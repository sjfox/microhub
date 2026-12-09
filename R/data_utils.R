## Script contains app-specific functions for data


# Reading the data for forecasting ----------------------------------------

parse_microhub_dates <- function(date) {
  date_chr <- as.character(date)
  numeric_parts <- regmatches(
    date_chr,
    regexec("^\\s*(\\d{1,2})[/-](\\d{1,2})[/-]\\d{2,4}\\s*$", date_chr)
  )
  first_part <- suppressWarnings(as.integer(vapply(
    numeric_parts,
    function(parts) if (length(parts) >= 3) parts[[2]] else NA_character_,
    character(1)
  )))

  ambiguous_order <- if (any(first_part > 12, na.rm = TRUE)) {
    "dmy"
  } else {
    "mdy"
  }

  parse_date_time(date_chr, orders = c("ymd", ambiguous_order)) |> as.Date()
}

# Plain note on how dates written with a day and month (04/10/2025) were
# read, with an example, so a wrong guess is caught before fitting. NULL when
# every date is written YYYY-MM-DD (unambiguous).
date_order_note <- function(date) {
  date_chr <- trimws(as.character(date))
  parts <- regmatches(date_chr, regexec("^(\\d{1,2})[/-](\\d{1,2})[/-](\\d{2,4})$", date_chr))
  keep <- lengths(parts) == 4
  if (!any(keep)) return(NULL)
  parts <- parts[keep]
  day_first <- any(suppressWarnings(as.integer(vapply(parts, `[[`, "", 2))) > 12, na.rm = TRUE)
  example <- date_chr[keep][[1]]
  read_as <- parse_microhub_dates(date_chr[keep])[[1]]
  if (is.na(read_as)) return(NULL)
  paste0("Dates were read as ", if (day_first) "day/month/year" else "month/day/year", ": ", example, " is ",
         as.integer(format(read_as, "%d")), " ", month.name[as.integer(format(read_as, "%m"))], " ",
         format(read_as, "%Y"), ". If that is wrong, write the dates as YYYY-MM-DD.")
}

# Datasets ------------------------------------------------------------------
# A weekly data file can hold several datasets (for example one per country),
# named in an optional `dataset` column. Each dataset is forecast on its own,
# with its own country (seasonal zone) and data type; its target groups (age
# groups, states) are fit together as usual. Files from MicroHub 2.1 named
# the column `retrospective_group`, which is still read.
DATASET_COL <- "dataset"
LEGACY_DATASET_COL <- "retrospective_group"

# The data with the dataset column under its current name, trimmed so
# "Argentina" and "Argentina " (a stray space from a spreadsheet) are one
# dataset.
normalize_dataset_column <- function(df) {
  if (is.null(df)) return(df)
  if (LEGACY_DATASET_COL %in% names(df) && !DATASET_COL %in% names(df)) {
    names(df)[names(df) == LEGACY_DATASET_COL] <- DATASET_COL
  }
  if (DATASET_COL %in% names(df)) df[[DATASET_COL]] <- trimws(as.character(df[[DATASET_COL]]))
  df
}

# The datasets in `df`, sorted; empty when it has no dataset column.
dataset_values <- function(df) {
  if (is.null(df) || !DATASET_COL %in% names(df)) return(character())
  v <- as.character(df[[DATASET_COL]])
  sort(unique(v[!is.na(v) & nzchar(v)]))
}

# One dataset's rows, without the dataset column; `df` itself when `dataset`
# is NULL or there is no dataset column.
dataset_slice <- function(df, dataset) {
  if (is.null(df) || is.null(dataset) || !DATASET_COL %in% names(df)) return(df)
  out <- df[as.character(df[[DATASET_COL]]) == dataset, , drop = FALSE]
  out[[DATASET_COL]] <- NULL
  out
}

# For checks that look at each target group's series on its own: the
# dataset folded into the target group's name, so the same age group in two
# countries is two series.
fold_dataset_into_group <- function(df) {
  if (is.null(df) || !DATASET_COL %in% names(df)) return(df)
  df$target_group <- paste0(df[[DATASET_COL]], " \u00b7 ", df$target_group)
  df[[DATASET_COL]] <- NULL
  df
}

read_raw_data <- function(file_path){
  ## Reads in the raw data and makes sure the date is nicely formatted
  data <- read_csv(
    file_path,
    col_types = cols(
      date = col_character(),
      target_group = col_character(),
      value = col_double(),
      .default = col_guess()
    )
  ) |>
    mutate(date = parse_microhub_dates(date))

  if ("population" %in% names(data)) {
    data <- data |> mutate(population = as.numeric(population))
  }

  normalize_dataset_column(data)
}

normalize_country_match_text <- function(value) {
  value |>
    tools::file_path_sans_ext() |>
    tolower() |>
    gsub("[^a-z0-9]+", " ", x = _) |>
    trimws()
}

country_from_upload_filename <- function(filename, epizone_data, default = "Paraguay") {
  if (is.null(filename) || is.na(filename) || !("COUNTRY" %in% names(epizone_data))) {
    return(default)
  }

  normalized_filename <- paste0(" ", normalize_country_match_text(basename(filename)), " ")
  countries <- unique(epizone_data$COUNTRY[!is.na(epizone_data$COUNTRY)])

  match_tbl <- tibble(
    country = countries,
    normalized_country = vapply(countries, normalize_country_match_text, character(1))
  ) |>
    mutate(
      is_match = vapply(
        normalized_country,
        function(country_text) {
          grepl(
            paste0(" ", country_text, " "),
            normalized_filename,
            fixed = TRUE
          )
        },
        logical(1)
      )
    ) |>
    filter(
      nchar(normalized_country) > 0,
      is_match
    ) |>
    mutate(match_length = nchar(normalized_country)) |>
    arrange(desc(match_length), country)

  if (nrow(match_tbl) == 0) {
    return(default)
  }

  match_tbl$country[[1]]
}

check_overall_completeness <- function(df){
  ## Checking to see if target groups sum to the overall category

  # Get vector of target groups
  target_groups <- df |>
    distinct(target_group) |>
    pull()

  # Check if "overall" category equals the sum of individual components
  overall_df <- df |>
    filter(!target_group == "Overall") |>
    summarize(target_sum = sum(value), .by = c("date")) |>
    left_join(
      df |> filter(target_group == "Overall"),
      by = join_by(date)
    ) |>
    mutate(overall_equal_sum = ifelse(target_sum == value, TRUE, FALSE))

  # Set `overall` reactive var to single_target or aggregate
  # If any of the dates the total of the target groups doesn't equal the overall
  # Only safe thing to do is assume the overall isn't aggregated
  ifelse(any(overall_df$overall_equal_sum == FALSE),
         "single_target",
         "aggregate")
}

get_weeks_to_drop <- function(data_to_drop){
  ## Takes the character input and outputs a numeric value
  switch(
    data_to_drop,
    "0 weeks" = 0,
    "1 week" = 1,
    "2 week" = 2,
    "3 week" = 3,
    "4 week" = 4,
    stop("Invalid data_to_drop option")
  )
}

## Most models forecast forward from each group's own last week, while the
## reference date and horizons are set from the latest week overall. When a
## group is a week or two behind (common for small jurisdictions), its
## forecasts would be labelled with the wrong target weeks. Trim every group
## back to the latest week that all groups have, as long as the lag is short.
## Groups that stopped reporting long ago (> max_lag_weeks) are left alone.
align_group_end_dates <- function(df, max_lag_weeks = 4L) {
  if (nrow(df) == 0 || !"target_group" %in% names(df)) return(df)
  ends <- df |>
    dplyr::filter(!is.na(value)) |>
    dplyr::group_by(target_group) |>
    dplyr::summarise(last_date = max(as.Date(date)), .groups = "drop")
  if (nrow(ends) < 2) return(df)
  latest <- max(ends$last_date)
  lag_weeks <- as.numeric(latest - ends$last_date) / 7
  recent <- ends$last_date[lag_weeks <= max_lag_weeks]
  common_end <- min(recent)
  if (common_end >= latest) return(df)
  df |> dplyr::filter(as.Date(date) <= common_end)
}

## A model can return missing or infinite values for a group whose series is
## too short or all zeros. Drop those groups (all of their rows) instead of
## letting them break plots, ensembles and scoring; report which were dropped.
drop_invalid_forecast_groups <- function(forecast_df) {
  # Groups a model skipped on purpose (see fit_groups_safely()) come back as an
  # attribute, so they are reported alongside groups with invalid values.
  skipped <- skipped_groups(forecast_df)
  if (is.null(forecast_df) || nrow(forecast_df) == 0) {
    return(list(data = forecast_df, dropped = names(skipped), reasons = skipped))
  }
  bad <- unique(as.character(forecast_df$target_group[!is.finite(as.numeric(forecast_df$value))]))
  bad <- setdiff(bad, names(skipped))
  reasons <- c(skipped, stats::setNames(rep("missing or infinite values", length(bad)), bad))
  if (length(reasons) == 0) {
    return(list(data = forecast_df, dropped = character(), reasons = character()))
  }
  data <- forecast_df[!as.character(forecast_df$target_group) %in% bad, , drop = FALSE]
  attr(data, "skipped_groups") <- NULL
  list(data = data, dropped = names(reasons), reasons = reasons)
}

# Groups a model left out, as a named character vector (group = reason).
skipped_groups <- function(forecast_df) {
  out <- attr(forecast_df, "skipped_groups", exact = TRUE)
  if (is.null(out)) character() else out
}

# One line per left-out group, e.g. "MA (fewer than 2 weeks of data)".
describe_skipped_groups <- function(reasons) {
  if (length(reasons) == 0) return("")
  paste0(names(reasons), " (", unname(reasons), ")", collapse = "; ")
}

# Fit each group on its own so that one group the model can't handle (too
# short, all zeros, no analogs) is left out instead of stopping the forecast
# for every group. `fit_one(group_name)` returns that group's forecast rows.
# Skipped groups and their reasons are attached as attr(, "skipped_groups");
# if every group fails, the first group's error is raised as before.
fit_groups_safely <- function(groups, fit_one) {
  reasons <- character()
  results <- vector("list", length(groups))
  first_error <- NULL
  for (i in seq_along(groups)) {
    results[[i]] <- tryCatch(fit_one(groups[[i]]), error = function(e) {
      if (is.null(first_error)) first_error <<- e
      reasons[[as.character(groups[[i]])]] <<- conditionMessage(e)
      NULL
    })
  }
  if (length(groups) > 0 && length(reasons) == length(groups)) stop(first_error)
  out <- dplyr::bind_rows(results)
  if (length(reasons) > 0) attr(out, "skipped_groups") <- reasons
  out
}

get_fcast_data <- function(df,
                           forecast_date,
                           data_to_drop,
                           excluded_seasons = NULL,
                           zone = NULL){
  ## This takes the raw data and makes sure that:
  ## the most recent data are set before the forecast data and
  ## removes the correct number of recent weeks

  ## First make sure you get the data frame to before the forecast date
  ## We allow keeping data on the forecast date, because theoretically
  ## You could produce the data and make your forecast for the future on the same day
  df <-   df |>
    filter(date <= forecast_date)




  ## Now find the most recent n dates that will be removed
  dates_to_remove <- df |>
    dplyr::distinct(date) |>
    dplyr::arrange(dplyr::desc(date)) |>
    dplyr::slice_head(n = get_weeks_to_drop(data_to_drop)) |>
    dplyr::pull(date)

  df <- df |>
    dplyr::filter(!(date %in% dates_to_remove)) |>
    arrange(date) |>
    align_group_end_dates()

  ## Optionally leave whole seasons out of training (e.g. pandemic years),
  ## closing the gap so models see one continuous weekly series.
  if (length(excluded_seasons) > 0) {
    df <- remove_seasons(df, excluded_seasons, zone)
  }
  df
}

get_plot_data <- function(df,
                           forecast_date,
                           data_to_drop){
  ## This takes the raw data and gets the data for plotting
  ## The key difference with the fcast data is that includes the
  ## data that are supposed to be dropped rather than removing them

  ## First make sure you get the data frame to before the forecast date
  ## We allow keeping data on the forecast date, because theoretically
  ## You could produce the data and make your forecast for the future on the same day
  df <-   df |>
    filter(date <= forecast_date)


  ## Now find the most recent n dates that will be removed
  dates_to_remove <- df |>
    dplyr::distinct(date) |>
    dplyr::arrange(dplyr::desc(date)) |>
    dplyr::slice_head(n = get_weeks_to_drop(data_to_drop)) |>
    dplyr::pull(date)

  df |>
    mutate(dropped_week = (date %in% dates_to_remove)) |>
    arrange(date)
}



get_fcast_horizon <- function(fcast_horizon,
                              data_df,
                              forecast_date){
  ## Calculates the total weeks of forecasts needed accounting for any
  ## gap between the last available training date and the first forecast week

  reference_date <- get_reference_date(
    data_df = data_df,
    forecast_date = forecast_date
  )

  most_recent_date <- data_df |>
    pull(date) |>
    as.Date() |>
    max(na.rm = TRUE)

  bridge_weeks <- max(
    0,
    as.integer(as.numeric(difftime(reference_date, most_recent_date, units = "days")) / 7) - 1
  )

  fcast_horizon + bridge_weeks
}



# Validation functions for data -------------------------------------------
# Function to validate data
## Infer whether a value column holds counts or 0-1 proportions, for use as
## the DEFAULT of the Data Type control on upload. The user can always
## override; this only picks the starting position.
##
## The obvious rule -- "everything in [0, 1] means proportion" -- is not quite
## safe on its own, because count data legitimately lands there: a rare outcome
## in a small jurisdiction gives a column of 0s and 1s, as do early-season weeks
## for almost any respiratory target. Integrality breaks the tie, since a
## genuine proportion series will essentially always contain a non-integer.
##
## Ambiguity therefore resolves to `default` ("count"), which is both the app's
## historical default and the lenient one for validation: every valid
## proportion row is also a valid count row, so a wrong guess here surfaces as
## a control the user flips rather than as a rejected upload.
detect_data_type <- function(values, default = "count") {
  values <- suppressWarnings(as.numeric(values))
  values <- values[!is.na(values) & is.finite(values)]

  if (length(values) == 0) {
    return(default)
  }

  # Negative values are invalid for both types; "count" gives the clearer
  # error message from validate_data(), so don't steer toward "proportion".
  if (any(values < 0)) {
    return("count")
  }

  # Anything above 1 cannot be a proportion on microhub's 0-1 scale.
  if (any(values > 1)) {
    return("count")
  }

  # Everything is within [0, 1]. All-integer means 0/1 counts, not proportions.
  if (all(values == floor(values))) {
    return(default)
  }

  "proportion"
}

## Detect a type per dataset, for a file of several datasets, where each
## dataset has its own Data Type. Returns a named
## list keyed by group value.
detect_data_type_by_group <- function(values, groups, default = "count") {
  groups <- as.character(groups)
  split_values <- split(values, groups)

  stats::setNames(
    lapply(split_values, detect_data_type, default = default),
    names(split_values)
  )
}

# The message for values that do not fit `data_type`, or NULL.
data_type_value_error <- function(values, data_type = "count") {
  if (identical(data_type, "proportion")) {
    if (any(values < 0 | values > 1, na.rm = TRUE)) {
      return("The 'value' column contains values outside the 0-1 range. Proportions must be expressed as a fraction between 0 and 1 (e.g. 0.42, not 42 or 42%).")
    }
    return(NULL)
  }
  if (any(values < 0, na.rm = TRUE)) return("The 'value' column contains negative values. Counts must be zero or positive.")
  # Counts models round forecasts to whole numbers, which would turn
  # proportions like 0.04 into 0. Refuse rather than silently do that.
  if (all(values <= 1, na.rm = TRUE) && any(abs(values - round(values)) > 1e-8, na.rm = TRUE)) {
    return("Every value is between 0 and 1 and some are fractions, so this looks like proportion data. Choose \"Proportion (0-1)\" as the data type, or upload counts.")
  }
  NULL
}

# Messages for data that do not fit the chosen data type: one type, or for a
# file of several datasets a named list with one type per dataset.
data_type_errors <- function(data, data_type, group_col = NULL) {
  values <- suppressWarnings(as.numeric(data$value))
  if (is.list(data_type) && !is.null(group_col) && group_col %in% names(data)) {
    groups <- as.character(data[[group_col]])
    return(unlist(lapply(names(data_type), function(g) {
      msg <- data_type_value_error(values[groups == g], data_type[[g]])
      if (!is.null(msg)) paste0("Dataset \"", g, "\": ", msg)
    })))
  }
  msg <- data_type_value_error(values, as.character(unlist(data_type))[1])
  if (is.null(msg)) character() else msg
}

# Checks an uploaded weekly data file, for either workflow. The data type is
# taken from the scale of the values (per dataset when `group_col` is in the
# file), and the file is checked against it. Returns the data when it passes.
check_weekly_upload <- function(datapath, fallback_type = "count", group_col = DATASET_COL) {
  tryCatch(check_weekly_upload_inner(utf8_csv_path(datapath), fallback_type, group_col),
           error = function(e) list(ok = FALSE, errors = paste("The file could not be read:", conditionMessage(e)),
                                    data = NULL, data_type = fallback_type, group_data_type = NULL, has_groups = FALSE))
}

# A CSV that is not valid UTF-8 (one saved from Excel on Windows, with names
# like "S\u00e3o Paulo" in Windows-1252) is converted to a UTF-8 copy, whose
# path is returned; otherwise `datapath` itself.
utf8_csv_path <- function(datapath) {
  bytes <- readBin(datapath, "raw", file.info(datapath)$size)
  text <- rawToChar(bytes[bytes != as.raw(0)])
  if (validUTF8(text)) return(datapath)
  converted <- iconv(text, from = "windows-1252", to = "UTF-8")
  if (is.na(converted)) converted <- iconv(text, from = "latin1", to = "UTF-8")
  out <- tempfile(fileext = ".csv")
  con <- file(out, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(converted)), con)
  out
}

check_weekly_upload_inner <- function(datapath, fallback_type, group_col) {
  peek <- normalize_dataset_column(tryCatch(readr::read_csv(datapath, show_col_types = FALSE), error = function(e) NULL))
  has_values <- !is.null(peek) && "value" %in% names(peek)
  has_groups <- !is.null(group_col) && !is.null(peek) && group_col %in% names(peek)
  detected <- if (has_values) tryCatch(detect_data_type(peek$value), error = function(e) fallback_type) else fallback_type
  group_types <- if (has_groups && has_values) detect_data_type_by_group(peek$value, peek[[group_col]]) else NULL
  errors <- tryCatch(unlist(validate_data(datapath, data_type = if (has_groups) NULL else detected), recursive = TRUE),
                     error = function(e) paste("Error:", conditionMessage(e)))
  data <- if (length(errors) == 0) read_raw_data(datapath) else NULL
  if (!is.null(data) && has_groups) errors <- data_type_errors(data, group_types, group_col)
  if (length(errors) > 0) data <- NULL
  list(ok = length(errors) == 0, errors = unname(errors), data = data,
       data_type = detected, group_data_type = group_types, has_groups = has_groups)
}

validate_data <- function(file, data_type = "count") {
  error_list <- list()
  df <- read_csv(file, show_col_types = FALSE)
  if (LEGACY_DATASET_COL %in% names(df) && !DATASET_COL %in% names(df)) {
    names(df)[names(df) == LEGACY_DATASET_COL] <- DATASET_COL
  }

  # Check 1: Does the csv have the required columns?
  curr_cols <- colnames(df)
  req_cols <- c("date", "target_group", "value")
  check1 <- all(req_cols %in% curr_cols)

  if (!check1) {
    missing_cols <- setdiff(req_cols, curr_cols)
    error_list$check1 <-
      paste(
        "Missing columns:",
        paste(missing_cols, collapse = ", ")
      )
    # Cannot continue further checks without required columns
    return(error_list)
  }

  # Check 2: Are dates parseable?
  parsed_dates <- suppressWarnings(parse_microhub_dates(df$date))
  bad_dates <- df$date[is.na(parsed_dates)]
  if (length(bad_dates) > 0) {
    example <- head(bad_dates, 3) |> paste(collapse = ", ")
    error_list$check2 <- paste0(
      "The 'date' column contains values that could not be parsed as dates (e.g., ", example, "). ",
      "Ensure dates are in YYYY-MM-DD, MM/DD/YYYY, MM-DD-YYYY, DD/MM/YYYY, or DD-MM-YYYY format."
    )
  }

  # Check 3: Is value numeric and non-negative? The values are checked as
  # written: read_csv() would guess "1,234" as a number here, but the data are
  # read with value = col_double(), which would make it missing.
  raw_values <- trimws(readr::read_csv(file, col_types = readr::cols(.default = readr::col_character()),
                                       show_col_types = FALSE)$value)
  written <- !is.na(raw_values) & nzchar(raw_values) & raw_values != "NA"
  unreadable <- written & is.na(suppressWarnings(as.numeric(raw_values)))
  if (any(unreadable)) {
    example <- head(unique(raw_values[unreadable]), 3) |> paste(collapse = ", ")
    error_list$check3 <- paste0(
      "The 'value' column must contain numbers only. Non-numeric values found: ", example, ". ",
      if (any(grepl(",", raw_values[unreadable], fixed = TRUE)))
        "Remove thousands separators and use a point for decimals (1234.5, not 1,234 or 1234,5)." else ""
    )
  } else if (!is.numeric(df$value) && !all(is.na(df$value))) {
    non_numeric <- unique(df$value[suppressWarnings(is.na(as.numeric(df$value)))])
    example <- head(non_numeric, 3) |> paste(collapse = ", ")
    error_list$check3 <- paste0(
      "The 'value' column must contain numbers only. Non-numeric values found: ", example, "."
    )
  } else {
    # Check 3b: value must be within the valid range for the selected data type
    # (skipped with data_type = NULL: a file of several datasets is checked
    # per dataset by data_type_errors()).
    range_error <- if (is.null(data_type)) NULL else data_type_value_error(df$value, data_type)
    if (!is.null(range_error)) error_list$check3b <- range_error

    # Check 3c: No missing values
    n_na <- sum(is.na(df$value))
    if (n_na > 0) {
      error_list$check3c <- paste0(
        "The 'value' column contains ", n_na, " missing (NA) value(s). All rows must have a count."
      )
    }
  }

  # An optional `dataset` column holds several datasets (e.g. one per
  # country), each forecast on its own. The duplicate-row and gap checks
  # below are then per dataset as well as per target group, and every
  # dataset must cover the same weeks (one forecast date, or one range of
  # past forecast weeks, applies to all of them).
  curr_cols <- colnames(df)
  has_group_col <- DATASET_COL %in% curr_cols
  dup_key_cols <- if (has_group_col) c(DATASET_COL, "date", "target_group") else c("date", "target_group")
  gap_group_cols <- if (has_group_col) c(DATASET_COL, "target_group") else "target_group"

  if (has_group_col) {
    # Trimmed as read_raw_data() will, so the checks see the same datasets.
    df[[DATASET_COL]] <- trimws(as.character(df[[DATASET_COL]]))

    blank_groups <- sum(is.na(df[[DATASET_COL]]) | !nzchar(df[[DATASET_COL]]))
    if (blank_groups > 0) {
      error_list$check_group <- paste0(
        "The 'dataset' column contains ", blank_groups,
        " blank or missing value(s). Every row must name its dataset when this column is used."
      )
    }
  }

  # Check 4: No duplicate (date, target_group[, dataset]) combinations
  dup_counts <- df |>
    dplyr::count(dplyr::across(dplyr::all_of(dup_key_cols))) |>
    dplyr::filter(n > 1)
  if (nrow(dup_counts) > 0) {
    example_row <- dup_counts[1, ]
    combo_label <- paste(
      vapply(dup_key_cols, function(col) paste0(col, "=", example_row[[col]]), character(1)),
      collapse = ", "
    )
    error_list$check4 <- paste0(
      "Duplicate rows found for ", nrow(dup_counts), " combination(s) of ",
      paste(dup_key_cols, collapse = "/"), " ",
      "(e.g., ", combo_label, "). ",
      "Each combination must appear exactly once."
    )
  }

  # Check 5: No gaps > 1 week in the date sequence (per target_group, and per
  # dataset when that column is present)
  if (!is.null(parsed_dates) && sum(!is.na(parsed_dates)) > 1) {
    df_dates <- df |>
      dplyr::mutate(parsed_date = parsed_dates) |>
      dplyr::filter(!is.na(parsed_date)) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(gap_group_cols))) |>
      dplyr::arrange(parsed_date) |>
      dplyr::mutate(gap_days = as.numeric(difftime(parsed_date, dplyr::lag(parsed_date), units = "days"))) |>
      dplyr::filter(!is.na(gap_days) & gap_days > 8) |>  # allow up to 8 days to handle rounding
      dplyr::ungroup()

    if (nrow(df_dates) > 0) {
      example_row <- df_dates[1, ]
      prev_date <- example_row$parsed_date - lubridate::days(round(example_row$gap_days))
      group_label <- if (has_group_col) {
        paste0("dataset '", example_row[[DATASET_COL]], "', target group '", example_row$target_group, "'")
      } else {
        paste0("group '", example_row$target_group, "'")
      }
      error_list$check5 <- paste0(
        "Missing weeks detected in the time series ",
        "(e.g., gap between ", format(prev_date, "%Y-%m-%d"), " and ",
        format(example_row$parsed_date, "%Y-%m-%d"), " in ", group_label, "). ",
        "The data should have one row per week per target group."
      )
    }
  }

  # Check 6: With datasets, every dataset must cover the same weeks.
  if (has_group_col && !is.null(parsed_dates) && sum(!is.na(parsed_dates)) > 0) {
    group_dates <- df |>
      dplyr::mutate(parsed_date = parsed_dates) |>
      dplyr::filter(!is.na(parsed_date), !is.na(.data[[DATASET_COL]]), nzchar(.data[[DATASET_COL]])) |>
      dplyr::distinct(.data[[DATASET_COL]], parsed_date)

    if (nrow(group_dates) > 0) {
      date_sets <- split(group_dates$parsed_date, group_dates[[DATASET_COL]])
      reference_group <- names(date_sets)[[1]]
      reference_dates_set <- sort(unique(date_sets[[reference_group]]))
      mismatched <- names(date_sets)[
        vapply(date_sets, function(x) !identical(sort(unique(x)), reference_dates_set), logical(1))
      ]

      if (length(mismatched) > 0) {
        error_list$check6 <- paste0(
          "Every dataset must cover the same weeks. ",
          "Dataset(s) with different weeks than '", reference_group, "': ",
          paste(mismatched, collapse = ", "), "."
        )
      }
    }
  }

  return(error_list)
}

# Function to validate population data

# validate_population <- function(file) {
#   error_list <- list()
#   df <- read.csv(file)
#
#   # Check 1: Does the csv have the required columns?
#   curr_cols <- colnames(df)
#   req_cols <- c("target_group", "population")
#   check1 <- all(req_cols %in% curr_cols)
#
#   if (!check1) {
#     missing_cols <- setdiff(req_cols, curr_cols)
#     error_list$check1 <-
#       paste(
#         "Missing columns:",
#         paste(missing_cols, collapse = ", ")
#       )
#   }
#
#   return(error_list)
# }

## Data-type-aware clipping + rounding applied to every model's final output.
## Centralizing this here (rather than inside each fit_process_*()) means a
## model that hasn't been updated to respect the proportion scale internally
## still can't emit an impossible value (negative, or above 1 for a
## proportion), and rounding precision matches the scale of the number.
finalize_forecast_value <- function(value, data_type = "count") {
  value <- pmax(as.numeric(value), 0)

  if (identical(data_type, "proportion")) {
    value <- pmin(value, 1)
    round(value, 4)
  } else {
    round(value, 0)
  }
}

## Format the forecasts for final use
get_reference_date <- function(data_df, forecast_date) {
  data_dates <- data_df |>
    pull(date) |>
    as.Date()

  if (length(data_dates) == 0 || all(is.na(data_dates))) {
    stop("data_df must contain at least one valid date")
  }

  weekday_counts <- table(lubridate::wday(data_dates, week_start = 1))
  series_weekday <- as.integer(names(weekday_counts)[which.max(weekday_counts)])

  forecast_date <- as.Date(forecast_date)
  forecast_weekday <- lubridate::wday(forecast_date, week_start = 1)
  days_ahead <- (series_weekday - forecast_weekday) %% 7

  if (days_ahead == 0) {
    days_ahead <- 7
  }

  forecast_date + days(days_ahead)
}

format_forecasts <- function(forecast_df,
                             model_name,
                             data_df,
                             data_to_drop,
                             forecast_date,
                             forecast_output = "all",
                             data_type = "count",
                             growth_cap = FALSE){

  ## Optional safeguard: cap implausibly fast growth (R/forecast_checks.R).
  ## data_df is the training data the model saw, so its last week anchors k.
  checked <- drop_invalid_forecast_groups(forecast_df)
  if (length(checked$dropped) > 0) {
    warning(
      model_name, " could not produce a valid forecast for: ",
      describe_skipped_groups(checked$reasons),
      ". These groups are left out.",
      call. = FALSE
    )
  }
  forecast_df <- checked$data

  if (isTRUE(growth_cap)) {
    forecast_df <- apply_growth_cap(forecast_df, data_df, data_type)
  }

  reference_date <- get_reference_date(
    data_df = data_df,
    forecast_date = forecast_date
  )

  most_recent_date <- data_df |>
    pull(date) |>
    as.Date() |>
    max(na.rm = TRUE)

  bridge_weeks <- max(
    0,
    as.integer(as.numeric(difftime(reference_date, most_recent_date, units = "days")) / 7) - 1
  )

  formatted_forecasts <- forecast_df |>
    mutate(reference_date = reference_date,
           horizon = horizon-bridge_weeks-1,
           target_end_date = reference_date + weeks(horizon),
           model = model_name
    ) |>
    dplyr::select(
      model,
      reference_date,
      horizon,
      target_end_date,
      target_group,
      output_type,
      output_type_id,
      value
    ) |>
    dplyr::mutate(value = finalize_forecast_value(value, data_type))

  if (identical(forecast_output, "horizon_gte_0")) {
    formatted_forecasts <- formatted_forecasts |>
      filter(horizon >= 0)
  } else if (!identical(forecast_output, "all")) {
    stop("Invalid forecast_output option")
  }

  formatted_forecasts
}

# Respiratory seasons ===========================================================
# One season definition for the whole app. A season starts at the zone's
# usual off-season low point: MMWR week 31 (late July/early August) in the
# northern zones A-C, MMWR week 5 (early February) in the southern zones D-E.
# Seasons are identified internally by the MMWR year in which they start.

season_start_week <- function(zone) {
  zone <- if (length(zone) == 0 || is.null(zone) || is.na(zone[1])) "" else toupper(as.character(zone[1]))
  if (zone %in% c("D", "E")) 5L else 31L
}

#' MMWR year in which each date's season starts.
season_start_year <- function(dates, zone) {
  mmwr <- MMWRweek::MMWRweek(as.Date(dates))
  start <- season_start_week(zone)
  as.integer(ifelse(mmwr[["MMWRweek"]] >= start, mmwr[["MMWRyear"]], mmwr[["MMWRyear"]] - 1L))
}

#' First day (Sunday) of each season.
season_start_date <- function(season_years, zone) {
  season_years <- as.integer(season_years)
  MMWRweek::MMWRweek2Date(season_years, rep(season_start_week(zone), length(season_years)))
}

#' Number of weeks in each season (52 or 53).
season_length_weeks <- function(season_years, zone) {
  as.integer(round(as.numeric(season_start_date(season_years + 1L, zone) -
                                season_start_date(season_years, zone)) / 7))
}

#' 1-based week of the season for each date.
season_week_of <- function(dates, zone) {
  dates <- as.Date(dates)
  start <- season_start_date(season_start_year(dates, zone), zone)
  as.integer(floor(as.numeric(dates - start) / 7)) + 1L
}

#' Display label: "2020-21" for northern zones, "2020" for southern zones,
#' whose seasons sit within one calendar year.
season_label <- function(season_years, zone) {
  season_years <- as.integer(season_years)
  if (season_start_week(zone) == 5L) {
    as.character(season_years)
  } else {
    paste0(season_years, "-", sprintf("%02d", (season_years + 1L) %% 100L))
  }
}

#' Seasons present in a dataset: one row per season with its label, the
#' first and last data dates, whether the data cover only part of it, and
#' whether it is the current season (the one containing the latest date).
list_data_seasons <- function(dates, zone) {
  dates <- sort(unique(as.Date(dates)))
  empty <- tibble::tibble(season = integer(), label = character(), first_date = as.Date(character()),
                          last_date = as.Date(character()), n_weeks = integer(),
                          partial = logical(), current = logical())
  if (length(dates) == 0) return(empty)
  seasons <- season_start_year(dates, zone)
  current <- season_start_year(max(dates), zone)
  tibble::tibble(date = dates, season = seasons) |>
    dplyr::group_by(season) |>
    dplyr::summarise(first_date = min(date), last_date = max(date), n_weeks = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(
      label = season_label(season, zone),
      partial = n_weeks < season_length_weeks(season, zone),
      current = season == current
    ) |>
    dplyr::select(season, label, first_date, last_date, n_weeks, partial, current)
}

#' Seasons that the "leave out the COVID-19 pandemic seasons" shortcut picks:
#' the seasons starting in 2020 and 2021 (Jul 2020 - Jul 2022 in the north,
#' Feb 2020 - Jan 2022 in the south).
pandemic_season_years <- function() c(2020L, 2021L)

#' Remove whole seasons from training data and close the gap.
#'
#' Every row in an excluded season is dropped, and all EARLIER rows move
#' forward by the combined length of the excluded seasons after them, so the
#' remaining data form one continuous weekly series. Rows after the last
#' excluded season keep their real dates, so forecasts still start from the
#' real latest week. Each moved row stays in the same week of its season, to
#' within one week when a 53-week season is involved.
#'
#' The current season (the one containing the latest date) is never removed,
#' and seasons with no data are ignored. The result carries attributes
#' `removed_seasons` (season start years actually removed) and `season_joins`
#' (one row per target group and join: the real date of the first week after
#' the join, the values either side, and the jump relative to that group's
#' typical week-to-week change).
remove_seasons <- function(df, excluded_seasons, zone) {
  if (is.null(df) || nrow(df) == 0 || length(excluded_seasons) == 0) return(df)
  dates <- as.Date(df$date)
  seasons <- season_start_year(dates, zone)
  current <- season_start_year(max(dates), zone)
  excluded <- sort(unique(as.integer(excluded_seasons)))
  excluded <- excluded[excluded != current & excluded %in% seasons]
  if (length(excluded) == 0) return(df)

  lengths <- stats::setNames(season_length_weeks(excluded, zone), excluded)
  keep <- !(seasons %in% excluded)
  kept_seasons <- seasons[keep]
  unique_kept <- sort(unique(kept_seasons))
  shift_by_season <- vapply(unique_kept, function(s) sum(lengths[excluded > s]), numeric(1))
  shift_weeks <- shift_by_season[match(kept_seasons, unique_kept)]

  out <- df[keep, , drop = FALSE]
  real_dates <- dates[keep]
  out$date <- real_dates + 7 * shift_weeks
  if (inherits(df$date, "Date")) out$date <- as.Date(out$date)

  # Joins: the first kept week after each run of excluded seasons, if any
  # earlier data were moved up against it.
  join_real_dates <- vapply(split(excluded, cumsum(c(1, diff(excluded) != 1))), function(block) {
    after <- real_dates[kept_seasons > max(block)]
    before <- real_dates[kept_seasons < min(block)]
    if (length(after) == 0 || length(before) == 0) NA_real_ else as.numeric(min(after))
  }, numeric(1))
  join_real_dates <- as.Date(stats::na.omit(join_real_dates), origin = "1970-01-01")
  joins <- season_join_jumps(out, real_dates, join_real_dates)

  attr(out, "removed_seasons") <- excluded
  attr(out, "season_joins") <- joins
  out
}

# Size of the step at each join, per target group, relative to that group's
# median absolute week-to-week change.
season_join_jumps <- function(shifted, real_dates, join_real_dates) {
  empty <- tibble::tibble(target_group = character(), join_date = as.Date(character()),
                          model_date = as.Date(character()),
                          before = numeric(), after = numeric(), ratio = numeric())
  if (length(join_real_dates) == 0) return(empty)
  df <- tibble::tibble(target_group = as.character(shifted$target_group),
                       date = as.Date(shifted$date), real_date = real_dates, value = shifted$value) |>
    dplyr::arrange(target_group, date)
  rows <- lapply(split(df, df$target_group), function(g) {
    typical <- stats::median(abs(diff(g$value)), na.rm = TRUE)
    lapply(join_real_dates, function(jd) {
      i <- match(jd, g$real_date)
      if (is.na(i) || i == 1) return(NULL)
      before <- g$value[i - 1]
      after <- g$value[i]
      tibble::tibble(target_group = g$target_group[1], join_date = jd, model_date = g$date[i],
                     before = before, after = after,
                     ratio = abs(after - before) / max(typical, .Machine$double.eps))
    })
  })
  out <- dplyr::bind_rows(unlist(rows, recursive = FALSE))
  if (nrow(out) == 0) empty else out
}

# What a forecast will use and cover, in words, for the Real-time forecast page: the latest
# week of data the models see, any recent weeks left out as incomplete, and
# the weeks being forecast (week 0 is the week of the forecast date, ending on
# get_reference_date()).
describe_forecast_weeks <- function(raw_data, forecast_date, weeks_to_drop = 0, horizon = 4) {
  if (is.null(raw_data) || nrow(raw_data) == 0 || length(forecast_date) != 1 || is.na(forecast_date)) return(NULL)
  forecast_date <- as.Date(forecast_date)
  available <- raw_data[!is.na(raw_data$date) & as.Date(raw_data$date) <= forecast_date, , drop = FALSE]
  if (nrow(available) == 0) {
    return(list(text = "There are no data on or before this forecast date. Choose a later date.", ok = FALSE))
  }
  dates <- sort(unique(as.Date(available$date)))
  n_drop <- max(0L, min(as.integer(weeks_to_drop), length(dates) - 1L))
  dropped <- utils::tail(dates, n_drop)
  used_last <- dates[length(dates) - n_drop]
  reference <- get_reference_date(available, forecast_date)
  horizon <- max(1L, as.integer(horizon))
  last_target <- reference + 7L * (horizon - 1L)
  day <- function(d) format(d, "%d %b %Y")
  span <- if (horizon == 1) day(reference) else
    paste0(format(reference, if (format(reference, "%Y") == format(last_target, "%Y")) "%d %b" else "%d %b %Y"),
           " \u2013 ", day(last_target))
  excluded <- if (n_drop == 0) "" else if (n_drop == 1) paste0(" (week ending ", day(dropped), " excluded)") else
    paste0(" (", n_drop, " weeks ending ", day(min(dropped)), " \u2013 ", day(max(dropped)), " excluded)")
  # Stale data: normally the latest data are from the week just before week
  # 0. Two or more weeks earlier (not counting weeks excluded on purpose)
  # means every forecast has to bridge a gap.
  gap_weeks <- as.integer(round(as.numeric(reference - max(dates)) / 7))
  stale <- gap_weeks >= 2
  stale_text <- if (stale) paste0(" The latest data are ", gap_weeks,
    " weeks before the first forecast week, so the forecast has to bridge that gap. Check the forecast date, or upload newer data.") else ""
  list(
    text = paste0("Latest data used: week ending ", day(used_last), excluded,
                  ". Forecasting weeks ending ", span, ".", stale_text),
    ok = TRUE, stale = stale, latest_used = used_last, reference_date = reference, last_target = last_target
  )
}

# Plain warnings for season joins (from leaving seasons out of training) where
# the two joined weeks differ by more than `factor` times the usual
# week-to-week change. `joins` is the "season_joins" attribute set by
# remove_seasons().
describe_large_season_joins <- function(joins, data_type = "count", factor = 4) {
  if (is.null(joins) || nrow(joins) == 0) return(character())
  big <- joins[is.finite(joins$ratio) & joins$ratio > factor, , drop = FALSE]
  fmt <- function(x) if (identical(data_type, "proportion")) format(signif(x, 2)) else format(round(x), big.mark = ",")
  vapply(seq_len(nrow(big)), function(i) sprintf(
    "%s: the join at %s jumps from %s to %s, about %.0f times the usual week-to-week change. This can distort forecasts.",
    big$target_group[i], format(big$join_date[i], "%d %b %Y"), fmt(big$before[i]), fmt(big$after[i]), big$ratio[i]),
    character(1))
}
