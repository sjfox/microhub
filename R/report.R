# Forecast report (PDF) =======================================================
# A short, plain report of the combined (ensemble) forecast for sharing. Page 1
# opens with a banner naming the country, the forecast date, the latest data
# and the models combined. Then, for each target group (two per page): the
# forecast plot (this season, last season faded, most likely value with 50%
# and 95% ranges) and a table of the forecast weeks with the same numbers.
#
# Fully translated (English, Spanish, Portuguese): every reader-facing string
# lives in .report_tr, and numbers and dates are localised. Pure base-R pdf()
# + ggplot2 + cowplot + gridExtra (no LaTeX or pandoc). External calls are
# namespaced so the module can be sourced on its own for testing.

`%||%` <- function(a, b) if (is.null(a)) b else a  # matches shiny's; for standalone sourcing

# ---- palette (Northern Arizona University brand: True Blue navy + Gold) -----
.report_palette <- list(
  banner = "#003466", accent = "#F1B300", zebra = "#EEF2F7",
  this_obs = "#1A1A1A", last_obs = "#C2792B", median = "#1F4E8C",
  band50 = "#7FA3CC", band95 = "#C7D6E8", dropped = "#C8102E", footer = "grey38")

# ---- translations ----------------------------------------------------------
# en holds every key (the fallback); es and pt override per key.
.report_tr <- list(
  en = list(
    thousands = ",", decimal = ".", de_dates = FALSE,
    month_abbr = c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"),
    month_full = c("January","February","March","April","May","June","July","August","September","October","November","December"),
    na_value = "n/a",
    title = "Forecast report",
    error_title = "Report could not be generated",
    error_body = "MicroHub could not build the forecast report from the current run. The application is still running; check that a combined forecast has been produced, then try downloading again.",
    subtitle = "Combined forecast issued %s  \u00b7  data through week ending %s",
    models_line = "Combines %s (%s of the models).",
    method_median = "median", method_mean = "mean", method_linear_pool = "linear pool",
    excluded_line = " The latest %d week(s) of data were left out as incomplete.",
    how_to_read = "The line is the most likely value. The dark band is where the true value should fall about half the time (50% range); the light band, about 95 times in 100 (95% range).",
    axis_x = "Week ending",
    axis_y_count = "Weekly count",
    axis_y_proportion = "Weekly proportion",
    legend_median = "Most likely",
    legend_excluded = "Left out (incomplete)",
    legend_50 = "50% range",
    legend_95 = "95% range",
    legend_last_week = "Last week used",
    tbl_week = "Week ending", tbl_median = "Most likely", tbl_50 = "50% range", tbl_95 = "95% range",
    range_sep = " - ",
    season_fmt = "%d season",
    season_fmt2 = "%d-%02d season",
    footer_issued = "forecast issued",
    footer_page = "Page %d of %d",
    groups = list(Overall = "Overall", Adults = "Adults", Pediatrics = "Pediatrics")
  ),
  es = list(
    thousands = ".", decimal = ",", de_dates = TRUE,
    month_abbr = c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic"),
    month_full = c("enero","febrero","marzo","abril","mayo","junio","julio","agosto","septiembre","octubre","noviembre","diciembre"),
    na_value = "n/d",
    title = "Informe de pron\u00f3stico",
    error_title = "No se pudo generar el informe",
    error_body = "MicroHub no pudo generar el informe de pron\u00f3stico a partir de la ejecuci\u00f3n actual. La aplicaci\u00f3n sigue en funcionamiento; verifique que se haya producido un pron\u00f3stico combinado e intente descargarlo de nuevo.",
    subtitle = "Pron\u00f3stico combinado emitido el %s  \u00b7  datos hasta la semana que termina el %s",
    models_line = "Combina %s (%s de los modelos).",
    method_median = "mediana", method_mean = "media", method_linear_pool = "agregaci\u00f3n lineal",
    excluded_line = " Se excluyeron las %d semana(s) m\u00e1s recientes por estar incompletas.",
    how_to_read = "La l\u00ednea es el valor m\u00e1s probable. La banda oscura es donde el valor real deber\u00eda caer aproximadamente la mitad de las veces (intervalo del 50%); la banda clara, unas 95 de cada 100 veces (intervalo del 95%).",
    axis_x = "Semana que termina el",
    axis_y_count = "Recuento semanal",
    axis_y_proportion = "Proporci\u00f3n semanal",
    legend_median = "M\u00e1s probable",
    legend_excluded = "Excluidas (incompletas)",
    legend_50 = "Intervalo del 50%",
    legend_95 = "Intervalo del 95%",
    legend_last_week = "\u00daltima semana utilizada",
    tbl_week = "Semana que termina", tbl_median = "M\u00e1s probable", tbl_50 = "Intervalo del 50%", tbl_95 = "Intervalo del 95%",
    season_fmt = "temporada %d",
    season_fmt2 = "temporada %d-%02d",
    footer_issued = "pron\u00f3stico emitido",
    footer_page = "P\u00e1gina %d de %d",
    groups = list(Overall = "Totales", Adults = "Adultos", Pediatrics = "Pedi\u00e1tricos")
  ),
  pt = list(
    thousands = ".", decimal = ",", de_dates = TRUE,
    month_abbr = c("jan","fev","mar","abr","mai","jun","jul","ago","set","out","nov","dez"),
    month_full = c("janeiro","fevereiro","mar\u00e7o","abril","maio","junho","julho","agosto","setembro","outubro","novembro","dezembro"),
    na_value = "n/d",
    title = "Relat\u00f3rio de previs\u00e3o",
    error_title = "N\u00e3o foi poss\u00edvel gerar o relat\u00f3rio",
    error_body = "O MicroHub n\u00e3o conseguiu gerar o relat\u00f3rio de previs\u00e3o a partir da execu\u00e7\u00e3o atual. O aplicativo continua em funcionamento; verifique se uma previs\u00e3o combinada foi gerada e tente baix\u00e1-lo novamente.",
    subtitle = "Previs\u00e3o combinada emitida em %s  \u00b7  dados at\u00e9 a semana que termina em %s",
    models_line = "Combina %s (%s dos modelos).",
    method_median = "mediana", method_mean = "m\u00e9dia", method_linear_pool = "agrega\u00e7\u00e3o linear",
    excluded_line = " As %d semana(s) mais recentes foram exclu\u00eddas por estarem incompletas.",
    how_to_read = "A linha \u00e9 o valor mais prov\u00e1vel. A faixa escura \u00e9 onde o valor real deve cair cerca de metade das vezes (faixa de 50%); a faixa clara, cerca de 95 em cada 100 vezes (faixa de 95%).",
    axis_x = "Semana que termina em",
    axis_y_count = "Contagem semanal",
    axis_y_proportion = "Propor\u00e7\u00e3o semanal",
    legend_median = "Mais prov\u00e1vel",
    legend_excluded = "Exclu\u00eddas (incompletas)",
    legend_50 = "Faixa de 50%",
    legend_95 = "Faixa de 95%",
    legend_last_week = "\u00daltima semana utilizada",
    tbl_week = "Semana que termina", tbl_median = "Mais prov\u00e1vel", tbl_50 = "Faixa de 50%", tbl_95 = "Faixa de 95%",
    season_fmt = "temporada %d",
    season_fmt2 = "temporada %d-%02d",
    footer_issued = "previs\u00e3o emitida em",
    footer_page = "P\u00e1gina %d de %d",
    groups = list(Overall = "Totais", Adults = "Adultos", Pediatrics = "Pedi\u00e1tricos")
  )
)

# A language's complete dictionary (per-key fallback to English).
.resolve_lang <- function(language) {
  language <- if (is.null(language)) "en" else tolower(as.character(language))
  if (!language %in% names(.report_tr)) language <- "en"
  L <- utils::modifyList(.report_tr$en, .report_tr[[language]])
  L$groups <- utils::modifyList(.report_tr$en$groups, .report_tr[[language]]$groups %||% list())
  L
}

# ---- localised number / date / label helpers -------------------------------
.fmtL <- function(x, L, is_proportion = FALSE) {
  if (length(x) == 0 || is.na(x)) return(L$na_value)
  # Proportions need decimals to stay legible.
  digits <- if (is_proportion) 3 else 0
  format(round(x, digits), big.mark = L$thousands, decimal.mark = L$decimal, nsmall = digits, trim = TRUE)
}
.date_long <- function(d, L) {
  d <- as.Date(d); dd <- as.integer(format(d, "%d")); m <- as.integer(format(d, "%m")); y <- format(d, "%Y")
  if (isTRUE(L$de_dates)) sprintf("%d de %s de %s", dd, L$month_full[m], y) else sprintf("%d %s %s", dd, L$month_abbr[m], y)
}
.grp_name <- function(g, L) { v <- L$groups[[g]]; if (is.null(v)) g else v }

# The app's zone code (A-E) as a season hemisphere: A-C span the year boundary
# (northern), D-E are calendar-year (southern), as in baseline-seasonal.R.
.zone_hemisphere <- function(s) {
  if (is.null(s) || length(s) != 1 || is.na(s)) return(NA_character_)
  s <- as.character(s)
  if (toupper(s) %in% c("A", "B", "C")) "northern"
  else if (toupper(s) %in% c("D", "E")) "southern"
  else if (s %in% c("northern", "southern")) s
  else "southern"
}
# The season containing date d: southern seasons are calendar years; northern
# seasons start in October.
.season_of <- function(d, hemisphere = "southern", L = .report_tr$en) {
  d <- as.Date(d); y <- lubridate::year(d); m <- lubridate::month(d)
  if (identical(hemisphere, "northern")) {
    sy <- if (m >= 10) y else y - 1
    list(start = as.Date(sprintf("%d-10-01", sy)), end = as.Date(sprintf("%d-09-30", sy + 1)),
         label = sprintf(L$season_fmt2, sy, (sy + 1) %% 100))
  } else {
    list(start = as.Date(sprintf("%d-01-01", y)), end = as.Date(sprintf("%d-12-31", y)),
         label = sprintf(L$season_fmt, y))
  }
}

# ---- page parts --------------------------------------------------------------
.report_banner_grob <- function(title, subtitle) {
  # shrink the title font for long "Report - Country" strings
  fs <- max(10L, min(20L, 980L %/% max(1L, nchar(title))))
  grid::grobTree(
    grid::rectGrob(gp = grid::gpar(fill = .report_palette$banner, col = NA)),
    grid::rectGrob(y = 0.04, height = 0.06, gp = grid::gpar(fill = .report_palette$accent, col = NA)),
    grid::textGrob(title, x = 0.025, hjust = 0, y = 0.62, gp = grid::gpar(col = "white", fontsize = fs, fontface = "bold")),
    grid::textGrob(subtitle, x = 0.025, hjust = 0, y = 0.27, gp = grid::gpar(col = "white", fontsize = 9.5)))
}

.report_text <- function(text, size = 9, colour = "#333333", width = 110, face = "plain") {
  cowplot::ggdraw() +
    cowplot::draw_label(paste(strwrap(text, width = width), collapse = "\n"), x = 0.01, hjust = 0,
                        size = size, colour = colour, fontface = face, lineheight = 1.1)
}

.with_margins <- function(content, lr = 0.05, top = 0.015, bottom = 0.02) {
  inner <- cowplot::plot_grid(NULL, content, NULL, ncol = 1, rel_heights = c(top, 1, bottom))
  cowplot::plot_grid(NULL, inner, NULL, ncol = 3, rel_widths = c(lr, 1, lr))
}
.report_footer <- function(page_num, total, report) {
  cowplot::ggdraw() +
    cowplot::draw_line(x = c(0.05, 0.95), y = c(0.88, 0.88), colour = "grey75", linewidth = 0.5) +
    cowplot::draw_label(report$footer_left, x = 0.05, y = 0.5, hjust = 0, size = 8, colour = .report_palette$footer) +
    cowplot::draw_label(sprintf(report$L$footer_page, page_num, total), x = 0.95, y = 0.5, hjust = 1, size = 8, colour = .report_palette$footer)
}
.report_page <- function(content, page_num, total, report) {
  cowplot::plot_grid(.with_margins(content), .report_footer(page_num, total, report), NULL,
                     ncol = 1, rel_heights = c(1, 0.034, 0.016))
}

# ---- forecast plot: this season vs last, most likely value, 50% and 95% ranges --
.report_forecast_plot <- function(grp, L) {
  pal <- .report_palette
  used <- dplyr::filter(grp$obs, !.data$dropped_week, !is.na(.data$value))
  dropped <- dplyr::filter(grp$obs, .data$dropped_week, !is.na(.data$value))
  q <- grp$q
  has_q <- !is.null(q) && nrow(q) > 0
  has_last <- !is.null(grp$last) && nrow(grp$last) > 0
  has_drop <- nrow(dropped) > 0
  this_lab <- grp$this_lab; prev_lab <- grp$prev_lab
  med_lab <- L$legend_median; drop_lab <- L$legend_excluded
  r50 <- L$legend_50; r95 <- L$legend_95; lw_lab <- L$legend_last_week
  # connect the last used point through the dropped weeks so the line has no gap
  red_seg <- if (has_drop && nrow(used) > 0) dplyr::arrange(dplyr::bind_rows(utils::tail(used, 1), dropped), .data$date) else dropped
  col_vals <- stats::setNames(c(pal$this_obs, pal$last_obs, pal$median, pal$dropped),
                              c(this_lab, prev_lab, med_lab, drop_lab))
  col_breaks <- c(if (has_last) prev_lab, this_lab, if (has_q) med_lab, if (has_drop) drop_lab)
  shp <- stats::setNames(c(16, 16, 16, 4), c(this_lab, prev_lab, med_lab, drop_lab))
  xlab_fn <- function(x) { m <- as.integer(format(x, "%m")); out <- paste(L$month_abbr[m], format(x, "%Y")); out[is.na(m)] <- ""; out }
  p <- ggplot2::ggplot()
  if (has_q) p <- p +
    ggplot2::geom_ribbon(data = q, ggplot2::aes(.data$target_end_date, ymin = .data$lo95, ymax = .data$hi95, fill = r95)) +
    ggplot2::geom_ribbon(data = q, ggplot2::aes(.data$target_end_date, ymin = .data$lo50, ymax = .data$hi50, fill = r50))
  if (has_last) p <- p +
    ggplot2::geom_line(data = grp$last, ggplot2::aes(.data$date_aligned, .data$value, colour = prev_lab), linewidth = 0.7, alpha = 0.5)
  if (has_q) p <- p +
    ggplot2::geom_line(data = q, ggplot2::aes(.data$target_end_date, .data$med, colour = med_lab), linewidth = 1) +
    ggplot2::geom_point(data = q, ggplot2::aes(.data$target_end_date, .data$med, colour = med_lab), size = 1.5)
  p <- p +
    ggplot2::geom_line(data = used, ggplot2::aes(.data$date, .data$value, colour = this_lab), linewidth = 0.55) +
    ggplot2::geom_point(data = used, ggplot2::aes(.data$date, .data$value, colour = this_lab), size = 1.2)
  if (has_drop) p <- p +
    ggplot2::geom_line(data = red_seg, ggplot2::aes(.data$date, .data$value, colour = drop_lab), linewidth = 0.7) +
    ggplot2::geom_point(data = dropped, ggplot2::aes(.data$date, .data$value, colour = drop_lab), shape = 4, size = 2.4, stroke = 1.1)
  p +
    ggplot2::geom_vline(data = data.frame(xi = grp$anchor),
      ggplot2::aes(xintercept = .data$xi, linetype = lw_lab), colour = "#3A3A3A", linewidth = 0.6,
      key_glyph = "path") +
    ggplot2::scale_colour_manual(name = NULL, values = col_vals, breaks = col_breaks,
      guide = ggplot2::guide_legend(order = 1, override.aes = list(shape = unname(shp[col_breaks]), linewidth = 1, size = 2.4))) +
    (if (has_q) ggplot2::scale_fill_manual(name = NULL, values = stats::setNames(c(pal$band50, pal$band95), c(r50, r95)),
      breaks = c(r50, r95), guide = ggplot2::guide_legend(order = 2))) +
    ggplot2::scale_linetype_manual(name = NULL, values = stats::setNames("42", lw_lab),
      guide = ggplot2::guide_legend(order = 3, override.aes = list(colour = "#3A3A3A"))) +
    ggplot2::scale_y_continuous(labels = scales::label_comma(big.mark = L$thousands, decimal.mark = L$decimal),
      breaks = scales::breaks_pretty(n = 5), expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
    ggplot2::scale_x_date(date_breaks = "1 month", labels = xlab_fn) +
    ggplot2::coord_cartesian(xlim = grp$x_lim) +
    ggplot2::labs(title = grp$group_disp, x = L$axis_x, y = grp$axis_y) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 13, colour = .report_palette$banner, margin = ggplot2::margin(b = 4)),
      plot.title.position = "plot",
      axis.line = ggplot2::element_line(colour = "grey45", linewidth = 0.5),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey92", linewidth = 0.4),
      axis.ticks = ggplot2::element_line(colour = "grey55", linewidth = 0.4),
      axis.text.x = ggplot2::element_text(size = 7.5),
      legend.position = "top", legend.justification = "left",
      legend.box = "horizontal", legend.direction = "horizontal",
      legend.margin = ggplot2::margin(0, 6, 0, 0), legend.box.spacing = grid::unit(2, "pt"),
      legend.spacing.x = grid::unit(3, "pt"),
      legend.text = ggplot2::element_text(size = 7.5, colour = "#2B2B2B"), legend.key.size = grid::unit(0.42, "cm"),
      axis.title = ggplot2::element_text(size = 8.5, colour = "grey25"),
      plot.margin = ggplot2::margin(4, 10, 2, 4))
}

# The forecast weeks as numbers: week ending, most likely value, 50% and 95% ranges.
.report_forecast_table <- function(grp, L, is_proportion = FALSE) {
  q <- grp$q
  q <- q[is.finite(q$horizon) & q$horizon >= 0, , drop = FALSE]
  if (nrow(q) == 0) return(cowplot::ggdraw())
  rng <- function(lo, hi) paste0(.fmtL(lo, L, is_proportion), L$range_sep, .fmtL(hi, L, is_proportion))
  df <- data.frame(
    week = vapply(q$target_end_date, .date_long, character(1), L = L),
    med = vapply(q$med, .fmtL, character(1), L = L, is_proportion = is_proportion),
    r50 = mapply(rng, q$lo50, q$hi50),
    r95 = mapply(rng, q$lo95, q$hi95),
    stringsAsFactors = FALSE)
  names(df) <- c(L$tbl_week, L$tbl_median, L$tbl_50, L$tbl_95)
  zebra <- rep(c("white", .report_palette$zebra), length.out = nrow(df))
  theme <- gridExtra::ttheme_minimal(
    base_size = 9,
    core = list(fg_params = list(hjust = 0, x = 0.06, col = "grey15"),
                bg_params = list(fill = zebra, col = "grey85", lwd = 0.5)),
    colhead = list(fg_params = list(col = "white", fontface = "bold", hjust = 0, x = 0.06),
                   bg_params = list(fill = .report_palette$banner, col = .report_palette$banner)))
  tbl <- gridExtra::tableGrob(df, rows = NULL, theme = theme,
                              widths = grid::unit(c(0.28, 0.2, 0.26, 0.26), "npc"))
  cowplot::ggdraw() + cowplot::draw_grob(tbl)
}

.report_group_block <- function(grp, L, is_proportion) {
  n_rows <- max(1, sum(is.finite(grp$q$horizon) & grp$q$horizon >= 0))
  cowplot::plot_grid(.report_forecast_plot(grp, L), NULL, .report_forecast_table(grp, L, is_proportion), NULL,
                     ncol = 1, rel_heights = c(1, 0.02, 0.075 * (n_rows + 1), 0.05))
}

# ---- main entry ------------------------------------------------------------
# `report`: one report from build_forecast_report(), or a list of them (one
# per dataset), each starting on a new page with its own banner.
write_forecast_report_pdf <- function(report, file, width = 8.5, height = 11) {
  reports <- if (!is.null(report$groups) || !is.null(report$L)) list(report) else report
  reports <- Filter(function(r) length(r$groups) > 0, reports)
  if (length(reports) == 0) stop("No ensemble forecast is available to report.")
  # Every report's pages, in order: list(report, blocks, first page?).
  pages <- unlist(lapply(reports, function(r) {
    blocks <- lapply(r$groups, .report_group_block, L = r$L, is_proportion = r$is_proportion)
    chunks <- split(blocks, ceiling(seq_along(blocks) / 2))
    lapply(seq_along(chunks), function(i) list(report = r, blocks = chunks[[i]], first = i == 1))
  }), recursive = FALSE)
  total <- length(pages)
  grDevices::pdf(file = file, width = width, height = height, onefile = TRUE)
  # close only OUR device on exit (never a Shiny/render device that might be current)
  dev_num <- grDevices::dev.cur()
  on.exit(if (dev_num %in% grDevices::dev.list()) grDevices::dev.off(dev_num), add = TRUE)

  for (i in seq_along(pages)) {
    page <- pages[[i]]
    r <- page$report
    page_blocks <- page$blocks
    if (length(page_blocks) == 1) page_blocks <- c(page_blocks, list(NULL))
    groups <- cowplot::plot_grid(plotlist = page_blocks, ncol = 1, rel_heights = c(1, 1))
    body <- if (page$first) {
      cowplot::plot_grid(
        .report_banner_grob(sprintf("%s - %s", r$L$title, r$country), r$subtitle),
        .report_text(r$intro, size = 9, width = 125),
        groups,
        ncol = 1, rel_heights = c(0.085, 0.06, 0.855))
    } else {
      groups
    }
    print(.report_page(body, i, total, r))
  }
  invisible(file)
}

# A one-page PDF that explains the report could not be built.
write_report_error_pdf <- function(file, language = "en", width = 8.5, height = 11) {
  L <- .resolve_lang(language)
  grDevices::pdf(file = file, width = width, height = height, onefile = TRUE)
  dev_num <- grDevices::dev.cur()
  on.exit(if (dev_num %in% grDevices::dev.list()) grDevices::dev.off(dev_num), add = TRUE)
  page <- cowplot::plot_grid(
    .report_banner_grob(L$title, ""),
    cowplot::ggdraw() +
      cowplot::draw_label(L$error_title, x = 0.05, y = 0.72, hjust = 0, fontface = "bold",
                          size = 15, colour = .report_palette$banner) +
      cowplot::draw_label(paste(strwrap(L$error_body, width = 88), collapse = "\n"),
                          x = 0.05, y = 0.5, hjust = 0, vjust = 1, size = 11, colour = "#333333"),
    NULL, ncol = 1, rel_heights = c(0.13, 0.82, 0.05))
  print(.with_margins(page))
  invisible(file)
}

# Everything the report shows, from a completed run. `ensemble` is the combined
# forecast (rv$ensemble); `raw_data` the uploaded data; `data_to_drop` the
# "Exclude recent incomplete weeks" setting.
build_forecast_report <- function(country, raw_data, ensemble, forecast_date,
                                  data_to_drop, seasonality = NA, ensemble_models = NULL,
                                  ensemble_method = NULL, language = "en",
                                  data_type = "count", ...) {
  L <- .resolve_lang(language)
  is_proportion <- identical(data_type, "proportion")
  fd <- as.Date(forecast_date)
  raw_data <- dplyr::mutate(raw_data, date = as.Date(.data$date), value = as.numeric(.data$value))
  ens <- ensemble |> dplyr::mutate(date = as.Date(.data$target_end_date), horizon = as.integer(round(.data$horizon)),
                                   q = as.character(.data$output_type_id), value = as.numeric(.data$value))
  pdat <- get_plot_data(raw_data, fd, data_to_drop)
  used <- get_fcast_data(raw_data, fd, data_to_drop)
  if (!nrow(used)) stop("No usable observed weeks remain after applying the data cutoff.")
  anchor <- max(used$date, na.rm = TRUE)
  groups <- sort(unique(ens$target_group))
  groups <- c(intersect("Overall", groups), setdiff(groups, "Overall"))  # Overall first
  hemi <- .zone_hemisphere(seasonality)
  cur_season <- .season_of(anchor, hemi, L)
  prev_season <- .season_of(cur_season$start - 1, hemi, L)
  # the current season from its start, and at least the last 16 weeks
  x_min <- min(cur_season$start, anchor - 112); x_max <- max(ens$date, na.rm = TRUE) + 3

  qlvls <- c(lo95 = "0.025", lo50 = "0.25", med = "0.5", hi50 = "0.75", hi95 = "0.975")
  wide_q <- function(g) {
    w <- ens |>
      dplyr::filter(.data$target_group == g, .data$q %in% qlvls) |>
      dplyr::select("horizon", "date", "q", "value") |>
      tidyr::pivot_wider(names_from = "q", values_from = "value")
    for (lvl in qlvls) if (!lvl %in% names(w)) w[[lvl]] <- NA_real_
    w |>
      dplyr::rename(dplyr::all_of(c(target_end_date = "date", qlvls))) |>
      dplyr::arrange(.data$target_end_date)
  }

  group_objs <- lapply(groups, function(g) {
    obs <- pdat |> dplyr::filter(.data$target_group == g, .data$date >= x_min, .data$date <= x_max) |>
      dplyr::select("date", "value", "dropped_week")
    last <- raw_data |> dplyr::filter(.data$target_group == g, !is.na(.data$value)) |>
      dplyr::transmute(date_aligned = .data$date + 364, value = .data$value) |>
      dplyr::filter(.data$date_aligned >= x_min, .data$date_aligned <= x_max)
    list(group_disp = .grp_name(g, L), obs = obs, last = last, q = wide_q(g),
         anchor = anchor, x_lim = c(x_min, x_max),
         this_lab = cur_season$label, prev_lab = prev_season$label,
         axis_y = if (is_proportion) L$axis_y_proportion else L$axis_y_count)
  })
  names(group_objs) <- groups

  method <- switch(ensemble_method %||% "median",
                   mean = L$method_mean, linear_pool = L$method_linear_pool, L$method_median)
  n_drop <- get_weeks_to_drop(data_to_drop)
  intro <- paste0(
    if (length(ensemble_models)) sprintf(L$models_line, paste(ensemble_models, collapse = ", "), method) else "",
    if (n_drop > 0) sprintf(L$excluded_line, n_drop) else "",
    " ", L$how_to_read)
  list(country = country, forecast_date = fd, L = L, is_proportion = is_proportion,
       subtitle = sprintf(L$subtitle, .date_long(fd, L), .date_long(anchor, L)),
       intro = trimws(intro),
       footer_left = sprintf("MicroHub%s  \u00b7  %s  \u00b7  %s %s",
                             if (exists("MICROHUB_VERSION")) paste0(" v", MICROHUB_VERSION) else "",
                             country, L$footer_issued, .date_long(fd, L)),
       groups = group_objs)
}
