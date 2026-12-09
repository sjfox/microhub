# MicroHub Forecasting Tool

![MicroHub home page](images/home-page.png)

## Table of Contents

-   [Purpose](#purpose)
-   [Currently Available Models](#currently-available-models)
-   [Installation](#installation)
    -   [1. Install R and RStudio](#1-install-r-and-rstudio)
    -   [2. Download the repository](#2-download-the-repository)
    -   [3. Open the project](#3-open-the-project)
    -   [4. Install required R packages](#4-install-required-r-packages)
    -   [5. Development model setup (optional)](#5-development-model-setup-optional)
    -   [6. Launch the application](#6-launch-the-application)
    -   [Docker quick start](#docker-quick-start)
-   [Using the Tool](#using-the-tool)
    -   [Real-time forecast](#real-time-forecast)
    -   [Test model performance](#test-model-performance)
    -   [Explore models](#explore-models)
-   [For developers](#for-developers)
-   [Model Descriptions](#model-descriptions)
-   [Acknowledgements](#acknowledgements)
-   [Contact](#contact)

---

## Purpose

The **MicroHub Forecasting Tool** is a general-purpose infectious disease forecasting dashboard designed to support real-time epidemic prediction within collaborative forecasting hub infrastructure. The tool allows users to upload epidemiological data and produce forecasts from established forecasting approaches that have been used across a number of seasonal infectious diseases and geographies.

The tool was originally developed to generate forecasts for Severe Acute Respiratory Illness (SARI) within the Paraguay sentinel surveillance system as part of the Paraguay Forecast Hub. Since its initial deployment, the software has been generalized to support infectious disease forecasting workflows across a wide range of pathogens, locations, and hub infrastructures. Ultimately, the MicroHub is designed to empower public health practitioners and forecasting teams with accessible, transparent, and operational forecasting tools that can be deployed locally while remaining fully compatible with modern hub-based forecasting infrastructure.

---

## Currently Available Models

The dashboard currently includes:

-   Three baseline models: **Regular Baseline**, **Optimal Baseline**, and **Seasonal Baseline**
-   Four main individual models: **Copycat**, **INFLAenza**, **flexGBQR**, and **STArima**
-   Development model in the **Development** tab: **FourCAT**
-   A combined forecast (ensemble) of any combination of individual models
-   **Test model performance**: score selected models on past forecast weeks

The tool facilitates three primary tasks:

### 1. Forecast Generation

Producing real-time forecasts using statistical, machine learning, and deep learning models on user-uploaded surveillance data, without requiring direct interaction with model source code.

### 2. Model Exploration, Visualization, and Ensembling

Visualizing epidemiological data and forecast outputs to support model diagnostics, parameter adjustment, and transparent interpretation. Users can also create ensemble predictions that aggregate individually generated forecasts and have often performed strongly in collaborative forecast hub settings.

### 3. Hub-Ready Output Formatting

The tool facilitates the export of forecasts in standardized formats compatible with the [**hubverse**](https://hubverse.io/) ecosystem, enabling seamless submission to forecasting hubs and integration into evaluation pipelines and reporting systems. By producing forecasts directly in hubverse-compliant formats, the MicroHub tool supports reproducible, interoperable forecasting workflows and lowers technical barriers for public health agencies wishing to produce forecasts for themselves or as part of collaborative forecast hubs.

---

## Installation

The MicroHub Forecasting Tool is implemented as a **Shiny dashboard in R**. Due to computational and software constraints, the tool is not hosted online and must be run locally.

The steps below assume introductory familiarity with R.

### 1. Install R and RStudio

Download and install:

-   R: <https://cran.r-project.org/>
-   RStudio Desktop: <https://posit.co/download/rstudio-desktop/>

More detailed setup instructions can be found in *Hands-On Programming with R*.

### 2. Download the repository

Clone or download the code from:

<https://github.com/sjfox/microhub>

You may download a `.zip` file by clicking the green **Code** button and selecting `Download ZIP`. Extract the folder to a location on your machine.

### 3. Open the project

Open `microhub.Rproj` in RStudio.

### 4. Install required R packages

**Windows users:** Install Rtools before installing the required packages:
<https://cran.r-project.org/bin/windows/Rtools/>

Rtools provides the build tools needed to install R packages from source on Windows. This is especially important because some MicroHub dependencies, including `epiprocess`, are installed from GitHub rather than CRAN binaries. Choose the Rtools version that matches your installed R version.

After installing Rtools, restart RStudio and confirm R can find it:

```r
Sys.which("make")
```

This should return a path rather than an empty string.

Run the `install-packages.R` script located in the `R/` folder. This script installs CRAN packages, R-INLA, and GitHub-only packages such as `epiprocess` and `simplets`.

> **Note:**
> The INFLAenza model depends on **R-INLA**, which is not available on CRAN.
> The project website and installation guidance are available at:
> <https://www.r-inla.org/>
> The package repository used by `install-packages.R` is:
> <https://inla.r-inla-download.org/R/stable>
> If the installation script finishes and `library(INLA)` runs successfully, INLA is properly installed.

### 5. Development model setup (optional)

The **Development** tab includes experimental models. **FourCAT** is a development deep learning model that requires Python 3.11 and a one-time environment setup. If you do not intend to run FourCAT, skip this section — all main workflow models will work without it.

#### 5a. Install Python 3.11 for FourCAT

FourCAT requires **Python 3.11 specifically** (not 3.12 or later) due to package compatibility with the model checkpoint files.

**macOS:**
```bash
brew install python@3.11
```
If you do not have Homebrew, install it first from <https://brew.sh>.

**Windows:**

Download the latest Python 3.11.x Windows installer from:
<https://www.python.org/downloads/windows/>

Run the installer and make sure to check **"Add Python to PATH"** during installation.

**Linux (Ubuntu/Debian):**
```bash
sudo apt install python3.11 python3.11-venv
```

#### 5b. Run the FourCAT setup script

Once Python 3.11 is installed, open RStudio and run:

```r
install.packages("reticulate")
source("R/setup_fourcat_env.R")
```

This script will:

1. Locate your Python 3.11 installation automatically
2. Create a Python virtual environment called `fourcat_env`
3. Install the required Python packages (`torch 2.2.2`, `pandas 2.2.3`, `numpy 1.26.4`)
4. Verify that everything installed correctly

The setup takes a few minutes on first run due to the size of the PyTorch package. You only need to run it once.

> **Note:** If you need to rebuild the environment from scratch, delete it first and then rerun the setup script:
>
> macOS/Linux: `rm -rf ~/.virtualenvs/fourcat_env`
>
> Windows: Delete the folder `%USERPROFILE%\.virtualenvs\fourcat_env`

#### 5c. FourCAT checkpoint files

FourCAT uses pre-trained model checkpoint files located in `data/fourcat_checkpoints/`. These files are included in the repository. The setup script does not need to download them.

### 6. Launch the application

Open `app.R` and click **Run App** in RStudio. The MicroHub dashboard will open in your browser.


---

### Docker quick start

If [Docker Desktop](https://www.docker.com/products/docker-desktop/) is installed, you can run MicroHub without installing R, RStudio, INLA, Python, or the app's package dependencies directly on your computer.

#### Run the prebuilt image with Docker Desktop

Docker Desktop search usually searches Docker Hub, so it may not find this image because MicroHub is hosted on GitHub Container Registry.

The most reliable way to download the GitHub-hosted image is to run this one-time command in Terminal or PowerShell:

```bash
docker pull ghcr.io/sjfox/microhub:latest
```

After the pull finishes, you can run the app from Docker Desktop:

1. Open Docker Desktop.
2. Go to **Images**.
3. Find `ghcr.io/sjfox/microhub`.
4. Click **Run**.
5. Open **Optional settings**.
6. Set **Host port** to `3838` and **Container port** to `3838`.
7. Click **Run**.

Then open:

```text
http://localhost:3838
```

To stop the app, go to **Containers** in Docker Desktop and click the stop button for the MicroHub container.

For a fully no-terminal install, publish a second copy of the image to Docker Hub. Then users can find and run the image directly from Docker Desktop search.

#### Build from the repository instead

If you are developing MicroHub or want to build the image yourself, run this from the repository root:

```bash
docker compose up --build
```

The first build can take a while because it installs R packages, INLA, Python packages, and the FourCAT PyTorch runtime. Later starts are much faster:

```bash
docker compose up
```

To stop the app, press `Ctrl+C` in the terminal running Docker Compose.

---


## Using the Tool

The app has two parallel workflows, **Test model performance** and **Real-time forecast**, plus **Help**, which walks through the intended workflow, each step and how to read the results. They are usually used in different sessions: compare models on past weeks of your data to choose which to trust, then make real-time forecasts each week. Each workflow has its own data and settings and the same steps (set up and run, results, export); the list of model configurations is shared.

Both workflows take data the same way. A file that fails the checks is not loaded: its problems are listed and the data already in use stay. The data type is set from the scale of the values, and changing it checks the data again. The country is guessed from the file name (for example `argentina_data.csv`); without one it is set to Paraguay and the app asks you to choose. Uploading new data over results asks first, and clears any INFLAenza neighbor-graph or seasonal-groups file, since those were checked against the previous data's target groups. When settings change after results are shown, a banner above the steps says so: **Settings changed** means run again from scratch, and **Model selection changed** means the results are still valid for the models they contain. Changing a setting back makes the results current again.

### Real-time forecast

1. Open **Real-time forecast → Data & run**. Upload a CSV, or select **Try example data**. Templates are beside the upload control. The example uses a forecast date appropriate to its historical data.
2. Review the detected data type, forecast date, country/seasonal pattern, weeks ahead, and how many recent incomplete weeks to exclude. Correct inferred settings when necessary.
3. Review **Models** and select **Generate forecast**. Every ticked model configuration is run; the standard set with recommended settings is ticked to start with (see *Model configurations* below). Experimental models such as FourCAT are marked "experimental" and are not ticked to start with; add them with **Add model or variant** or run them from **Explore models**.
4. Review **Results**. A median combined forecast (ensemble) of one configuration of each standard model (the first in the list) is built automatically when at least two succeed; if only variants of one model ran, all of them are combined. Its actual members are listed, and the forecast selector lets you inspect individual models. **Customize combined forecast** provides alternative ensemble methods, membership, and outside-model uploads.
5. Open **Export**: the **Forecast data** card downloads the forecasts (with a preview), and **Plots and settings** has the plots PDF and **Model settings used (.json)**. Choose which models to include and how to package them (one file, one file per model, or forecast hub files). **Save this week's forecast (.zip)** keeps the data file used, every forecast, the model settings and a note of the run's settings together; keep one each week to score your real forecasts at the end of the season.
6. To submit to a forecast hub, choose **Forecast hub submission files (.zip)** under **Download as**, enter your team name and the hub's target name (for example `wk inc flu hosp`). The zip holds one file per model named `<reference_date>-<team>-<model>.csv`, with the hubverse columns (`reference_date`, `target`, `horizon`, `location`, `target_end_date`, `output_type`, `output_type_id`, `value`) and only horizons 0 and later. Each target group becomes the `location`, so name your target groups with the hub's location codes.

Before you generate a forecast, the Data & run tab gives a best guess of how many recent weeks to exclude as incomplete. For each target group it fits a trend to the 4 weeks before the latest weeks and looks for the shape late reporting leaves: the latest weeks below that trend (and below the last complete week), more so each week. Groups are combined into one guess. A real fall in cases can look similar, so the guess never changes the setting. The line under the forecast date also warns when the latest data are 2 or more weeks before the first forecast week.

CSV input requires `date`, `target_group`, and numeric `value` columns; an optional `population` column supports population adjustment. Use the downloaded template for examples. Counts and proportions on a 0–1 scale are supported.

**Several datasets in one file.** An optional `dataset` column holds several datasets, such as one per country, on both pages (template: "Several datasets in one file"). Each dataset is forecast on its own, using only its own rows, with its own country (seasonal pattern) and data type, chosen under **2. Settings** in place of the page's single ones. Its target groups (age groups, states) are fit together as usual, so the model settings decide how they share information, while datasets never share information. Every dataset must cover the same weeks; the forecast date or past forecast weeks, weeks ahead, safeguards and model configurations apply to all of them. The data panel and Results show one dataset at a time, the combined forecast is built per dataset, exports carry a `dataset` column and forecast hub files go in one folder per dataset. One INFLAenza neighbour graph or seasonal-group file serves every dataset, which works when the datasets share target group names; a spatial configuration is refused if the graph links none of some dataset's groups. Seasons to leave out are listed under the first dataset's seasonal pattern and left out under each dataset's own. Files from MicroHub 2.1 that name the column `retrospective_group` still work.

**Advanced settings** on Data & run hold two training-data safeguards. **Test model performance** has its own copy of both, saved with each comparison:

-   **Seasons to leave out of training** lists every season in your data before the current one. Leave out seasons whose data do not reflect normal patterns, such as the COVID-19 pandemic seasons (**Leave out the COVID-19 pandemic seasons** ticks the seasons starting in 2020 and 2021). Only whole seasons can be left out: earlier seasons are moved up to close the gap, so every model still sees one continuous weekly series, and the latest weeks keep their real dates. Seasons start at MMWR week 31 in northern zones (A–C) and week 5 in southern zones (D–E); the same definition is used by the Seasonal Baseline, flexGBQR and Copycat. When seasons are left out, the Data tab shows the joined training series, and warns about any large jump where seasons were joined. At least two seasons and 52 weeks must remain. In comparisons, forecast dates inside a left-out season are skipped.
-   **Limit implausibly fast growth** (on by default) keeps each non-baseline model's forecast range below the fastest rises seen in your own data.

#### Model configurations

A *model configuration* is one model with its settings, under the name shown in results, exports and reports, for example "STArima" (recommended settings) or "STArima (K: 5)". There is one list of configurations for the whole app, shown under **3. Models** on both setup panels:

-   The tick on the Data & run tab chooses what **Generate forecast** runs; the tick on the comparison page chooses what **Compare models** runs. The two are independent, so you can test variants in a comparison without changing your weekly forecast.
-   The pencil edits a configuration's settings everywhere it is used. The copy button (or **Add model or variant**) adds another configuration of a model. **Test several values** adds one configuration per combination of the values you tick or type (up to 24 at a time); each one is fitted separately, so runs take longer.
-   Names are generated from the settings that differ from the recommended values unless you type one. Baseline configurations keep "Baseline" in their name, and no other configuration may use it.
-   **Save, load or reset model settings** saves the list as a `.json` file to reuse or share, loads one, or goes back to the recommended settings. Test model performance has the same section; configurations loaded there are ticked for Compare. Loading on either page can add the file's configurations to your list or replace it.
-   The automatic combined forecast uses the same rule as Real-time forecast: one configuration of each standard model, the first in the list (all of them when only variants of one model were compared). Baselines and FourCAT are never automatic members.

Editing a configuration that produced a forecast marks the forecast out of date; rerun before exporting or combining. Ticking, unticking or adding configurations does not. Rerunning an individual model clears its previous ensemble so it can be rebuilt with the new result. A batch ensemble uses only successful members of that batch.

### Test model performance

**1. Data & setup.** Upload a CSV, select **Try example data** (finalized influenza hospital admissions for five US states, February 2022 to July 2026, with the forecast weeks set to November 2025 – March 2026), select **Use the real-time forecast's data and settings** (a one-time copy of the data, country, data type, recent weeks excluded, seasons left out and growth limit; later changes on either page do not affect the other), or open a saved comparison: **Choose .zip** for the file from Save comparison, or **Choose folder** if it was unzipped (your browser may ask you to confirm uploading the folder's files). Comparisons saved by versions before 2.1.0 cannot be opened; run them again. The right-hand side shows the data being compared, with the same plots as Data & run: the time series with the past forecast weeks shaded, the respiratory season comparison, the training series when seasons are left out, and a data preview. Choose the first and last forecast weeks (each past forecast is made in its forecast week from data before it, as a weekly forecast would be), weeks ahead and how many recent incomplete weeks to exclude (use the same value as your weekly forecast so the comparison reflects real reporting delays). The setup panel has the same sections, in the same order, as Real-time forecast's: **1. Data**, **2. Settings**, **3. Models**, **4. Advanced settings**. **4. Advanced settings** holds the comparison's own seasons to leave out and growth limit. Tick the configurations under **3. Models**, then select **Compare models**. The comparison always includes Regular Baseline as the reference, and automatically builds a median combined forecast with the same members Real-time forecast would use.

Comparisons run in a separate R process so the app remains usable. The page switches to **2. Results**, which shows progress. **Stop after current fit** finishes the active model fit and keeps completed forecasts. A stopped run is incomplete; saving it preserves those partial results. Running it again starts a complete comparison. Configuration controls are locked while a comparison runs.

**2. Results.** The score table shows relative WIS, 50% and 95% interval coverage, and evaluated forecast counts. Lower relative WIS is better; 1 equals the named reference. Enable **Show all scoring metrics** for the full table or expand the forecast and score breakdowns for more detail: past forecasts for one target group at a time (or all of them together, up to 6), and accuracy by target group and by forecast week. Results use finalized data, not archived real-time snapshots, so they are a best case and do not guarantee future performance; the "In short" summary also says when no model clearly beat the baseline or when the scores come from only about one season. **Use these versions in Real-time forecast** ticks the version of each compared model with the lowest relative WIS for **Generate forecast** and puts it first among its model's versions, so the combined forecast uses it; other versions stay in the list, unticked. **Download best versions as settings (.json)** saves the same versions to load in a later session under **Save, load or reset model settings**. If two configurations of a model produced identical forecasts, the page says so: the setting probably does not apply to your data (for example, STArima uses no seasonal pattern with under two years of data).

**3. Export.** **Save comparison (.zip)** saves everything needed to see the results again without rerunning: the data and settings, the model configurations, every past forecast, and the scores, as plain CSV files, plus `microhub-model-settings.json`, which **Load settings** reads on either page. **Download plots (.pdf)** saves every Results plot in one file, with at most 6 target groups on a page. Opening the saved zip under Data & setup shows the same summary, tables and plots, and restores how the comparison was run: the data, country, data type, forecast weeks, weeks ahead, recent weeks excluded, seasons left out, growth limit and name, with exactly its configurations ticked for Compare (adding any that are not in your list; your forecast ticks are unchanged). **Run summary and model status** under Results lists these settings. After any complete comparison, ticking more configurations and selecting **Compare models** again fits only the new ones, and the automatic combined forecast is rebuilt to include them. Under Results, below the tables and plots as on Real-time forecast, **Customize combined forecast** changes the scoring reference, the combining method and the members. A banner above the steps says when the comparison shown no longer matches the setup. Past-forecast plots use the same colours and plain-language key as Real-time forecast's plot. 3. Export's **Plots and settings** card also has **Model settings used (.json)**: every configuration compared. A file with a `dataset` column compares each dataset on its own (see "Several datasets in one file" above). INFLAenza's neighbour-graph and seasonal-group files, and an optional comparison name, are under **4. Advanced settings**.

### Explore models

**Real-time forecast → Explore models** runs one variant of a model at a time on your real-time data, with each model's methodology, the INFLAenza spatial/seasonal uploads, the baselines, and the experimental FourCAT model. The left side of each model's page shows all of its settings (each with an info icon explaining it), **Reset to default** and an optional variant name; **Run** fits exactly those settings. Settings already in your model list rerun that configuration under its name; new settings are added to **3. Models**, unticked for Generate forecast and comparisons (tick them there to use them). INFLAenza's neighbor-graph and seasonal-groups uploads are under its **Advanced settings**. The right side lists, under **Forecast shown**, every variant of the model with a current forecast (whether it ran here or with Generate forecast), plots the one you pick, and can copy its settings to the form. Forecasts run here are added to Results and Export; the combined forecast is kept unless you rerun one of its members. A run that fails says why and leaves the earlier forecast, and a new variant that fails is not added. Removing, renaming or editing a configuration in **3. Models** drops or renames only its own forecast (and the combined forecast, if it was a member). Generate forecast clears them and refits only the ticked configurations. After uploading a neighbor graph or seasonal groups file, a button switches the INFLAenza configurations used in the forecast to the spatial structure or one curve per seasonal group.

FourCAT still requires its optional Python environment for source installations; see setup above. Docker and desktop builds install every package the app loads (including hubEvals, hubEnsembles, arrow and fable/feasts for STArima). The desktop app saves comparison runs to a per-user folder (`tools::R_user_dir("MicroHub", "data")`) rather than inside the application; set `MICROHUB_DATA_DIR` to choose another location.

---

## For developers

-   **Tests:** `Rscript run_tests.R` runs the unit tests and `Rscript tests/workflow-smoke.R` runs the app's main workflow headlessly. Both run on every pull request (`.github/workflows/tests.yml`), and the Docker image is only published when they pass.
-   **Model validation suite:** `validation/` scores every model on real data before a release. `Rscript validation/fetch_data.R` downloads US hospital admissions for influenza, COVID-19 and RSV (national, states and territories, with the weekly data snapshots published by the CDC forecast hubs) and WHO FluNet/FluID series for 12 countries with different seasonal patterns. `Rscript validation/run_suite.R --workers 28` runs weekly retrospective forecasts for two seasons in parallel (about 1–2 hours on a 32-core machine; rerunning resumes), and `Rscript validation/summarize.R` writes `validation/results/full/report.html` with relative WIS, coverage and pass/fail release checks. See `validation/data/README.md` for sources and caveats.
-   **Version:** `R/version.R` is the single source of the app version. `tools/check-version.sh` checks that `package.json`, `src-tauri/tauri.conf.json` and `src-tauri/Cargo.toml` match, and that a release tag equals `v` + that version.
-   Planning notes and reviews from development are in `dev-notes/`; finished plans are in `dev-notes/archive/`.

---

## Model Descriptions

### Regular Baseline

A flat baseline model that projects the most recent observed value forward across all forecast horizons. Provides a simple reference point for evaluating more complex models.

### Optimal Baseline

A variant of the regular baseline that uses an 8-week trailing window to estimate the baseline level, which can better reflect recent trends compared to the single most recent value.

### Seasonal Baseline

A seasonally-adjusted baseline that incorporates historical seasonal patterns to project forward. Useful when strong seasonal structure is present in the data. By default it forecasts a typical year for this time of the season. The optional **Follow the current level** setting (in its advanced settings and in Test model performance) moves that curve up or down to match the last 3 weeks of data, for when reporting levels have changed over the years. With it on, **Recalibrate uncertainty** can also be ticked to size the ranges for each week ahead from how much the data have drifted from the curve in the past.

### Copycat

A method-of-analogues model. It finds past weeks, at the same time of year in earlier years, whose recent trend matched the last few weeks of your data, and projects what happened next in those weeks as possible futures. Optional settings add matching on season size and change how many recent weeks are matched. (This was the development model "CalCopycat"; the earlier spline-based Copycat has been removed.)

### INFLAenza

A Bayesian hierarchical model implemented using R-INLA. Uses a random walk seasonal component and an autoregressive temporal component to produce calibrated probabilistic forecasts. Well-suited for multi-group surveillance data.

### flexGBQR

flexGBQR is a year-round gradient-boosted quantile regression model. It learns from recent trends, the time of year and the typical peak timing in your data. Training seasons follow your country's epidemic zone, and by default only in-season weeks are used for training. Its **Fitting speed** setting chooses **Quick**, the default (one median model per bag, with the range built from past errors by horizon and time of year, formerly "parGBQR"; about 6 times faster), or **Thorough** (one LightGBM model per requested quantile, formerly "newGBQR").

### STArima

STArima is a regression with ARIMA errors on a Box-Cox scale: Fourier terms (sine/cosine pairs with a 52-week period) describe a smooth yearly seasonal curve, and an automatically selected ARIMA follows how the current season departs from it. Uncertainty comes from bootstrapped residual simulation. The **Fourier terms (K)** setting (1–6, default 3, or chosen for each group by AICc) controls how detailed the seasonal curve can be. The seasonal model needs more than two years of data; with less, a plain ARIMA is used.

### FourCAT

FourCAT is a development deep learning model based on a Transformer encoder architecture with Fourier-augmented epiweek embeddings. Trained on multi-season surveillance data across multiple locations, FourCAT captures complex seasonal and temporal patterns to produce calibrated probabilistic forecasts. Forecasts are generated from an ensemble of three model seeds and averaged to improve robustness.

FourCAT requires a one-time Python environment setup only if you want to run it — see [Development model setup](#5-development-model-setup-optional) above.

---

## Acknowledgements

The MicroHub tool originated through close collaboration with public health partners in Paraguay, including the Ministerio de Salud Pública y Bienestar Social (MSPBS), the Pan American Health Organization (PAHO), the Council for State and Territorial Epidemiologists (CSTE), and the Centers for Disease Control and Prevention (CDC). The authors gratefully acknowledge the foundational work supporting the Paraguay Forecast Hub and the development of the original SARI forecasting workflows that informed this generalized tool through CSTE/CDC grant NU38OT000297.

We especially thank Jadey Ryan for the initial development of the Shiny application and integration of forecasting model software. Additional feedback from members of the CSTE, CDC, and MIDAS forecasting working groups also greatly strengthened the tool's development.

The content is solely the responsibility of the authors and does not necessarily represent the official views of MSPBS, PAHO, CSTE, CDC, or MIDAS.

---

## Contact

Spencer J. Fox\
School of Informatics, Computing, and Cyber Systems\
Northern Arizona University\
[spencer.fox@nau.edu](mailto:spencer.fox@nau.edu)
