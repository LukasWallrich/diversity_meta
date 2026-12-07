
  # To launch the app manually, use shiny::shinyAppDir(YOURPATH) or the Run App button in RStudio

  suppressPackageStartupMessages(library(dplyr))

  # Model fits use small matrices, which a multithreaded BLAS (such as OpenBLAS) slows down badly
  # when other processes share the cores. One BLAS thread where RhpcBLASctl is installed; not in
  # the browser. The package is named through a variable so that static exports do not bundle it.
  # A controller that fails leaves BLAS as it is; the app still starts.
  blas_control <- "RhpcBLASctl"
  if (!grepl("emscripten", R.version$os) && requireNamespace(blas_control, quietly = TRUE))
    try(getExportedValue(blas_control, "blas_set_num_threads")(1), silent = TRUE)

  # Ensure required packages are installed
  if (!suppressMessages(requireNamespace("clubSandwich", quietly = TRUE))) {
  stop("Missing dependency: clubSandwich. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("dplyr", quietly = TRUE))) {
  stop("Missing dependency: dplyr. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("DT", quietly = TRUE))) {
  stop("Missing dependency: DT. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("ggplot2", quietly = TRUE))) {
  stop("Missing dependency: ggplot2. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("glue", quietly = TRUE))) {
  stop("Missing dependency: glue. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("htmltools", quietly = TRUE))) {
  stop("Missing dependency: htmltools. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("jsonlite", quietly = TRUE))) {
  stop("Missing dependency: jsonlite. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("metafor", quietly = TRUE))) {
  stop("Missing dependency: metafor. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("methods", quietly = TRUE))) {
  stop("Missing dependency: methods. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("parallel", quietly = TRUE))) {
  stop("Missing dependency: parallel. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("plotly", quietly = TRUE))) {
  stop("Missing dependency: plotly. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("poibin", quietly = TRUE))) {
  stop("Missing dependency: poibin. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("puniform", quietly = TRUE))) {
  stop("Missing dependency: puniform. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("purrr", quietly = TRUE))) {
  stop("Missing dependency: purrr. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("readxl", quietly = TRUE))) {
  stop("Missing dependency: readxl. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("rlang", quietly = TRUE))) {
  stop("Missing dependency: rlang. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("robumeta", quietly = TRUE))) {
  stop("Missing dependency: robumeta. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("shiny", quietly = TRUE))) {
  stop("Missing dependency: shiny. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("shinycssloaders", quietly = TRUE))) {
  stop("Missing dependency: shinycssloaders. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("shinyjs", quietly = TRUE))) {
  stop("Missing dependency: shinyjs. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("shinythemes", quietly = TRUE))) {
  stop("Missing dependency: shinythemes. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("shinyWidgets", quietly = TRUE))) {
  stop("Missing dependency: shinyWidgets. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("stringr", quietly = TRUE))) {
  stop("Missing dependency: stringr. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("tibble", quietly = TRUE))) {
  stop("Missing dependency: tibble. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("tidyr", quietly = TRUE))) {
  stop("Missing dependency: tidyr. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("weightr", quietly = TRUE))) {
  stop("Missing dependency: weightr. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("writexl", quietly = TRUE))) {
  stop("Missing dependency: writexl. Install dependencies before launching; see dependencies.csv.")
  }
if (!suppressMessages(requireNamespace("zcurve", quietly = TRUE))) {
  stop("Missing dependency: zcurve. Install dependencies before launching; see dependencies.csv.")
  }
  if (utils::packageVersion('ggplot2') < '3.5.0') stop('ggplot2 >= 3.5.0 is required; install dependencies before launch.')

  # Ensure component files can be found
   f <- '.'

  if(!(file.exists('server.R'))) {
    message('server.R not found in current working directory. Trying to automatically ',
            'identify location of this script - in case of errors, please set the ',
            'working directory.')


    # With thanks to https://stackoverflow.com/a/55322344/10581449
    getCurrentFileLocation <-  function()
    {
      this_file <- commandArgs() %>%
        tibble::enframe(name = NULL) %>%
        tidyr::separate(col=value, into=c('key', 'value'), sep='=', fill='right') %>%
        dplyr::filter(key == '--file') %>%
        dplyr::pull(value)
      if (length(this_file)==0)
      {
        stop('Cannot locate app folder. Set the working directory or launch with shiny::runApp(app_folder).')
      }
      return(dirname(this_file))
    }

    f <- getCurrentFileLocation()
  }

  # Source and set elements of app
  library(shiny)
  source(file.path(f, 'helpers.R'), local = TRUE)
  source(file.path(f, 'analysis.R'), local = TRUE)
  source(file.path(f, 'computations.R'), local = TRUE)
  source(file.path(f, 'selection_links.R'), local = TRUE)
  source(file.path(f, 'code_export.R'), local = TRUE)
  metaUI_app_dir <- normalizePath(f) # code export copies models.R and analysis code from here
  # The default analysis, fitted when the app was built; ignored once the app's files change.
  metaUI_opening <- metaUI_opening_load(f)
  source(file.path(f, 'bayesian.R'), local = TRUE)
  source(file.path(f, 'models.R'), local = TRUE)
  source(file.path(f, 'labels_and_options.R'), local = TRUE)
  # Optional study details written at build time (see metaUI::fetch_study_metadata()); never fetched here.
  metaUI_study_info <- if (file.exists(file.path(f, 'study_info.rds'))) readRDS(file.path(f, 'study_info.rds')) else NULL
  metaUI_study_details_html <- if (is.null(metaUI_study_info)) character() else metaUI_study_details(metaUI_study_info)
  metaUI_study_reference_text <- if (is.null(metaUI_study_info)) character() else metaUI_study_reference(metaUI_study_info)
  source(file.path(f, 'dmetar_contributions.R'), local = TRUE)
  server <- source(file.path(f, 'server.R'), local = TRUE) %>% purrr::pluck('value')
  ui <- source(file.path(f, 'ui.R'), local = TRUE)  %>% purrr::pluck('value')
  metaUI_eff_size_type_label <- "r (corrected for attenuation)"
  metaUI__df <- readRDS(file.path(f, 'dataset.rds'))
  metaUI_dataset_key <- unname(tools::md5sum(file.path(f, 'dataset.rds')))

# Draw one small plot when the app starts, so that the first visitor's plots do not wait for
# the graphics packages to load and compile.
invisible(tryCatch(local({ p <- tempfile(fileext = ".png"); on.exit(unlink(p), add = TRUE); shiny::plotPNG(function() print(ggplot2::ggplot(data.frame(x = 1:3), ggplot2::aes(x)) + ggplot2::geom_histogram(bins = 3)),
  p, width = 60, height = 40) }), error = function(e) NULL))
