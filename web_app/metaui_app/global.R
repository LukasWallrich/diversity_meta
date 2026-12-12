
  # To launch the app manually, use shiny::shinyAppDir(YOURPATH) or the Run App button in RStudio

  # The app's own models need no tidyverse package; dplyr is attached below only if models.R is edited.

  # Model fits use small matrices, which a multithreaded BLAS (such as OpenBLAS) slows down badly
  # when other processes share the cores. One BLAS thread where RhpcBLASctl is installed; not in
  # the browser. The package is named through a variable so that static exports do not bundle it.
  # A controller that fails leaves BLAS as it is; the app still starts.
  blas_control <- "RhpcBLASctl"
  if (!grepl("emscripten", R.version$os) && requireNamespace(blas_control, quietly = TRUE))
    try(getExportedValue(blas_control, "blas_set_num_threads")(1), silent = TRUE)

  # Ensure required packages are installed without eagerly loading every namespace at startup.
  metaUI_missing_pkgs <- c("clubSandwich", "DT", "ggplot2", "htmltools", "jsonlite", "Matrix", "metafor", "methods", "parallel", "poibin", "readxl", "rlang", "shiny", "shinycssloaders", "shinyjs", "shinythemes", "shinyWidgets", "writexl", "zcurve")
  metaUI_missing_pkgs <- metaUI_missing_pkgs[!nzchar(vapply(metaUI_missing_pkgs, function(p) system.file(package = p), character(1)))]
  if (length(metaUI_missing_pkgs))
    stop("Missing dependency: ", metaUI_missing_pkgs[1L], ". Install dependencies before launching; see dependencies.csv.", call. = FALSE)
  rm(metaUI_missing_pkgs)
  if (FALSE) {
    # Static dependency hints for shinylive and rsconnect discovery without eager loading.
    requireNamespace("clubSandwich", quietly = TRUE)
    requireNamespace("DT", quietly = TRUE)
    requireNamespace("ggplot2", quietly = TRUE)
    requireNamespace("htmltools", quietly = TRUE)
    requireNamespace("jsonlite", quietly = TRUE)
    requireNamespace("Matrix", quietly = TRUE)
    requireNamespace("metafor", quietly = TRUE)
    requireNamespace("methods", quietly = TRUE)
    requireNamespace("parallel", quietly = TRUE)
    requireNamespace("poibin", quietly = TRUE)
    requireNamespace("readxl", quietly = TRUE)
    requireNamespace("rlang", quietly = TRUE)
    requireNamespace("shiny", quietly = TRUE)
    requireNamespace("shinycssloaders", quietly = TRUE)
    requireNamespace("shinyjs", quietly = TRUE)
    requireNamespace("shinythemes", quietly = TRUE)
    requireNamespace("shinyWidgets", quietly = TRUE)
    requireNamespace("writexl", quietly = TRUE)
    requireNamespace("zcurve", quietly = TRUE)
  }
  if (utils::packageVersion('ggplot2') < '3.5.0') stop('ggplot2 >= 3.5.0 is required; install dependencies before launch.')

  # Ensure component files can be found
   f <- '.'

  if(!(file.exists('server.R'))) {
    message('server.R not found in current working directory. Trying to automatically ',
            'identify location of this script - in case of errors, please set the ',
            'working directory.')


    # The script's folder from Rscript's --file= argument (after https://stackoverflow.com/a/55322344/10581449).
    getCurrentFileLocation <-  function()
    {
      args <- commandArgs()
      this_file <- sub('^--file=', '', args[startsWith(args, '--file=')])
      if (length(this_file)==0)
      {
        stop('Cannot locate app folder. Set the working directory or launch with shiny::runApp(app_folder).')
      }
      return(dirname(this_file))
    }

    f <- getCurrentFileLocation()
  }

  # Source and set elements of app (drop srcrefs on template code to avoid retaining parse
  # metadata; keep default keep.source for models.R so author comments in metaui_model() remain).
  library(shiny)
  source(file.path(f, 'helpers.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'analysis.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'computations.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'selection_links.R'), local = TRUE, keep.source = FALSE)
  source(file.path(f, 'code_export.R'), local = TRUE, keep.source = FALSE)
  metaUI_app_dir <- normalizePath(f) # code export copies models.R and analysis code from here
  # The default analysis, fitted when the app was built; ignored once the app's files change.
  metaUI_opening <- metaUI_opening_load(f)
  source(file.path(f, 'bayesian.R'), local = TRUE, keep.source = FALSE)
  # Decide slim mode at startup so editing models.R in place keeps dplyr (if installed) and every data column.
  metaUI_slim_runtime <- file.exists(file.path(f, 'models.R')) &&
    identical(rlang::hash(readLines(file.path(f, 'models.R'), warn = FALSE)), "0986bdc55121d7dc447b805fcfa3e435")
  if (!metaUI_slim_runtime) {
    dplyr_pkg <- "dplyr"
    if (requireNamespace(dplyr_pkg, quietly = TRUE))
      suppressPackageStartupMessages(library(dplyr_pkg, character.only = TRUE))
    rm(dplyr_pkg)
  }
  source(file.path(f, 'models.R'), local = TRUE, keep.source = TRUE)
  source(file.path(f, 'labels_and_options.R'), local = TRUE, keep.source = FALSE)
  # Optional study details written at build time (see metaUI::fetch_study_metadata()); never fetched here.
  metaUI_study_info <- if (file.exists(file.path(f, 'study_info.rds'))) readRDS(file.path(f, 'study_info.rds')) else NULL
  metaUI_study_text <- metaUI_study_details_load(f, metaUI_study_info) # formatted at build while still current
  metaUI_study_details_html <- metaUI_study_text$details
  metaUI_study_reference_text <- metaUI_study_text$reference
  source(file.path(f, 'dmetar_contributions.R'), local = TRUE, keep.source = FALSE)
  server <- source(file.path(f, 'server.R'), local = TRUE, keep.source = FALSE)$value
  ui <- source(file.path(f, 'ui.R'), local = TRUE, keep.source = FALSE)$value
  if (!grepl("emscripten", R.version$os)) {
    for (metaUI_fn in c("metaUI_rve_ce", "metaUI_che_vcov_sparse", "metaUI_cr2_contrast_df",
        "metaUI_aggregate", "metaUI_loo_blocks", "metaUI_loo_estimates", "metaUI_bayesian_grid",
        "metaUI_puni_star_ll", "metaUI_puni_star_fit")) {
      if (exists(metaUI_fn, inherits = FALSE) && is.function(get(metaUI_fn, inherits = FALSE)))
        assign(metaUI_fn, compiler::cmpfun(get(metaUI_fn, inherits = FALSE)))
    }
    rm(metaUI_fn)
  }
  # Disable R's runtime JIT once a native Shiny server starts: otherwise the second visitor triggers
  # a synchronous JIT compile of the large server() closure (~3-5 s stall and ~25-45 MiB retained).
  # Installed packages and the hot kernels above are already byte-compiled; restore on app stop.
  metaUI_manage_jit <- local({
    managed <- FALSE
    function() {
      if (managed || !isTRUE(shiny::isRunning()) || grepl("emscripten", R.version$os)) return(invisible(NULL))
      managed <<- TRUE
      prev <- compiler::enableJIT(0)
      shiny::onStop(function() {
        compiler::enableJIT(prev)
        managed <<- FALSE
      }, session = NULL)
      invisible(NULL)
    }
  })
  metaUI_eff_size_type_label <- "Correlation (r)"
  # metaUI__df_full holds every column of the authors' data (downloads, uploads, code export); metaUI__df
  # is what the app filters and fits. With only metaUI's models it keeps the mapped (metaUI__) columns.
  metaUI__df <- metaUI_app_data(readRDS(file.path(f, 'dataset.rds')), slim = metaUI_slim_runtime)
  metaUI__df_full <- metaUI__df$full
  metaUI__df <- metaUI__df$data
  metaUI_dataset_key <- unname(tools::md5sum(file.path(f, 'dataset.rds')))
  # Fits of the published data with metaUI's own models, shared by this process's visitor sessions
  # (fit_cache_entries per store; 0 shares none). Uploads and the authors' own models never enter.
  metaUI_shared_entries <- if (metaUI_slim_runtime) 3L else 0L
  metaUI_shared_fits <- metaUI_shared_cache(metaUI_shared_entries, max_bytes = 64 * 1024^2)
  metaUI_shared_moderators <- metaUI_shared_cache(metaUI_shared_entries * sum(startsWith(names(metaUI__df), 'metaUI__filter_')), max_bytes = 16 * 1024^2)
  rm(metaUI_shared_entries)
