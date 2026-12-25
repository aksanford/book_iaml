# Psych 752: install and update every R package you need for the semester
#
# You usually do not need to open this file: rendering check_setup.qmd runs it.
# Run it yourself if check_setup.qmd tells you to:
#   1. In RStudio, choose Session > Restart R.
#   2. Open this file and click "Source" (top right of the editor).
#   3. When it finishes, restart R again and render check_setup.qmd.
#
# Leave it running until you see "Finished". The first run downloads more than
# 1 GB and can take 10 to 30 minutes. You need about 10 GB of free disk space
# while it runs. About half of that is freed again once it is done.
# It is safe to run again: it only installs what is missing or out of date.
# Packages that the course does not use are left alone.

local({

  # Packages used in the course -------------------------------------------------

  course_pkgs <- c(
    # core: data wrangling, modeling, and reports
    "tidyverse", "tidymodels", "here", "janitor", "skimr", "e1071",
    "knitr", "rmarkdown", "kableExtra", "devtools", "reprex", "xfun",
    "data.table", "magrittr", "modeldata", "palmerpenguins", "mlbench",
    # plots
    "cowplot", "corrplot", "scatterplot3d", "rpart.plot",
    # statistical and machine learning algorithms
    "glmnet", "kknn", "discrim", "MASS", "klaR", "naivebayes", "nnet", "car",
    "rpart", "baguette", "ranger", "Matrix",
    # resampling and parallel processing
    "themis", "future", "foreach", "doParallel", "tictoc",
    # neural networks
    "brulee", "torch",
    # explanation and model comparison
    "DALEX", "DALEXtra", "tidyposterior", "vip",
    # text
    "tidytext", "textrecipes", "tokenizers", "stopwords", "SnowballC",
    "text2vec",
    # a little encouragement
    "praise"
  )

  # Only used to draw the digit images in chapter 10. On a Mac it also needs
  # XQuartz (https://www.xquartz.org), so a failure here is not a problem.
  optional_pkgs <- "imager"

  # Packages that were removed from CRAN: the last version is still available
  archived_pkgs <- c(
    vip = "https://cloud.r-project.org/src/contrib/Archive/vip/vip_0.4.6.tar.gz"
  )

  oldest_r <- "4.5.0"

  # Free disk space in GB where `path` is, or NA if we cannot tell
  free_gb <- function(path) {
    tryCatch({
      if (.Platform$OS.type == "windows") {
        drive <- substr(normalizePath(path), 1, 1)
        out <- system2("powershell", c("-NoProfile", "-Command",
                                       paste0("(Get-PSDrive ", drive, ").Free")),
                       stdout = TRUE, stderr = FALSE)
        as.numeric(out[1]) / 1e9
      } else {
        out <- system2("df", c("-Pk", shQuote(path)), stdout = TRUE)
        as.numeric(strsplit(out[2], " +")[[1]][4]) / 1e6
      }
    }, error = function(e) NA, warning = function(w) NA)
  }

  # Does torch work? Test it in a separate R process: torch cannot recheck itself
  # in the session that installed it, and a bad install can crash R
  torch_works <- function() {
    old <- Sys.getenv("R_LIBS", unset = NA)
    on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old))
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    script <- tempfile(fileext = ".R")
    on.exit(unlink(script), add = TRUE)
    writeLines("cat('RESULT', as.numeric(torch::torch_tensor(2)$mul(21)))",
               script)
    out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                    shQuote(script), stdout = TRUE,
                                    stderr = TRUE))
    any(grepl("RESULT 42", out))
  }

  # Check that this computer is ready ------------------------------------------

  say <- function(...) message("\n== ", ...)

  if (getRversion() < oldest_r) {
    stop("You have R ", getRversion(), ", but the course needs R ", oldest_r,
         " or newer.\nInstall the current version from ",
         "https://cloud.r-project.org, restart RStudio, and run this again.",
         call. = FALSE)
  }

  old_options <- options(
    repos = c(CRAN = "https://cloud.r-project.org"),
    timeout = max(1800, getOption("timeout")),
    # never ask whether to build a package from source
    install.packages.compile.from.source = "never"
  )
  on.exit(options(old_options), add = TRUE)

  # Ready-made (binary) packages exist for Windows and Mac. Others build.
  has_binaries <- .Platform$OS.type == "windows" ||
    grepl("^mac", .Platform$pkgType)
  pkg_type <- if (has_binaries) "binary" else "source"

  # Make sure there is a package folder that we are allowed to write to
  if (file.access(.libPaths()[1], 2) != 0) {
    user_lib <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep)[[1]][1]
    user_lib <- path.expand(user_lib)
    dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(user_lib, .libPaths()))
  }
  lib <- .libPaths()[1]
  if (file.access(lib, 2) != 0) {
    stop("R cannot write to your package folder:\n  ", lib,
         "\nSend this message to your TA.", call. = FALSE)
  }

  # Work out what is missing or out of date ------------------------------------

  say("Checking which packages you need")
  available <- available.packages(type = pkg_type)
  if (nrow(available) == 0) {
    stop("R could not reach the package server. Check your internet ",
         "connection and run this again.", call. = FALSE)
  }

  base_pkgs <- rownames(installed.packages(priority = "base"))
  find_needed <- function(pkgs) {
    # include vip's dependencies, because vip itself is not on CRAN
    pkgs <- c(pkgs, if ("vip" %in% pkgs) c("foreach", "yardstick"))
    deps <- tools::package_dependencies(
      pkgs, available, recursive = TRUE,
      which = c("Depends", "Imports", "LinkingTo")
    )
    setdiff(unique(c(pkgs, unlist(deps))), base_pkgs)
  }

  # Is the copy that R would load missing or older than the one on CRAN?
  is_behind <- function(pkgs) {
    installed <- installed.packages()
    vapply(pkgs, function(p) {
      if (!p %in% rownames(installed)) return(TRUE)
      if (!p %in% rownames(available)) return(FALSE)
      mine <- installed[match(p, rownames(installed)), "Version"]
      package_version(mine) < package_version(available[p, "Version"])
    }, logical(1))
  }

  needed <- find_needed(course_pkgs)
  optional <- setdiff(find_needed(optional_pkgs), needed)
  to_do <- c(needed, optional)
  to_do <- to_do[is_behind(to_do)]

  # Windows cannot replace a package while it is in use. check_setup.qmd lists the
  # packages that the render itself is using in PSYCH752_IN_USE.
  in_use <- c(loadedNamespaces(),
              strsplit(Sys.getenv("PSYCH752_IN_USE"), ",")[[1]])
  in_use <- intersect(to_do, in_use)
  if (length(in_use) > 0) {
    stop("Nothing was installed, because these packages need updating but are ",
         "in use: ", paste(in_use, collapse = ", "),
         ".\nChoose Session > Restart R, open requirements.R, and click Source ",
         "before doing anything else.\nThen render check_setup.qmd again.",
         call. = FALSE)
  }

  # Install --------------------------------------------------------------------

  # Try everything together, which is fastest, then retry failures one by one
  install <- function(pkgs) {
    pkgs <- intersect(pkgs, rownames(available))
    if (length(pkgs) == 0) return(invisible())
    try(utils::install.packages(pkgs, lib = lib, type = pkg_type,
                         dependencies = FALSE))
    for (p in pkgs[is_behind(pkgs)]) {
      try(utils::install.packages(p, lib = lib, type = pkg_type))
    }
  }

  if (length(to_do) == 0) {
    say("All packages are already installed and up to date")
  } else {
    say("Installing or updating ", length(to_do), " packages in ", lib)
    install(to_do)
  }

  for (p in names(archived_pkgs)) {
    if (p %in% rownames(available)) next   # it is back on CRAN
    if (p %in% rownames(installed.packages())) next
    say("Installing ", p, " from the CRAN archive")
    try(utils::install.packages(archived_pkgs[[p]], lib = lib, repos = NULL,
                         type = "source"))
  }

  # Neural networks need the torch libraries as well as the torch package ------

  # Unpacking the libraries briefly takes twice their final size
  torch_gb <- if (.Platform$OS.type == "windows") 7 else 3
  torch_ready <- FALSE
  torch_space <- TRUE
  if ("torch" %in% rownames(installed.packages())) {
    # The version without graphics card support works on every computer
    if (!nzchar(Sys.getenv("CUDA"))) {
      Sys.setenv(CUDA = "cpu")
      on.exit(Sys.unsetenv("CUDA"), add = TRUE)
    }
    torch_ready <- torch_works()
    free <- free_gb(lib)
    torch_space <- is.na(free) || free >= torch_gb
    if (!torch_ready && torch_space) {
      say("Downloading the torch libraries for neural networks")
      try(torch::install_torch(reinstall = TRUE, .inform_restart = FALSE))
      torch_ready <- torch_works()
    }
  }

  # Report ---------------------------------------------------------------------

  missing <- setdiff(needed, rownames(installed.packages()))
  outdated <- setdiff(needed[is_behind(needed)], missing)
  missing_optional <- setdiff(optional_pkgs, rownames(installed.packages()))

  say("Finished")
  if (length(missing) > 0) {
    message("NOT installed: ", paste(missing, collapse = ", "))
  }
  if (length(outdated) > 0) {
    message("NOT updated: ", paste(outdated, collapse = ", "))
  }
  if (!torch_ready) {
    message("NOT ready: the torch libraries (needed for unit 10)",
            if (!torch_space) {
              paste0("\n  They need ", torch_gb, " GB of free disk space to ",
                     "install, and you have ", round(free, 1),
                     " GB.\n  Free up some space first.")
            })
  }
  if (length(missing_optional) > 0) {
    message("Skipped (optional, fine to ignore): ",
            paste(missing_optional, collapse = ", "))
  }
  ok <- length(missing) + length(outdated) == 0 && torch_ready
  if (ok) {
    message("Everything is installed. If you ran this script yourself, restart R ",
            "(Session > Restart R)\nand render check_setup.qmd.")
  } else {
    message("\nRestart R (Session > Restart R), open requirements.R, and click ",
            "Source. If the same lines\nappear, copy everything in the Console ",
            "and send it to your TA.")
  }
  invisible(ok)
})
