# Psych 752: check that your computer is ready for the semester
#
# HOW TO USE
#   1. Run install_packages.R first.
#   2. In RStudio, choose Session > Restart R.
#   3. Open this file and click "Source" (top right of the editor).
#
# It takes a few minutes. Each check tries a small version of something you will
# do in the course and prints one of these:
#   PASS  it works
#   WARN  it works, but read the note
#   FAIL  it needs fixing: follow the note, restart R, and run this again
# If you still see FAIL, send the report file named at the end to your TA.

local({

  results <- data.frame(status = character(), check = character(),
                        note = character())
  details <- character()
  # keep the plots in a temporary file instead of the Plots pane
  work_dir <- tempfile("check_setup_")
  dir.create(work_dir)

  record <- function(status, check, note = "") {
    results[nrow(results) + 1, ] <<- list(status, check, note)
    message(sprintf("%-5s %s", status, check),
            if (nzchar(note)) paste0("\n        ", note))
  }
  warn <- function(note) structure(list(note = note), class = "check_warn")

  # Run one check, given as a function. An error means FAIL, and `fix` tells the student what to do.
  # Return warn("...") from the code to give a WARN instead of a PASS.
  check <- function(name, code, fix = "Run install_packages.R again.") {
    out <- tryCatch({
      utils::capture.output(
        value <- suppressWarnings(suppressMessages(code()))
      )
      value
    }, error = function(e) e)

    if (inherits(out, "error")) {
      why <- conditionMessage(out)
      parent <- out$parent
      while (inherits(parent, "error")) {
        why <- paste(why, conditionMessage(parent), sep = " / ")
        parent <- parent$parent
      }
      details <<- c(details, paste0("[", name, "] ", why))
      record("FAIL", name, fix)
    } else if (inherits(out, "check_warn")) {
      record("WARN", name, out$note)
    } else {
      record("PASS", name)
    }
    invisible()
  }

  # Run code in a separate R session that uses the same packages
  run_r <- function(args) {
    old <- Sys.getenv("R_LIBS", unset = NA)
    on.exit(if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old))
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    system2(file.path(R.home("bin"), "Rscript"), args,
            stdout = TRUE, stderr = TRUE)
  }

  save_plot <- function(plot) {
    file <- tempfile("plot_", work_dir, ".png")
    ggplot2::ggsave(file, plot, width = 4, height = 3, dpi = 72)
    stopifnot(file.size(file) > 0)
  }

  # R and packages -------------------------------------------------------------

  message("\n-- R and packages")

  check("R version", function() {
    stopifnot(getRversion() >= "4.5.0")
  }, "Install the current version of R from https://cloud.r-project.org.")

  if (Sys.info()[["sysname"]] == "Darwin") {
    check("R matches your Mac's processor", function() {
      apple_chip <- suppressWarnings(
        system("sysctl -n hw.optional.arm64", intern = TRUE,
               ignore.stderr = TRUE))
      if (identical(apple_chip, "1") && R.version$arch == "x86_64") {
        stop("Intel version of R on an Apple silicon Mac")
      }
    }, paste("You have the Intel version of R on a Mac with an Apple chip.",
             "Install the Apple silicon (arm64) version of R."))
  }

  course_pkgs <- c(
    "tidyverse", "tidymodels", "here", "janitor", "skimr", "e1071", "knitr",
    "rmarkdown", "kableExtra", "devtools", "reprex", "xfun", "data.table",
    "magrittr", "modeldata", "palmerpenguins", "mlbench", "cowplot",
    "corrplot", "scatterplot3d", "rpart.plot", "glmnet", "kknn", "discrim",
    "MASS", "klaR", "naivebayes", "nnet", "car", "rpart", "baguette",
    "ranger", "Matrix", "themis", "future", "foreach", "doParallel", "tictoc",
    "brulee", "torch", "DALEX", "DALEXtra", "tidyposterior", "vip",
    "tidytext", "textrecipes", "tokenizers", "stopwords", "SnowballC",
    "text2vec", "praise"
  )

  check("The course packages attach together", function() {
    # The same settings and order as the course scripts, each in a clean session
    units <- list(
      "units 2 to 4" = c(
        "library(janitor, include.only = c('clean_names', 'tabyl'))",
        "library(cowplot, include.only = 'plot_grid')",
        "library(kableExtra, exclude = 'group_rows')",
        "library(MASS, exclude = 'select')",
        "library(kknn)",
        "library(discrim, exclude = 'smoothness')"),
      "units 5 to 10" = c(
        "library(xfun, include.only = 'cache_rds')",
        "library(future)",
        "library(Matrix, exclude = c('expand', 'pack', 'unpack'))",
        "library(baguette)",
        "library(ranger)",
        "library(brulee)"),
      "unit 11" = c(
        "library(DALEX, exclude = 'explain')",
        "library(DALEXtra)",
        "library(tidyposterior)"),
      "unit 12" = c(
        "library(tidytext)",
        "library(textrecipes)",
        "library(tokenizers)",
        "library(SnowballC)",
        "library(stopwords)")
    )
    for (unit in names(units)) {
      script <- file.path(work_dir, "attach.R")
      writeLines(c("library(tidyverse)", "library(tidymodels)",
                   "options(conflicts.policy = 'depends.ok')",
                   units[[unit]], "cat('ALL ATTACHED')"), script)
      out <- run_r(shQuote(script))
      if (!any(grepl("ALL ATTACHED", out))) {
        stop(unit, ": ", paste(utils::tail(out, 8), collapse = " "))
      }
    }
  })

  installed <- vapply(course_pkgs, function(p) {
    tryCatch({
      suppressWarnings(suppressPackageStartupMessages(loadNamespace(p)))
      TRUE
    }, error = function(e) {
      details <<- c(details, paste0("[load ", p, "] ", conditionMessage(e)))
      FALSE
    })
  }, logical(1))
  if (all(installed)) {
    record("PASS", "Every course package is installed and loads")
  } else {
    record("FAIL", "Every course package is installed and loads",
           paste0("Run install_packages.R again. Problem packages: ",
                  paste(course_pkgs[!installed], collapse = ", ")))
  }

  core_ok <- all(installed[c("tidyverse", "tidymodels")])
  if (!core_ok) {
    message("\nThe remaining checks need tidyverse and tidymodels, so they ",
            "were skipped.")
  } else {

  check("Packages are recent enough", function() {
    # tune 2.0 changed parallel processing; ggplot2 4.0 changed how plots work
    stopifnot(utils::packageVersion("tune") >= "2.0.0",
              utils::packageVersion("ggplot2") >= "4.0.0")
  })

  suppressWarnings(suppressPackageStartupMessages({
    library(tidyverse)
    library(tidymodels)
  }))

  # Files, internet, and reports -----------------------------------------------

  message("\n-- Files, internet, and reports")

  check("Read and write data files", function() {
    file <- file.path(work_dir, "cars.csv")
    write_csv(mtcars, file)
    stopifnot(nrow(read_csv(file, show_col_types = FALSE)) == 32)
  }, "R could not save a file. Send the report to your TA.")

  support <- new.env(parent = globalenv())
  check("Load the course's shared functions from GitHub", function() {
    for (f in c("fun_eda.R", "fun_plots.R", "fun_ml.R")) {
      source(paste0("https://github.com/jjcurtin/lab_support/blob/main/", f,
                    "?raw=true"), local = support)
    }
  }, paste("Check your internet connection. A VPN, firewall, or campus",
           "network can also block GitHub."))

  check("Render a Quarto report to HTML", function() {
    # RStudio comes with its own copy of Quarto
    quarto <- c(Sys.getenv("QUARTO_PATH"), Sys.which("quarto"),
                "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe",
                "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
                "/usr/local/bin/quarto")
    quarto <- quarto[nzchar(quarto) & file.exists(quarto)]
    if (length(quarto) == 0) stop("Quarto was not found")
    writeLines(c(
      "---", "title: Test", "format:", "  html:",
      "    embed-resources: true", "---", "",
      "```{r}", "#| message: false", "library(ggplot2)",
      "ggplot(mtcars, aes(wt, mpg)) + geom_point()",
      "kableExtra::kable_styling(kableExtra::kbl(head(mtcars)))", "```"
    ), file.path(work_dir, "report.qmd"))
    old_wd <- setwd(work_dir)
    on.exit(setwd(old_wd), add = TRUE)
    # make Quarto use this copy of R and these packages
    old_env <- Sys.getenv(c("QUARTO_R", "R_LIBS"), unset = NA, names = TRUE)
    on.exit({
      for (v in names(old_env)) {
        if (is.na(old_env[[v]])) Sys.unsetenv(v)
        else do.call(Sys.setenv, as.list(old_env[v]))
      }
    }, add = TRUE)
    Sys.setenv(QUARTO_R = R.home("bin"),
               R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    # A busy computer can make the first try fail, so allow a second one
    for (i in 1:2) {
      out <- system2(quarto[1], c("render", "report.qmd"),
                     stdout = TRUE, stderr = TRUE)
      if (file.exists("report.html")) break
    }
    if (!file.exists("report.html")) {
      stop(paste(utils::tail(out, 8), collapse = " "))
    }
  }, paste("Update RStudio, which includes Quarto, or install Quarto from",
           "https://quarto.org/docs/get-started/."))

  # Plots ----------------------------------------------------------------------

  message("\n-- Plots")

  check("Basic plots", function() {
    save_plot(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
                geom_smooth(method = "lm", formula = y ~ x))
  })

  check("Plots with a continuous color legend", function() {
    save_plot(ggplot(mtcars, aes(wt, mpg, color = hp)) + geom_point())
    save_plot(count(mpg, class, drv) |>
                ggplot(aes(class, drv, fill = n)) + geom_tile())
  }, paste("ggplot2 and the packages under it are out of step. Restart R and",
           "run install_packages.R again."))

  check("Combined, correlation, and tree plots", function() {
    p <- ggplot(mtcars, aes(mpg)) + geom_histogram(bins = 10)
    save_plot(cowplot::plot_grid(p, p))
    grDevices::png(file.path(work_dir, "base.png"))
    on.exit(grDevices::dev.off(), add = TRUE)
    corrplot::corrplot(cor(mtcars))
    rpart.plot::rpart.plot(rpart::rpart(Species ~ ., iris))
  })

  # Models ---------------------------------------------------------------------

  message("\n-- Models")

  cars <- as_tibble(mtcars)
  two_class <- iris |>
    filter(Species != "setosa") |>
    mutate(Species = factor(Species)) |>
    as_tibble()

  fits <- function(spec, formula, data) {
    pred <- spec |> fit(formula, data = data) |> predict(data)
    stopifnot(nrow(pred) == nrow(data), !anyNA(pred))
  }

  check("Linear regression, KNN, and glmnet (units 3 to 6)", function() {
    fits(linear_reg(), mpg ~ ., cars)
    fits(nearest_neighbor(neighbors = 5) |> set_engine("kknn") |>
           set_mode("regression"), mpg ~ ., cars)
    fits(linear_reg(penalty = 0.1, mixture = 0.5) |> set_engine("glmnet"),
         mpg ~ ., cars)
    fits(logistic_reg(penalty = 0.1, mixture = 1) |> set_engine("glmnet"),
         Species ~ ., two_class)
  })

  check("Discriminant analysis and naive Bayes (unit 4)", function() {
    loadNamespace("discrim")
    fits(parsnip::discrim_linear() |> set_engine("MASS"), Species ~ ., iris)
    fits(parsnip::discrim_regularized(frac_common_cov = 0.5,
                                      frac_identity = 0.5) |>
           set_engine("klaR"), Species ~ ., iris)
    fits(parsnip::naive_Bayes() |> set_engine("naivebayes") |>
           set_mode("classification"), Species ~ ., iris)
    fits(multinom_reg() |> set_engine("nnet"), Species ~ ., iris)
  })

  check("Upsampling and SMOTE (unit 8)", function() {
    uneven <- slice(two_class, 1:70)
    for (step in list(themis::step_upsample, themis::step_smote)) {
      baked <- recipe(Species ~ ., uneven) |>
        step(Species) |>
        prep() |>
        bake(NULL)
      stopifnot(nrow(baked) == 100)
    }
  })

  check("Trees, bagging, and random forests (unit 9)", function() {
    loadNamespace("baguette")
    fits(decision_tree(mode = "classification") |> set_engine("rpart"),
         Species ~ ., iris)
    fits(parsnip::bag_tree(mode = "classification") |>
           set_engine("rpart", times = 3), Species ~ ., iris)
    fits(rand_forest(mode = "classification", trees = 50) |>
           set_engine("ranger"), Species ~ ., iris)
  })

  # Resampling -----------------------------------------------------------------

  message("\n-- Resampling, tuning, and parallel processing")

  check("Tune a model", function() {
    set.seed(1)
    tuned <- linear_reg(penalty = tune(), mixture = 1) |>
      set_engine("glmnet") |>
      tune_grid(preprocessor = recipe(mpg ~ ., cars),
                resamples = vfold_cv(cars, v = 3),
                grid = tibble(penalty = c(0.01, 0.1, 1)))
    stopifnot(nrow(collect_metrics(tuned)) == 6)
    save_plot(autoplot(tuned))
  })

  check("Parallel processing (units 5 to 12)", function() {
    cores <- parallel::detectCores(logical = FALSE)
    old_plan <- future::plan(future::multisession, workers = 2)
    on.exit(future::plan(old_plan), add = TRUE)
    set.seed(1)
    # Each fold reports which R process it ran in
    ran <- fit_resamples(
      linear_reg(), mpg ~ wt, vfold_cv(cars, v = 6),
      control = control_resamples(extract = function(x) Sys.getpid())
    )
    if (any(lengths(ran$.metrics) == 0)) stop("folds failed")
    pids <- unique(unlist(lapply(ran$.extracts, function(x) x$.extracts)))
    if (length(setdiff(pids, Sys.getpid())) == 0) {
      stop("the work did not leave the main R process")
    }
    if (is.na(cores) || cores < 2) {
      warn("This computer has one processor core, so big models will be slow.")
    }
  }, paste("If your computer asked whether R may accept network connections,",
           "choose Allow. Then restart R and run this again."))

  check("Save slow results with cache_rds()", function() {
    dir <- paste0(work_dir, "/cache/")
    slow <- function() {
      xfun::cache_rds({ runif(1) }, rerun = FALSE, dir = dir, file = "test")
    }
    stopifnot(identical(slow(), slow()))
  })

  # Later units ----------------------------------------------------------------

  message("\n-- Later units (these take the longest)")

  torch_fix <- paste("Restart R and run install_packages.R again. On Windows,",
                     "also install the Microsoft Visual C++ Redistributable",
                     "(https://aka.ms/vs/17/release/vc_redist.x64.exe).")
  check("The torch libraries load (unit 10)", function() {
    # Test in a separate R process, because a bad install can crash R
    script <- file.path(work_dir, "torch.R")
    writeLines("cat('RESULT', as.numeric(torch::torch_tensor(2)$mul(21)))",
               script)
    out <- run_r(shQuote(script))
    if (!any(grepl("RESULT 42", out))) stop(paste(utils::tail(out, 6), collapse = " "))
  }, torch_fix)
  torch_ok <- utils::tail(results$status, 1) == "PASS"

  if (torch_ok) {
    check("Fit a neural network (unit 10)", function() {
      set.seed(1)
      scaled <- mutate(cars, across(everything(), \(x) as.numeric(scale(x))))
      fits(mlp(hidden_units = 3, epochs = 10, penalty = 0.01) |>
             set_engine("brulee") |> set_mode("regression"), mpg ~ ., scaled)
    }, torch_fix)
  } else {
    record("FAIL", "Fit a neural network (unit 10)",
           "Skipped until the torch libraries load.")
  }

  check("Explain a model with DALEX (unit 11)", function() {
    loadNamespace("DALEXtra")
    model <- linear_reg() |> fit(mpg ~ ., data = cars)
    explainer <- DALEXtra::explain_tidymodels(
      model, data = select(cars, -mpg), y = cars$mpg, verbose = FALSE)
    set.seed(1)
    save_plot(plot(DALEX::model_parts(explainer, B = 2)))
    DALEX::predict_parts(explainer, new_observation = cars[1, ],
                         type = "shap", B = 2)
    DALEX::model_profile(explainer, variables = "wt", type = "accumulated")
  })

  check("Bayesian model comparison (unit 11)", function() {
    set.seed(1)
    acc <- vfold_cv(cars, v = 10) |>
      select(id, splits) |>
      mutate(full = runif(10, 0.7, 0.9), compact = runif(10, 0.6, 0.8))
    posterior <- tidyposterior::perf_mod(acc, seed = 1, iter = 500,
                                         chains = 1, refresh = 0)
    stopifnot(nrow(tidy(posterior, seed = 1)) > 0)
  })

  check("Work with text (unit 12)", function() {
    messages <- tibble(
      text = c("Win a free prize today", "Are we meeting for lunch",
               "Free cash prize waiting", "See you at the meeting today"),
      label = factor(c("spam", "ham", "spam", "ham")))
    stopifnot(nrow(tidytext::unnest_tokens(messages, word, text)) > 10,
              nrow(tidytext::get_stopwords(source = "snowball")) > 100,
              nrow(tidytext::get_stopwords(source = "smart")) > 100)
    features <- recipe(label ~ text, messages) |>
      textrecipes::step_tokenize(text, engine = "tokenizers",
                                 token = "words") |>
      textrecipes::step_stem(text) |>
      textrecipes::step_tokenfilter(text, max_tokens = 5) |>
      textrecipes::step_tfidf(text) |>
      prep() |>
      bake(NULL)
    stopifnot(ncol(features) == 6)
  })

  check("Variable importance with vip (unit 12)", function() {
    stopifnot(nrow(vip::vi(lm(mpg ~ ., cars), method = "model")) == 10)
  })

  } # end of the checks that need tidyverse and tidymodels

  # Report ---------------------------------------------------------------------

  n <- table(factor(results$status, c("PASS", "WARN", "FAIL")))
  report <- file.path(getwd(), "setup_report.txt")
  versions <- vapply(course_pkgs, function(p) {
    tryCatch(as.character(utils::packageVersion(p)),
             error = function(e) "MISSING")
  }, character(1))
  lines <- c(
    paste("Psych 752 setup report,", format(Sys.time(), "%Y-%m-%d %H:%M")),
    paste(R.version.string, "|", utils::sessionInfo()$running, "|",
          R.version$platform),
    "",
    paste0(format(results$status, width = 5), " ", results$check,
           ifelse(nzchar(results$note), paste0("\n        ", results$note), "")),
    "", "Error messages:", if (length(details)) details else "none",
    "", "Package versions:", paste(names(versions), versions)
  )
  # leave the user's name, which is usually in the home folder, out of the file
  homes <- unique(c(path.expand("~"), Sys.getenv(c("HOME", "USERPROFILE"))))
  homes <- homes[nzchar(homes)]
  homes <- unique(c(homes, gsub("\\", "/", homes, fixed = TRUE)))
  for (h in homes[order(-nchar(homes))]) {
    lines <- gsub(h, "~", lines, fixed = TRUE)
  }
  saved <- tryCatch({
    writeLines(lines, report)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  unlink(work_dir, recursive = TRUE)

  message("\n", n[["PASS"]], " passed, ", n[["WARN"]], " with a note, ",
          n[["FAIL"]], " failed.")
  if (n[["FAIL"]] == 0) {
    message("Your computer is ready for the course.")
  } else {
    message("Follow the notes next to each FAIL, restart R, and run this again.")
  }
  if (saved) message("Report saved to ", report)
  invisible(results)
})
