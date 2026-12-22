# Survey bot classification | edit this section, then source the whole file.
bot_source <- "both"            # "OG", "revised", "both"
classifier <- "both"            # "xgboost", "logistic", "both"
new_bots <- FALSE               # TRUE refreshes selected revised fits. Reset to FALSE to resume.
force_refit <- FALSE            # TRUE refreshes all selected fits, including OG if selected.
data_path <- # specify path
og_archive <- # specify path
results_root <- # specify path

run_descriptives <- TRUE
run_concentration <- TRUE
run_benchmarks <- TRUE
run_primary <- TRUE
run_robustness <- TRUE
run_orient4_orient6_sensitivity <- FALSE # Joint exclusion from the answers-only model.
run_revised_timing_correlations <- TRUE # Spearman correlations on the selected revised bots.
run_revised_drop_one <- FALSE       # Refit revised-bot XGBoost after dropping each selected predictor.
revised_drop_one_top_n <- 10L       # Number of highest-gain encoded features to check per specification.
orient4_log_paths <- c(OG = "", revised = "") # Optional local JSONL paths for the answer-mode audit.
orient4_log_versions <- c(OG = "2026-10-13.2", revised = "2026-12-07.5-gross-margins-timing")
create_figures <- TRUE
create_tables <- TRUE
save_predictions <- TRUE        # CSV exports. Checkpoints always keep scores to allow re-evaluation.
revised_sample_seed <- 20261216L # One random draw of completed revised interviews before any splits.
split_seed <- 123L
split_seeds <- 1:50
bot_fractions <- c("100%" = 1, "50%" = 0.5, "20%" = 0.2, "10%" = 0.1)
threshold <- 0.50
lambda_grid <- 10^seq(2, -5, length.out = 41)
xgb_threads <- 4L
max_rounds <- 1000L
early_stop <- 30L
analysis_revision <- "rr_1"     # Increase after changing estimation code or the splitting algorithm.

# Remove whole item families in both cohorts before constructing any variables.
# These exclusions also cover ERW_STARTb, ERW_STARTDATE, derived text and page timings.
excluded_families <- c("ERW_RETRO", "ERW_START", "RECLINK", "SURVEY_END", "employment_duration_months")
# Schooling is assigned in v2. Remove the same four timings in both cohorts for comparability.
persona_times <- paste0("duration_", c("ALT", "GES", "BULA", "BIL_1"))
# Use the job-orientation and trust batteries, excluding the scripted attention check.
attitude_pattern <- "^(ORIENT|VER)_[0-9]+$"

# Setup -----------------------------------------------------------------------
stopifnot(length(bot_source) == 1L, bot_source %in% c("both", "OG", "revised"),
          length(classifier) == 1L, classifier %in% c("both", "logistic", "xgboost"),
          length(threshold) == 1L, threshold > 0, threshold < 1, length(split_seeds) > 0L,
          !anyDuplicated(split_seeds), length(bot_fractions) > 0, all(bot_fractions > 0 & bot_fractions <= 1),
          !is.null(names(bot_fractions)), all(nzchar(names(bot_fractions))), !anyDuplicated(names(bot_fractions)))
sources <- if (bot_source == "both") c("OG", "revised") else bot_source
engines <- if (classifier == "both") c("xgboost", "logistic") else classifier
if (run_revised_drop_one) {
  if (!("revised" %in% sources && "xgboost" %in% engines))
    stop("Drop-one requires the revised cohort and the XGBoost classifier.")
  if (!is.numeric(revised_drop_one_top_n) || length(revised_drop_one_top_n) != 1L ||
      !is.finite(revised_drop_one_top_n) || revised_drop_one_top_n < 1L ||
      revised_drop_one_top_n != floor(revised_drop_one_top_n))
    stop("Set revised_drop_one_top_n to a positive whole number.")
}
orient4_log_paths <- orient4_log_paths[nzchar(orient4_log_paths)]
run_main_analysis <- run_primary || run_robustness || run_benchmarks
run_regular_fits <- run_primary || run_robustness || run_orient4_orient6_sensitivity
run_fits <- run_regular_fits || run_revised_drop_one
run_cohort_analysis <- run_fits || run_benchmarks ||
  run_descriptives || run_concentration || (run_revised_timing_correlations && "revised" %in% sources)
model_order <- c("All response times", "Without persona response times", "Answers only", "Attitudes only")
model_colors <- setNames(c("#E34F47", "#EDA923", "#5B87BD", "#278579"), model_order)
panel_labels <- setNames(c("All response\ntimes", "Without persona\nresponse times",
                           "Answers only", "Attitudes only"), model_order)
metric_order <- c("Accuracy", "Bot precision", "Bot recall", "Specificity", "F1", "ROC AUC", "PR AUC")
engine_names <- c(xgboost = "XGBoost", logistic = "Ridge logistic regression")

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path) || file.access(path, 2L) != 0L) stop("Cannot write to ", path)
  path
}
# Match the project .Rprofile. Never prepend the old, shared Rlib directory.
r_id <- paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = "-")
if (.Platform$OS.type == "windows") {
  project_lib <- getOption("bots.project_lib", file.path(getwd(), "Rlib", r_id))
  if (basename(project_lib) != r_id) stop("Restart R with the updated project .Rprofile.")
  project_lib <- normalizePath(ensure_dir(project_lib), winslash = "/", mustWork = TRUE)
  .libPaths(c(project_lib, file.path("Z:/R", r_id)))
  options(timeout = max(300, getOption("timeout", 60)))
  message(R.version.string, " | Project library ", project_lib)
}
packages <- c("data.table", if (run_cohort_analysis) "stringi")
if (length(orient4_log_paths)) packages <- c(packages, "jsonlite")
if (create_figures) packages <- c(packages, "ggplot2", "scales")
if (run_fits) {
  packages <- c(packages, "recipes", "pROC", "PRROC", if (create_tables && run_primary) "knitr",
                if ("xgboost" %in% engines) "xgboost", if ("logistic" %in% engines) "glmnet")
}
# Retry the same IAB repository as plain text if the standard index download fails.
binary_index <- function(binary_url) {
  index <- tryCatch(utils::available.packages(contriburl = binary_url, type = "win.binary",
                                              ignore_repo_cache = TRUE, quiet = FALSE),
                    error = function(e) { message(conditionMessage(e)); NULL })
  if (NROW(index)) return(index)
  message("Retrying the plain PACKAGES file from the same repository.")
  tmp <- tempfile("iab_index_")
  if (!dir.create(tmp)) stop("Cannot create a temporary directory for the package index.")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  lines <- readLines(paste0(binary_url, "/PACKAGES"), warn = FALSE)
  if (!any(startsWith(lines, "Package: "))) stop("No package records found at ", binary_url)
  writeLines(lines, file.path(tmp, "PACKAGES"), useBytes = TRUE)
  local_url <- paste0("file:", normalizePath(tmp, winslash = "/"))
  index <- utils::available.packages(contriburl = local_url, type = "win.binary")
  if (nrow(index)) index[, "Repository"] <- binary_url
  index
}

# Only contact the internal repository if a required package cannot load.
setup_packages <- function(pkgs) {
  needed <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (!length(needed)) return(invisible(TRUE))
  if (.Platform$OS.type != "windows") stop("Cannot load ", paste(needed, collapse = ", "))
  
  repo <- "https://nexus.webapp.sdst.sbaintern.de/repository/proxy_r_official"
  binary_url <- utils::contrib.url(repo, type = "win.binary")
  message("Checking Windows packages at ", binary_url)
  index <- binary_index(binary_url)
  if (!nrow(index)) stop("R could not read the Windows package index at ", binary_url,
                         ". See the preceding warning. No packages were installed.")
  absent <- setdiff(needed, rownames(index))
  if (length(absent)) stop("Missing from this R version's binary index at ", binary_url,
                           " | ", paste(absent, collapse = ", "))
  
  if (!requireNamespace("fdzinstall", quietly = TRUE)) {
    tools_url <- "https://github.webapp.dst.baintern.de/iab/ToolsAB/raw/master/fdzinstall_R"
    utils::install.packages(paste0(tools_url, "/fdzinstall_1.2.tar.gz"), repos = NULL,
                            type = "source", lib = project_lib)
    if (!requireNamespace("fdzinstall", quietly = TRUE)) stop("Could not load fdzinstall in ", project_lib)
  }
  # Check transitive dependencies as well, including missing dependencies of existing packages.
  deps <- tools::package_dependencies(needed, db = index, recursive = TRUE)
  missing_deps <- setdiff(unique(unlist(deps, use.names = FALSE)), rownames(utils::installed.packages()))
  install <- unique(c(intersect(missing_deps, rownames(index)), needed))
  message("Installing into ", project_lib, " | ", paste(install, collapse = ", "))
  fdzinstall::fdzinstall(install, lib = project_lib, type = "win.binary", available = index)
  for (pkg in pkgs) {
    tryCatch(loadNamespace(pkg), error = function(e)
      stop("Cannot load ", pkg, " after installation. ", conditionMessage(e), call. = FALSE))
  }
  invisible(TRUE)
}
setup_packages(packages)
if (.Platform$OS.type != "windows" && grepl("^[A-Za-z]:", results_root))
  stop("Set data_path and results_root to the mounted locations on this system.")
if (run_cohort_analysis && !dir.exists(data_path)) stop("Data directory unavailable: ", data_path)
library(data.table)
if (create_figures) library(ggplot2)

# A temporary file in the same directory prevents a failed write from replacing a good checkpoint.
save_checkpoint <- function(object, path) {
  tmp <- tempfile("run_", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) stop("Could not commit checkpoint: ", path)
}
read_checkpoint <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}
fingerprint <- function(object) {
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(object, tmp, compress = FALSE)
  unname(tools::md5sum(tmp))
}
csv <- function(x, folder, name) {
  if (create_tables) fwrite(x, file.path(folder, paste0(name, ".csv")), na = "NA")
}
save_plot <- function(plot, folder, name, width, height, cohort, engine = NULL) {
  cohort_label <- switch(cohort, OG = "Original bot", revised = "Revised bot", both = "Original bot and revised bot")
  cohort_suffix <- switch(cohort, OG = "original_bot", revised = "revised_bot", both = "both_bots")
  plot <- plot + labs(subtitle = paste(c(cohort_label, plot$labels$subtitle), collapse = "\n"))
  filename <- paste0(paste(c(name, engine, cohort_suffix), collapse = "_"), ".png")
  if (interactive()) print(plot)
  ggsave(file.path(folder, filename), plot, width = width, height = height, dpi = 300, bg = "white")
}
# Keep a matching existing cache. Isolate other R versions so switching back can resume it.
cache_folder <- function(folder) {
  base <- ensure_dir(file.path(folder, "cache"))
  separate <- file.path(base, paste0("R-", r_id))
  if (dir.exists(separate)) return(ensure_dir(separate))
  saved_r <- read_checkpoint(file.path(base, "active_settings.rds"))$settings$r
  if (is.null(saved_r) || identical(saved_r, R.version.string)) return(base)
  ensure_dir(separate)
}
make_paths <- function(cohort) {
  root <- file.path(results_root, paste0("Bots_", cohort))
  paths <- list(descriptive = ensure_dir(file.path(root, "descriptive")),
                benchmarks = ensure_dir(file.path(root, "benchmarks")), splits = ensure_dir(file.path(root, "splits")))
  for (engine in engines) {
    folder <- file.path(root, engine)
    paths[[engine]] <- list(cache = cache_folder(folder),
                            figures = ensure_dir(file.path(folder, "figures")),
                            tables = ensure_dir(file.path(folder, "tables")))
  }
  paths
}
comparison_dir <- ensure_dir(file.path(results_root, "comparison"))
comparison_tables <- ensure_dir(file.path(comparison_dir, "tables"))
comparison_figures <- ensure_dir(file.path(comparison_dir, "figures"))
output_dirs <- if (run_cohort_analysis) setNames(lapply(sources, make_paths), sources)

# Data and eligibility ---------------------------------------------------------
input_files <- function(cohort) {
  bot_file <- function(kind) {
    base <- paste0("06_", kind, "_bots")
    if (cohort == "revised") return(file.path(data_path, kind, paste0(base, ".rds")))
    archived <- file.path(og_archive, paste0(base, "_OG.rds"))
    if (kind == "paradata" && !file.exists(archived)) {
      sibling <- file.path(dirname(dirname(og_archive)), "paradata", "archive_bots", basename(archived))
      if (file.exists(sibling)) return(sibling)
      stop("Missing OG paradata. Checked ", archived, " and ", sibling)
    }
    archived
  }
  files <- c(human_survey = file.path(data_path, "surveydata", "01_surveydata_nosi.rds"),
             human_para = file.path(data_path, "paradata", "01_paradata_nosi.rds"),
             bot_survey = bot_file("surveydata"), bot_para = bot_file("paradata"))
  if (!all(file.exists(files))) stop("Missing data: ", paste(files[!file.exists(files)], collapse = ", "))
  files
}
excluded_item <- function(x) {
  item <- sub("^(duration_|start_|end_)", "", x, ignore.case = TRUE)
  grepl(paste0("^(", paste(excluded_families, collapse = "|"), ")"), item, ignore.case = TRUE)
}
as_code <- function(x) suppressWarnings(as.numeric(sub("^X", "", trimws(as.character(x)))))
completed_survey <- function(survey_file, expected_group) {
  survey <- as.data.table(readRDS(survey_file))
  stopifnot(all(c("id", "sample_id", "status") %in% names(survey)))
  survey <- survey[status == 1]
  if (!nrow(survey) || anyNA(survey$sample_id) || !all(survey$sample_id == expected_group))
    stop("Check completed cases and sample_id in ", survey_file)
  if (anyNA(survey$id) || anyDuplicated(survey$id)) stop("Invalid or duplicate interview IDs in ", survey_file)
  survey
}
read_group <- function(survey_file, para_file, expected_group) {
  survey <- completed_survey(survey_file, expected_group)
  para <- as.data.table(readRDS(para_file))
  if (!"id" %in% names(para) || anyDuplicated(para$id)) stop("Expected one row per ID in ", para_file)
  # Only page durations enter from paradata. Exclude calendar dates and technical fields.
  timing <- grep("^duration_", names(para), value = TRUE)
  fields <- unique(c(names(survey), names(para)))
  removed <- fields[excluded_item(fields)]
  audit <- data.table(sample_id = rep(expected_group, length(removed)), field = removed)
  timing <- timing[!excluded_item(timing)]
  if (!length(timing)) stop("No eligible duration columns in ", para_file)
  if (any(!survey$id %in% para$id)) warning("Missing paradata for completed cases in ", survey_file)
  drop <- c("status", "device", "password", "voucher_code", "incentive", "reminder", "SURVEY_START",
            "QUESTION_ORDER", "QUESTION_ORDER_ALL", "OPEN_1_answered", "BIRTHDATE", "survey_date", "target")
  fields <- names(survey)
  remove <- excluded_item(fields) | fields %in% c(drop, timing) |
    grepl("^(start_|end_|int_|VIG_[0-9]+$)|DATE$|timestamp", fields, ignore.case = TRUE)
  survey <- survey[, fields[!remove], with = FALSE]
  dt <- merge(survey, para[, c("id", timing), with = FALSE], by = "id", all.x = TRUE, sort = TRUE)
  dt[, id := as.character(id)]
  for (v in timing) {
    seconds <- as_code(dt[[v]])
    seconds[!is.finite(seconds) | seconds < 0] <- NA_real_
    set(dt, j = v, value = seconds)
  }
  for (v in intersect(c("ERW_1A13", "OPEN_1"), names(dt))) {
    text <- stringi::stri_trim_both(as.character(dt[[v]]))
    missing <- is.na(text) | text %in% c("", "-98", "-99")
    text[missing] <- ""
    set(dt, j = paste0(v, "_words"), value = stringi::stri_count_words(text))
    set(dt, j = paste0(v, "_characters"), value = stringi::stri_length(text))
    set(dt, j = paste0(v, "_answered"), value = as.integer(!missing))
    dt[, (v) := NULL]
  }
  list(data = dt, excluded = audit)
}

# Match the number of completed OG interviews once, before descriptives and estimation.
# read_group has already joined survey answers and durations and sorted the rows by ID.
select_revised_bots <- function(rows, folder) {
  archive <- file.path(og_archive, "06_surveydata_bots_OG.rds")
  if (file.exists(archive)) {
    target_n <- nrow(completed_survey(archive, "bots"))
  } else if (bot_source == "revised") {
    target_n <- 258L
    warning("OG survey unavailable. Using the original study count of 258 completed bots.")
  } else stop("Cannot determine the OG sample size from ", archive)
  
  available_n <- nrow(rows)
  if (available_n < target_n) stop("Only ", available_n, " completed revised bots for ", target_n, " OG bots.")
  keep <- seq_len(available_n)
  if (available_n > target_n) {
    set.seed(revised_sample_seed)
    keep <- sort(sample.int(available_n, target_n, replace = FALSE))
  }
  selected <- rows[keep]
  stopifnot(nrow(selected) == target_n, !anyDuplicated(selected$id))
  record <- list(seed = revised_sample_seed, available = available_n, retained = target_n,
                 excluded = available_n - target_n, selected_ids = selected$id)
  selection_file <- file.path(folder, "revised_bot_selection.rds")
  if (!identical(read_checkpoint(selection_file), record)) save_checkpoint(record, selection_file)
  message("Revised bots | retained ", target_n, " of ", available_n, " completed interviews",
          " | excluded ", available_n - target_n, " | seed ", revised_sample_seed)
  selected
}
prepare_cohort <- function(cohort, dirs) {
  files <- input_files(cohort)
  humans <- read_group(files["human_survey"], files["human_para"], "nosi")
  bots <- read_group(files["bot_survey"], files["bot_para"], "bots")
  a <- names(humans$data)
  b <- names(bots$data)
  if (!setequal(a, b)) stop("Unmatched input fields: ", paste(c(setdiff(a, b), setdiff(b, a)), collapse = ", "))
  if (cohort == "revised") bots$data <- select_revised_bots(bots$data, dirs$splits)
  dt <- rbindlist(list(humans$data, bots$data), use.names = TRUE)
  stopifnot(!any(excluded_item(names(dt))))
  main_outputs <- run_main_analysis || run_descriptives || run_concentration
  if (main_outputs) csv(rbindlist(list(humans$excluded, bots$excluded)), dirs$descriptive, "excluded_fields")
  ids <- dt[, .(sample_id, id)]
  dt[, target := as.integer(sample_id == "bots")]
  dt[, c("sample_id", "id") := NULL]
  predictors <- setdiff(names(dt), "target")
  times <- grep("^duration_", predictors, value = TRUE)
  attitudes <- setdiff(grep(attitude_pattern, predictors, value = TRUE), "ORIENT_9")
  if (length(attitudes) < 2L) stop("Check the ORIENT and VER item names.")
  specs <- setNames(list(predictors, setdiff(predictors, persona_times), setdiff(predictors, times), attitudes), model_order)
  if (main_outputs) {
    csv(rbindlist(lapply(model_order, function(m) data.table(model = m, predictor = specs[[m]]))),
        dirs$descriptive, "predictors_by_specification")
  }
  message(cohort, " | ", sum(dt$target == 0L), " humans and ", sum(dt$target == 1L), " bots")
  list(data = as.data.frame(dt), ids = ids, specs = specs, times = times, files = files)
}

# Matched holdouts, nested training samples and shared fold assignments -----------
# Sample each class separately, even when bots account for less than 5% of cases.
make_split <- function(y, seed) {
  set.seed(seed)
  select <- function(rows) rows[sample.int(length(rows), floor(0.8 * length(rows)))]
  h <- select(which(y == 0L))
  b <- select(which(y == 1L))
  if (min(length(h), length(b)) < 3L) stop("Need at least three training cases per class for shared CV.")
  test <- setdiff(seq_along(y), c(h, b))
  set.seed(10000L + seed)
  list(humans = h, bots = b[sample.int(length(b))], test = test)
}
make_folds <- function(y, seed) {
  k <- min(5L, sum(y == 1L), sum(y == 0L))
  set.seed(seed)
  fold <- integer(length(y))
  for (g in 0:1) {
    rows <- which(y == g)
    fold[rows[sample.int(length(rows))]] <- rep(seq_len(k), length.out = length(rows))
  }
  lapply(seq_len(k), function(i) which(fold == i))
}
make_plan <- function(y, drop_one = FALSE) {
  plan <- list()
  skipped <- list()
  stages <- c(if (run_primary || run_benchmarks || run_orient4_orient6_sensitivity || drop_one) "primary",
              if (run_robustness) "robustness")
  for (stage in stages) {
    seeds <- if (stage == "primary") split_seed else split_seeds
    fractions <- if (stage == "primary") c("100%" = 1) else bot_fractions
    for (s in seeds) {
      parts <- make_split(y, s)
      kept <- round(length(parts$bots) * fractions)
      for (j in seq_along(fractions)) {
        n <- kept[[j]]
        key <- sprintf("%s_s%03d_n%04d", stage, s, n)
        if (n < 3L || duplicated(kept)[j]) {
          skipped[[length(skipped) + 1L]] <- data.table(stage = stage, split_seed = s, bot_fraction = names(fractions)[j],
                                                        n_training_bots = n, reason = if (n < 3L) "Insufficient for ridge CV" else "Duplicate retained count")
          next
        }
        rows <- c(parts$humans, head(parts$bots, n))
        seed <- 100000L + 100L * s + n
        set.seed(20000L + s + n)
        train <- rows[sample.int(length(rows))]
        folds <- make_folds(y[train], seed)
        plan[[key]] <- list(stage = stage, split_seed = s, bot_fraction = names(fractions)[j],
                            train = train, test = parts$test, folds = folds, seed = seed)
      }
    }
  }
  if (length(skipped)) message(length(skipped), " training subsets skipped due to class size or duplicated counts.")
  list(runs = plan, skipped = rbindlist(skipped))
}

# Estimation ------------------------------------------------------------------
prepare_matrices <- function(train, test, predictors, ridge, track_sources = FALSE) {
  train <- train[, predictors, drop = FALSE]
  test <- test[, predictors, drop = FALSE]
  for (v in predictors) {
    if (is.factor(train[[v]]) || is.logical(train[[v]])) {
      train[[v]] <- as.character(train[[v]])
      test[[v]] <- as.character(test[[v]])
    }
    if (is.numeric(train[[v]])) {
      train[[v]][!is.finite(train[[v]])] <- NA_real_
      test[[v]][!is.finite(test[[v]])] <- NA_real_
    }
  }
  keep <- vapply(train, function(x) any(!is.na(x)), logical(1))
  train <- train[, keep, drop = FALSE]
  test <- test[, keep, drop = FALSE]
  rec <- recipes::recipe(~ ., data = train) |>
    recipes::step_string2factor(recipes::all_nominal_predictors()) |>
    recipes::step_unknown(recipes::all_nominal_predictors(), new_level = "missing") |>
    recipes::step_novel(recipes::all_nominal_predictors(), new_level = "new")
  if (ridge && any(vapply(train, is.numeric, logical(1)))) {
    rec <- rec |>
      recipes::step_indicate_na(recipes::all_numeric_predictors()) |>
      recipes::step_impute_median(recipes::all_numeric_predictors())
  }
  # Record the recipe's actual dummy names so sibling items with shared prefixes stay distinct.
  dummy_columns <- list()
  dummy_naming <- recipes::dummy_names
  if (track_sources) {
    dummy_naming <- function(var, lvl, ordinal) {
      columns <- recipes::dummy_names(var, lvl, ordinal)
      dummy_columns[[var]] <<- columns
      columns
    }
  }
  rec <- rec |>
    recipes::step_zv(recipes::all_predictors()) |>
    recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = TRUE, naming = dummy_naming) |>
    recipes::step_zv(recipes::all_predictors())
  prep <- recipes::prep(rec, training = train, retain = TRUE)
  x <- data.matrix(recipes::bake(prep, new_data = NULL))
  x_new <- data.matrix(recipes::bake(prep, new_data = test))
  if (!identical(colnames(x), colnames(x_new)) || any(excluded_item(colnames(x)))) stop("Invalid model columns.")
  if (ncol(x) < 1L + as.integer(ridge)) stop("Too few nonconstant predictors for this specification.")
  if (ridge && (any(!is.finite(x)) || any(!is.finite(x_new)))) stop("Nonfinite ridge input.")
  out <- list(x = x, x_new = x_new)
  if (track_sources) {
    out$sources <- setNames(colnames(x), colnames(x))
    for (item in names(dummy_columns))
      out$sources[intersect(dummy_columns[[item]], colnames(x))] <- item
    stopifnot(all(out$sources %in% predictors))
  }
  out
}
pr_auc <- function(y, scores) {
  PRROC::pr.curve(scores.class0 = scores[y == 1L], scores.class1 = scores[y == 0L], curve = FALSE)$auc.integral
}
fit_xgboost <- function(train, test, predictors, folds, seed) {
  m <- prepare_matrices(train, test, predictors, ridge = FALSE)
  y <- train$target
  dtrain <- xgboost::xgb.DMatrix(data = m$x, label = y, missing = NA_real_, nthread = xgb_threads)
  dtest <- xgboost::xgb.DMatrix(data = m$x_new, missing = NA_real_, nthread = xgb_threads)
  params <- list(objective = "binary:logistic", eval_metric = "aucpr", eta = 0.05, max_depth = 4L,
                 min_child_weight = 1, subsample = 0.80, colsample_bytree = 0.80, lambda = 1, alpha = 0,
                 scale_pos_weight = sum(y == 0L) / sum(y == 1L), nthread = xgb_threads, seed = seed)
  set.seed(seed)
  cv <- xgboost::xgb.cv(params = params, data = dtrain, nrounds = max_rounds, nfold = length(folds),
                        folds = folds, stratified = FALSE, early_stopping_rounds = early_stop,
                        maximize = TRUE, verbose = 0)
  log <- as.data.table(cv$evaluation_log)
  scores <- log[["test_aucpr_mean"]]
  if (!length(scores) || !any(is.finite(scores))) stop("No finite XGBoost validation PR AUC.")
  best <- which.max(replace(scores, !is.finite(scores), -Inf))
  set.seed(seed)
  fit <- xgboost::xgb.train(params = params, data = dtrain, nrounds = best, verbose = 0)
  features <- as.data.table(xgboost::xgb.importance(model = fit, feature_names = colnames(m$x)))
  if (!nrow(features)) features <- data.table(Feature = character(), Gain = numeric())
  features[, importance := Gain]
  list(scores = as.numeric(predict(fit, dtest)), features = features, columns = colnames(m$x),
       best_rounds = best, selected_lambda = NA_real_, cv_pr_auc = scores[best])
}
ridge_path <- function(x, y) {
  w <- ifelse(y == 1L, sum(y == 0L) / sum(y == 1L), 1)
  glmnet::glmnet(x = x, y = y, family = "binomial", weights = w, alpha = 0, lambda = lambda_grid,
                 standardize = TRUE, maxit = 100000L)
}
fit_logistic <- function(train, test, predictors, folds, seed) {
  set.seed(seed)
  y <- train$target
  cv <- matrix(NA_real_, nrow = length(folds), ncol = length(lambda_grid))
  for (k in seq_along(folds)) {
    val <- folds[[k]]
    est <- setdiff(seq_along(y), val)
    m <- prepare_matrices(train[est, , drop = FALSE], train[val, , drop = FALSE], predictors, ridge = TRUE)
    path <- ridge_path(m$x, y[est])
    scores <- as.matrix(predict(path, newx = m$x_new, s = lambda_grid, type = "response"))
    cv[k, ] <- vapply(seq_along(lambda_grid), function(j) pr_auc(y[val], scores[, j]), numeric(1))
  }
  mean_pr <- colMeans(cv)
  if (any(!is.finite(mean_pr))) stop("Invalid ridge validation PR AUC.")
  best <- which(mean_pr >= max(mean_pr) - 1e-12)[1]
  lambda <- lambda_grid[best]
  m <- prepare_matrices(train, test, predictors, ridge = TRUE)
  path <- ridge_path(m$x, y)
  beta <- as.matrix(coef(path, s = lambda))
  features <- data.table(Feature = colnames(m$x), Coefficient = as.numeric(beta[-1, 1]))
  features[, Standardized_coefficient := Coefficient * apply(m$x, 2, sd)]
  features[, importance := abs(Standardized_coefficient)]
  list(scores = as.numeric(predict(path, newx = m$x_new, s = lambda, type = "response")),
       features = features, columns = colnames(m$x), best_rounds = NA_integer_,
       selected_lambda = lambda, cv_pr_auc = mean_pr[best])
}

# Common evaluation. Intervals describe the primary test set, not the repeated splits.
evaluate <- function(y, flag, scores = NULL, intervals = TRUE) {
  stopifnot(length(y) == length(flag), !anyNA(flag), all(flag %in% 0:1))
  tp <- sum(flag == 1L & y == 1L)
  fp <- sum(flag == 1L & y == 0L)
  tn <- sum(flag == 0L & y == 0L)
  fn <- sum(flag == 0L & y == 1L)
  numer <- c(tp + tn, tp, tp, tn, 2 * tp)
  denom <- c(length(y), tp + fp, tp + fn, tn + fp, 2 * tp + fp + fn)
  values <- ifelse(denom > 0, numer / denom, NA_real_)
  if (!is.null(scores)) {
    roc <- pROC::roc(y, scores, levels = c(0, 1), direction = "<", quiet = TRUE)
    values <- c(values, as.numeric(pROC::auc(roc)), pr_auc(y, scores))
  }
  out <- data.table(Metric = head(metric_order, length(values)), Value = values, TP = tp, FP = fp, TN = tn, FN = fn)
  if (intervals) {
    out[, `:=`(lower_95 = NA_real_, upper_95 = NA_real_)]
    for (i in 1:4) {
      if (denom[i] == 0L) next
      # For specificity, use the correctly classified humans out of all test humans.
      ci <- stats::binom.test(numer[i], denom[i], conf.level = 0.95)$conf.int
      out[i, `:=`(lower_95 = ci[1], upper_95 = ci[2])]
    }
  }
  out
}
# Five exploratory flags evaluated on the same primary test cases. Missing evidence
# produces no flag. The coverage column records how many cases could be assessed.
benchmarks <- function(d, split, folder) {
  x <- d$data
  train <- split$train
  test <- split$test
  y <- x$target
  rules <- list()
  notes <- character()
  if (all(c("BIL_1", "ORIENT_4") %in% names(x))) {
    bil <- as_code(x$BIL_1)
    job <- as_code(x$ORIENT_4)
    rules$schooling_job <- ifelse(bil %in% 1:4 & job %in% 1:4, bil == 3 & job == 2, NA)
    notes["schooling_job"] <- "Exploratory rule from OG: BIL_1 = 3 and ORIENT_4 = 2"
  }
  if ("duration_ALT" %in% names(x)) {
    age <- x$duration_ALT
    eligible <- train[is.finite(age[train])]
    if (length(unique(y[eligible])) == 2L) {
      tab <- data.table(seconds = age[eligible], bot = y[eligible])[, .(b = sum(bot), h = sum(1 - bot)), by = seconds]
      setorder(tab, seconds)
      # Maximize training sensitivity + specificity - 1 over both cutoff directions.
      diff <- cumsum(tab$b) / sum(tab$b) - cumsum(tab$h) / sum(tab$h)
      pick <- which.max(abs(diff))
      cutoff <- tab$seconds[pick]
      rules$age_time <- if (diff[pick] >= 0) age <= cutoff else age > cutoff
      notes["age_time"] <- paste("Training Youden cutoff, seconds", if (diff[pick] >= 0) "<=" else ">", cutoff)
    }
  }
  times <- as.matrix(x[, d$times, drop = FALSE])
  elapsed <- rowSums(times, na.rm = TRUE)
  elapsed[rowSums(is.finite(times)) == 0L] <- NA_real_
  limit <- median(elapsed[train[y[train] == 0L]], na.rm = TRUE) / 3
  rules$speeding <- elapsed < limit
  notes["speeding"] <- paste("Eligible page time below one third of the human training median, seconds", signif(limit, 5))
  if ("ORIENT_9" %in% names(x)) {
    check <- as_code(x$ORIENT_9)
    rules$attention <- ifelse(check %in% c(-99, 1:4), check != -99, NA)
    notes["attention"] <- "ORIENT_9 responses 1-4 are failures, -99 is a pass"
  }
  trust <- grep("^VER_[0-9]+$", names(x), value = TRUE)
  if (length(trust) >= 2L) {
    trust_data <- as.data.frame(lapply(x[trust], as_code))
    rules$straightlining <- apply(trust_data, 1, function(z) if (all(z %in% 0:10)) length(unique(z)) == 1L else NA)
    notes["straightlining"] <- "Identical valid ratings on every trust item"
  }
  results <- rbindlist(lapply(names(rules), function(rule) {
    flag <- rules[[rule]][test]
    ans <- evaluate(y[test], as.integer(flag %in% TRUE))
    ans[, `:=`(benchmark = rule, definition = unname(notes[rule]), assessed = sum(!is.na(flag)), total = length(test))]
    ans
  }))
  csv(results, folder, "primary_benchmarks")
  print(dcast(results, benchmark + assessed + total ~ Metric, value.var = "Value"), digits = 3)
  results
}

# Descriptive distributions ----------------------------------------------------
report_revised_timing_correlations <- function(d, folder) {
  fields <- d$times
  if (length(fields) < 2L) stop("At least two page-duration predictors are required for correlations.")
  
  # The cohort already contains the same selected revised bots used for model fitting.
  # Use recorded page durations before imputation and keep complete pairs for each comparison.
  bots <- d$data[d$data$target == 1L, fields, drop = FALSE]
  field_pairs <- utils::combn(fields, 2L, simplify = FALSE)
  correlations <- rbindlist(lapply(field_pairs, function(pair) {
    x <- bots[[pair[1L]]]
    y <- bots[[pair[2L]]]
    paired <- is.finite(x) & is.finite(y)
    x <- x[paired]
    y <- y[paired]
    rho <- if (length(unique(x)) > 1L && length(unique(y)) > 1L)
      stats::cor(x, y, method = "spearman") else NA_real_
    items <- sub("^duration_", "", pair)
    data.table(item_1 = items[1L], item_2 = items[2L], n_selected_bots = nrow(bots),
               n_complete_pairs = sum(paired), spearman_rho = rho)
  }))
  message("Page-duration correlations | ", nrow(correlations), " pairs among ", nrow(bots), " revised bots")
  print(head(correlations[order(-abs(spearman_rho), na.last = TRUE)], 10L))
  csv(correlations, folder, "timing_correlations")
  correlations
}

describe_sample <- function(d, folder, cohort) {
  df <- as.data.table(d$data)
  df[, sample_id := ifelse(target == 1L, "bots", "nosi")]
  timing <- melt(df, id.vars = "sample_id", measure.vars = d$times, variable.name = "field", value.name = "seconds")
  timing[, item := sub("^duration_", "", as.character(field))]
  timing_stats <- timing[, .(valid = sum(is.finite(seconds)), median_seconds = median(seconds, na.rm = TRUE),
                             unique_times = uniqueN(seconds, na.rm = TRUE)), by = .(item, sample_id)]
  csv(timing_stats, folder, "response_times")
  rates <- df[, .(completed = .N), by = sample_id]
  for (v in intersect(c("OPEN_1_answered", "ERW_1A13_answered", "ORIENT_9"), names(df))) {
    rates[, (v) := vapply(sample_id, function(g) {
      z <- as_code(df[[v]][df$sample_id == g])
      if (v == "ORIENT_9") z <- ifelse(z %in% c(-99, 1:4), z != -99, NA)
      mean(z, na.rm = TRUE)
    }, numeric(1))]
  }
  if ("ORIENT_9" %in% names(rates)) setnames(rates, "ORIENT_9", "attention_failure")
  csv(rates, folder, "response_rates")
  print(rates)
  if (create_figures) {
    ord <- dcast(timing_stats, item ~ sample_id, value.var = "median_seconds")
    ord[, delta := bots - nosi]
    timing[, item := factor(item, levels = ord[order(delta, na.last = TRUE), item])]
    timing[, respondent := ifelse(sample_id == "bots", "Bots", "Human respondents")]
    timing_plot <- ggplot(timing[is.finite(seconds)], aes(seconds, item, fill = respondent)) +
      geom_boxplot(width = 0.65, alpha = 0.62, linewidth = 0.35, outlier.shape = NA, orientation = "y") +
      scale_fill_manual(values = c("Bots" = "#D73027", "Human respondents" = "#4575B4")) +
      coord_cartesian(xlim = c(0, 80)) +
      labs(title = "Response durations of bots and human respondents", x = "Response duration in seconds",
           y = NULL, fill = NULL, subtitle = "Ordered by the difference in median response times. Outliers are hidden.") +
      theme_minimal(base_size = 12) + theme(legend.position = "top", panel.grid.minor = element_blank())
    save_plot(timing_plot, folder, "response_duration_boxplots", 13, max(5, 2 + 0.26 * length(d$times)),
              cohort = cohort)
  }
  if (!all(c("BIL_1", "ORIENT_4", "VER_4") %in% names(df))) return(invisible(NULL))
  plot_df <- df[, .(sample_id, BIL_1, ORIENT_4, VER_4)]
  plot_df[, respondent_type := factor(sample_id, levels = c("nosi", "bots"),
                                      labels = c("Human respondents", "Bots"))]
  
  plot_df[, bil_code := suppressWarnings(as.numeric(sub("^X", "", as.character(BIL_1))))]
  plot_df[, orient_4_plot := suppressWarnings(as.numeric(as.character(ORIENT_4)))]
  plot_df[, ver_4_plot := suppressWarnings(as.numeric(as.character(VER_4)))]
  
  feature_order <- c("BIL_1\nHighest general schooling qualification",
                     "ORIENT_4\nImportance of a recognized and respected job",
                     "VER_4\nTrust in politicians")
  
  # Define valid categories so absent responses are displayed as zero.
  response_categories <- rbindlist(list(
    data.table(Feature = feature_order[1], Response_order = 1:4,
               Response = c("No qualification", "Lower secondary",
                            "Intermediate secondary", "University entrance")),
    data.table(Feature = feature_order[2], Response_order = 1:4,
               Response = c("Very important", "Rather important",
                            "Rather unimportant", "Not important")),
    data.table(Feature = feature_order[3], Response_order = 0:10,
               Response = as.character(0:10))))
  
  # Create distribution_data before filtering or aggregating it.
  distribution_data <- rbindlist(list(
    plot_df[, .(respondent_type, Feature = feature_order[1], Response_order = bil_code)],
    plot_df[, .(respondent_type, Feature = feature_order[2], Response_order = orient_4_plot)],
    plot_df[, .(respondent_type, Feature = feature_order[3], Response_order = ver_4_plot)]))
  
  # Exclude missing codes and other values outside the valid response categories.
  distribution_data <- merge(distribution_data, response_categories,
                             by = c("Feature", "Response_order"), all = FALSE)
  distribution_data <- distribution_data[!is.na(respondent_type)]
  
  distribution_counts <- distribution_data[, .(n = .N),
                                           by = .(Feature, Response, Response_order, respondent_type)]
  
  response_grid <- response_categories[, .(respondent_type = c("Human respondents", "Bots")),
                                       by = .(Feature, Response, Response_order)]
  response_grid[, respondent_type := factor(respondent_type,
                                            levels = c("Human respondents", "Bots"))]
  
  distribution_summary <- merge(response_grid, distribution_counts,
                                by = c("Feature", "Response", "Response_order", "respondent_type"),
                                all.x = TRUE)
  
  distribution_summary[is.na(n), n := 0L]
  distribution_summary[, Share := if (sum(n) > 0L) n / sum(n) else NA_real_,
                       by = .(Feature, respondent_type)]
  distribution_summary[, Feature := factor(Feature, levels = feature_order)]
  distribution_summary[, respondent_type := factor(respondent_type,
                                                   levels = c("Human respondents", "Bots"))]
  
  setorder(distribution_summary, Feature, Response_order, respondent_type)
  
  distribution_summary[, Response_plot := sprintf("%02d___%s", Response_order, Response)]
  distribution_summary[, Response_plot := factor(Response_plot, levels = unique(Response_plot))]
  distribution_summary[, Share_label := fifelse(Share > 0 & Share < 0.01,
                                                scales::percent(Share, accuracy = 0.1),
                                                scales::percent(Share, accuracy = 1))]
  
  csv(distribution_summary, folder, "answer_distributions")
  if (!create_figures) return(invisible(NULL))
  answer_distribution_plot <- ggplot(distribution_summary,
                                     aes(x = Response_plot, y = Share, fill = respondent_type)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7, alpha = 0.85) +
    geom_text(aes(label = Share_label), position = position_dodge(width = 0.8),
              vjust = -0.3, size = 3) +
    facet_wrap(~Feature, scales = "free_x", ncol = 1) +
    scale_x_discrete(labels = function(x) sub("^[0-9]+___", "", x)) +
    scale_y_continuous(limits = c(0, 1.2), breaks = seq(0, 0.9, 0.3),
                       labels = scales::label_percent()) +
    scale_fill_manual(values = c("Human respondents" = "#4575B4", "Bots" = "#D73027")) +
    labs(title = "Distributions of selected survey items",
         subtitle = "Percentages are calculated separately within each respondent type, excluding missing responses",
         x = NULL, y = "Share of respondents", fill = NULL) +
    theme_minimal(base_size = 12) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", hjust = 0),
          plot.title = element_text(face = "bold"), legend.position = "top",
          axis.text.x = element_text(size = 9))
  
  save_plot(answer_distribution_plot, folder, "answer_distributions", 11, 9, cohort = cohort)
}
concentration <- function(d, cohort, folder) {
  items <- setdiff(names(d$data), c("target", d$times))
  items <- items[!grepl("_(words|characters|answered)$", items)]
  result <- rbindlist(lapply(items, function(item) {
    value <- trimws(as.character(d$data[[item]]))
    if (item == "ORIENT_9") value[value %in% c("-99", "X-99")] <- "Pass"
    value[value %in% c("", "-98", "-99", "X-98", "X-99")] <- NA_character_
    x <- data.table(group = ifelse(d$data$target == 1L, paste(cohort, "bots"), "Humans"), value = value)
    x[, {
      counts <- sort(table(value), decreasing = TRUE)
      .(item = item, valid = sum(counts), missing = sum(is.na(value)),
        modal_response = if (length(counts)) names(counts)[1] else NA_character_,
        modal_share = if (length(counts)) max(counts) / sum(counts) else NA_real_)
    }, by = group]
  }))
  csv(result, folder, "response_concentration")
  result
}

# Checkpoints and run metadata -------------------------------------------------
# Old unfiltered files in Bots_OG and Bots_revised have different inputs and are never reused here.
# Each fit is keyed by cohort data, algorithm, settings, actual row/fold plan and predictor names.
# A refresh marker is committed before the first refit so an interrupted run can be resumed safely.
cache_settings <- function(d, engine, dirs, cohort) {
  folder <- dirs[[engine]]$cache
  deps <- c("recipes", "data.table", "stringi", if (engine == "logistic") "glmnet" else "xgboost")
  settings <- list(revision = analysis_revision, cohort = cohort, engine = engine, r = R.version.string,
                   packages = sapply(deps, function(p) as.character(packageVersion(p))),
                   fitting = if (engine == "logistic") lambda_grid else c(max_rounds, early_stop, xgb_threads),
                   data_hash = fingerprint(list(d$data, d$ids)), excluded = excluded_families)
  key <- fingerprint(settings)
  marker <- file.path(folder, "active_settings.rds")
  current <- read_checkpoint(marker)
  if (force_refit || (new_bots && cohort == "revised") || !identical(current$key, key) ||
      !length(current$generation)) {
    current <- list(key = key, settings = settings, generation = basename(tempfile("gen_")))
    save_checkpoint(current, marker)
  }
  current$generation
}
fit_one <- function(d, entry, engine, model, key, generation, folder,
                    predictors = d$specs[[model]], variant_suffix = "") {
  path <- file.path(folder, sprintf("%s_spec%02d%s.rds", key, match(model, model_order), variant_suffix))
  signature <- fingerprint(list(generation, predictors, entry))
  fit <- read_checkpoint(path)
  if (is.list(fit) && identical(fit$signature, signature) && length(fit$scores) == length(entry$test) &&
      all(is.finite(fit$scores)) && is.data.frame(fit$features) && length(fit$columns)) return(fit)
  message("Fitting ", engine, " | ", key, " | ", model, variant_suffix)
  fun <- if (engine == "xgboost") fit_xgboost else fit_logistic
  fit <- fun(d$data[entry$train, , drop = FALSE], d$data[entry$test, , drop = FALSE], predictors, entry$folds, entry$seed)
  stopifnot(length(fit$scores) == length(entry$test), all(is.finite(fit$scores)), all(fit$scores >= 0 & fit$scores <= 1))
  fit$signature <- signature
  save_checkpoint(fit, path)
  fit
}
rank_features <- function(fit) {
  f <- as.data.table(fit$features)
  setorder(f, -importance, Feature)
  f[, rank := seq_len(.N)]
  f
}
run_stage <- function(d, plan, engine, cohort, stage, generation, dirs) {
  metrics <- features <- predictions <- columns <- list()
  keys <- names(plan)[vapply(plan, function(p) p$stage == stage, logical(1))]
  if (!length(keys)) stop("No eligible splits for ", stage)
  for (key in keys) {
    entry <- plan[[key]]
    train_y <- d$data$target[entry$train]
    y <- d$data$target[entry$test]
    for (spec in model_order) {
      fit <- fit_one(d, entry, engine, spec, key, generation, dirs$cache)
      flag <- as.integer(fit$scores >= threshold)
      m <- evaluate(y, flag, fit$scores, intervals = stage == "primary")
      m[, `:=`(n_training_humans = sum(train_y == 0L), n_training_bots = sum(train_y == 1L),
               n_test_humans = sum(y == 0L), n_test_bots = sum(y == 1L), threshold_used = threshold,
               n_predictors = length(d$specs[[spec]]), n_encoded = length(fit$columns),
               best_rounds = fit$best_rounds, selected_lambda = fit$selected_lambda, cv_pr_auc = fit$cv_pr_auc)]
      f <- rank_features(fit)
      pred <- data.table(test_row = seq_along(y), source_row = entry$test, observed = ifelse(y == 1L, "bot", "human"),
                         probability_bot = fit$scores, predicted = ifelse(flag == 1L, "bot", "human"))
      for (tab in list(m, f, pred)) {
        if (nrow(tab)) tab[, `:=`(bot_source = cohort, classifier = engine, model = spec, split_seed = entry$split_seed,
                                  bot_fraction = entry$bot_fraction)]
      }
      i <- length(metrics) + 1L
      metrics[[i]] <- m
      if (nrow(f)) features[[i]] <- f
      if (save_predictions) predictions[[i]] <- pred
      if (stage == "primary") columns[[i]] <- data.table(model = spec, encoded_predictor = fit$columns)
    }
  }
  out <- list(metrics = rbindlist(metrics), features = rbindlist(features, fill = TRUE))
  if (stage == "primary") csv(rbindlist(columns), dirs$tables, "primary_encoded_predictors")
  csv(out$metrics, dirs$tables, paste0(stage, "_metrics"))
  suffix <- if (engine == "logistic") "_coefficients" else "_importance"
  if (nrow(out$features)) csv(out$features, dirs$tables, paste0(stage, suffix))
  if (save_predictions) fwrite(rbindlist(predictions), file.path(dirs$tables, paste0(stage, "_predictions.csv")))
  out
}

# Predictor exclusion on the primary holdout -----------------------------------
primary_run_key <- function(plan) {
  primary <- vapply(plan, function(p) p$stage == "primary", logical(1))
  stopifnot(sum(primary) == 1L)
  names(plan)[primary]
}
exclusion_metrics <- function(fit, y) {
  m <- evaluate(y, as.integer(fit$scores >= threshold), fit$scores, intervals = FALSE)
  m[1L, .(bots_detected = TP, n_test_bots = TP + FN, humans_flagged = FP, n_test_humans = TN + FP,
          recall = m[Metric == "Bot recall", Value], specificity = m[Metric == "Specificity", Value],
          pr_auc = m[Metric == "PR AUC", Value])]
}
primary_exclusion_sensitivity <- function(d, plan, engine, cohort, generation, dirs, model, excluded) {
  key <- primary_run_key(plan)
  entry <- plan[[key]]
  predictors <- d$specs[[model]]
  missing_items <- setdiff(excluded, predictors)
  if (length(missing_items)) stop("Missing predictors in ", model, ": ", paste(missing_items, collapse = ", "))
  kept <- setdiff(predictors, excluded)
  y <- d$data$target[entry$test]
  baseline <- fit_one(d, entry, engine, model, key, generation, dirs$cache)
  suffix <- paste0("_without_", paste(excluded, collapse = "_"))
  reduced <- fit_one(d, entry, engine, model, key, generation, dirs$cache,
                     predictors = kept, variant_suffix = suffix)
  excluded_pattern <- paste0("^(", paste(excluded, collapse = "|"), ")($|_)")
  stopifnot(!any(grepl(excluded_pattern, reduced$columns)))
  
  rows <- function(fit, label, n_predictors) {
    cbind(data.table(bot_source = cohort, classifier = engine, model, specification = label,
                     split_seed = entry$split_seed, threshold_used = threshold, n_predictors),
          exclusion_metrics(fit, y))
  }
  removed <- paste(excluded, collapse = " and ")
  rbindlist(list(rows(baseline, paste("With", removed), length(predictors)),
                 rows(reduced, paste("Without", removed), length(kept))))
}

revised_xgboost_drop_one <- function(d, plan, generation, dirs) {
  key <- primary_run_key(plan)
  entry <- plan[[key]]
  train <- d$data[entry$train, , drop = FALSE]
  test <- d$data[entry$test, , drop = FALSE]
  results <- rbindlist(lapply(model_order, function(spec) {
    predictors <- d$specs[[spec]]
    baseline <- fit_one(d, entry, "xgboost", spec, key, generation, dirs$cache)
    ranked <- rank_features(baseline)
    top <- head(ranked[is.finite(importance) & importance > 0], revised_drop_one_top_n)
    if (!nrow(top)) {
      warning("No positive-gain predictors to drop in ", spec, call. = FALSE)
      return(NULL)
    }
    mapping <- prepare_matrices(train, test, predictors, ridge = FALSE, track_sources = TRUE)$sources
    stopifnot(identical(names(mapping), baseline$columns), all(top$Feature %in% names(mapping)))
    top[, dropped_predictor := unname(mapping[Feature])]
    candidates <- top[, .(best_gain_rank = first(rank), best_gain = first(importance),
                          top_ranked_features = paste(Feature, collapse = " | ")), by = dropped_predictor]
    reference <- exclusion_metrics(baseline, test$target)
    counts <- reference[, .(n_test_bots, n_test_humans)]
    reference[, c("n_test_bots", "n_test_humans") := NULL]
    setnames(reference, paste0("full_", names(reference)))
    rbindlist(lapply(seq_len(nrow(candidates)), function(i) {
      candidate <- candidates[i]
      predictor <- candidate$dropped_predictor
      kept <- setdiff(predictors, predictor)
      reduced <- fit_one(d, entry, "xgboost", spec, key, generation, dirs$cache,
                         predictors = kept, variant_suffix = paste0("_without_", predictor))
      dropped_columns <- names(mapping)[mapping == predictor]
      stopifnot(!any(dropped_columns %in% reduced$columns))
      metrics <- exclusion_metrics(reduced, test$target)
      metrics[, c("n_test_bots", "n_test_humans") := NULL]
      setnames(metrics, paste0("drop_one_", names(metrics)))
      changes <- data.table(delta_pr_auc = metrics$drop_one_pr_auc - reference$full_pr_auc,
                            delta_recall = metrics$drop_one_recall - reference$full_recall,
                            delta_specificity = metrics$drop_one_specificity - reference$full_specificity)
      details <- data.table(bot_source = "revised", classifier = "xgboost", model = spec,
                            split_seed = entry$split_seed, threshold_used = threshold,
                            n_predictors_full = length(predictors), n_predictors_drop_one = length(kept),
                            n_encoded_columns_dropped = length(dropped_columns))
      cbind(details, candidate, counts, reference, metrics, changes)
    }))
  }))
  if (!nrow(results)) stop("No positive-gain predictors to assess in the revised XGBoost models.")
  csv(results, dirs$tables, "revised_xgboost_drop_one")
  results
}

# Answer-mode audit of completed bot log records ------------------------------
orient4_log_audit <- function(path, cohort, version) {
  if (!file.exists(path)) stop("Missing bot log: ", path)
  if (length(version) != 1L || is.na(version) || !nzchar(version))
    stop("Set the bot version for the ORIENT_4 log audit: ", cohort)
  options <- c("Sehr wichtig", "Eher wichtig", "Eher nicht wichtig", "Überhaupt nicht wichtig")
  item <- "eine arbeit, die anerkannt und geachtet wird"
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  records <- lapply(which(nzchar(trimws(lines))), function(i) {
    run <- tryCatch(jsonlite::fromJSON(lines[[i]], simplifyVector = FALSE),
                    error = function(e) stop("Invalid JSON in ", path, ", line ", i, call. = FALSE))
    if (!identical(run$status, "finished") || !identical(run$bot_version, version)) return(NULL)
    unresolved <- list(mode = "unresolved", rather_important = NA, raw = NA_real_, effective = NA_real_)
    pages <- Filter(function(page) {
      q <- page$question_text
      is.character(q) && any(grepl(item, tolower(gsub("[[:space:]]+", " ", q)), fixed = TRUE))
    }, run$history)
    if (length(pages) != 1L) return(unresolved)
    page <- pages[[1L]]
    actions <- Filter(function(action) {
      identical(action$action, "click") && any(trimws(action$value) %in% options)
    }, page$actions)
    if (length(actions) != 1L) return(unresolved)
    action <- actions[[1L]]
    executed <- Filter(function(x) identical(x$element, action$element_key) && isTRUE(x$success),
                       page$execution)
    if (length(executed) != 1L || !any(action$answer_mode %in% c("direct", "sampled"))) return(unresolved)
    result <- list(mode = action$answer_mode, rather_important = trimws(action$value) == "Eher wichtig",
                   raw = NA_real_, effective = NA_real_)
    if (action$answer_mode == "direct") return(result)
    
    draws <- Filter(function(draw) identical(draw$chosen_element_key, action$element_key), page$sampling)
    if (length(draws) != 1L) return(result)
    draw <- draws[[1L]]
    labels <- vapply(draw$options, function(option) trimws(option$label), character(1))
    idx <- match("Eher wichtig", labels)
    probability <- function(values) {
      p <- unlist(values, use.names = FALSE)
      if (is.na(idx) || length(p) != length(labels) || !is.numeric(p) ||
          any(!is.finite(p) | p < 0 | p > 1) || abs(sum(p) - 1) > 1e-8) return(NA_real_)
      p[[idx]]
    }
    result$effective <- probability(draw$probabilities)
    # The original schema stored the model's normalized weights as probabilities.
    result$raw <- if (is.null(draw$raw_probabilities) && cohort == "OG") result$effective else
      probability(draw$raw_probabilities)
    result
  })
  modes <- rbindlist(records)
  if (!nrow(modes)) stop("No completed log records for ", cohort, " (", version, ") in ", path)
  summary <- function(x, fun) if (any(is.finite(x))) fun(x[is.finite(x)]) else NA_real_
  modes[, .(bot_source = cohort, bot_version = version, completed_log_runs = .N,
            direct = sum(mode == "direct"), sampled = sum(mode == "sampled"),
            unresolved = sum(mode == "unresolved"), rather_important_count = sum(rather_important, na.rm = TRUE),
            raw_probabilities_available = sum(is.finite(raw)), raw_probability_min = summary(raw, min),
            raw_probability_median = summary(raw, median), raw_probability_max = summary(raw, max),
            effective_probabilities_available = sum(is.finite(effective)),
            effective_probability_median = summary(effective, median))]
}

# Tables and plots ------------------------------------------------------------
feature_label <- function(x) ifelse(startsWith(x, "duration_"), paste0(sub("^duration_", "", x), " (response time)"), x)
report_primary <- function(out, engine, dirs, cohort) {
  m <- copy(out$metrics)
  m[, model := factor(model, levels = model_order)]
  m[, Metric := factor(Metric, levels = metric_order)]
  performance <- dcast(m, Metric ~ model, value.var = "Value")
  setcolorder(performance, c("Metric", model_order))
  print(performance, digits = 4)
  csv(performance, dirs$tables, "primary_performance")
  counts <- m[Metric == "Accuracy", .(model, TP, FP, TN, FN, n_training_humans, n_training_bots, n_test_humans,
                                      n_test_bots, n_predictors, n_encoded, best_rounds, selected_lambda, cv_pr_auc)]
  print(counts)
  csv(counts, dirs$tables, "primary_counts_and_tuning")
  if (create_tables) {
    latex <- knitr::kable(performance, format = "latex", booktabs = TRUE, digits = 3,
                          caption = paste(engine_names[engine], "performance on the test sample."),
                          label = paste0(engine, "_performance"))
    writeLines(as.character(latex), file.path(dirs$tables, "primary_performance.tex"))
  }
  if (!create_figures) return(invisible(NULL))
  cells <- counts[, .(Actual = c("Human", "Human", "Bot", "Bot"), Predicted = rep(c("Human", "Bot"), 2),
                      n = c(TN, FP, FN, TP)), by = model]
  cells[, Share := n / sum(n), by = .(model, Actual)]
  cells[, Actual := factor(Actual, levels = c("Bot", "Human"))]
  cells[, Predicted := factor(Predicted, levels = c("Human", "Bot"))]
  cm <- ggplot(cells, aes(Predicted, Actual, fill = Share)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = sprintf("%d\n(%.1f%%)", n, 100 * Share)), size = 4) +
    facet_wrap(~model, nrow = 1, labeller = as_labeller(panel_labels)) + coord_equal() +
    scale_fill_gradient(low = "#F2F6FA", high = "#4575B4", limits = c(0, 1), labels = scales::label_percent()) +
    labs(title = paste(engine_names[engine], "classification on the test sample"), x = "Predicted respondent type",
         y = "Actual respondent type", fill = "Within-class share") + theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), strip.text = element_text(face = "bold"), legend.position = "bottom")
  save_plot(cm, dirs$figures, "confusion_matrices", 13, 5.2, cohort = cohort, engine = engine)
  if (!nrow(out$features)) return(invisible(NULL))
  top <- copy(out$features[rank <= 10])
  top[, model := factor(model, levels = model_order)]
  setorder(top, model, -rank)
  top[, item := paste(model, feature_label(Feature), sep = "___")]
  top[, item := factor(item, levels = unique(item))]
  ridge <- engine == "logistic"
  top[, value := if (ridge) Standardized_coefficient else Gain]
  p <- ggplot(top, aes(value, item, fill = model)) + geom_col(width = 0.72, show.legend = FALSE) +
    facet_wrap(~model, scales = "free_y", ncol = 1) + scale_fill_manual(values = model_colors) +
    scale_y_discrete(labels = function(x) sub("^.*___", "", x)) +
    labs(title = if (ridge) "Standardized ridge coefficients" else "XGBoost feature importance",
         subtitle = "Up to ten highest-ranked predictors in each specification", y = NULL,
         x = if (ridge) "Change in fitted log-odds of being a bot per training-sample SD" else "Share of total gain") +
    theme_minimal(base_size = 12) + theme(strip.text = element_text(face = "bold", hjust = 0),
                                          panel.grid.major.y = element_blank())
  if (!ridge) p <- p + scale_x_continuous(labels = scales::label_percent())
  save_plot(p, dirs$figures, if (ridge) "coefficients" else "feature_importance", 11, 12,
            cohort = cohort, engine = engine)
}
summarize_runs <- function(m) {
  m[, {
    z <- Value[is.finite(Value)]
    q <- if (length(z)) quantile(z, c(0, .05, .25, .50, .75, .95, 1), names = FALSE) else rep(NA_real_, 7)
    .(splits = .N, valid = length(z), mean = if (length(z)) mean(z) else NA_real_, minimum = q[1], p05 = q[2],
      p25 = q[3], median = q[4], p75 = q[5], p95 = q[6], maximum = q[7])
  }, by = .(bot_source, classifier, model, bot_fraction, n_training_bots, Metric)]
}
report_robustness <- function(out, engine, dirs, cohort) {
  m <- copy(out$metrics)
  summary <- summarize_runs(m)
  csv(summary, dirs$tables, "robustness_summary")
  print(summary[Metric %in% c("Bot precision", "Bot recall", "F1", "PR AUC")], digits = 3)
  sizes <- unique(m[, .(bot_fraction, n_training_humans, n_training_bots, n_test_humans, n_test_bots)])
  setorder(sizes, -n_training_bots)
  csv(sizes, dirs$tables, "training_bot_counts")
  print(sizes)
  if (nrow(out$features)) {
    # Use all completed splits in the denominator, even when a feature had no split or was constant.
    totals <- m[Metric == "Accuracy", .(runs = .N), by = .(model, bot_fraction)]
    f <- merge(out$features, totals, by = c("model", "bot_fraction"))
    stability <- f[, .(mean_importance = sum(importance) / runs[1],
                       top_predictor_share = sum(rank == 1L & importance > 0) / runs[1],
                       top_five_share = sum(rank <= 5L & importance > 0) / runs[1],
                       top_ten_share = sum(rank <= 10L & importance > 0) / runs[1]),
                   by = .(model, bot_fraction, Feature)]
    setorder(stability, model, bot_fraction, -top_predictor_share, -mean_importance)
    csv(stability, dirs$tables, "feature_stability")
  }
  if (!create_figures) return(summary)
  counts <- function(x) factor(x, levels = sizes$bot_fraction, labels = paste(sizes$n_training_bots, "bots"))
  metrics <- c("Bot precision", "Bot recall", "F1", "PR AUC")
  plot_data <- m[Metric %in% metrics & is.finite(Value)]
  plot_data[, `:=`(training = counts(bot_fraction), model = factor(model, levels = model_order),
                   Metric = factor(Metric, levels = metrics))]
  lower <- max(0, floor((min(plot_data$Value) - .01) / .05) * .05)
  perf <- ggplot(plot_data, aes(training, Value, fill = model)) +
    geom_boxplot(width = .76, outlier.alpha = .35, position = position_dodge2(preserve = "single")) +
    facet_wrap(~Metric, ncol = 2) + scale_fill_manual(values = model_colors) +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 6), labels = scales::label_percent(accuracy = 1)) +
    coord_cartesian(ylim = c(lower, 1.005)) + guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(title = paste(engine_names[engine], "across repeated data splits"),
         subtitle = paste(length(split_seeds), "stratified train-test splits"),
         x = "Number of bots retained in the training sample", y = "Test-sample performance", fill = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))
  save_plot(perf, dirs$figures, "robustness_performance", 12, 8, cohort = cohort, engine = engine)
  if (!nrow(out$features)) return(summary)
  top <- stability[top_predictor_share > 0]
  if (!nrow(top)) return(summary)
  top[, `:=`(training = counts(bot_fraction), model = factor(model, levels = model_order), item = feature_label(Feature))]
  ord <- top[, .(peak = max(top_predictor_share)), by = item][order(peak, item), item]
  top[, item := factor(item, levels = ord)]
  stable <- ggplot(top, aes(top_predictor_share, item, fill = model)) +
    geom_col(width = .72, show.legend = FALSE) +
    facet_grid(model ~ training, scales = "free_y", space = "free_y", switch = "y",
               labeller = labeller(model = as_labeller(panel_labels))) +
    scale_fill_manual(values = model_colors) +
    scale_x_continuous(breaks = c(0, .5, 1), limits = c(0, 1.04), labels = scales::label_percent()) +
    labs(title = paste(engine_names[engine], "predictor stability"), y = NULL, x = "Share of repeated splits",
         subtitle = if (engine == "xgboost") "Highest gain" else "Largest absolute standardized coefficient") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = 9),
          panel.spacing.x = grid::unit(0.65, "cm"))
  stability_height <- max(8, 2 + .33 * uniqueN(top, by = c("model", "item")))
  save_plot(stable, dirs$figures, "feature_stability", 13, stability_height, cohort = cohort, engine = engine)
  summary
}

# One plan per cohort, shared by every classifier and all specifications ---------
analyze_cohort <- function(cohort) {
  dirs <- output_dirs[[cohort]]
  d <- prepare_cohort(cohort, dirs)
  result <- list()
  if (run_descriptives) describe_sample(d, dirs$descriptive, cohort)
  if (run_revised_timing_correlations && cohort == "revised")
    result$timing_correlations <- report_revised_timing_correlations(d, dirs$descriptive)
  if (run_concentration) result$concentration <- concentration(d, cohort, dirs$descriptive)
  drop_one <- run_revised_drop_one && cohort == "revised"
  fit_engines <- if (run_regular_fits) engines else if (drop_one) "xgboost" else character()
  if (!length(fit_engines) && !run_benchmarks) return(result)
  plan <- make_plan(d$data$target, drop_one)
  if (run_main_analysis) {
    save_checkpoint(list(ids = d$ids, runs = plan$runs, specs = d$specs, input_files = d$files),
                    file.path(dirs$splits, "assignments.rds"))
    if (!nrow(plan$skipped)) plan$skipped <- data.table(stage = character(), split_seed = integer(),
                                                        bot_fraction = character(), n_training_bots = integer(), reason = character())
    csv(plan$skipped, dirs$splits, "skipped_subsets")
  }
  if (run_benchmarks) {
    result$benchmarks <- benchmarks(d, plan$runs[[1]], dirs$benchmarks)
    result$benchmarks[, bot_source := cohort]
  }
  for (engine in fit_engines) {
    message("Analyzing ", cohort, " | ", engine_names[engine])
    folder <- dirs[[engine]]
    gen <- cache_settings(d, engine, dirs, cohort)
    if (run_primary) {
      primary <- run_stage(d, plan$runs, engine, cohort, "primary", gen, folder)
      report_primary(primary, engine, folder, cohort)
      result$primary <- rbindlist(list(result$primary, primary$metrics))
    }
    if (run_orient4_orient6_sensitivity) {
      sensitivity <- primary_exclusion_sensitivity(d, plan$runs, engine, cohort, gen, folder, "Answers only",
                                                   c("ORIENT_4", "ORIENT_6"))
      result$orient4_orient6 <- rbindlist(list(result$orient4_orient6, sensitivity))
    }
    if (drop_one && engine == "xgboost") {
      result$drop_one <- revised_xgboost_drop_one(d, plan$runs, gen, folder)
      print(result$drop_one)
    }
    if (run_robustness) {
      robust <- run_stage(d, plan$runs, engine, cohort, "robustness", gen, folder)
      summary <- report_robustness(robust, engine, folder, cohort)
      result$summary <- rbindlist(list(result$summary, summary))
      result$robustness <- rbindlist(list(result$robustness, robust$metrics))
    }
    if (run_primary || run_robustness)
      writeLines(capture.output(sessionInfo()), file.path(folder$tables, "sessionInfo.txt"))
  }
  result
}
analysis_results <- if (run_cohort_analysis) setNames(lapply(sources, analyze_cohort), sources)

# Compare only the cohorts and classifiers selected for this run.
selection <- paste(bot_source, classifier, sep = "_")
combine <- function(field) rbindlist(lapply(analysis_results, `[[`, field), use.names = TRUE)
if (run_orient4_orient6_sensitivity) {
  orient4_orient6_results <- combine("orient4_orient6")
  print(orient4_orient6_results)
  csv(orient4_orient6_results, comparison_tables, paste0(selection, "_orient4_orient6_sensitivity"))
}
if (length(orient4_log_paths)) {
  # Log runs are counted independently of the selected survey-analysis samples.
  log_audit <- rbindlist(lapply(names(orient4_log_paths), function(cohort) {
    orient4_log_audit(orient4_log_paths[[cohort]], cohort, orient4_log_versions[[cohort]])
  }))
  print(log_audit)
  csv(log_audit, comparison_tables, "orient4_log_audit")
}
if (run_concentration) {
  concentration_table <- unique(combine("concentration"))
  csv(concentration_table, comparison_tables, paste0(bot_source, "_concentration"))
  if (create_figures) {
    # Match the group markers and top-to-bottom item order in the appendix figure.
    item_order <- c("ALTa", "ALTb", "AGE_OCT25", "GES", "BULA", "ERW_1", "ERW_1_1_1", "ERW_1_1_2",
                    "STA", "BIL_1", "BIL_2", paste0("ORIENT_", 1:12), paste0("VER_", 1:7),
                    paste0("EVAL_VIG_", 1:6))
    plot_data <- copy(concentration_table)
    plot_data[, item := factor(item, levels = rev(union(item_order, item)))]
    plot_data[, group := factor(group, levels = c("Humans", "OG bots", "revised bots"),
                                labels = c("Humans", "Original bots", "Revised bots"))]
    concentration_plot <- ggplot(plot_data, aes(item, modal_share, color = group, shape = group)) +
      geom_point(size = 2.5, position = position_dodge(width = .55), na.rm = TRUE) + coord_flip() +
      scale_color_manual(values = c("Humans" = "#333333", "Original bots" = "#0072B2", "Revised bots" = "#E69F00")) +
      scale_shape_manual(values = c("Humans" = 16, "Original bots" = 17, "Revised bots" = 15)) +
      scale_x_discrete(labels = function(x) ifelse(x == "AGE_OCT25", "AGE_OCT25 (derived)", x)) +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .25), labels = scales::label_percent()) +
      labs(title = "Concentration of survey answers", y = "Share selecting the most common response",
           subtitle = "Within each group and item, excluding missing answers", x = NULL, color = NULL, shape = NULL) +
      theme_minimal(base_size = 11) + theme(legend.position = "top", panel.grid.minor = element_blank())
    save_plot(concentration_plot, comparison_figures, "concentration",
              10, max(5, 2 + .29 * uniqueN(concentration_table$item)), cohort = bot_source)
  }
}
if (run_benchmarks) csv(combine("benchmarks"), comparison_tables, paste0(bot_source, "_benchmarks"))
if (run_primary) {
  primary_metrics <- combine("primary")
  csv(primary_metrics, comparison_tables, paste0(selection, "_primary"))
  primary_specificity <- primary_metrics[Metric == "Specificity",
                                         .(bot_source, classifier, model, split_seed, threshold_used, n_test_humans,
                                           humans_correctly_classified = TN, humans_flagged = FP, specificity = Value, lower_95, upper_95)]
  csv(primary_specificity, comparison_tables, paste0(selection, "_primary_specificity"))
  prevalence_table <- primary_metrics[Metric == "Accuracy", {
    p <- c(.01, .05, .10)
    sensitivity <- TP / (TP + FN)
    false_alarm <- FP / (TN + FP)
    denom <- p * sensitivity + (1 - p) * false_alarm
    .(prevalence = p, projected_precision = ifelse(denom > 0, p * sensitivity / denom, NA_real_))
  }, by = .(bot_source, classifier, model)]
  csv(prevalence_table, comparison_tables, paste0(selection, "_projected_precision"))
}
if (run_robustness) {
  robustness_metrics <- combine("robustness")
  robustness_summary <- combine("summary")
  csv(robustness_summary, comparison_tables, paste0(selection, "_robustness"))
  if (length(engines) == 2L) {
    paired <- dcast(robustness_metrics, bot_source + model + split_seed + bot_fraction + n_training_bots +
                      n_test_bots + n_test_humans + Metric ~ classifier, value.var = "Value")
    paired[, xgboost_minus_logistic := xgboost - logistic]
    csv(paired, comparison_tables, paste0(selection, "_paired_differences"))
  }
}
message("Finished. Results: ", results_root)
