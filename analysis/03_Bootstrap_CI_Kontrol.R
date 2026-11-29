# Audit the Webb confidence intervals using the stored estimates and bootstrap settings.

bootstrap_retry <- function(model, term, clusters, iterations, weight, seed, original_p) {
  fit_formula <- stats::formula(model)
  response <- all.vars(fit_formula[[2L]])
  regression_data <- as.data.frame(fixest::fixest_data(model, sample = "estimation"))
  stopifnot(length(response) == 1L, all(c(response, term, "symbol", "date") %in% names(regression_data)),
            is.numeric(regression_data[[term]]))
  estimate <- unname(stats::coef(model)[term])
  standard_error <- sqrt(stats::vcov(model)[term, term])
  stopifnot(is.finite(estimate), is.finite(standard_error), standard_error > 0)

  # Translating Y by c * X shifts the coefficient and every null by c. This
  # supplies a different starting scale for the same test-inversion problem.
  shift <- standard_error - estimate
  regression_data[[response]] <- regression_data[[response]] + shift * regression_data[[term]]
  regression_data$symbol <- factor(as.character(regression_data$symbol))
  regression_data$date <- factor(as.character(regression_data$date))
  shifted_model <- fixest::feols(fit_formula, data = regression_data,
    cluster = reformulate(clusters), data.save = FALSE, warn = FALSE, notes = FALSE)
  shifted_estimate <- unname(stats::coef(shifted_model)[term])
  stopifnot(isTRUE(all.equal(shifted_estimate, estimate + shift, tolerance = 1e-7)))

  set.seed(seed)
  dqrng::dqset.seed(seed)
  fit_test <- fwildclusterboot::boottest(shifted_model, param = term, B = iterations,
    clustid = clusters, bootcluster = "symbol", fe = "symbol", type = weight,
    impose_null = TRUE, bootstrap_type = "fnw11", sign_level = 0.05,
    ssc = fwildclusterboot::boot_ssc(adj = TRUE, fixef.K = "none", cluster.adj = TRUE,
                                      cluster.df = "conventional"),
    conf_int = TRUE, r = shift, engine = "R")

  p_value <- as.numeric(fit_test$p_val)
  bounds <- as.numeric(fit_test$conf_int) - shift
  if (length(p_value) != 1L) p_value <- NA_real_
  if (!is.finite(p_value) || abs(p_value - original_p) > 1 / iterations + 1e-10) {
    return(list(lower = NA_real_, upper = NA_real_, repeat_p = p_value, status = "p_value_check_failed"))
  }
  if (!valid_ci(bounds) || estimate < bounds[1L] || estimate > bounds[2L]) {
    return(list(lower = NA_real_, upper = NA_real_, repeat_p = p_value, status = "interval_unavailable"))
  }
  list(lower = bounds[1L], upper = bounds[2L], repeat_p = p_value, status = "recovered_by_shifted_inversion")
}

valid_ci <- function(bounds) length(bounds) == 2L && all(is.finite(bounds)) && bounds[1L] <= bounds[2L]

check_bootstrap_ci <- function(audit_file, output_file) {
  if (!identical(basename(audit_file), "publication_audit.csv")) {
    stop("Select csv/publication_audit.csv from the finished run.")
  }
  out_dir <- dirname(dirname(normalizePath(audit_file, winslash = "/", mustWork = TRUE)))
  seed_line <- paste(readLines(file.path(out_dir, "logs", "config_dput.txt"), warn = FALSE), collapse = " ")
  seed_match <- regmatches(seed_line, regexec("\\bSEED\\s*=\\s*([0-9]+)L?", seed_line, perl = TRUE))[[1L]]
  if (length(seed_match) != 2L) stop("Bootstrap seed could not be read from config_dput.txt.")
  seed <- as.integer(seed_match[2L])
  missing_packages <- c("fixest", "fwildclusterboot", "dqrng")
  missing_packages <- missing_packages[!vapply(missing_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) stop("Missing packages: ", paste(missing_packages, collapse = ", "))

  tables <- c(baseline = "table3b_wild_cluster_bootstrap.csv", operational = "review_operational_wild_bootstrap.csv")
  stored_models <- c(baseline = "models_baseline.rds", operational = "models_fund_specific.rds")
  prefixes <- c(baseline = "baseline_", operational = "fund_specific_")

  results <- lapply(names(tables), function(group) {
    csv <- file.path(out_dir, "csv", tables[[group]])
    if (group == "operational" && !file.exists(csv)) return(NULL)
    rows <- read.csv(csv, na.strings = c("", "NA", "NaN"), stringsAsFactors = FALSE)
    stopifnot(all(c("model", "term", "B", "weight_type", "fwildclusterboot_version",
      "p_value_wild", "conf_low_wild", "conf_high_wild", "status") %in% names(rows)))
    if (group == "baseline") rows$variance_clusters <- rep("symbol+date", nrow(rows))
    if (!nrow(rows)) return(NULL)
    rows$ci_low_checked <- rows$conf_low_wild
    rows$ci_high_checked <- rows$conf_high_wild
    rows$p_value_crosscheck <- NA_real_
    rows$ci_check <- "original_interval_present"
    rows$ci_note <- ""
    needs_check <- which(!is.finite(rows$conf_low_wild) | !is.finite(rows$conf_high_wild) |
      rows$conf_low_wild > rows$conf_high_wild)
    if (!length(needs_check)) return(rows)

    model_file <- file.path(out_dir, "rds", stored_models[[group]])
    models <- if (file.exists(model_file)) readRDS(model_file) else list()
    for (i in needs_check) {
      rows$ci_low_checked[i] <- rows$ci_high_checked[i] <- NA_real_
      rows$ci_check[i] <- "interval_unavailable"
      p0 <- rows$p_value_wild[i]
      if (is.na(p0) || !is.finite(p0) || p0 < 0 || p0 > 1) {
        rows$ci_check[i] <- "p_value_unavailable"
        next
      }
      if (is.na(rows$fwildclusterboot_version[i]) ||
          as.character(utils::packageVersion("fwildclusterboot")) != rows$fwildclusterboot_version[i]) {
        rows$ci_note[i] <- "Original fwildclusterboot version required for the same bootstrap draws."
        next
      }
      row_model <- models[[substring(rows$model[i], nchar(prefixes[[group]]) + 1L)]]
      if (is.null(row_model)) {
        rows$ci_note[i] <- "Saved model unavailable."
        next
      }
      message("Checking ", rows$model[i], " (", rows$variance_clusters[i], ")")
      fixed <- tryCatch(bootstrap_retry(row_model, rows$term[i],
        strsplit(rows$variance_clusters[i], "+", fixed = TRUE)[[1L]],
        as.integer(rows$B[i]), rows$weight_type[i], seed, p0), error = function(e) e)
      if (inherits(fixed, "error")) {
        rows$ci_note[i] <- conditionMessage(fixed)
        next
      }
      rows$ci_check[i] <- fixed$status
      rows$ci_low_checked[i] <- fixed$lower
      rows$ci_high_checked[i] <- fixed$upper
      rows$p_value_crosscheck[i] <- fixed$repeat_p
    }
    rows
  })
  combined <- do.call(rbind, results)
  if (is.null(combined)) stop("No bootstrap rows were found.")
  write.csv(combined, output_file, row.names = FALSE, na = "")
  print(as.data.frame(table(combined$ci_check)), row.names = FALSE)
  message("Confidence interval audit: ", output_file)
  invisible(output_file)
}
