# ==============================================================================
# Crypto ETP In-Kind Market Quality v2.2.2 full revision
# ==============================================================================
# Title:
#   From Cash-Only to In-Kind: Creation-Redemption Design and Market Quality
#   in U.S. Spot Crypto ETPs
#
# Purpose:
#   Single-file reproducible pipeline for studying the July 2025 U.S. regulatory
#   transition permitting in-kind creation/redemption in spot Bitcoin and Ether
#   exchange-traded products (ETPs).
#
# Core empirical question:
#   How did price alignment, daily spread proxies and trading activity evolve
#   around regulatory permission and fund-specific disclosures on in-kind processing?
#
# Primary data:
#   Yahoo Finance daily OHLCV (frozen/cached locally after first successful pull).
#
# External data:
#   1) Fund-level documentation dates are encoded in a transparent manifest using
#      public SEC/issuer evidence available through 2026-09-20.
#   2) BASLAT_TAM_ANALIZ.R supplies official daily price/NAV ratios.
#      For a standalone run, daily NAV levels can still be supplied in:
#         data_external/nav_history.csv
#      Schema: ticker,date,nav
#      NAV is optional for development runs but mandatory, with coverage thresholds,
#      when PUBLICATION_MODE=true. NAV data are never fabricated.
#
# Main identification:
#   A) Regulatory-date difference-in-differences:
#        crypto ETPs vs matched/broad commodity-ETP controls,
#        fund FE + date FE, event date 2025-07-29.
#   B) Fund-specific implementation robustness:
#        registration or agreement-form dates,
#        fund FE + date FE.
#
# IMPORTANT INTERPRETATION:
#   The July 29, 2025 SEC action was anticipated to some degree and coincided with
#   other crypto-ETP regulatory actions. Therefore, this pipeline does NOT label
#   the common-date design as a clean unanticipated causal shock. The analysis is
#   descriptive. We assess sensitivity to the document dates, candidate controls,
#   pre-event trends, placebo dates and alternative windows.
#
# Reproducibility:
#   - deterministic seed
#   - local Yahoo cache
#   - objective eligibility rules
#   - no blind winsorization
#   - past-only stress thresholds
#   - immutable output manifests + SHA-256 hashes
#   - session/package version audit
#
# Key methodological references:
#   Abdi, F. & Ranaldo, A. (2017), RFS 30(12), 4437-4480.
#   Corwin, S.A. & Schultz, P. (2012), Journal of Finance 67(2), 719-760.
#   Amihud, Y. (2002), Journal of Financial Markets 5(1), 31-56.
#
# Key institutional references:
#   SEC, 2025-07-29: in-kind creations/redemptions permitted for spot crypto ETPs.
#   BlackRock registration amendments effective 2025-07-31. IBIT reported four
#   signed in-kind AP agreements. ETHA reported none then or on 2025-08-05.
#   The report filed 2025-11-06 named Virtu without dating execution.
#   See nav_check/sources.csv and check_nav.py for the ETHA exclusion.
#   Fidelity FBTC/FETH registration amendments effective 2025-07-31.
#   Bitwise BITB/ETHW registration and announcement: 2025-07-31.
#   VanEck HODL/ETHV AP agreement update: 2025-11-20.
#   ARKB prospectus supplement allowing in-kind alternative: 2025-07-30.
#   ARKB is retained as a medium-confidence date and excluded from high-confidence
#   fund-specific primary robustness.
#
# Version: 2.2.2-FULL
# Run from the project directory that contains data_cache/yahoo/.
# PUBLICATION_MODE=false is the development default. Set it to true for the
# publication gates after preparing the NAV input and corporate-action coverage.
# Each run writes its own results directory.
# This working version adds reviewer-requested diagnostics and a source-bounded
# within-crypto event-time comparison. The common-date regressions report
# descriptive differences. Original v2.1 outputs belong to the submitted run.
# For NAV input, optionally add market_price and price_source. Each price and NAV
# must refer to the same date, currency and split/share basis. The optional price
# must use a documented closing-price convention. Legacy ticker,date,nav is
# supported and uses the Yahoo close from the frozen panel.
# V2.1 clean publication lock:
#   - freezes the empirically usable Yahoo-supported U.S. spot-crypto ETP universe;
#   - removes CETH from the requested universe because Yahoo Finance returned no OHLCV
#     history after repeated audited attempts; no ticker substitution or fabricated data;
#   - retains 19 requested/eligible crypto ETPs in the frozen analysis universe plus
#     six commodity-ETP controls, subject to the objective eligibility audit;
#   - retains DEFI only in the manifest as a documented structural exclusion
#     (include_main=FALSE) because its product/ticker/strategy changed across the sample;
#   - preserves regulatory-date DiD, documentation-date models, Sun-Abraham,
#     wild-cluster bootstrap, pre-trend/placebo diagnostics, underlying-market controls,
#     stress tests, concentration analysis, NAV gates, corporate-action audit, hashes,
#     session/package audit and reproducibility controls from the validated V1 pipeline;
#   - writes all V2 outputs to a new directory so no V1 result can be silently reused;
#   - publication-figure labels use association/difference terminology rather than
#     causal-effect wording where pre-trend diagnostics caution against causal claims;
#   - institutional-timeline labels are positioned/wrapped to prevent clipping.
# Frozen study end date: 2026-09-18 (last U.S. trading Friday before 2026-09-20)
# ==============================================================================

options(stringsAsFactors = FALSE, scipen = 999, timeout = 300)
Sys.setenv(TZ = "UTC")

# ------------------------------------------------------------------------------
# 00. CONFIG
# ------------------------------------------------------------------------------

PUBLICATION_MODE_ENV <- identical(tolower(Sys.getenv("PUBLICATION_MODE", "false")), "true")
REQUIRE_NAV_DEFAULT <- if (PUBLICATION_MODE_ENV) "true" else "false"
full_run <- get0(".crypto_etp_run", inherits = FALSE)
use_issuer_ratios <- !is.null(full_run$issuer_nav_file)

CFG <- list(
  VERSION               = "2.2.2-FULL",
  SEED                  = 20260920L,
  DATA_START            = as.Date("2023-01-01"),
  SAMPLE_START          = as.Date("2024-01-11"),
  END_DATE              = as.Date("2026-09-18"),
  REG_DATE              = as.Date("2025-07-29"),
  MATCH_PRE_START       = as.Date("2025-01-02"),
  MATCH_PRE_END         = as.Date("2025-07-28"),
  MIN_TRADING_DAYS      = 100L,
  MIN_POS_VOLUME_SHARE  = 0.95,
  MIN_MEDIAN_PRICE      = 1.00,
  EVENT_WINDOW_DAYS     = 120L,
  EVENT_BIN_DAYS        = 5L,
  OP_EVENT_WINDOW_DAYS  = 40L,
  MATCH_K               = 2L,
  STRESS_LOOKBACK       = 252L,
  STRESS_MIN_HISTORY    = 126L,
  STRESS_Q              = 0.90,
  LAUNCH_BURN_IN        = 20L,
  PRETREND_ALPHA        = 0.05,
  WILD_BOOT_B           = 9999L,
  WILD_BOOT_TYPE        = "webb",
  HAC_LAG               = 5L,
  NAV_MIN_TOTAL_ROWS    = 500L,
  NAV_MIN_FUNDS         = 6L,
  NAV_MIN_FUNDS_ASSET   = 2L,
  NAV_MIN_HIGHCONF      = 4L,
  NAV_MIN_HIGHCONF_ASSET= 2L,
  NAV_MIN_PRE_IMPL_DAYS = 20L,
  NAV_MIN_POST_IMPL_DAYS= 20L,
  CACHE_MAX_STALE_DAYS  = 0L,
  YAHOO_MAX_ATTEMPTS    = 6L,
  YAHOO_BACKOFF_SEC     = 5,
  FWILD_REPO            = "https://s3alfisc.r-universe.dev",
  PUBLICATION_MODE      = PUBLICATION_MODE_ENV,
  REFRESH_DATA          = identical(tolower(Sys.getenv("REFRESH_DATA", "false")), "true"),
  AUTO_INSTALL          = !identical(tolower(Sys.getenv("AUTO_INSTALL", "true")), "false"),
  REQUIRE_NAV           = identical(tolower(Sys.getenv("REQUIRE_NAV", REQUIRE_NAV_DEFAULT)), "true"),
  NAV_INPUT_MODE        = if (use_issuer_ratios) "issuer_reported_ratio" else "nav_levels",
  DOWNLOAD_CORP_ACTIONS = !identical(tolower(Sys.getenv("DOWNLOAD_CORP_ACTIONS", "true")), "false"),
  WRITE_RENV_LOCK       = identical(tolower(Sys.getenv("WRITE_RENV_LOCK", if (PUBLICATION_MODE_ENV) "true" else "false")), "true")
)

set.seed(CFG$SEED)

# Persist repository provenance for both installation and renv snapshot/restore.
# CRAN remains the default source; fwildclusterboot is maintained on R-universe.
options(repos = c(
  FWILD = CFG$FWILD_REPO,
  CRAN = "https://cloud.r-project.org"
))

ROOT <- normalizePath(".", winslash = "/", mustWork = TRUE)
if (is.null(full_run$output_dir)) {
  run_name <- "out_crypto_etp_inkind_v2_2_2_FULL"
  run_dir <- file.path(ROOT, run_name)
  if (!dir.create(run_dir, showWarnings = FALSE)) {
    if (!dir.exists(run_dir)) stop("Cannot create output directory: ", run_dir)
    stamp <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
    run_dir <- tempfile(paste0(run_name, "_", stamp, "_"), tmpdir = ROOT)
    if (!dir.create(run_dir, showWarnings = FALSE)) stop("Cannot create output directory: ", run_dir)
  }
} else {
  run_dir <- normalizePath(full_run$output_dir, winslash = "/", mustWork = TRUE)
  if (any(dir.exists(file.path(run_dir, c("csv", "tex", "figs", "rds", "logs"))))) {
    stop("Select a new output directory for the full run.")
  }
}
message("Output directory: ", run_dir)

DIR <- list(
  cache     = file.path(ROOT, "data_cache", "yahoo"),
  external  = file.path(ROOT, "data_external"),
  out       = run_dir,
  csv       = file.path(run_dir, "csv"),
  tex       = file.path(run_dir, "tex"),
  figs      = file.path(run_dir, "figs"),
  rds       = file.path(run_dir, "rds"),
  logs      = file.path(run_dir, "logs")
)
invisible(lapply(DIR, dir.create, recursive = TRUE, showWarnings = FALSE))

# ------------------------------------------------------------------------------
# 00A. PACKAGES
# ------------------------------------------------------------------------------

required_pkgs <- c(
  "data.table", "quantmod", "xts", "zoo", "fixest",
  "ggplot2", "openxlsx", "digest", "sandwich", "lmtest", if (use_issuer_ratios) "jsonlite"
)
optional_cran_pkgs <- c("dqrng", "renv")
optional_pkgs <- c("fwildclusterboot", optional_cran_pkgs)

install_if_missing <- function(pkgs, required = TRUE,
                               repos = "https://cloud.r-project.org") {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss) && CFG$AUTO_INSTALL) {
    message("Installing missing package(s): ", paste(miss, collapse = ", "))
    try(
      install.packages(
        miss,
        repos = repos,
        dependencies = NA
      ),
      silent = TRUE
    )
  }
  miss2 <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss2) && required) {
    stop(
      "Required package(s) unavailable: ", paste(miss2, collapse = ", "),
      "\nInstall them and rerun. Set AUTO_INSTALL=true to allow automatic installation."
    )
  }
  invisible(setdiff(pkgs, miss2))
}

install_if_missing(required_pkgs, required = TRUE)
install_if_missing(optional_cran_pkgs, required = FALSE)

# fwildclusterboot was removed from CRAN but is actively maintained on the
# author's R-universe. A clean publication machine therefore needs this
# explicit repository fallback rather than a CRAN-only install attempt.
if (!requireNamespace("fwildclusterboot", quietly = TRUE) && CFG$AUTO_INSTALL) {
  message("Installing fwildclusterboot from R-universe...")
  try(
    install.packages(
      "fwildclusterboot",
      repos = c(CFG$FWILD_REPO, "https://cloud.r-project.org"),
      dependencies = NA
    ),
    silent = TRUE
  )
}
optional_available <- optional_pkgs[
  vapply(optional_pkgs, requireNamespace, logical(1), quietly = TRUE)
]

# Publication-mode preflight: fail early, before data downloads, if the packages
# needed for reproducible few-cluster inference / locking are unavailable.
if (CFG$PUBLICATION_MODE) {
  publication_pkgs <- c("fwildclusterboot", "dqrng", "renv")
  missing_publication_pkgs <- publication_pkgs[
    !vapply(publication_pkgs, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing_publication_pkgs)) {
    stop(
      "PUBLICATION_MODE=true: required publication package(s) unavailable: ",
      paste(missing_publication_pkgs, collapse = ", "),
      ". Install them (fwildclusterboot from ", CFG$FWILD_REPO,
      ") and rerun."
    )
  }
}

suppressPackageStartupMessages({
  library(data.table)
  library(quantmod)
  library(xts)
  library(zoo)
  library(fixest)
  library(ggplot2)
  library(openxlsx)
  library(digest)
})

# ------------------------------------------------------------------------------
# 00B. HELPERS
# ------------------------------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

safe_name <- function(x) {
  y <- gsub("[^A-Za-z0-9._-]+", "_", x)
  y <- gsub("^_+|_+$", "", y)
  y
}

write_csv_safe <- function(x, file) {
  xx <- as.data.table(x)
  if (ncol(xx) == 0L) {
    xx <- data.table(status = "no_rows_or_columns_generated")
  }
  data.table::fwrite(xx, file, na = "")
  invisible(file)
}

roll_mean_min <- function(x, n, min_obs = ceiling(0.80 * n)) {
  n <- as.integer(n)
  z <- data.table::frollmean(x, n = n, align = "right", na.rm = TRUE)
  cnt <- data.table::frollsum(!is.na(x), n = n, align = "right")
  z[cnt < min_obs] <- NA_real_
  z
}

past_rolling_quantile <- function(x, width = 252L, min_obs = 126L, prob = 0.90) {
  # STRICTLY PAST-ONLY: shift(x, 1) before rolling.
  xp <- data.table::shift(x, 1L)
  zoo::rollapplyr(
    xp,
    width = width,
    FUN = function(z) {
      z <- z[is.finite(z)]
      if (length(z) < min_obs) return(NA_real_)
      as.numeric(stats::quantile(z, probs = prob, na.rm = TRUE, type = 8))
    },
    fill = NA_real_,
    partial = TRUE
  )
}

nearest_trading_date <- function(target, trading_dates) {
  trading_dates <- sort(unique(as.Date(trading_dates)))
  if (target %in% trading_dates) return(as.Date(target))
  future <- trading_dates[trading_dates > target]
  if (length(future)) return(as.Date(future[1L]))
  past <- trading_dates[trading_dates < target]
  if (length(past)) return(as.Date(tail(past, 1L)))
  as.Date(NA)
}

.RUNTIME_AUDIT <- new.env(parent = emptyenv())
.RUNTIME_AUDIT$vcov_psd <- list()

record_vcov_psd <- function(model_name, context, message) {
  k <- length(.RUNTIME_AUDIT$vcov_psd) + 1L
  .RUNTIME_AUDIT$vcov_psd[[k]] <- data.table(
    event_id = k,
    model = as.character(model_name),
    context = as.character(context),
    message = as.character(message)
  )
  invisible(NULL)
}

with_vcov_psd_audit <- function(expr, model_name = "unknown", context = "unknown") {
  withCallingHandlers(
    force(expr),
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("VCOV matrix is not positive definite", msg, fixed = TRUE)) {
        record_vcov_psd(model_name, context, msg)
        invokeRestart("muffleWarning")
      }
    }
  )
}

model_tidy <- function(model, model_name = "model") {
  if (is.null(model)) return(data.table())
  b  <- coef(model)
  se <- with_vcov_psd_audit(se(model), model_name, "se")
  pv <- with_vcov_psd_audit(pvalue(model), model_name, "pvalue")
  ci <- try(
    with_vcov_psd_audit(confint(model), model_name, "confint"),
    silent = TRUE
  )
  sample <- fixest::fixest_data(model, sample = "estimation")
  out <- data.table(
    model = model_name,
    n_obs = stats::nobs(model),
    n_funds = uniqueN(sample$symbol),
    n_dates = uniqueN(sample$date),
    term = names(b),
    estimate = as.numeric(b),
    std_error = as.numeric(se),
    p_value = as.numeric(pv)
  )
  if (!inherits(ci, "try-error") && nrow(ci) == nrow(out)) {
    out[, `:=`(
      conf_low = as.numeric(ci[, 1L]),
      conf_high = as.numeric(ci[, 2L])
    )]
  } else {
    out[, `:=`(
      conf_low = estimate - 1.96 * std_error,
      conf_high = estimate + 1.96 * std_error
    )]
  }
  out
}

fit_fe <- function(dt, outcome, rhs, fe = "symbol + date",
                   cluster = "~symbol + date", weights = NULL) {
  dd <- copy(dt)
  need <- unique(c(outcome, all.vars(as.formula(paste("~", rhs)))))
  if (!all(need %in% names(dd))) return(NULL)
  if (sum(is.finite(dd[[outcome]])) < 50L) return(NULL)
  f <- as.formula(paste0(outcome, " ~ ", rhs, " | ", fe))
  cl <- as.formula(cluster)
  tryCatch(
    with_vcov_psd_audit(
      fixest::feols(
        f,
        data = dd,
        cluster = cl,
        weights = weights,
        data.save = TRUE,
        warn = FALSE,
        notes = FALSE
      ),
      model_name = paste0(outcome, " ~ ", rhs),
      context = "feols"
    ),
    error = function(e) {
      message("Model failed [", outcome, "]: ", conditionMessage(e))
      NULL
    }
  )
}

save_fixest_tex <- function(models, file, title = NULL) {
  models <- models[!vapply(models, is.null, logical(1))]
  if (!length(models)) return(invisible(FALSE))
  args <- c(
    models,
    list(
      tex = TRUE,
      file = file,
      replace = TRUE,
      title = title %||% ""
    )
  )
  out <- try(
    with_vcov_psd_audit(
      do.call(fixest::etable, args),
      model_name = basename(file),
      context = "etable"
    ),
    silent = TRUE
  )
  invisible(!inherits(out, "try-error"))
}

audit_covariance <- function(model, model_name, terms = NULL) {
  request <- ~symbol + date
  raw <- suppressWarnings(stats::vcov(model, vcov = request, vcov_fix = FALSE))
  repaired <- with_vcov_psd_audit(
    stats::vcov(model, vcov = request, vcov_fix = TRUE), model_name, "raw_vs_repaired"
  )
  # Sun-Abraham covariance is indexed by unaggregated cohort-period terms.
  if (is.null(terms)) terms <- rownames(raw)
  raw <- raw[terms, terms, drop = FALSE]
  repaired <- repaired[terms, terms, drop = FALSE]
  eig <- eigen((raw + t(raw)) / 2, symmetric = TRUE, only.values = TRUE)$values
  tolerance <- max(abs(eig)) * 1e-10
  data.table(
    model = model_name, n_terms = length(terms),
    min_raw_eigenvalue = min(eig), max_raw_eigenvalue = max(eig),
    n_negative_raw = sum(eig < -tolerance),
    rank_raw_positive = sum(eig > tolerance),
    raw_rcond = rcond(raw),
    repair_frobenius = norm(repaired - raw, type = "F"),
    repair_max_abs_diag_change = max(abs(diag(repaired) - diag(raw)))
  )
}

joint_wald_zero <- function(model, terms, label = "joint_zero") {
  terms <- intersect(terms, names(coef(model)))
  if (!length(terms)) return(data.table(test = label, n_terms = 0L,
    statistic = NA_real_, df = NA_integer_, p_value = NA_real_, status = "no_terms"))

  diagnostics <- audit_covariance(model, label, terms)
  result <- cbind(data.table(test = label, statistic = NA_real_, df = NA_integer_,
                            p_value = NA_real_, status = "unstable_raw_covariance"),
                  diagnostics[, !"model"])
  if (diagnostics$n_negative_raw > 0L || diagnostics$rank_raw_positive < length(terms) ||
      diagnostics$raw_rcond < 1e-10) return(result)

  V <- suppressWarnings(stats::vcov(model, vcov = ~symbol + date, vcov_fix = FALSE))[terms, terms, drop = FALSE]
  b <- coef(model)[terms]
  wald <- drop(crossprod(b, solve(V, b)))
  result[, `:=`(statistic = wald, df = length(terms),
    p_value = pchisq(wald, df = length(terms), lower.tail = FALSE),
    status = "asymptotic_chi_square")]
  result
}

strict_placebo_window <- function(trading_dates, placebo_date, regulatory_date, half_width) {
  index <- match(placebo_date, trading_dates)
  last_pre_index <- sum(trading_dates < regulatory_date)
  if (is.na(index)) return(NULL)
  width <- min(half_width, index - 1L, last_pre_index - index)
  if (width < 1L) return(NULL)
  list(half_width = width, first_date = trading_dates[index - width],
       last_date = trading_dates[index + width])
}


wild_boot_tidy <- function(model, param, model_name,
                           B = CFG$WILD_BOOT_B,
                           type = CFG$WILD_BOOT_TYPE, cluster_vars = c("symbol", "date")) {
  if (is.null(model) || !requireNamespace("fwildclusterboot", quietly = TRUE)) {
    return(data.table(
      model = model_name, term = param, B = B, weight_type = type,
      fwildclusterboot_version = if (requireNamespace("fwildclusterboot", quietly = TRUE)) {
        as.character(utils::packageVersion("fwildclusterboot"))
      } else NA_character_,
      p_value_wild = NA_real_, conf_low_wild = NA_real_, conf_high_wild = NA_real_,
      status = "fwildclusterboot_unavailable_or_model_null"
    ))
  }

  if (requireNamespace("dqrng", quietly = TRUE)) dqrng::dqset.seed(CFG$SEED)
  set.seed(CFG$SEED)
  fwild_version <- as.character(utils::packageVersion("fwildclusterboot"))

  boot_data <- try(
    as.data.table(fixest::fixest_data(model, sample = "estimation")),
    silent = TRUE
  )
  if (inherits(boot_data, "try-error") ||
      !all(c("symbol", "date") %in% names(boot_data))) {
    return(data.table(
      model = model_name, term = param, B = B, weight_type = type,
      fwildclusterboot_version = fwild_version,
      p_value_wild = NA_real_, conf_low_wild = NA_real_, conf_high_wild = NA_real_,
      status = "failed_to_recover_fixest_estimation_data"
    ))
  }

  boot_data[, symbol := factor(as.character(symbol))]
  boot_data[, date := factor(as.character(date))]

  boot_model <- try(
    fixest::feols(
      stats::formula(model),
      data = boot_data,
      cluster = reformulate(cluster_vars),
      data.save = FALSE,
      warn = FALSE,
      notes = FALSE
    ),
    silent = TRUE
  )
  if (inherits(boot_model, "try-error")) {
    return(data.table(
      model = model_name, term = param, B = B, weight_type = type,
      fwildclusterboot_version = fwild_version,
      p_value_wild = NA_real_, conf_low_wild = NA_real_, conf_high_wild = NA_real_,
      status = paste0("bootstrap_refit_failed: ", as.character(boot_model))
    ))
  }

  run_boottest <- function(conf_int_flag) {
    try(
      withCallingHandlers(
        fwildclusterboot::boottest(
          boot_model,
          param = param,
          B = B,
          clustid = cluster_vars,
          bootcluster = "symbol",
          fe = "symbol",
          type = type,
          impose_null = TRUE,
          bootstrap_type = "fnw11",
          sign_level = 0.05,
          ssc = fwildclusterboot::boot_ssc(
            adj = TRUE, fixef.K = "none", cluster.adj = TRUE,
            cluster.df = "conventional"
          ),
          conf_int = conf_int_flag,
          engine = "R"
        ),
        warning = function(w) {
          msg <- conditionMessage(w)
          if (grepl(
            "seeding behavior for random number generation for `boottest()` has changed",
            msg,
            fixed = TRUE
          )) invokeRestart("muffleWarning")
        }
      ),
      silent = TRUE
    )
  }

  bt <- run_boottest(TRUE)
  ci_status <- "with_ci"
  first_error <- if (inherits(bt, "try-error")) as.character(bt) else NA_character_
  if (inherits(bt, "try-error")) {
    bt <- run_boottest(FALSE)
    ci_status <- "pvalue_only"
  }
  if (inherits(bt, "try-error")) {
    second_error <- as.character(bt)
    data_saved_issue <- grepl(
      "DATA_SAVED",
      paste(first_error %||% "", second_error),
      fixed = TRUE
    )
    return(data.table(
      model = model_name, term = param, B = B, weight_type = type,
      fwildclusterboot_version = fwild_version,
      p_value_wild = NA_real_, conf_low_wild = NA_real_, conf_high_wild = NA_real_,
      status = paste0(
        if (data_saved_issue) "failed_DATA_SAVED_environment: "
        else "failed_with_and_without_ci: ",
        "first=", first_error %||% "",
        "; second=", second_error
      )
    ))
  }

  ci <- if (identical(ci_status, "with_ci")) suppressWarnings(as.numeric(bt$conf_int)) else numeric()
  data.table(
    model = model_name,
    term = param,
    B = B,
    weight_type = type,
    fwildclusterboot_version = fwild_version,
    p_value_wild = as.numeric(bt$p_val),
    conf_low_wild = if (length(ci) >= 1L) ci[1L] else NA_real_,
    conf_high_wild = if (length(ci) >= 2L) ci[2L] else NA_real_,
    status = if (identical(ci_status, "with_ci")) "ok" else "ok_pvalue_only"
  )
}

smd_value <- function(x_t, x_c) {
  x_t <- x_t[is.finite(x_t)]
  x_c <- x_c[is.finite(x_c)]
  if (length(x_t) < 2L || length(x_c) < 2L) return(NA_real_)
  sp <- sqrt((stats::var(x_t) + stats::var(x_c)) / 2)
  if (!is.finite(sp) || sp <= 0) return(NA_real_)
  (mean(x_t) - mean(x_c)) / sp
}

lm_hac_tidy <- function(data, outcome, rhs, model_name, lag = CFG$HAC_LAG) {
  dd <- copy(data)
  f <- as.formula(paste(outcome, "~", rhs))
  fit <- try(stats::lm(f, data = dd), silent = TRUE)
  if (inherits(fit, "try-error")) return(data.table())
  vc <- try(sandwich::NeweyWest(fit, lag = lag, prewhite = FALSE, adjust = TRUE), silent = TRUE)
  if (inherits(vc, "try-error")) vc <- stats::vcov(fit)
  ct <- lmtest::coeftest(fit, vcov. = vc)
  data.table(
    model = model_name,
    term = rownames(ct),
    estimate = as.numeric(ct[, 1L]),
    std_error = as.numeric(ct[, 2L]),
    statistic = as.numeric(ct[, 3L]),
    p_value = as.numeric(ct[, 4L]),
    conf_low = as.numeric(ct[, 1L] - 1.96 * ct[, 2L]),
    conf_high = as.numeric(ct[, 1L] + 1.96 * ct[, 2L])
  )
}

write_dt_tex <- function(dt, file, caption = NULL, digits = 4L) {
  x <- as.data.table(dt)
  esc <- function(z) {
    z <- as.character(z)
    z <- gsub("\\\\", "\\\\textbackslash{}", z)
    z <- gsub("_", "\\\\_", z, fixed = TRUE)
    z <- gsub("%", "\\\\%", z, fixed = TRUE)
    z <- gsub("&", "\\\\&", z, fixed = TRUE)
    z
  }
  fmt <- function(v) {
    if (is.numeric(v)) return(ifelse(is.na(v), "", formatC(v, digits = digits, format = "f")))
    esc(v)
  }
  lines <- c("\\begin{table}[!htbp]", "\\centering")
  if (!is.null(caption)) lines <- c(lines, paste0("\\caption{", esc(caption), "}"))
  lines <- c(lines, paste0("\\begin{tabular}{", paste(rep("l", ncol(x)), collapse = ""), "}"), "\\hline")
  lines <- c(lines, paste(esc(names(x)), collapse = " & "), "\\\\ \\hline")
  if (nrow(x)) {
    for (i in seq_len(nrow(x))) {
      vals <- vapply(x, function(v) fmt(v[i]), character(1))
      lines <- c(lines, paste(vals, collapse = " & "), "\\\\")
    }
  }
  lines <- c(lines, "\\hline", "\\end{tabular}", "\\end{table}")
  writeLines(lines, file)
  invisible(file)
}

sha256_file <- function(f) {
  if (!file.exists(f)) return(NA_character_)
  digest::digest(file = f, algo = "sha256", serialize = FALSE)
}

# ------------------------------------------------------------------------------
# 00C. PUBLICATION-MODE INPUT PREFLIGHT
# ------------------------------------------------------------------------------

# Do not spend a full Yahoo/bootstrap run only to discover at the NAV stage that
# the mandatory external input was missing. Detailed schema/coverage validation
# still occurs in Section 08.
nav_file <- if (use_issuer_ratios) full_run$issuer_nav_file else file.path(DIR$external, "nav_history.csv")
nav_input_fields <- if (use_issuer_ratios) {
  c("ticker", "date", "signed_premium_bps", "source_file")
} else {
  c("ticker", "date", "nav")
}
if (CFG$PUBLICATION_MODE) {
  if (!file.exists(nav_file) || is.na(file.info(nav_file)$size) ||
      file.info(nav_file)$size <= 0) {
    stop(
      "PUBLICATION_MODE=true requires a populated NAV input: ", nav_file
    )
  }
  nav_preflight <- try(data.table::fread(nav_file), silent = TRUE)
  if (inherits(nav_preflight, "try-error") ||
      !all(nav_input_fields %in% names(nav_preflight))) {
    stop(
      "NAV input is unreadable or lacks required fields: ", paste(nav_input_fields, collapse = ", ")
    )
  }

  nav_preflight[, ticker := toupper(trimws(as.character(ticker)))]
  if (nrow(nav_preflight) < CFG$NAV_MIN_TOTAL_ROWS ||
      data.table::uniqueN(nav_preflight$ticker) < CFG$NAV_MIN_FUNDS) {
    stop(
      "PUBLICATION_MODE=true: NAV input fails the basic early coverage preflight ",
      "(rows >= ", CFG$NAV_MIN_TOTAL_ROWS, "; unique tickers >= ", CFG$NAV_MIN_FUNDS,
      "). Detailed BTC/ETH/high-confidence coverage is checked later."
    )
  }
}

# ------------------------------------------------------------------------------
# 01. UNIVERSE MANIFEST
# ------------------------------------------------------------------------------
# Notes:
# - "launch_date" means start of the relevant U.S. spot-ETP regime for this study.
# - Legacy conversions and mini spin-offs are explicitly marked.
# - The legacy in_kind_effective_date is the study's document marker.
#   High confidence applies to the date of a document, never to first use.
# - Unverified dates stay NA rather than being guessed.

crypto_manifest <- data.table(
  symbol = c(
    # Bitcoin
    "IBIT","FBTC","ARKB","BITB","BTCO","HODL","EZBC","BRRR","BTCW","GBTC","DEFI","BTC",
    # Ether (CETH intentionally removed: Yahoo Finance OHLCV unavailable in frozen run)
    "ETHA","FETH","ETHW","ETHV","QETH","EZET","ETHE","ETH"
  ),
  asset = c(
    rep("BTC", 12L),
    rep("ETH", 8L)
  ),
  sponsor = c(
    "BlackRock","Fidelity","ARK/21Shares","Bitwise","Invesco/Galaxy","VanEck",
    "Franklin Templeton","CoinShares/Valkyrie","WisdomTree","Grayscale","Hashdex","Grayscale",
    "BlackRock","Fidelity","Bitwise","VanEck","Invesco/Galaxy",
    "Franklin Templeton","Grayscale","Grayscale"
  ),
  launch_date = as.Date(c(
    "2024-01-11","2024-01-11","2024-01-11","2024-01-11","2024-01-11","2024-01-11",
    "2024-01-11","2024-01-11","2024-01-11","2024-01-11","2024-03-27","2024-07-31",
    "2024-07-23","2024-07-23","2024-07-23","2024-07-23",
    "2024-07-23","2024-07-23","2024-07-23","2024-07-23"
  )),
  legacy_conversion = c(
    FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE,TRUE,FALSE,
    FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE,FALSE
  ),
  mini_spinoff = c(
    FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE,
    FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE
  ),
  regulatory_permission_date = CFG$REG_DATE,
  in_kind_effective_date = as.Date(c(
    # Bitcoin
    "2025-07-31",  # IBIT: SEC effectiveness
    "2025-07-31",  # FBTC: SEC effectiveness
    "2025-07-30",  # ARKB: prospectus supplement allows in-kind alternative (medium confidence)
    "2025-07-31",  # BITB: issuer says "will now offer"
    NA,            # BTCO
    "2025-11-20",  # HODL
    NA,            # EZBC
    NA,            # BRRR
    NA,            # BTCW
    NA,            # GBTC
    NA,            # DEFI
    NA,            # BTC Mini
    # Ether
    "2025-07-31",  # ETHA: registration only, no signed in-kind AP agreement then
    "2025-07-31",  # FETH
    "2025-07-31",  # ETHW
    "2025-11-20",  # ETHV
    NA,            # QETH
    NA,            # EZET
    NA,            # ETHE
    NA             # ETH Mini
  )),
  implementation_confidence = c(
    "high","high","medium","high","unknown","high","unknown","unknown","unknown","unknown","unknown","unknown",
    "high","high","high","high","unknown","unknown","unknown","unknown"
  ),
  implementation_evidence = c(
    "SEC EFFECT 2025-07-31",
    "SEC EFFECT 2025-07-31",
    "SEC 424B3 supplement filed 2025-07-30; in-kind alternative disclosed",
    "Bitwise issuer announcement 2025-07-31: will now offer in-kind",
    "Not hard-coded: verify operational date before fund-specific use",
    "SEC filing: AP agreement updated effective 2025-11-20",
    "SEC filing: permission granted but issuer had not yet implemented as of report date",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: non-standard conversion history",
    "Not hard-coded: mini spin-off",
    "SEC EFFECT 2025-07-31",
    "SEC EFFECT 2025-07-31",
    "Bitwise issuer announcement 2025-07-31: will now offer in-kind",
    "SEC filing: AP agreement updated effective 2025-11-20",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: verify operational date before fund-specific use",
    "Not hard-coded: mini spin-off"
  ),
  implementation_source_url = c(
    "https://www.sec.gov/Archives/edgar/data/1980994/999999999525002418/9999999995-25-002418-index.htm",
    "https://www.sec.gov/Archives/edgar/data/1852317/999999999525002427/9999999995-25-002427-index.htm",
    "https://www.sec.gov/Archives/edgar/data/1869699/000121390025069319/ea0250862-424b3_ark21shares.htm",
    "https://bitwiseinvestments.com/newsroom/bitwises-bitcoin-and-ether-etps-to-offer-in-kind-creations-and-redemptions",
    NA,
    "https://www.sec.gov/Archives/edgar/data/1838028/000183802825000020/hodl-20251120.htm",
    "https://www.sec.gov/Archives/edgar/data/1992870/000114036125030876/R17.htm",
    NA, NA, NA, NA, NA,
    "https://www.sec.gov/Archives/edgar/data/2000638/999999999525002420/9999999995-25-002420-index.html",
    "https://www.sec.gov/Archives/edgar/data/2000046/999999999525002421/xslEFFECTX01/primary_doc.xml",
    "https://bitwiseinvestments.com/newsroom/bitwises-bitcoin-and-ether-etps-to-offer-in-kind-creations-and-redemptions",
    "https://www.sec.gov/Archives/edgar/data/1860788/000186078825000012/ethv-20251120.htm",
    NA, NA, NA, NA
  ),
  regulatory_source_url = "https://www.sec.gov/newsroom/press-releases/2025-101-sec-permits-kind-creations-redemptions-crypto-etps",
  include_main = c(
    TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,FALSE,TRUE,
    TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE
  ),
  exclusion_reason = c(
    rep(NA_character_, 10L),
    "Hashdex product/ticker/strategy changed across the sample; not a stable single-asset BTC ETP",
    NA_character_,
    rep(NA_character_, 8L)
  )
)

control_manifest <- data.table(
  symbol = c("GLD","IAU","SLV","SIVR","PPLT","PALL"),
  asset = "COMMODITY",
  sponsor = c(
    "State Street/WGC","BlackRock","BlackRock","abrdn","abrdn","abrdn"
  ),
  launch_date = as.Date(c(
    "2004-11-18","2005-01-21","2006-04-21","2009-07-24","2010-01-08","2010-01-08"
  )),
  legacy_conversion = FALSE,
  mini_spinoff = FALSE,
  regulatory_permission_date = as.Date(NA),
  in_kind_effective_date = as.Date(NA),
  implementation_confidence = "not_applicable",
  implementation_evidence = "Commodity ETP control; not treated by 2025 crypto in-kind reform",
  implementation_source_url = NA_character_,
  regulatory_source_url = NA_character_,
  include_main = TRUE,
  exclusion_reason = NA_character_
)

factor_manifest <- data.table(
  symbol = c("BTC-USD","ETH-USD","^VIX","SPY"),
  role = c("BTC underlying proxy","ETH underlying proxy","stress control","broad equity control")
)

universe_manifest <- rbindlist(
  list(
    copy(crypto_manifest)[, cohort := "CRYPTO"],
    copy(control_manifest)[, cohort := "CONTROL"]
  ),
  fill = TRUE
)

# V2 frozen-universe invariants. These are design choices, not adaptive exclusions.
expected_main_crypto <- c(
  "IBIT","FBTC","ARKB","BITB","BTCO","HODL","EZBC","BRRR","BTCW","GBTC","BTC",
  "ETHA","FETH","ETHW","ETHV","QETH","EZET","ETHE","ETH"
)
expected_controls <- c("GLD","IAU","SLV","SIVR","PPLT","PALL")

if (!setequal(
  crypto_manifest[include_main == TRUE, symbol],
  expected_main_crypto
)) {
  stop("V2 frozen crypto universe changed unexpectedly.")
}
if (!setequal(control_manifest$symbol, expected_controls)) {
  stop("V2 frozen control universe changed unexpectedly.")
}
if ("CETH" %in% universe_manifest$symbol) {
  stop("V2 invariant violated: CETH must not be requested or analyzed.")
}

write_csv_safe(universe_manifest, file.path(DIR$csv, "etp_manifest.csv"))
write_csv_safe(factor_manifest, file.path(DIR$csv, "factor_manifest.csv"))

# VanEck prospectuses and quarterly reports support a cash comparison through
# September. Daily access from October 1 to November 19 remains unverified.
source_bounded_cash_only <- function() {
  data.table(
    symbol = c("HODL", "ETHV"), cash_only_through = as.Date("2025-09-30"),
    cash_only_evidence = "Form 10-Q, capital share transactions; subsequent prospectus supplements describe cash as the prevailing process",
    cash_only_source_url = c(
      "https://www.sec.gov/Archives/edgar/data/1838028/000093041325003438/c114208_10q-ixbrl.htm",
      "https://www.sec.gov/Archives/edgar/data/1860788/000093041325003439/c114209_10q-ixbrl.htm"
    )
  )
}

build_nav_panel <- function(panel, nav_input) {
  nav_data <- merge(panel[cohort == "CRYPTO"],
    nav_input[, .(symbol, date, nav, market_price, price_source)],
    by = c("symbol", "date"), all = FALSE)
  nav_data[, nav_comparison_price := fifelse(is.finite(market_price), market_price, close)]
  nav_data[, nav_price_basis := fifelse(is.finite(market_price), price_source, "Yahoo close")]
  nav_data <- nav_data[is.finite(nav_comparison_price) & nav_comparison_price > 0]
  setorder(nav_data, symbol, date)
  nav_data[, premium_discount := nav_comparison_price / nav - 1]
  nav_data[, `:=`(abs_premium_discount = abs(premium_discount),
                  signed_premium_bps = 1e4 * premium_discount,
                  nav_basis_flag = abs(log1p(premium_discount)) > log(2))]
  nav_data[, abs_premium_bps := abs(signed_premium_bps)]
  nav_data[, c("nav_ret", "tracking_gap_nav") := {
    consecutive <- trade_index - shift(trade_index) == 1L &
      nav_price_basis == shift(nav_price_basis)
    nav_return <- log(nav / shift(nav))
    market_return <- log(nav_comparison_price / shift(nav_comparison_price))
    .(fifelse(consecutive, nav_return, NA_real_),
      fifelse(consecutive, market_return - nav_return, NA_real_))
  }, by = symbol]
  nav_data[, abs_tracking_gap_nav := abs(tracking_gap_nav)]
  nav_data
}

build_issuer_ratio_panel <- function(panel, nav_input) {
  nav_data <- merge(panel[cohort == "CRYPTO"],
    nav_input[, .(symbol, date, signed_premium_bps, nav_source_file = source_file)],
    by = c("symbol", "date"))
  setorder(nav_data, symbol, date)
  nav_data[, `:=`(nav_price_basis = paste(sponsor, "issuer-reported price/NAV"),
    premium_discount = signed_premium_bps / 1e4, abs_premium_bps = abs(signed_premium_bps))]
  nav_data[, `:=`(abs_premium_discount = abs(premium_discount),
    nav_basis_flag = abs(log1p(premium_discount)) > log(2))]
  # The price-minus-NAV log return is the change in log(P/NAV).
  nav_data[, tracking_gap_nav := {
    log_ratio <- log1p(premium_discount)
    fifelse(trade_index - shift(trade_index) == 1L, log_ratio - shift(log_ratio), NA_real_)
  }, by = symbol]
  nav_data[, abs_tracking_gap_nav := abs(tracking_gap_nav)]
  nav_data
}

operational_event_comparison <- function(panel, outcomes, trading_dates, window_days) {
  # Fixed comparison funds within each asset, with documented cash-only status
  # through the entire event window. Event-time gaps use equal fund weights.
  evidence <- source_bounded_cash_only()
  funds <- unique(panel[, .(symbol, asset, sponsor, high_conf_implementation, in_kind_effective_date)])
  cohort_starts <- sort(unique(funds[high_conf_implementation == TRUE, in_kind_effective_date]))
  support <- list()
  event_time <- list()
  for (numeric_date in as.numeric(cohort_starts)) {
    cohort_date <- as.Date(numeric_date, origin = "1970-01-01")
    if (cohort_date < min(trading_dates) || cohort_date > max(trading_dates)) next
    event_index <- match(nearest_trading_date(cohort_date, trading_dates), trading_dates)
    starts <- max(1L, event_index - window_days)
    ends <- min(length(trading_dates), event_index + window_days)
    days <- trading_dates[starts:ends]
    last_day <- max(days)
    documented_donors <- evidence[cash_only_through >= last_day, symbol]
    for (underlying in sort(unique(funds$asset))) {
      members <- funds[asset == underlying & high_conf_implementation == TRUE &
                        in_kind_effective_date == cohort_date]
      donors <- funds[asset == underlying & symbol %in% documented_donors &
                       (is.na(in_kind_effective_date) | in_kind_effective_date > last_day)]
      if (!nrow(members)) next
      for (y in outcomes) {
        # AR/CS use six OHLC sessions for five pair contributions. The date on
        # which an agreement takes effect is excluded from the pure post period.
        first_pure_post <- if (y %in% c("ar_spread_5_bps", "cs_spread_5_bps")) 6L else 1L
        data <- panel[symbol %in% c(members$symbol, donors$symbol) & date %in% days,
                      .(symbol, date, event_day = trade_index - event_index, value = get(y))]
        data <- data[is.finite(value) & (event_day < 0L | event_day >= first_pure_post)]
        eligible <- data[, .(pre = any(event_day < 0L), post = any(event_day >= first_pure_post)), by = symbol]
        member_ids <- intersect(members$symbol, eligible[pre & post, symbol])
        donor_ids <- intersect(donors$symbol, eligible[pre & post, symbol])
        details <- data.table(
          cohort_date = cohort_date, asset = underlying, outcome = y,
          first_date = min(days), last_date = last_day, first_pure_post = first_pure_post,
          cohort_funds = nrow(members), comparison_candidates = nrow(donors),
          treated_funds = length(member_ids), comparison_funds = length(donor_ids),
          treated_sponsors = uniqueN(members[symbol %in% member_ids, sponsor]),
          comparison_sponsors = uniqueN(donors[symbol %in% donor_ids, sponsor]),
          treated_tickers = paste(member_ids, collapse = ", "),
          comparison_tickers = paste(donor_ids, collapse = ", "),
          pre_sessions = 0L, post_sessions = 0L, reference_sessions = 0L,
          avg_post_centered_gap = NA_real_, status = "insufficient_outcome_coverage"
        )
        if (!nrow(donors)) details[, status := "no_documented_cash_only_comparison"]
        if (length(member_ids) && length(donor_ids)) {
          group_means <- data[symbol %in% c(member_ids, donor_ids), .(
            treated_mean = mean(value[symbol %in% member_ids]),
            comparison_mean = mean(value[symbol %in% donor_ids]),
            n_treated = sum(symbol %in% member_ids), n_comparison = sum(symbol %in% donor_ids)
          ), by = .(date, event_day)]
          group_means <- group_means[n_treated == length(member_ids) & n_comparison == length(donor_ids)]
          setorder(group_means, date)
          group_means[, gap := treated_mean - comparison_mean]
          reference <- tail(group_means[event_day < 0L, gap], 10L)
          post_count <- group_means[event_day >= first_pure_post, .N]
          if (length(reference) && post_count) {
            group_means[, `:=`(cohort_date = cohort_date, asset = underlying, outcome = y,
                              centered_gap = gap - mean(reference))]
            details[, `:=`(pre_sessions = group_means[event_day < 0L, .N], post_sessions = post_count,
              reference_sessions = length(reference),
              avg_post_centered_gap = group_means[event_day >= first_pure_post, mean(centered_gap)],
              status = "descriptive_equal_fund_weights")]
            event_time[[length(event_time) + 1L]] <- group_means
          }
        }
        support[[length(support) + 1L]] <- details
      }
    }
  }
  list(support = rbindlist(support, fill = TRUE), event_time = rbindlist(event_time, fill = TRUE))
}


# ------------------------------------------------------------------------------
# 02. YAHOO DOWNLOAD WITH LOCAL FREEZE/CACHE
# ------------------------------------------------------------------------------

extract_yahoo_ohlcv <- function(x, symbol) {
  if (!NROW(x)) stop("No Yahoo rows for ", symbol)
  dt <- as.data.table(x, keep.rownames = "date")
  dt[, date := as.Date(date)]

  pick_col <- function(suffix, required = TRUE) {
    idx <- grep(paste0("\\.", suffix, "$"), names(dt), ignore.case = TRUE)
    if (!length(idx)) {
      if (required) stop("Missing ", suffix, " for ", symbol)
      return(rep(NA_real_, nrow(dt)))
    }
    as.numeric(dt[[idx[1L]]])
  }

  out <- data.table(
    symbol = symbol,
    date = dt$date,
    open = pick_col("Open"),
    high = pick_col("High"),
    low = pick_col("Low"),
    close = pick_col("Close"),
    volume = pick_col("Volume", required = FALSE),
    adjusted = pick_col("Adjusted", required = FALSE)
  )
  out[!is.finite(adjusted), adjusted := close]
  out[]
}

download_one_yahoo <- function(symbol, from, to, refresh = FALSE,
                               max_attempts = CFG$YAHOO_MAX_ATTEMPTS) {
  cache_file <- file.path(DIR$cache, paste0(safe_name(symbol), ".rds"))

  if (file.exists(cache_file) && !refresh) {
    x <- readRDS(cache_file)
    x <- x[date >= from & date <= to]
    cache_max <- if (nrow(x)) max(x$date, na.rm = TRUE) else as.Date(NA)
    cache_stale_days <- if (is.finite(as.numeric(cache_max))) as.integer(to - cache_max) else Inf

    if (nrow(x) && is.finite(cache_stale_days) &&
        cache_stale_days <= CFG$CACHE_MAX_STALE_DAYS) {
      return(x)
    }

    message(
      "Cached Yahoo file for ", symbol,
      " does not cover frozen END_DATE (cached through ",
      ifelse(is.na(cache_max), "NA", as.character(cache_max)),
      "); refreshing."
    )
  }

  last_err <- NULL
  for (attempt in seq_len(max_attempts)) {
    ans <- tryCatch({
      z <- suppressWarnings(
        quantmod::getSymbols(
          Symbols = symbol,
          src = "yahoo",
          from = from,
          to = to + 1L,
          auto.assign = FALSE,
          warnings = FALSE
        )
      )
      extract_yahoo_ohlcv(z, symbol)
    }, error = function(e) {
      last_err <<- e
      NULL
    })

    if (!is.null(ans) && nrow(ans)) {
      ans <- ans[date >= from & date <= to]
      attr(ans, "retrieved_at_utc") <- format(Sys.time(), tz = "UTC", usetz = TRUE)
      saveRDS(ans, cache_file)
      return(ans)
    }
    # Yahoo throttling is common in long symbol batches. Use a deterministic,
    # progressively longer backoff before deciding the symbol is unavailable.
    if (attempt < max_attempts) {
      Sys.sleep(CFG$YAHOO_BACKOFF_SEC * attempt)
    }
  }

  stop(
    "Yahoo download failed for ", symbol,
    if (!is.null(last_err)) paste0(": ", conditionMessage(last_err)) else ""
  )
}

all_symbols <- unique(c(
  universe_manifest[include_main == TRUE, symbol],
  factor_manifest$symbol
))

snapshot_file <- full_run$yahoo_snapshot
frozen_snapshot <- NULL
if (!is.null(snapshot_file)) {
  frozen_snapshot <- as.data.table(readRDS(snapshot_file))
  snapshot_columns <- c("symbol", "date", "open", "high", "low", "close", "volume", "adjusted")
  if (!all(snapshot_columns %in% names(frozen_snapshot))) {
    stop("The verified Yahoo snapshot lacks fields required for the full run: ", snapshot_file)
  }
  frozen_snapshot[, date := as.Date(date)]
  if (anyNA(frozen_snapshot$date) || !setequal(frozen_snapshot$symbol, all_symbols) ||
      anyDuplicated(frozen_snapshot, by = c("symbol", "date")) ||
      any(frozen_snapshot[, max(date) != CFG$END_DATE, by = symbol]$V1)) {
    stop("The Yahoo snapshot does not match the frozen 29-symbol sample: ", snapshot_file)
  }
  message("Verified frozen Yahoo snapshot: ", snapshot_file)
}
yahoo_input <- data.table(
  mode = if (is.null(snapshot_file)) "local_cache_then_yahoo" else "verified_frozen_snapshot",
  source = if (is.null(snapshot_file)) DIR$cache else snapshot_file,
  sha256 = if (is.null(snapshot_file)) NA_character_ else sha256_file(snapshot_file)
)
write_csv_safe(yahoo_input, file.path(DIR$csv, "yahoo_input_manifest.csv"))

message("Downloading/loading Yahoo data for ", length(all_symbols), " symbols...")
raw_list <- vector("list", length(all_symbols))
names(raw_list) <- all_symbols

mandatory_factor_symbols <- factor_manifest$symbol
download_audit_rows <- vector("list", length(all_symbols))

for (i in seq_along(all_symbols)) {
  sym_i <- all_symbols[i]
  message(sprintf("[%02d/%02d] %s", i, length(all_symbols), sym_i))

  err_i <- NULL
  ans_i <- if (!is.null(frozen_snapshot)) {
    frozen_snapshot[symbol == sym_i & date >= CFG$DATA_START & date <= CFG$END_DATE]
  } else tryCatch(
    download_one_yahoo(
      sym_i,
      from = CFG$DATA_START,
      to = CFG$END_DATE,
      refresh = CFG$REFRESH_DATA
    ),
    error = function(e) {
      err_i <<- conditionMessage(e)
      NULL
    }
  )

  raw_list[[i]] <- ans_i
  download_audit_rows[[i]] <- data.table(
    symbol = sym_i,
    mandatory_factor = sym_i %in% mandatory_factor_symbols,
    download_ok = !is.null(ans_i) && nrow(ans_i) > 0L,
    n_rows = if (!is.null(ans_i)) nrow(ans_i) else 0L,
    first_date = if (!is.null(ans_i) && nrow(ans_i)) min(ans_i$date) else as.Date(NA),
    last_date = if (!is.null(ans_i) && nrow(ans_i)) max(ans_i$date) else as.Date(NA),
    error = err_i %||% ""
  )

  # Small inter-symbol pause reduces burst throttling. Failed symbols already used
  # the longer retry/backoff schedule inside download_one_yahoo().
  if (is.null(frozen_snapshot)) Sys.sleep(0.75)
}

yahoo_download_audit <- rbindlist(download_audit_rows, fill = TRUE)
write_csv_safe(
  yahoo_download_audit,
  file.path(DIR$csv, "yahoo_download_audit.csv")
)

failed_mandatory <- yahoo_download_audit[
  mandatory_factor == TRUE & download_ok == FALSE, symbol
]
if (length(failed_mandatory)) {
  stop(
    "Mandatory Yahoo factor download(s) failed: ",
    paste(failed_mandatory, collapse = ", "),
    ". These series are required for the design. Inspect yahoo_download_audit.csv."
  )
}

failed_nonmandatory <- yahoo_download_audit[
  mandatory_factor == FALSE & download_ok == FALSE, symbol
]
if (length(failed_nonmandatory)) {
  warning(
    "Yahoo did not return ", length(failed_nonmandatory),
    " non-mandatory ETP/control symbol(s): ",
    paste(failed_nonmandatory, collapse = ", "),
    ". They will be transparently excluded by data availability; no ticker substitution ",
    "or fabricated data will be used. Inspect yahoo_download_audit.csv."
  )
}

raw_all <- rbindlist(raw_list, fill = TRUE)
if (!nrow(raw_all)) stop("Yahoo returned no usable data for any requested symbol.")
setorder(raw_all, symbol, date)
saveRDS(raw_all, file.path(DIR$rds, "yahoo_raw_frozen.rds"))

# Frozen-end coverage audit includes every requested symbol, including download
# failures. Missing non-mandatory ETP/control symbols are explicit data-availability
# exclusions; mandatory factor failures have already stopped the pipeline above.
coverage_observed <- raw_all[, .(
  first_date = min(date, na.rm = TRUE),
  last_date = max(date, na.rm = TRUE),
  end_staleness_days = as.integer(CFG$END_DATE - max(date, na.rm = TRUE))
), by = symbol]

cache_coverage <- merge(
  data.table(symbol = all_symbols),
  coverage_observed,
  by = "symbol",
  all.x = TRUE
)
cache_coverage[, mandatory_factor := symbol %in% mandatory_factor_symbols]
cache_coverage[, end_coverage_ok :=
  !is.na(last_date) &
  is.finite(end_staleness_days) &
  end_staleness_days <= CFG$CACHE_MAX_STALE_DAYS
]
write_csv_safe(cache_coverage, file.path(DIR$csv, "yahoo_cache_coverage_audit.csv"))
cache_provenance <- rbindlist(lapply(all_symbols, function(ticker) {
  path <- if (is.null(snapshot_file)) file.path(DIR$cache, paste0(safe_name(ticker), ".rds")) else snapshot_file
  if (!file.exists(path)) return(data.table(symbol = ticker, cached = FALSE))
  data.table(
    symbol = ticker, cached = TRUE,
    retrieved_at_utc = if (is.null(snapshot_file)) {
      attr(readRDS(path), "retrieved_at_utc") %||% NA_character_
    } else NA_character_,
    file_mtime_utc = format(file.info(path)$mtime, tz = "UTC", usetz = TRUE),
    sha256 = if (is.null(snapshot_file)) sha256_file(path) else yahoo_input$sha256
  )
}), fill = TRUE)
write_csv_safe(cache_provenance, file.path(DIR$csv, "yahoo_cache_provenance.csv"))

bad_mandatory_coverage <- cache_coverage[
  mandatory_factor == TRUE & end_coverage_ok == FALSE, symbol
]
if (length(bad_mandatory_coverage)) {
  stop(
    "Mandatory Yahoo factor series do not cover frozen END_DATE: ",
    paste(bad_mandatory_coverage, collapse = ", "),
    ". Inspect yahoo_cache_coverage_audit.csv."
  )
}

# ------------------------------------------------------------------------------
# 02B. CORPORATE ACTION AUDIT (DIVIDENDS / SPLITS)
# ------------------------------------------------------------------------------

empty_action_dt <- function() {
  data.table(
    symbol = character(),
    action_date = as.Date(character()),
    action_type = character(),
    action_value = character()
  )
}

xts_actions_to_dt <- function(x, symbol, action_type) {
  # quantmod may legitimately return NULL/empty xts/NA when no action exists.
  if (is.null(x) || !NROW(x) ||
      (length(x) == 1L && all(is.na(x))) ||
      !xts::is.xts(x)) {
    return(empty_action_dt())
  }
  data.table(
    symbol = symbol,
    action_date = as.Date(index(x)),
    action_type = action_type,
    action_value = as.character(as.numeric(x[, 1L]))
  )
}

download_actions_one <- function(symbol) {
  cache_file <- file.path(DIR$cache, paste0(safe_name(symbol), "_actions.rds"))

  # A disabled or failed attempt does not certify corporate-action coverage.
  if (file.exists(cache_file) && !CFG$REFRESH_DATA) {
    cached <- try(readRDS(cache_file), silent = TRUE)
    if (!inherits(cached, "try-error") &&
        is.list(cached) && !data.table::is.data.table(cached) &&
        is.data.table(cached$data) && is.data.table(cached$audit) &&
        identical(try(as.Date(cached$requested_end), silent = TRUE), CFG$END_DATE) &&
        nrow(cached$audit) == 1L && identical(cached$audit$symbol, symbol) &&
        identical(cached$audit$status, "ok") &&
        isTRUE(cached$audit$dividend_request_ok) && isTRUE(cached$audit$split_request_ok)) {
      return(cached)
    }
  }

  out <- empty_action_dt()

  if (!CFG$DOWNLOAD_CORP_ACTIONS) {
    audit_row <- data.table(
      symbol = symbol,
      requested_end = CFG$END_DATE,
      dividend_request_ok = FALSE,
      split_request_ok = FALSE,
      n_dividends = 0L,
      n_splits = 0L,
      status = "disabled"
    )
    return(list(data = out, audit = audit_row, requested_end = CFG$END_DATE))
  }

  dv <- try(
    suppressWarnings(
      quantmod::getDividends(
        symbol, from = CFG$DATA_START, to = CFG$END_DATE + 1L,
        src = "yahoo", auto.assign = FALSE, auto.update = FALSE
      )
    ),
    silent = TRUE
  )
  dv_ok <- !inherits(dv, "try-error")
  dv_dt <- if (dv_ok) xts_actions_to_dt(dv, symbol, "dividend") else empty_action_dt()

  sp <- try(
    suppressWarnings(
      quantmod::getSplits(
        symbol, from = CFG$DATA_START, to = CFG$END_DATE + 1L,
        src = "yahoo", auto.assign = FALSE, auto.update = FALSE
      )
    ),
    silent = TRUE
  )
  sp_ok <- !inherits(sp, "try-error")
  sp_dt <- if (sp_ok) xts_actions_to_dt(sp, symbol, "split") else empty_action_dt()

  out <- rbindlist(list(dv_dt, sp_dt), fill = TRUE)
  if (!nrow(out)) out <- empty_action_dt()
  setorder(out, symbol, action_date, action_type)

  audit_row <- data.table(
    symbol = symbol,
    requested_end = CFG$END_DATE,
    dividend_request_ok = dv_ok,
    split_request_ok = sp_ok,
    n_dividends = nrow(dv_dt),
    n_splits = nrow(sp_dt),
    status = if (dv_ok && sp_ok) "ok" else "download_failure"
  )

  ans <- list(data = out, audit = audit_row, requested_end = CFG$END_DATE)
  if (dv_ok && sp_ok) saveRDS(ans, cache_file)
  ans
}

action_requested_symbols <- unique(universe_manifest[include_main == TRUE, symbol])

# Corporate actions are relevant only for symbols with usable price history.
# If Yahoo price history itself is unavailable for any requested symbol,
# do not make redundant dividend/split calls that can only return another 404.
action_symbols <- intersect(
  action_requested_symbols,
  yahoo_download_audit[download_ok == TRUE, symbol]
)

action_results <- lapply(action_symbols, download_actions_one)

corporate_actions <- if (length(action_results)) {
  rbindlist(lapply(action_results, function(z) z$data), fill = TRUE)
} else {
  empty_action_dt()
}
if (!ncol(corporate_actions)) corporate_actions <- empty_action_dt()

corporate_action_download_audit <- if (length(action_results)) {
  rbindlist(lapply(action_results, function(z) z$audit), fill = TRUE)
} else {
  data.table(
    symbol = character(),
    requested_end = as.Date(character()),
    dividend_request_ok = logical(),
    split_request_ok = logical(),
    n_dividends = integer(),
    n_splits = integer(),
    status = character()
  )
}

skipped_action_symbols <- setdiff(action_requested_symbols, action_symbols)
if (length(skipped_action_symbols)) {
  skipped_action_audit <- data.table(
    symbol = skipped_action_symbols,
    requested_end = CFG$END_DATE,
    dividend_request_ok = NA,
    split_request_ok = NA,
    n_dividends = 0L,
    n_splits = 0L,
    status = "skipped_price_unavailable"
  )
  corporate_action_download_audit <- rbindlist(
    list(corporate_action_download_audit, skipped_action_audit),
    fill = TRUE
  )
}

setorder(corporate_action_download_audit, symbol)

corporate_action_download_ok <-
  nrow(corporate_action_download_audit) == length(action_requested_symbols) &&
  all(corporate_action_download_audit$status %in% c("ok", "skipped_price_unavailable")) &&
  all(
    corporate_action_download_audit[
      status == "ok",
      dividend_request_ok == TRUE & split_request_ok == TRUE
    ]
  )

write_csv_safe(corporate_actions, file.path(DIR$csv, "corporate_actions.csv"))
write_csv_safe(
  corporate_action_download_audit,
  file.path(DIR$csv, "corporate_action_download_audit.csv")
)

# ------------------------------------------------------------------------------
# 03. RAW DATA QUALITY AUDIT
# ------------------------------------------------------------------------------

quality_raw <- raw_all[, .(
  first_date = min(date, na.rm = TRUE),
  last_date = max(date, na.rm = TRUE),
  n_rows = .N,
  n_duplicate_dates = .N - uniqueN(date),
  n_missing_open = sum(!is.finite(open)),
  n_missing_high = sum(!is.finite(high)),
  n_missing_low = sum(!is.finite(low)),
  n_missing_close = sum(!is.finite(close)),
  n_missing_volume = sum(!is.finite(volume)),
  n_nonpositive_price = sum(
    open <= 0 | high <= 0 | low <= 0 | close <= 0,
    na.rm = TRUE
  ),
  n_negative_volume = sum(volume < 0, na.rm = TRUE),
  n_ohlc_logic_fail = sum(
    high + 1e-12 < pmax(open, close, na.rm = TRUE) |
      low - 1e-12 > pmin(open, close, na.rm = TRUE) |
      high + 1e-12 < low,
    na.rm = TRUE
  )
), by = symbol]

write_csv_safe(quality_raw, file.path(DIR$csv, "data_quality_raw.csv"))

if (quality_raw[, sum(n_duplicate_dates)] > 0L) {
  stop("Duplicate symbol-date rows detected in Yahoo raw data.")
}
if (quality_raw[, sum(n_nonpositive_price)] > 0L) {
  stop("Non-positive OHLC price detected. Inspect data_quality_raw.csv.")
}
if (quality_raw[, sum(n_negative_volume)] > 0L) {
  stop("Negative Yahoo volume detected. Inspect data_quality_raw.csv.")
}

# OHLC logic failures are flagged, not automatically deleted.
if (quality_raw[, sum(n_ohlc_logic_fail)] > 0L) {
  warning(
    "OHLC logic failures detected. They remain in the frozen raw data but invalid ",
    "rows are excluded from spread/range calculations. Inspect data_quality_raw.csv."
  )
}

# ------------------------------------------------------------------------------
# 04. FEATURE ENGINEERING: RETURNS, LIQUIDITY, RANGE VOLATILITY
# ------------------------------------------------------------------------------

feature_one_symbol <- function(d) {
  d <- copy(d)
  setorder(d, date)

  d[, ohlc_valid :=
      is.finite(open) & is.finite(high) & is.finite(low) & is.finite(close) &
      open > 0 & high > 0 & low > 0 & close > 0 &
      high >= pmax(open, close) &
      low <= pmin(open, close) &
      high >= low]

  d[, adj_for_return := fifelse(is.finite(adjusted) & adjusted > 0, adjusted, close)]
  d[, ret := log(adj_for_return / shift(adj_for_return, 1L))]
  d[, raw_ret := log(close / shift(close, 1L))]
  d[, abs_ret := abs(ret)]

  d[, dollar_volume := fifelse(
    is.finite(volume) & volume >= 0 & is.finite(close) & close > 0,
    close * volume,
    NA_real_
  )]
  d[, log_dollar_volume := log1p(dollar_volume)]

  # Amihud: |return| per USD million of dollar volume.
  d[, amihud_million := fifelse(
    is.finite(ret) & is.finite(dollar_volume) & dollar_volume > 0,
    abs(ret) / (dollar_volume / 1e6),
    NA_real_
  )]
  d[, log_amihud := log1p(amihud_million)]

  d[, `:=`(
    log_open = fifelse(ohlc_valid, log(open), NA_real_),
    log_high = fifelse(ohlc_valid, log(high), NA_real_),
    log_low = fifelse(ohlc_valid, log(low), NA_real_),
    log_close = fifelse(ohlc_valid, log(close), NA_real_)
  )]

  d[, hl_range := log_high - log_low]
  d[, parkinson_var := (hl_range^2) / (4 * log(2))]
  d[, garman_klass_var :=
      0.5 * (log_high - log_low)^2 -
      (2 * log(2) - 1) * (log_close - log_open)^2]

  # --------------------------------------------------------------------------
  # Abdi-Ranaldo (2017) CHL spread moment.
  #
  # S^2 = E[(2c_t-h_t-l_t)(2c_t-h_{t+1}-l_{t+1})].
  #
  # To avoid using future information when assigning a daily observation, the
  # two-day contribution is aligned to the SECOND date:
  #   q_t = (2c_{t-1}-h_{t-1}-l_{t-1}) *
  #         (2c_{t-1}-h_t-l_t).
  #
  # Rolling estimates use only information available through date t.
  # --------------------------------------------------------------------------

  d[, ar_moment :=
      (2 * shift(log_close, 1L) - shift(log_high, 1L) - shift(log_low, 1L)) *
      (2 * shift(log_close, 1L) - log_high - log_low)]

  d[, ar_spread_pair := sqrt(pmax(ar_moment, 0))]
  d[, ar_moment_5 := roll_mean_min(ar_moment, 5L, 4L)]
  d[, ar_spread_5 := sqrt(pmax(ar_moment_5, 0))]
  d[, ar_spread_20 := sqrt(pmax(roll_mean_min(ar_moment, 20L, 15L), 0))]

  d[, `:=`(
    ar_spread_pair_bps = 1e4 * ar_spread_pair,
    ar_spread_5_bps = 1e4 * ar_spread_5,
    ar_spread_20_bps = 1e4 * ar_spread_20
  )]

  # --------------------------------------------------------------------------
  # Corwin-Schultz (2012) two-day high-low spread estimator.
  # Aligned to the second day and used as robustness.
  # --------------------------------------------------------------------------

  beta_cs <- (d$log_high - d$log_low)^2 +
    (shift(d$log_high, 1L) - shift(d$log_low, 1L))^2

  high_2d <- pmax(d$high, shift(d$high, 1L), na.rm = FALSE)
  low_2d  <- pmin(d$low, shift(d$low, 1L), na.rm = FALSE)
  gamma_cs <- log(high_2d / low_2d)^2

  denom_cs <- 3 - 2 * sqrt(2)
  alpha_cs <- (sqrt(2 * beta_cs) - sqrt(beta_cs)) / denom_cs -
    sqrt(gamma_cs / denom_cs)

  alpha_cs[!is.finite(alpha_cs)] <- NA_real_
  d[, cs_alpha_raw := alpha_cs]
  d[, cs_clipped_share_5 := roll_mean_min(as.numeric(cs_alpha_raw < 0), 5L, 4L)]
  alpha_cs <- pmax(alpha_cs, 0)

  d[, cs_spread_pair := 2 * (exp(alpha_cs) - 1) / (1 + exp(alpha_cs))]
  d[, cs_spread_5 := roll_mean_min(cs_spread_pair, 5L, 4L)]
  d[, cs_spread_20 := roll_mean_min(cs_spread_pair, 20L, 15L)]
  d[, `:=`(
    cs_spread_pair_bps = 1e4 * cs_spread_pair,
    cs_spread_5_bps = 1e4 * cs_spread_5,
    cs_spread_20_bps = 1e4 * cs_spread_20
  )]

  # Keep both log returns so the audit can distinguish a possible split from a tail day.
  d[, extreme_raw_flag := is.finite(raw_ret) & abs(raw_ret) > 0.30]
  d[, extreme_adjusted_flag := is.finite(ret) & abs(ret) > 0.30]
  d[, extreme_return_flag := extreme_raw_flag | extreme_adjusted_flag]

  d[]
}

features_all <- rbindlist(
  lapply(split(raw_all, by = "symbol", keep.by = TRUE), feature_one_symbol),
  fill = TRUE
)
setorder(features_all, symbol, date)

extreme_return_audit <- features_all[extreme_return_flag == TRUE,
  .(symbol, date, open, high, low, close, adjusted, volume, raw_ret, ret,
    extreme_raw_flag, extreme_adjusted_flag, ohlc_valid)
]
if (nrow(extreme_return_audit)) {
  extreme_return_audit[, corporate_action_within_3d := FALSE]
  extreme_return_audit[, nearest_action_days := NA_integer_]
  for (ii in seq_len(nrow(extreme_return_audit))) {
    aa <- corporate_actions[symbol == extreme_return_audit$symbol[ii]]
    if (nrow(aa)) {
      dd <- abs(as.integer(aa$action_date - extreme_return_audit$date[ii]))
      extreme_return_audit$nearest_action_days[ii] <- min(dd, na.rm = TRUE)
      extreme_return_audit$corporate_action_within_3d[ii] <- min(dd, na.rm = TRUE) <= 3L
    }
  }
}
write_csv_safe(extreme_return_audit, file.path(DIR$csv, "extreme_return_audit.csv"))
write_csv_safe(extreme_return_audit, file.path(DIR$csv, "corporate_action_audit.csv"))

saveRDS(features_all, file.path(DIR$rds, "features_all.rds"))

# ------------------------------------------------------------------------------
# 05. BUILD ETP PANEL + OBJECTIVE ELIGIBILITY
# ------------------------------------------------------------------------------

etp_panel <- merge(
  features_all,
  universe_manifest,
  by = "symbol",
  all = FALSE
)

# Respect publication universe and product availability.
etp_panel <- etp_panel[include_main == TRUE]
etp_panel <- etp_panel[
  date >= pmax(CFG$SAMPLE_START, launch_date) & date <= CFG$END_DATE
]

etp_panel[, crypto_etp := as.integer(cohort == "CRYPTO")]
etp_panel[, btc_etp := as.integer(cohort == "CRYPTO" & asset == "BTC")]
etp_panel[, eth_etp := as.integer(cohort == "CRYPTO" & asset == "ETH")]
etp_panel[, control_etp := as.integer(cohort == "CONTROL")]
etp_panel[, post_reg := as.integer(date >= CFG$REG_DATE)]
etp_panel[, treated_post := crypto_etp * post_reg]

# Trading-day age after each fund's study launch.
setorder(etp_panel, symbol, date)
etp_panel[, trading_age := seq_len(.N), by = symbol]

eligibility <- etp_panel[, .(
  n_days = .N,
  first_date = min(date),
  last_date = max(date),
  positive_volume_share = mean(is.finite(volume) & volume > 0, na.rm = TRUE),
  median_price = median(close, na.rm = TRUE),
  median_dollar_volume = median(dollar_volume, na.rm = TRUE),
  n_extreme_return_flags = sum(extreme_return_flag, na.rm = TRUE),
  n_valid_ar5 = sum(is.finite(ar_spread_5_bps)),
  n_valid_cs5 = sum(is.finite(cs_spread_5_bps))
), by = .(symbol, cohort, asset)]

eligibility[, eligible :=
  n_days >= CFG$MIN_TRADING_DAYS &
  positive_volume_share >= CFG$MIN_POS_VOLUME_SHARE &
  is.finite(median_price) & median_price >= CFG$MIN_MEDIAN_PRICE
]

# Requested ETP/control symbols that Yahoo did not return are retained explicitly
# in the eligibility audit rather than disappearing from the sample silently.
missing_etp_symbols <- setdiff(
  universe_manifest[include_main == TRUE, symbol],
  eligibility$symbol
)
if (length(missing_etp_symbols)) {
  missing_meta <- universe_manifest[
    symbol %in% missing_etp_symbols,
    .(symbol, cohort, asset)
  ]
  missing_rows <- missing_meta[, .(
    symbol, cohort, asset,
    n_days = 0L,
    first_date = as.Date(NA),
    last_date = as.Date(NA),
    positive_volume_share = NA_real_,
    median_price = NA_real_,
    median_dollar_volume = NA_real_,
    n_extreme_return_flags = 0L,
    n_valid_ar5 = 0L,
    n_valid_cs5 = 0L,
    eligible = FALSE,
    eligibility_reason = "Yahoo OHLCV unavailable after configured retries"
  )]
  eligibility[, eligibility_reason := fifelse(
    eligible,
    "eligible",
    "failed objective trading-days/volume/price rule"
  )]
  eligibility <- rbindlist(list(eligibility, missing_rows), fill = TRUE)
} else {
  eligibility[, eligibility_reason := fifelse(
    eligible,
    "eligible",
    "failed objective trading-days/volume/price rule"
  )]
}

write_csv_safe(eligibility, file.path(DIR$csv, "ticker_eligibility.csv"))

eligible_symbols <- eligibility[eligible == TRUE, symbol]
panel <- etp_panel[symbol %in% eligible_symbols]
setorder(panel, symbol, date)

if (uniqueN(panel[cohort == "CRYPTO", symbol]) < 8L) {
  stop("Fewer than 8 crypto ETPs passed objective eligibility. Inspect ticker_eligibility.csv.")
}
if (uniqueN(panel[cohort == "CONTROL", symbol]) < 3L) {
  stop("Fewer than 3 control ETPs passed objective eligibility.")
}

# ------------------------------------------------------------------------------
# 06. FACTOR/STRESS PANEL: PAST-ONLY VIX THRESHOLD + UNDERLYING RETURNS
# ------------------------------------------------------------------------------

# Strict timing discipline for state variables:
# - The daily ETF outcomes are U.S.-close observations.
# - Yahoo crypto daily bars are not guaranteed to share the ETF's 4pm ET cutoff.
# - VIX's official close can also occur after the regular ETF close.
# Therefore all VIX and BTC/ETH state variables used in regressions are lagged
# before being merged to date t. This prevents same-date post-close information
# from entering the explanatory/state variables.

vix <- features_all[symbol == "^VIX", .(date, vix_close = close)]
setorder(vix, date)
vix[, vix_state_lag1 := shift(vix_close, 1L)]
vix[, vix_q90_past := past_rolling_quantile(
  vix_state_lag1,
  width = CFG$STRESS_LOOKBACK,
  min_obs = CFG$STRESS_MIN_HISTORY,
  prob = CFG$STRESS_Q
)]
vix[, stress_vix := as.integer(
  is.finite(vix_state_lag1) & is.finite(vix_q90_past) &
    vix_state_lag1 > vix_q90_past
)]

underlying <- rbindlist(list(
  features_all[symbol == "BTC-USD",
               .(date, asset = "BTC",
                 under_ret_concurrent = ret,
                 under_close = close)],
  features_all[symbol == "ETH-USD",
               .(date, asset = "ETH",
                 under_ret_concurrent = ret,
                 under_close = close)]
))
setorder(underlying, asset, date)

# For ETF date t, use the immediately preceding crypto-calendar day's return.
# On a Monday this is Sunday's crypto return, so weekend information available
# before the U.S. session is retained without using Monday post-close crypto data.
underlying[, under_ret := shift(under_ret_concurrent, 1L), by = asset]
underlying[, under_abs_ret := abs(under_ret)]
underlying[, under_abs_q90_past := past_rolling_quantile(
  under_abs_ret,
  width = CFG$STRESS_LOOKBACK,
  min_obs = CFG$STRESS_MIN_HISTORY,
  prob = CFG$STRESS_Q
), by = asset]
underlying[, stress_under := as.integer(
  is.finite(under_abs_ret) & is.finite(under_abs_q90_past) &
    under_abs_ret > under_abs_q90_past
)]

panel <- merge(panel, vix, by = "date", all.x = TRUE)
panel <- merge(
  panel,
  underlying[, .(
    date, asset, under_ret, under_abs_ret, under_close,
    under_abs_q90_past, stress_under
  )],
  by = c("date", "asset"),
  all.x = TRUE
)

panel[is.na(stress_vix), stress_vix := 0L]

# Legacy active_inkind marks whether a document date has been reached.
# It cannot establish AP readiness or use. Unresolved dates remain unclassified.
panel[, high_conf_implementation :=
        cohort == "CRYPTO" & implementation_confidence == "high" &
        !is.na(in_kind_effective_date)]
panel[, active_inkind := fifelse(
  cohort == "CONTROL", 0L,
  fifelse(high_conf_implementation, as.integer(date >= in_kind_effective_date), NA_integer_)
)]

# Heterogeneity indicators.
panel[, post_btc := btc_etp * post_reg]
panel[, post_eth := eth_etp * post_reg]
panel[, post_legacy := as.integer(cohort == "CRYPTO" & legacy_conversion) * post_reg]
panel[, post_mini := as.integer(cohort == "CRYPTO" & mini_spinoff) * post_reg]
panel[, post_new := as.integer(
  cohort == "CRYPTO" & !legacy_conversion & !mini_spinoff
) * post_reg]

# Stress interactions for DiD.
panel[, treated_stress := crypto_etp * stress_vix]
panel[, treated_post_stress := crypto_etp * post_reg * stress_vix]

# Crypto-specific market-condition controls. Controls receive zero exposure so that
# date fixed effects continue to absorb common market shocks while these variables
# absorb strictly lagged BTC/ETH-specific return and volatility conditions.
panel[, under_ret_exposure := fifelse(crypto_etp == 1L & is.finite(under_ret), under_ret, 0)]
panel[, under_abs_exposure := fifelse(crypto_etp == 1L & is.finite(under_abs_ret), under_abs_ret, 0)]
panel[, under_stress0 := fifelse(crypto_etp == 1L & stress_under == 1L, 1L, 0L)]
panel[, treated_under_stress := crypto_etp * under_stress0]
panel[, treated_post_under_stress := crypto_etp * post_reg * under_stress0]

trading_dates <- sort(unique(panel$date))
reg_trade_date <- nearest_trading_date(CFG$REG_DATE, trading_dates)
reg_index <- match(reg_trade_date, trading_dates)

date_index_dt <- data.table(
  date = trading_dates,
  trade_index = seq_along(trading_dates)
)
date_index_dt[, rel_trade_day := trade_index - reg_index]

panel <- merge(panel, date_index_dt, by = "date", all.x = TRUE)
saveRDS(panel, file.path(DIR$rds, "analysis_panel.rds"))

# ------------------------------------------------------------------------------
# 07. PRE-REFORM SIZE CLASSIFICATION
# ------------------------------------------------------------------------------

pre_size <- panel[
  cohort == "CRYPTO" &
    date >= CFG$MATCH_PRE_START & date <= CFG$MATCH_PRE_END,
  .(
    pre_mean_log_dv = mean(log_dollar_volume, na.rm = TRUE),
    pre_median_dv = median(dollar_volume, na.rm = TRUE)
  ),
  by = symbol
]

med_size <- median(pre_size$pre_mean_log_dv, na.rm = TRUE)
pre_size[, large_pre := as.integer(pre_mean_log_dv >= med_size)]

panel <- merge(panel, pre_size, by = "symbol", all.x = TRUE)
panel[cohort != "CRYPTO", large_pre := 0L]
panel[is.na(large_pre), large_pre := 0L]
panel[, small_pre := as.integer(cohort == "CRYPTO" & large_pre == 0L)]
panel[, large_crypto := as.integer(cohort == "CRYPTO" & large_pre == 1L)]
panel[, post_large := large_crypto * post_reg]
panel[, post_small := small_pre * post_reg]

# ------------------------------------------------------------------------------
# 08. NAV MEASUREMENT AND COVERAGE
# ------------------------------------------------------------------------------

if (!use_issuer_ratios && !file.exists(nav_file)) {
  fwrite(
    data.table(
      ticker = character(),
      date = as.Date(character()),
      nav = numeric()
    ),
    nav_file
  )
  message(
    "Created optional NAV template: ", nav_file,
    "\nPopulate ticker,date,nav to activate NAV/premium-discount analysis."
  )
}

empty_nav_coverage_dt <- function() {
  data.table(
    symbol = character(),
    asset = character(),
    high_conf = logical(),
    implementation_date = as.Date(character()),
    n_nav = integer(),
    first_nav = as.Date(character()),
    last_nav = as.Date(character()),
    n_pre_reg = integer(),
    n_post_reg = integer(),
    n_pre_impl = integer(),
    n_post_impl = integer(),
    implementation_coverage_ok = logical()
  )
}

empty_nav_input_quality_dt <- function() {
  data.table(
    n_rows = integer(),
    n_bad_date = integer(),
    n_bad_nav = integer(),
    n_duplicate_symbol_date = integer(),
    n_unknown_tickers = integer(),
    n_bad_optional_market_price = integer()
  )
}

nav_available <- FALSE
nav_panel <- data.table()
nav_coverage <- empty_nav_coverage_dt()
nav_input_quality <- empty_nav_input_quality_dt()
nav_highconf_good <- 0L
nav_highconf_btc_good <- 0L
nav_highconf_eth_good <- 0L

try({
  nav_raw <- fread(nav_file)
  if (nrow(nav_raw)) {
    stopifnot(all(nav_input_fields %in% names(nav_raw)))

    nav_raw[, original_row := .I]
    nav_raw[, date := as.Date(date)]
    nav_raw[, symbol := toupper(trimws(as.character(ticker)))]
    if (use_issuer_ratios) {
      nav_raw[, signed_premium_bps := suppressWarnings(as.numeric(signed_premium_bps))]
      nav_input_quality <- nav_raw[, .(
        n_rows = .N,
        n_bad_date = sum(is.na(date)),
        n_bad_reported_ratio = sum(!is.finite(signed_premium_bps) | signed_premium_bps <= -1e4),
        n_duplicate_symbol_date = .N - uniqueN(paste(symbol, date)),
        n_unknown_tickers = sum(!symbol %in% crypto_manifest[include_main == TRUE, symbol]),
        n_missing_source_file = sum(is.na(source_file) | !nzchar(trimws(source_file)))
      )]
      if (any(unlist(nav_input_quality)[-1L] > 0L)) {
        stop("Invalid, duplicated, or undocumented issuer NAV ratios in ", nav_file)
      }
      nav_panel <- build_issuer_ratio_panel(panel, nav_raw)
    } else {
      nav_raw[, nav := suppressWarnings(as.numeric(nav))]

      if ("market_price" %in% names(nav_raw)) {
        if (!"price_source" %in% names(nav_raw)) {
          stop("NAV input with market_price must record price_source for that price.")
        }
        price_text <- trimws(as.character(nav_raw$market_price))
        nav_raw[, `:=`(market_price = suppressWarnings(as.numeric(price_text)),
          price_source = trimws(as.character(price_source)))]
        if (any(!is.na(price_text) & nzchar(price_text) & is.na(nav_raw$market_price))) {
          stop("NAV input contains a nonnumeric optional market_price.")
        }
      } else {
        nav_raw[, `:=`(market_price = NA_real_, price_source = "")]
      }

      nav_input_quality <- nav_raw[, .(
        n_rows = .N,
        n_bad_date = sum(is.na(date)),
        n_bad_nav = sum(!is.finite(nav) | nav <= 0),
        n_duplicate_symbol_date = .N - uniqueN(paste(symbol, date)),
        n_unknown_tickers = sum(!symbol %in% crypto_manifest[include_main == TRUE, symbol]),
        n_bad_optional_market_price = sum(
          !is.na(market_price) & (!is.finite(market_price) | market_price <= 0 |
            is.na(price_source) | !nzchar(trimws(price_source)))
        )
      )]

      if (nav_input_quality$n_duplicate_symbol_date > 0L) {
        dup_nav <- nav_raw[
          duplicated(nav_raw, by = c("symbol", "date")) |
          duplicated(nav_raw, by = c("symbol", "date"), fromLast = TRUE)
        ]
        write_csv_safe(dup_nav, file.path(DIR$csv, "nav_duplicate_rows.csv"))
        stop(
          "Duplicate NAV ticker-date rows detected. Inspect ",
          file.path(DIR$csv, "nav_duplicate_rows.csv"), "."
        )
      }

      if (nav_input_quality$n_bad_optional_market_price > 0L) {
        stop("Nonpositive or undocumented market_price in NAV input.")
      }

      nav_raw <- nav_raw[
        !is.na(date) & is.finite(nav) & nav > 0 &
        symbol %in% crypto_manifest[include_main == TRUE, symbol]
      ]

      nav_panel <- build_nav_panel(panel, nav_raw)
    }

    if (!nrow(nav_panel)) stop("No common symbol-date rows between the NAV and analysis panels.")
    nav_coverage <- nav_panel[, {
      impl <- unique(in_kind_effective_date)
      impl <- impl[!is.na(impl)]
      impl_date <- if (length(impl)) impl[1L] else as.Date(NA)

      n_pre_impl <- if (!is.na(impl_date)) sum(date < impl_date, na.rm = TRUE) else 0L
      n_post_impl <- if (!is.na(impl_date)) sum(date >= impl_date, na.rm = TRUE) else 0L

      .(
        asset = asset[1L],
        high_conf = high_conf_implementation[1L],
        implementation_date = impl_date,
        n_nav = .N,
        first_nav = min(date),
        last_nav = max(date),
        n_pre_reg = sum(date < CFG$REG_DATE),
        n_post_reg = sum(date >= CFG$REG_DATE),
        n_pre_impl = n_pre_impl,
        n_post_impl = n_post_impl,
        implementation_coverage_ok =
          high_conf_implementation[1L] &&
          !is.na(impl_date) &&
          n_pre_impl >= CFG$NAV_MIN_PRE_IMPL_DAYS &&
          n_post_impl >= CFG$NAV_MIN_POST_IMPL_DAYS
      )
    }, by = symbol]

    nav_highconf_good <- nav_coverage[implementation_coverage_ok == TRUE, uniqueN(symbol)]
    nav_highconf_btc_good <- nav_coverage[
      implementation_coverage_ok == TRUE & asset == "BTC", uniqueN(symbol)
    ]
    nav_highconf_eth_good <- nav_coverage[
      implementation_coverage_ok == TRUE & asset == "ETH", uniqueN(symbol)
    ]

    nav_available <-
      !any(nav_panel$nav_basis_flag) &&
      nrow(nav_panel) >= CFG$NAV_MIN_TOTAL_ROWS &&
      uniqueN(nav_panel$symbol) >= CFG$NAV_MIN_FUNDS &&
      uniqueN(nav_panel[asset == "BTC", symbol]) >= CFG$NAV_MIN_FUNDS_ASSET &&
      uniqueN(nav_panel[asset == "ETH", symbol]) >= CFG$NAV_MIN_FUNDS_ASSET &&
      nav_highconf_good >= CFG$NAV_MIN_HIGHCONF &&
      nav_highconf_btc_good >= CFG$NAV_MIN_HIGHCONF_ASSET &&
      nav_highconf_eth_good >= CFG$NAV_MIN_HIGHCONF_ASSET
  }
}, silent = FALSE)

if (nrow(nav_panel)) {
  write_csv_safe(nav_panel[, .(
    n_rows = .N, first_date = min(date), last_date = max(date),
    n_price_nav_ratio_outside_half_to_two = sum(nav_basis_flag),
    n_consecutive_tracking = sum(is.finite(tracking_gap_nav))
  ), by = .(symbol, nav_price_basis)], file.path(DIR$csv, "nav_price_basis_audit.csv"))
}

write_csv_safe(nav_coverage, file.path(DIR$csv, "nav_coverage_audit.csv"))
write_csv_safe(nav_input_quality, file.path(DIR$csv, "nav_input_quality.csv"))

nav_input_manifest <- data.table(
  input = if (use_issuer_ratios) "nav/nav_daily.csv" else "data_external/nav_history.csv",
  input_type = CFG$NAV_INPUT_MODE,
  present = file.exists(nav_file),
  bytes = if (file.exists(nav_file)) file.info(nav_file)$size else NA_real_,
  sha256 = if (file.exists(nav_file)) sha256_file(nav_file) else NA_character_
)
write_csv_safe(nav_input_manifest, file.path(DIR$csv, "external_input_manifest.csv"))

if (CFG$REQUIRE_NAV && !nav_available) {
  stop(
    "REQUIRE_NAV=true but NAV coverage is insufficient. Requirements: total rows >= ",
    CFG$NAV_MIN_TOTAL_ROWS, "; funds >= ", CFG$NAV_MIN_FUNDS,
    "; >= ", CFG$NAV_MIN_FUNDS_ASSET, " funds per BTC/ETH; >= ",
    CFG$NAV_MIN_HIGHCONF, " high-confidence implementation funds overall, including >= ",
    CFG$NAV_MIN_HIGHCONF_ASSET, " BTC and >= ", CFG$NAV_MIN_HIGHCONF_ASSET,
    " ETH high-confidence funds with >= ", CFG$NAV_MIN_PRE_IMPL_DAYS,
    " pre- and >= ", CFG$NAV_MIN_POST_IMPL_DAYS,
    " post-implementation NAV days. Inspect nav_coverage_audit.csv."
  )
}

if (nav_available) {
  write_csv_safe(nav_panel, file.path(DIR$csv, "nav_analysis_panel.csv"))
} else if (CFG$PUBLICATION_MODE) {
  stop(
    "PUBLICATION_MODE=true requires publication-grade daily NAV coverage. ",
    "Inspect ", nav_file, " and nav_coverage_audit.csv."
  )
}

# ------------------------------------------------------------------------------
# 09. DESCRIPTIVE TABLES
# ------------------------------------------------------------------------------

primary_outcome <- "ar_spread_5_bps"
secondary_outcomes <- c("log_amihud", "cs_spread_5_bps", "log_dollar_volume")
analysis_outcomes <- c(primary_outcome, secondary_outcomes)
summarize_revision_outcomes <- function(panel, outcomes) {
  rbindlist(lapply(outcomes, function(y) {
    panel[, {
      outcome_values <- get(y)
      valid <- is.finite(outcome_values)
      values <- outcome_values[valid]
      percentiles <- if (length(values)) quantile(values, c(.05, .25, .75, .95), names = FALSE) else rep(NA_real_, 4L)
      .(outcome = y, n_fund_days = sum(valid), n_funds = uniqueN(symbol[valid]),
        n_missing = sum(!valid), mean = if (length(values)) mean(values) else NA_real_,
        median = median(values), sd = sd(values),
        p05 = percentiles[1L], p25 = percentiles[2L],
        p75 = percentiles[3L], p95 = percentiles[4L])
    }, by = .(cohort, post_reg)]
  }))
}

summarize_spread_truncation <- function(panel) {
  panel[, .(
    ar_pair_n = sum(is.finite(ar_moment)), ar_pair_negative_share = mean(ar_moment < 0, na.rm = TRUE),
    ar_5_n = sum(is.finite(ar_moment_5)), ar_5_negative_share = mean(ar_moment_5 < 0, na.rm = TRUE),
    ar_5_zero_share = mean(ar_spread_5_bps == 0, na.rm = TRUE),
    cs_pair_n = sum(is.finite(cs_alpha_raw)), cs_pair_negative_share = mean(cs_alpha_raw < 0, na.rm = TRUE),
    cs_5_n = sum(is.finite(cs_spread_5_bps)), cs_5_zero_share = mean(cs_spread_5_bps == 0, na.rm = TRUE),
    cs_5_any_clipped_share = mean(cs_clipped_share_5 > 0, na.rm = TRUE)
  ), by = .(cohort, post_reg)]
}

compare_window_aggregation <- function(panel) {
  regular <- copy(panel)
  setorder(regular, symbol, trade_index)
  regular[, six_consecutive_sessions := trade_index - shift(trade_index, 5L) == 5L, by = symbol]
  same_regime <- regular[six_consecutive_sessions == TRUE &
                          (rel_trade_day < 0L | rel_trade_day >= 5L)]
  specifications <- list(
    five_day_within_regime = same_regime,
    five_day_nonoverlap = same_regime[rel_trade_day %% 6L == 5L]
  )
  rbindlist(lapply(names(specifications), function(nm) {
    rbindlist(lapply(c("ar_spread_5_bps", "cs_spread_5_bps"), function(y) {
      result <- model_tidy(fit_fe(specifications[[nm]], y, "treated_post"), paste(nm, y, sep = "_"))
      if (nrow(result)) result[, `:=`(outcome = y, aggregation = nm)]
      result
    }), fill = TRUE)
  }), fill = TRUE)
}


review_description <- summarize_revision_outcomes(panel, analysis_outcomes)
write_csv_safe(review_description, file.path(DIR$csv, "review_outcome_distribution.csv"))

spread_truncation <- summarize_spread_truncation(panel)
write_csv_safe(spread_truncation, file.path(DIR$csv, "review_spread_truncation.csv"))

summary_prepost <- panel[, .(
  n = .N,
  n_funds = uniqueN(symbol),
  mean_ar5_bps = mean(ar_spread_5_bps, na.rm = TRUE),
  median_ar5_bps = median(ar_spread_5_bps, na.rm = TRUE),
  mean_cs5_bps = mean(cs_spread_5_bps, na.rm = TRUE),
  mean_log_amihud = mean(log_amihud, na.rm = TRUE),
  mean_log_dollar_volume = mean(log_dollar_volume, na.rm = TRUE),
  mean_parkinson = mean(parkinson_var, na.rm = TRUE),
  mean_abs_ret = mean(abs_ret, na.rm = TRUE)
), by = .(cohort, asset, post_reg)]

write_csv_safe(summary_prepost, file.path(DIR$csv, "table2_pre_post_summary.csv"))

# Monthly liquidity panel for descriptive/robustness use.
panel[, month := as.Date(format(date, "%Y-%m-01"))]
monthly_panel <- panel[, .(
  ar_spread_month_bps = 1e4 * sqrt(pmax(mean(ar_moment, na.rm = TRUE), 0)),
  cs_spread_month_bps = mean(cs_spread_pair_bps, na.rm = TRUE),
  amihud_month = median(amihud_million, na.rm = TRUE),
  log_dv_month = mean(log_dollar_volume, na.rm = TRUE),
  ret_month = sum(ret, na.rm = TRUE),
  n_days = .N
), by = .(symbol, cohort, asset, month, legacy_conversion, mini_spinoff)]

write_csv_safe(monthly_panel, file.path(DIR$csv, "monthly_liquidity_panel.csv"))

# ------------------------------------------------------------------------------
# 10. BASELINE DIFFERENCE-IN-DIFFERENCES
# ------------------------------------------------------------------------------
# Identification:
#   Y_it = alpha_i + delta_t + beta*(Crypto_i x Post_t) + error_it
#
# With fund FE and date FE, Crypto_i and Post_t main effects are absorbed.
# Inference uses two-way fund/date clustered standard errors.

baseline_models <- list()
baseline_results <- list()

for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  baseline_models[[y]] <- m
  baseline_results[[y]] <- model_tidy(m, paste0("baseline_", y))
}

baseline_results_dt <- rbindlist(baseline_results, fill = TRUE)
if (nrow(baseline_results_dt)) {
  baseline_results_dt[, endpoint_family := fifelse(
    model == paste0("baseline_", primary_outcome), "primary", "secondary"
  )]
  baseline_results_dt[, p_holm_secondary := NA_real_]
  idx_secondary <- which(
    baseline_results_dt$term == "treated_post" &
      baseline_results_dt$endpoint_family == "secondary"
  )
  if (length(idx_secondary)) {
    baseline_results_dt$p_holm_secondary[idx_secondary] <- p.adjust(
      baseline_results_dt$p_value[idx_secondary], method = "holm"
    )
  }
}
write_csv_safe(
  baseline_results_dt,
  file.path(DIR$csv, "table3_baseline_did.csv")
)
saveRDS(baseline_models, file.path(DIR$rds, "models_baseline.rds"))
save_fixest_tex(
  baseline_models,
  file.path(DIR$tex, "table3_baseline_did.tex"),
  title = "Descriptive common-date comparison of market-quality measures"
)

# Few-cluster robustness: wild cluster bootstrap at the fund level while retaining
# two-way clustering structure in the bootstrap score calculation.
wild_boot_results <- rbindlist(lapply(names(baseline_models), function(y) {
  wild_boot_tidy(
    baseline_models[[y]],
    param = "treated_post",
    model_name = paste0("baseline_", y)
  )
}), fill = TRUE)
write_csv_safe(wild_boot_results, file.path(DIR$csv, "table3b_wild_cluster_bootstrap.csv"))
write_dt_tex(
  wild_boot_results,
  file.path(DIR$tex, "table3b_wild_cluster_bootstrap.tex"),
  caption = "Wild-cluster bootstrap uncertainty for common-date differences"
)

# ------------------------------------------------------------------------------
# 11. COMMON-DATE DYNAMIC EVENT STUDY
# ------------------------------------------------------------------------------

panel[, calendar_fund_age_days := pmax(as.numeric(date - launch_date), 0)]
panel[, log_calendar_fund_age := log1p(calendar_fund_age_days)]
panel[, crypto_log_fund_age := crypto_etp * log_calendar_fund_age]
panel[, centered_time := trade_index - reg_index]
panel[, crypto_linear_time := crypto_etp * centered_time]
panel[, event_week := floor(rel_trade_day / CFG$EVENT_BIN_DAYS)]

event_min_bin <- floor(-CFG$EVENT_WINDOW_DAYS / CFG$EVENT_BIN_DAYS)
event_max_bin <- floor(CFG$EVENT_WINDOW_DAYS / CFG$EVENT_BIN_DAYS)

event_panel <- panel[
  rel_trade_day >= -CFG$EVENT_WINDOW_DAYS &
    rel_trade_day <= CFG$EVENT_WINDOW_DAYS
]

event_models <- list()
event_results <- list()

for (y in analysis_outcomes) {
  m <- fit_fe(
    event_panel,
    outcome = y,
    rhs = "i(event_week, crypto_etp, ref = -1)",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  event_models[[y]] <- m
  tmp <- model_tidy(m, paste0("event_", y))
  if (nrow(tmp)) {
    tmp[, event_week := suppressWarnings(as.integer(
      sub(".*event_week::(-?[0-9]+).*", "\\1", term)
    ))]
    tmp <- tmp[is.finite(event_week)]
  }
  event_results[[y]] <- tmp
}

event_results_dt <- rbindlist(event_results, fill = TRUE)
write_csv_safe(
  event_results_dt,
  file.path(DIR$csv, "table4_dynamic_event_study.csv")
)
saveRDS(event_models, file.path(DIR$rds, "models_event_study.rds"))

# Formal joint pre-trend test: all identified pre-event coefficients excluding the
# reference period (-1) are jointly tested against zero.
pretrend_tests <- rbindlist(lapply(names(event_models), function(y) {
  mm <- event_models[[y]]
  if (is.null(mm)) return(data.table())
  cn <- names(coef(mm))
  pre_terms <- cn[grepl("event_week::-", cn, fixed = TRUE)]
  pre_week <- suppressWarnings(as.integer(sub(".*event_week::(-?[0-9]+).*", "\\1", pre_terms)))
  pre_terms <- pre_terms[is.finite(pre_week) & pre_week <= -2L]
  out <- joint_wald_zero(mm, pre_terms, label = paste0("pretrend_", y))
  out[, outcome := y]
  out
}), fill = TRUE)
write_csv_safe(pretrend_tests, file.path(DIR$csv, "table4b_joint_pretrend_tests.csv"))
economic_pretrend <- event_results_dt[event_week <= -2L, .(
  n_bins = .N, mean_pre = mean(estimate), mean_abs_pre = mean(abs(estimate)),
  rms_pre = sqrt(mean(estimate^2)), min_pre = min(estimate), max_pre = max(estimate)
), by = model]
write_csv_safe(economic_pretrend, file.path(DIR$csv, "review_pretrend_magnitudes.csv"))
write_dt_tex(
  pretrend_tests,
  file.path(DIR$tex, "table4b_joint_pretrend_tests.tex"),
  caption = "Joint tests of pre-treatment event-study coefficients"
)

# Plot primary event-study outcome.
event_plot_dt <- event_results_dt[model == "event_ar_spread_5_bps"]
if (nrow(event_plot_dt)) {
  p_event <- ggplot(
    event_plot_dt,
    aes(x = event_week * CFG$EVENT_BIN_DAYS, y = estimate)
  ) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_vline(xintercept = 0, linetype = 3) +
    geom_errorbar(
      aes(ymin = conf_low, ymax = conf_high),
      width = 1.5
    ) +
    geom_point() +
    labs(
      title = "Dynamic spread differences around the July 2025 in-kind regulatory transition",
      subtitle = "Common-date comparison: crypto ETPs relative to commodity-ETP controls; fund and date fixed effects",
      x = "Trading days relative to SEC regulatory date (5-day bins)",
      y = "Abdi-Ranaldo spread difference (basis points)"
    ) +
    theme_minimal(base_size = 11)

  ggsave(
    file.path(DIR$figs, "figure3_event_study_ar_spread.png"),
    p_event,
    width = 8.5, height = 5.2, dpi = 320
  )
}

# ------------------------------------------------------------------------------
# 12. BTC vs ETH HETEROGENEITY
# ------------------------------------------------------------------------------

asset_models <- list()
asset_results <- list()

for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "post_btc + post_eth",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  asset_models[[y]] <- m
  asset_results[[y]] <- model_tidy(m, paste0("btc_eth_", y))
}

asset_results_dt <- rbindlist(asset_results, fill = TRUE)
asset_equality <- rbindlist(lapply(analysis_outcomes, function(y) {
  # Reparameterizing the original model yields the Ether-minus-Bitcoin contrast.
  model <- fit_fe(panel, y, "treated_post + post_eth")
  result <- model_tidy(model, paste0("eth_minus_btc_", y))
  if (nrow(result)) result <- result[term == "post_eth"]
  result
}), fill = TRUE)
if (nrow(asset_equality)) {
  asset_equality[, p_holm := p.adjust(p_value, method = "holm", n = length(analysis_outcomes))]
}
write_csv_safe(asset_equality, file.path(DIR$csv, "review_bitcoin_ether_equality.csv"))
write_csv_safe(
  asset_results_dt,
  file.path(DIR$csv, "table5_btc_eth_heterogeneity.csv")
)
saveRDS(asset_models, file.path(DIR$rds, "models_btc_eth.rds"))
save_fixest_tex(
  asset_models,
  file.path(DIR$tex, "table5_btc_eth_heterogeneity.tex"),
  title = "Bitcoin versus Ether heterogeneity"
)

# ------------------------------------------------------------------------------
# 13. FUND-TYPE HETEROGENEITY: LEGACY / MINI / NEW + SIZE
# ------------------------------------------------------------------------------

type_models <- list()
size_models <- list()
type_results <- list()
size_results <- list()

for (y in analysis_outcomes) {
  mt <- fit_fe(
    panel,
    outcome = y,
    rhs = "post_new + post_legacy + post_mini",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  ms <- fit_fe(
    panel,
    outcome = y,
    rhs = "post_large + post_small",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )

  type_models[[y]] <- mt
  size_models[[y]] <- ms
  type_results[[y]] <- model_tidy(mt, paste0("type_", y))
  size_results[[y]] <- model_tidy(ms, paste0("size_", y))
}

write_csv_safe(
  rbindlist(type_results, fill = TRUE),
  file.path(DIR$csv, "table6_fund_type_heterogeneity.csv")
)
write_csv_safe(
  rbindlist(size_results, fill = TRUE),
  file.path(DIR$csv, "table7_size_heterogeneity.csv")
)
save_fixest_tex(type_models, file.path(DIR$tex, "table6_fund_type_heterogeneity.tex"), title = "Fund-type heterogeneity")
save_fixest_tex(size_models, file.path(DIR$tex, "table7_size_heterogeneity.tex"), title = "Pre-reform size heterogeneity")

# ------------------------------------------------------------------------------
# 14. STRESS-STATE INTERACTION
# ------------------------------------------------------------------------------
# Date FE absorbs the common stress level. We estimate whether the crypto-control
# differential during stress changed after the reform.

stress_models <- list()
stress_results <- list()

for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post + treated_stress + treated_post_stress",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  stress_models[[y]] <- m
  stress_results[[y]] <- model_tidy(m, paste0("stress_", y))
}

stress_results_dt <- rbindlist(stress_results, fill = TRUE)
write_csv_safe(
  stress_results_dt,
  file.path(DIR$csv, "table8_stress_interactions.csv")
)
save_fixest_tex(
  stress_models,
  file.path(DIR$tex, "table8_stress_interactions.tex"),
  title = "Global-stress heterogeneity"
)

# Crypto-specific stress interaction using strictly lagged, past-only BTC/ETH states.
under_stress_models <- list()
under_stress_results <- list()
for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post + treated_under_stress + treated_post_under_stress",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  under_stress_models[[y]] <- m
  under_stress_results[[y]] <- model_tidy(m, paste0("under_stress_", y))
}
under_stress_results_dt <- rbindlist(under_stress_results, fill = TRUE)
write_csv_safe(
  under_stress_results_dt,
  file.path(DIR$csv, "table8b_crypto_specific_stress.csv")
)

# Underlying-market confounding robustness: absorb strictly lagged BTC/ETH return and
# absolute-return conditions in addition to common date fixed effects.
underlying_adjusted_models <- list()
underlying_adjusted_results <- list()
for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post + under_ret_exposure + under_abs_exposure",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  underlying_adjusted_models[[y]] <- m
  underlying_adjusted_results[[y]] <- model_tidy(m, paste0("underlying_adjusted_", y))
}
underlying_adjusted_dt <- rbindlist(underlying_adjusted_results, fill = TRUE)
write_csv_safe(
  underlying_adjusted_dt,
  file.path(DIR$csv, "table8c_underlying_adjusted_did.csv")
)
save_fixest_tex(
  underlying_adjusted_models,
  file.path(DIR$tex, "table8c_underlying_adjusted_did.tex"),
  title = "Difference-in-differences adjusted for crypto-specific underlying conditions"
)

# Young-fund maturation / differential trend robustness.
fund_age_models <- list()
fund_age_results <- list()
for (y in analysis_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post + crypto_log_fund_age + crypto_linear_time",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  fund_age_models[[y]] <- m
  fund_age_results[[y]] <- model_tidy(m, paste0("fund_age_", y))
}
fund_age_results_dt <- rbindlist(fund_age_results, fill = TRUE)
write_csv_safe(
  fund_age_results_dt,
  file.path(DIR$csv, "table8d_fund_age_trend_robustness.csv")
)

# ------------------------------------------------------------------------------
# 15. FUND-SPECIFIC HIGH-CONFIDENCE IMPLEMENTATION ROBUSTNESS
# ------------------------------------------------------------------------------
# This specification intentionally excludes unknown/medium-confidence dates.
# The panel contrasts staggered fund documents, including registration for
# all six July funds. Operational dates remain unobserved.

impl_panel <- panel[
  cohort == "CRYPTO" &
    high_conf_implementation == TRUE &
    !is.na(in_kind_effective_date)
]

impl_models <- list()
impl_results <- list()

if (uniqueN(impl_panel$symbol) >= 4L &&
    uniqueN(impl_panel$in_kind_effective_date) >= 2L) {

  for (y in analysis_outcomes) {
    m <- fit_fe(
      impl_panel,
      outcome = y,
      rhs = "active_inkind",
      fe = "symbol + date",
      cluster = "~symbol + date"
    )
    impl_models[[y]] <- m
    impl_results[[y]] <- model_tidy(m, paste0("fund_specific_", y))
  }

  write_csv_safe(
    rbindlist(impl_results, fill = TRUE),
    file.path(DIR$csv, "table9_fund_specific_implementation.csv")
  )
  saveRDS(impl_models, file.path(DIR$rds, "models_fund_specific.rds"))
  impl_boot <- rbindlist(lapply(names(impl_models), function(y) {
    rbindlist(lapply(list(c("symbol", "date"), "symbol"), function(clusters) {
      result <- wild_boot_tidy(impl_models[[y]], "active_inkind",
                              paste0("fund_specific_", y), cluster_vars = clusters)
      result[, variance_clusters := paste(clusters, collapse = "+")]
      result
    }))
  }), fill = TRUE)
  write_csv_safe(impl_boot, file.path(DIR$csv, "review_operational_wild_bootstrap.csv"))
} else {
  warning("Fund-specific implementation robustness skipped: insufficient staggered verified dates.")
}

# Sun-Abraham staggered-adoption robustness using high-confidence adopters plus
# commodity ETPs as never-treated controls (cohort 0 lies outside trading periods).
sa_panel <- panel[cohort == "CONTROL" | high_conf_implementation == TRUE]
sa_panel[, sa_cohort := 0L]
for (ss in unique(sa_panel[high_conf_implementation == TRUE, symbol])) {
  dd <- unique(sa_panel[symbol == ss, in_kind_effective_date])
  if (length(dd) && !is.na(dd[1L])) {
    td <- nearest_trading_date(dd[1L], trading_dates)
    ci <- match(td, trading_dates)
    if (is.finite(ci)) sa_panel[symbol == ss, sa_cohort := as.integer(ci)]
  }
}

sa_models <- list()
sa_att_results <- list()
sa_period_results <- list()
if (uniqueN(sa_panel[sa_cohort > 0L, sa_cohort]) >= 2L && uniqueN(sa_panel[sa_cohort == 0L, symbol]) >= 2L) {
  for (y in analysis_outcomes) {
    f_sa <- as.formula(paste0(y, " ~ sunab(sa_cohort, trade_index, ref.p = -1) | symbol + date"))
    m <- try(
      with_vcov_psd_audit(
        fixest::feols(
          f_sa,
          data = sa_panel,
          cluster = ~symbol + date,
          data.save = TRUE,
          warn = FALSE,
          notes = FALSE
        ),
        model_name = paste0("sunab_", y),
        context = "feols"
      ),
      silent = TRUE
    )
    if (inherits(m, "try-error")) next
    sa_models[[y]] <- m
    sample_sa <- fixest::fixest_data(m, sample = "estimation")
    count_sa <- data.table(n_obs = stats::nobs(m), n_funds = uniqueN(sample_sa$symbol),
                           n_dates = uniqueN(sample_sa$date))
    att <- try(stats::aggregate(m, "att"), silent = TRUE)
    if (!inherits(att, "try-error")) {
      aa <- as.data.table(att, keep.rownames = "term")
      setnames(aa, old = names(aa), new = make.names(names(aa), unique = TRUE))
      aa[, outcome := y]
      sa_att_results[[y]] <- cbind(aa, count_sa)
    }
    per <- try(stats::aggregate(m, "period"), silent = TRUE)
    if (!inherits(per, "try-error")) {
      pp <- as.data.table(per, keep.rownames = "term")
      setnames(pp, old = names(pp), new = make.names(names(pp), unique = TRUE))
      pp[, outcome := y]
      sa_period_results[[y]] <- cbind(pp, count_sa)
    }
  }
}
sa_att_dt <- rbindlist(sa_att_results, fill = TRUE)
sa_period_dt <- rbindlist(sa_period_results, fill = TRUE)
write_csv_safe(sa_att_dt, file.path(DIR$csv, "table9b_sunab_att.csv"))
write_csv_safe(sa_period_dt, file.path(DIR$csv, "table9c_sunab_dynamic.csv"))
saveRDS(sa_models, file.path(DIR$rds, "models_sunab.rds"))

revision_cohort_data <- copy(panel[cohort == "CRYPTO"])
if (nrow(nav_panel)) {
  # A source-bounded NAV pilot may be informative before full publication coverage.
  revision_cohort_data[nav_panel[nav_basis_flag == FALSE], on = .(symbol, date),
                       abs_premium_bps := i.abs_premium_bps]
}
cohort_outcomes <- intersect(c("abs_premium_bps", analysis_outcomes), names(revision_cohort_data))
cohort_comparison <- operational_event_comparison(revision_cohort_data, cohort_outcomes,
                                                   trading_dates, CFG$OP_EVENT_WINDOW_DAYS)
write_csv_safe(cohort_comparison$event_time, file.path(DIR$csv, "review_operational_event_time.csv"))
write_csv_safe(cohort_comparison$support, file.path(DIR$csv, "review_operational_support.csv"))

cohort_sponsors <- unique(revision_cohort_data[high_conf_implementation == TRUE, sponsor])
cohort_sponsor_sensitivity <- rbindlist(lapply(sort(cohort_sponsors), function(omitted) {
  result <- operational_event_comparison(revision_cohort_data[sponsor != omitted], cohort_outcomes,
                                         trading_dates, CFG$OP_EVENT_WINDOW_DAYS)$support
  if (nrow(result)) result[, omitted_sponsor := omitted]
  result
}), fill = TRUE)
write_csv_safe(cohort_sponsor_sensitivity, file.path(DIR$csv, "review_operational_omit_sponsor.csv"))

# ------------------------------------------------------------------------------
# 16. MATCHED COMMODITY-ETP CONTROLS
# ------------------------------------------------------------------------------

match_features <- panel[
  date >= CFG$MATCH_PRE_START & date <= CFG$MATCH_PRE_END,
  .(
    mean_log_dv = mean(log_dollar_volume, na.rm = TRUE),
    mean_ar20 = mean(ar_spread_20_bps, na.rm = TRUE),
    mean_park = mean(parkinson_var, na.rm = TRUE),
    mean_abs_ret = mean(abs_ret, na.rm = TRUE)
  ),
  by = .(symbol, cohort, asset)
]

match_cols <- c("mean_log_dv","mean_ar20","mean_park","mean_abs_ret")
for (v in match_cols) {
  mu <- mean(match_features[[v]], na.rm = TRUE)
  sdv <- sd(match_features[[v]], na.rm = TRUE)
  if (!is.finite(sdv) || sdv <= 0) sdv <- 1
  match_features[, paste0(v, "_z") := (get(v) - mu) / sdv]
}
zcols <- paste0(match_cols, "_z")

treated_syms <- match_features[cohort == "CRYPTO", symbol]
control_syms <- match_features[cohort == "CONTROL", symbol]

match_map <- rbindlist(lapply(treated_syms, function(ts) {
  tr <- match_features[symbol == ts]
  if (!nrow(tr)) return(NULL)

  cc <- copy(match_features[symbol %in% control_syms])
  for (z in zcols) {
    cc[, paste0("d_", z) := (get(z) - tr[[z]][1L])^2]
  }
  dcols <- paste0("d_", zcols)
  cc[, distance := sqrt(rowSums(.SD, na.rm = FALSE)), .SDcols = dcols]
  cc <- cc[is.finite(distance)][order(distance)]

  if (!nrow(cc)) return(NULL)
  cc <- head(cc, CFG$MATCH_K)

  data.table(
    pair_id = paste0(ts, "__", cc$symbol),
    treated_symbol = ts,
    control_symbol = cc$symbol,
    distance = cc$distance
  )
}), fill = TRUE)

# Feature-wise common support based on the observed pre-reform control range.
control_bounds <- rbindlist(lapply(match_cols, function(v) {
  data.table(
    variable = v,
    lo = min(match_features[cohort == "CONTROL", get(v)], na.rm = TRUE),
    hi = max(match_features[cohort == "CONTROL", get(v)], na.rm = TRUE)
  )
}))
support_flags <- match_features[cohort == "CRYPTO", .(treated_symbol = symbol)]
support_flags[, common_support := TRUE]
for (v in match_cols) {
  lo <- control_bounds[variable == v, lo]
  hi <- control_bounds[variable == v, hi]
  vals <- match_features[match(support_flags$treated_symbol, symbol), get(v)]
  support_flags[, common_support := common_support & is.finite(vals) & vals >= lo & vals <= hi]
}
match_map <- merge(match_map, support_flags, by = "treated_symbol", all.x = TRUE)
write_csv_safe(match_map, file.path(DIR$csv, "control_match_map.csv"))
write_csv_safe(control_bounds, file.path(DIR$csv, "matching_common_support_bounds.csv"))

# Standardized balance before and after nearest-neighbor matching.
balance_unmatched <- rbindlist(lapply(match_cols, function(v) {
  data.table(
    variable = v,
    stage = "unmatched",
    smd = smd_value(
      match_features[cohort == "CRYPTO", get(v)],
      match_features[cohort == "CONTROL", get(v)]
    )
  )
}))

pair_features <- copy(match_map[common_support == TRUE])

# Explicitly audit reuse because the small commodity-control pool can cause the
# same control to serve multiple treated ETPs. Balance is computed on the exact
# estimation sample only.
if (nrow(pair_features)) {
  pair_features[, treated_match_count := .N, by = treated_symbol]
  pair_features[, control_reuse_count := .N, by = control_symbol]

  reuse_by_control <- unique(pair_features[, .(control_symbol, control_reuse_count)])
  reuse_by_treated <- unique(pair_features[, .(treated_symbol, treated_match_count)])

  match_map <- merge(match_map, reuse_by_control, by = "control_symbol", all.x = TRUE)
  match_map <- merge(match_map, reuse_by_treated, by = "treated_symbol", all.x = TRUE)
  match_map[is.na(control_reuse_count), control_reuse_count := 0L]
  match_map[is.na(treated_match_count), treated_match_count := 0L]
  write_csv_safe(match_map, file.path(DIR$csv, "control_match_map.csv"))
  write_csv_safe(reuse_by_control, file.path(DIR$csv, "matching_control_reuse_audit.csv"))
}

for (v in match_cols) {
  tv <- setNames(match_features[, .(symbol, value = get(v))], c("treated_symbol", paste0(v, "_treated")))
  cv <- setNames(match_features[, .(symbol, value = get(v))], c("control_symbol", paste0(v, "_control")))
  pair_features <- merge(pair_features, tv, by = "treated_symbol", all.x = TRUE)
  pair_features <- merge(pair_features, cv, by = "control_symbol", all.x = TRUE)
}
balance_matched <- rbindlist(lapply(match_cols, function(v) {
  data.table(
    variable = v,
    stage = "matched",
    smd = smd_value(pair_features[[paste0(v, "_treated")]], pair_features[[paste0(v, "_control")]])
  )
}))
matching_balance <- rbind(balance_unmatched, balance_matched)
write_csv_safe(matching_balance, file.path(DIR$csv, "matching_balance_smd.csv"))
write_dt_tex(
  matching_balance,
  file.path(DIR$tex, "matching_balance_smd.tex"),
  caption = "Matching balance diagnostics"
)

build_matched_stack <- function(base_panel, mmap) {
  if (!nrow(mmap)) return(data.table())
  stacks <- vector("list", nrow(mmap))
  for (j in seq_len(nrow(mmap))) {
    mm <- mmap[j]
    dd <- copy(base_panel[symbol %in% c(mm$treated_symbol, mm$control_symbol)])
    dd[, pair_id := mm$pair_id]
    dd[, pair_treated := as.integer(symbol == mm$treated_symbol)]
    dd[, pair_post := pair_treated * post_reg]

    tr_k <- if ("treated_match_count" %in% names(mm) && is.finite(mm$treated_match_count)) {
      max(as.numeric(mm$treated_match_count), 1)
    } else 1
    cr_k <- if ("control_reuse_count" %in% names(mm) && is.finite(mm$control_reuse_count)) {
      max(as.numeric(mm$control_reuse_count), 1)
    } else 1

    # Main stacked matching remains unweighted for comparability. This inverse-
    # reuse weight is used in an explicit robustness model so no heavily reused
    # commodity control can dominate that robustness estimate.
    dd[, match_weight_reuse := fifelse(
      pair_treated == 1L,
      1 / tr_k,
      1 / (tr_k * cr_k)
    )]
    stacks[[j]] <- dd
  }
  rbindlist(stacks, fill = TRUE)
}

matched_stack <- build_matched_stack(panel, match_map[common_support == TRUE])
matched_models <- list()
matched_results <- list()
matched_reuse_models <- list()
matched_reuse_results <- list()

if (nrow(matched_stack)) {
  # Normalize only for numerical stability; relative weighting is unchanged.
  if ("match_weight_reuse" %in% names(matched_stack)) {
    mw <- mean(matched_stack$match_weight_reuse, na.rm = TRUE)
    if (is.finite(mw) && mw > 0) matched_stack[, match_weight_reuse := match_weight_reuse / mw]
  }

  for (y in analysis_outcomes) {
    m <- fit_fe(
      matched_stack,
      outcome = y,
      rhs = "pair_post",
      fe = "pair_id^symbol + pair_id^date",
      cluster = "~symbol + date"
    )
    mr <- fit_fe(
      matched_stack,
      outcome = y,
      rhs = "pair_post",
      fe = "pair_id^symbol + pair_id^date",
      cluster = "~symbol + date",
      weights = ~match_weight_reuse
    )

    matched_models[[y]] <- m
    matched_reuse_models[[y]] <- mr
    matched_results[[y]] <- model_tidy(m, paste0("matched_", y))
    matched_reuse_results[[y]] <- model_tidy(mr, paste0("matched_reuse_weighted_", y))
  }

  write_csv_safe(
    rbindlist(matched_results, fill = TRUE),
    file.path(DIR$csv, "table10_matched_control_did.csv")
  )
  write_csv_safe(
    rbindlist(matched_reuse_results, fill = TRUE),
    file.path(DIR$csv, "table10b_matched_control_reuse_weighted.csv")
  )
  saveRDS(matched_models, file.path(DIR$rds, "models_matched_controls.rds"))
  saveRDS(matched_reuse_models, file.path(DIR$rds, "models_matched_controls_reuse_weighted.rds"))
}

# ------------------------------------------------------------------------------
# 17. WINDOW ROBUSTNESS
# ------------------------------------------------------------------------------

window_grid <- c(40L, 60L, 90L, 120L)
window_results <- list()

for (W in window_grid) {
  dd <- panel[rel_trade_day >= -W & rel_trade_day <= W]
  for (y in analysis_outcomes) {
    m <- fit_fe(
      dd,
      outcome = y,
      rhs = "treated_post",
      fe = "symbol + date",
      cluster = "~symbol + date"
    )
    tt <- model_tidy(m, paste0("window_", W, "_", y))
    tt[, window := W]
    tt[, outcome := y]
    window_results[[length(window_results) + 1L]] <- tt
  }
}

window_results_dt <- rbindlist(window_results, fill = TRUE)
write_csv_safe(
  window_results_dt,
  file.path(DIR$csv, "robustness_event_windows.csv")
)

# ------------------------------------------------------------------------------
# 18. SAMPLE ROBUSTNESS
# ------------------------------------------------------------------------------

sample_specs <- list(
  all_eligible = panel,
  exclude_legacy = panel[!(cohort == "CRYPTO" & legacy_conversion)],
  exclude_mini = panel[!(cohort == "CRYPTO" & mini_spinoff)],
  exclude_legacy_and_mini = panel[
    !(cohort == "CRYPTO" & (legacy_conversion | mini_spinoff))
  ],
  launch_burn_in = panel[
    cohort == "CONTROL" | trading_age > CFG$LAUNCH_BURN_IN
  ]
)

sample_robust_results <- list()

for (nm in names(sample_specs)) {
  dd <- sample_specs[[nm]]
  for (y in analysis_outcomes) {
    m <- fit_fe(
      dd,
      outcome = y,
      rhs = "treated_post",
      fe = "symbol + date",
      cluster = "~symbol + date"
    )
    tt <- model_tidy(m, paste0("sample_", nm, "_", y))
    tt[, sample_spec := nm]
    tt[, outcome := y]
    sample_robust_results[[length(sample_robust_results) + 1L]] <- tt
  }
}

sample_robust_dt <- rbindlist(sample_robust_results, fill = TRUE)
write_csv_safe(
  sample_robust_dt,
  file.path(DIR$csv, "robustness_samples.csv")
)

# ------------------------------------------------------------------------------
# 19. ALTERNATIVE LIQUIDITY OUTCOMES
# ------------------------------------------------------------------------------

alt_outcomes <- c(
  "ar_spread_pair_bps",
  "ar_spread_20_bps",
  "cs_spread_pair_bps",
  "cs_spread_20_bps",
  "amihud_million",
  "hl_range",
  "parkinson_var",
  "garman_klass_var"
)

alt_results <- list()
for (y in alt_outcomes) {
  m <- fit_fe(
    panel,
    outcome = y,
    rhs = "treated_post",
    fe = "symbol + date",
    cluster = "~symbol + date"
  )
  tt <- model_tidy(m, paste0("alt_", y))
  tt[, outcome := y]
  alt_results[[length(alt_results) + 1L]] <- tt
}

alt_results_dt <- rbindlist(alt_results, fill = TRUE)
write_csv_safe(
  alt_results_dt,
  file.path(DIR$csv, "robustness_alternative_liquidity_measures.csv")
)

aggregation_sensitivity <- compare_window_aggregation(panel)
write_csv_safe(aggregation_sensitivity, file.path(DIR$csv, "review_rolling_window_sensitivity.csv"))

# ------------------------------------------------------------------------------
# 20. PLACEBO DATES
# ------------------------------------------------------------------------------

placebo_targets <- as.Date(c(
  "2024-09-03",
  "2024-11-01",
  "2025-01-02",
  "2025-03-03",
  "2025-05-01"
))
placebo_dates <- unique(vapply(
  placebo_targets,
  nearest_trading_date,
  FUN.VALUE = as.Date("1970-01-01"),
  trading_dates = trading_dates
))
placebo_dates <- as.Date(placebo_dates, origin = "1970-01-01")

placebo_results <- list()
placebo_W <- 60L
for (pd_num in as.numeric(placebo_dates)) {
  pd <- as.Date(pd_num, origin = "1970-01-01")
  pidx <- match(pd, trading_dates)
  if (is.na(pidx)) {
    placebo_results[[length(placebo_results) + 1L]] <- data.table(
      model = paste0("placebo_", pd), term = NA_character_, estimate = NA_real_,
      std_error = NA_real_, p_value = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
      placebo_date = pd, status = "date_not_in_trading_calendar"
    )
    next
  }
  placebo_bounds <- strict_placebo_window(trading_dates, pd, CFG$REG_DATE, placebo_W)
  if (is.null(placebo_bounds)) next
  dd <- copy(panel[date >= placebo_bounds$first_date & date <= placebo_bounds$last_date])
  dd[, placebo_post := as.integer(date >= pd)]
  dd[, placebo_treated_post := crypto_etp * placebo_post]
  model_p <- fit_fe(dd, "ar_spread_5_bps", "placebo_treated_post",
                    fe = "symbol + date", cluster = "~symbol + date")
  tt <- model_tidy(model_p, paste0("placebo_", pd))
  if (!nrow(tt)) {
    tt <- data.table(
      model = paste0("placebo_", pd), term = NA_character_, estimate = NA_real_,
      std_error = NA_real_, p_value = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
      status = if (is.null(model_p)) "model_failed" else "no_estimable_coefficient"
    )
  } else {
    tt[, status := "estimated"]
  }
  tt[, `:=`(placebo_date = pd, window_sessions = placebo_bounds$half_width,
            first_date = min(dd$date), last_date = max(dd$date))]
  placebo_results[[length(placebo_results) + 1L]] <- tt
}
placebo_dt <- rbindlist(placebo_results, fill = TRUE)
write_csv_safe(placebo_dt, file.path(DIR$csv, "robustness_placebo_dates.csv"))

# ------------------------------------------------------------------------------
# 21. LIQUIDITY/TRADING CONCENTRATION: HHI + TOP-3 SHARE
# ------------------------------------------------------------------------------

crypto_daily <- panel[
  cohort == "CRYPTO" &
    is.finite(dollar_volume) & dollar_volume > 0,
  .(symbol, asset, date, dollar_volume)
]

crypto_daily[, total_dv := sum(dollar_volume, na.rm = TRUE), by = .(asset, date)]
crypto_daily[, volume_share := dollar_volume / total_dv]

concentration <- crypto_daily[, .(
  n_funds = .N,
  total_dollar_volume = sum(dollar_volume, na.rm = TRUE),
  hhi_volume = sum(volume_share^2, na.rm = TRUE),
  top3_share = sum(sort(volume_share, decreasing = TRUE)[seq_len(min(3L, .N))],
                   na.rm = TRUE)
), by = .(asset, date)]

concentration[, post_reg := as.integer(date >= CFG$REG_DATE)]
write_csv_safe(
  concentration,
  file.path(DIR$csv, "liquidity_concentration_daily.csv")
)

# Formal interrupted-time-series tests for concentration. These are intentionally
# descriptive/quasi-experimental complements rather than the primary DiD estimand.
concentration <- merge(
  concentration,
  underlying[, .(asset, date, under_abs_ret)],
  by = c("asset", "date"),
  all.x = TRUE
)
concentration[, trend := seq_len(.N), by = asset]
concentration[, event_trend0 := trend[which.min(abs(as.numeric(date - CFG$REG_DATE)))], by = asset]
concentration[, post_trend := pmax(trend - event_trend0, 0)]

hhi_its_results <- rbindlist(lapply(unique(concentration$asset), function(a) {
  dd <- concentration[asset == a]
  rbindlist(list(
    lm_hac_tidy(dd, "hhi_volume", "post_reg + trend + post_trend + under_abs_ret", paste0("HHI_", a)),
    lm_hac_tidy(dd, "top3_share", "post_reg + trend + post_trend + under_abs_ret", paste0("Top3_", a))
  ), fill = TRUE)
}), fill = TRUE)
write_csv_safe(hhi_its_results, file.path(DIR$csv, "table_concentration_its_hac.csv"))
write_dt_tex(
  hhi_its_results,
  file.path(DIR$tex, "table_concentration_its_hac.tex"),
  caption = "Interrupted-time-series tests for ETP trading concentration"
)

p_hhi <- ggplot(
  concentration,
  aes(x = date, y = hhi_volume, linetype = asset)
) +
  geom_line() +
  geom_vline(xintercept = CFG$REG_DATE, linetype = 3) +
  labs(
    title = "Trading-volume concentration within U.S. spot crypto ETP cohorts",
    subtitle = "Daily Herfindahl-Hirschman Index; vertical line = 29 July 2025",
    x = NULL,
    y = "Volume-share HHI",
    linetype = "Underlying"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(DIR$figs, "figure5_volume_hhi.png"),
  p_hhi,
  width = 8.5, height = 5.0, dpi = 320
)

# ------------------------------------------------------------------------------
# 22. DESCRIPTIVE LIQUIDITY TRAJECTORIES
# ------------------------------------------------------------------------------

liq_daily <- panel[, .(
  ar5_bps_median = median(ar_spread_5_bps, na.rm = TRUE),
  cs5_bps_median = median(cs_spread_5_bps, na.rm = TRUE),
  log_amihud_median = median(log_amihud, na.rm = TRUE),
  log_dv_median = median(log_dollar_volume, na.rm = TRUE)
), by = .(date, cohort)]

p_liq <- ggplot(
  liq_daily,
  aes(x = date, y = ar5_bps_median, color = cohort, linetype = cohort)
) +
  geom_line(linewidth = 0.48) +
  scale_color_manual(name = "ETP group", values = c(CRYPTO = "#204F79", CONTROL = "#BD481F"),
                     labels = c(CRYPTO = "Crypto ETPs", CONTROL = "Commodity ETPs")) +
  scale_linetype_manual(name = "ETP group", values = c(CRYPTO = "solid", CONTROL = "longdash"),
                        labels = c(CRYPTO = "Crypto ETPs", CONTROL = "Commodity ETPs")) +
  geom_vline(xintercept = CFG$REG_DATE, linetype = 3) +
  labs(
    title = "Daily low-frequency spread proxy around the in-kind transition",
    subtitle = "Median five-day Abdi-Ranaldo low-frequency spread proxy",
    x = NULL,
    y = "Spread proxy (basis points)"
  ) +
  theme_minimal(base_size = 11)

ggsave(
  file.path(DIR$figs, "figure2_liquidity_trajectory.png"),
  p_liq,
  width = 8.5, height = 5.0, dpi = 320
)

# ------------------------------------------------------------------------------
# 23. OPTIONAL NAV/PREMIUM-DISCOUNT ANALYSIS
# ------------------------------------------------------------------------------

nav_results_dt <- data.table()
if (nav_available) {
  nav_impl <- nav_panel[
    high_conf_implementation == TRUE &
      !is.na(in_kind_effective_date)
  ]
  if (uniqueN(nav_impl$symbol) >= 4L &&
      uniqueN(nav_impl$in_kind_effective_date) >= 2L) {

    nav_models <- list(
      abs_premium = fit_fe(
        nav_impl,
        "abs_premium_discount",
        "active_inkind",
        fe = "symbol + date",
        cluster = "~symbol + date"
      ),
      abs_tracking = fit_fe(
        nav_impl,
        "abs_tracking_gap_nav",
        "active_inkind",
        fe = "symbol + date",
        cluster = "~symbol + date"
      )
    )
    nav_results_dt <- rbindlist(list(
      model_tidy(nav_models$abs_premium, "nav_abs_premium"),
      model_tidy(nav_models$abs_tracking, "nav_abs_tracking")
    ), fill = TRUE)

    write_csv_safe(
      nav_results_dt,
      file.path(DIR$csv, "table_nav_fund_specific_implementation.csv")
    )
    saveRDS(nav_models, file.path(DIR$rds, "models_nav.rds"))
  }
}

# ------------------------------------------------------------------------------
# 24. PRE/POST EFFECT SIZE SUMMARY FOR PRIMARY OUTCOMES
# ------------------------------------------------------------------------------

effect_summary <- baseline_results_dt[
  term == "treated_post",
  .(model, estimate, std_error, conf_low, conf_high, p_value, endpoint_family, p_holm_secondary)
]
write_csv_safe(
  effect_summary,
  file.path(DIR$csv, "primary_effect_summary.csv")
)
effect_magnitudes <- rbindlist(lapply(names(baseline_models), function(y) {
  model <- baseline_models[[y]]
  sample <- as.data.table(fixest::fixest_data(model, sample = "estimation"))
  pre <- sample[cohort == "CRYPTO" & post_reg == 0L, get(y)]
  if (!length(pre)) return(NULL)
  beta <- unname(coef(model)["treated_post"])
  data.table(
    outcome = y, estimate = beta, n_obs = stats::nobs(model),
    n_crypto_pre = length(pre), pre_mean = mean(pre), pre_median = median(pre),
    pct_pre_mean_bps_outcome = if (endsWith(y, "_bps") && mean(pre) > 0) 100 * beta / mean(pre) else NA_real_,
    pct_pre_median_bps_outcome = if (endsWith(y, "_bps") && median(pre) > 0) 100 * beta / median(pre) else NA_real_,
    pct_ratio_one_plus_outcome = if (startsWith(y, "log_")) 100 * expm1(beta) else NA_real_
  )
}), fill = TRUE)
write_csv_safe(effect_magnitudes, file.path(DIR$csv, "review_common_date_magnitudes.csv"))

# ------------------------------------------------------------------------------
# 24B. PUBLICATION FIGURES
# ------------------------------------------------------------------------------

# Institutional timeline.
timeline_dt <- data.table(
  date = as.Date(c("2024-01-11", "2024-07-23", "2025-03-28", "2025-07-29", "2025-07-31", "2025-11-20")),
  event = c(
    "U.S. spot BTC ETP\ntrading begins",
    "U.S. spot ETH ETP\ntrading begins",
    "Fed note highlights cash-only\narbitrage frictions",
    "SEC permits in-kind\ncreations/redemptions",
    "Early verified fund\nimplementations",
    "VanEck verified AP-agreement\nimplementations"
  )
)
timeline_dt[, y := seq_len(.N)]

# Keep early-event labels to the right and later-event labels to the left so the
# final labels remain inside the plotting area rather than being clipped.
timeline_dt[, label_date := date + fifelse(
  date >= as.Date("2025-07-29"), -10L, 10L
)]
timeline_dt[, label_hjust := fifelse(
  date >= as.Date("2025-07-29"), 1, 0
)]

p_timeline <- ggplot(timeline_dt, aes(x = date, y = y)) +
  geom_segment(aes(xend = date, y = 0, yend = y)) +
  geom_point(size = 2.4) +
  geom_text(
    aes(x = label_date, label = event, hjust = label_hjust),
    size = 3,
    lineheight = 0.95
  ) +
  scale_x_date(expand = expansion(mult = c(0.02, 0.05))) +
  scale_y_continuous(NULL, breaks = NULL, expand = expansion(mult = c(0.04, 0.10))) +
  labs(
    title = "Institutional timeline for U.S. spot crypto ETP market design",
    x = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.margin = margin(t = 8, r = 26, b = 8, l = 8)
  )

ggsave(
  file.path(DIR$figs, "figure1_institutional_timeline.png"),
  p_timeline,
  width = 10.5, height = 5.8, dpi = 320
)

# BTC vs ETH treatment effects for the primary endpoint.
asset_plot_dt <- asset_results_dt[
  model == paste0("btc_eth_", primary_outcome) & term %in% c("post_btc", "post_eth")
]
if (nrow(asset_plot_dt)) {
  asset_plot_dt[, label := fifelse(term == "post_btc", "Bitcoin ETPs", "Ether ETPs")]
  p_asset <- ggplot(asset_plot_dt, aes(x = label, y = estimate)) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.15) +
    geom_point(size = 2.4) +
    labs(
      title = "Bitcoin versus Ether post-transition heterogeneity",
      x = NULL,
      y = "Post-transition difference in Abdi-Ranaldo spread (bps)"
    ) +
    theme_minimal(base_size = 11)
  ggsave(file.path(DIR$figs, "figure4_btc_eth_heterogeneity.png"), p_asset, width = 6.5, height = 4.5, dpi = 320)
}

# Global vs crypto-specific stress effects.
stress_plot_dt <- rbindlist(list(
  stress_results_dt[model == paste0("stress_", primary_outcome) & term == "treated_post_stress",
                    .(stress = "VIX stress", estimate, conf_low, conf_high)],
  under_stress_results_dt[model == paste0("under_stress_", primary_outcome) & term == "treated_post_under_stress",
                          .(stress = "Underlying crypto stress", estimate, conf_low, conf_high)]
), fill = TRUE)
if (nrow(stress_plot_dt)) {
  p_stress <- ggplot(stress_plot_dt, aes(x = stress, y = estimate)) +
    geom_hline(yintercept = 0, linetype = 2) +
    geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.15) +
    geom_point(size = 2.4) +
    labs(
      title = "Stress-state heterogeneity",
      x = NULL,
      y = "Incremental post-transition association (bps)"
    ) +
    theme_minimal(base_size = 11)
  ggsave(file.path(DIR$figs, "figure6_stress_heterogeneity.png"), p_stress, width = 6.8, height = 4.5, dpi = 320)
}

# NAV/premium-discount dynamics if the required external layer is available.
if (nav_available) {
  nav_daily_fig <- nav_panel[, .(
    median_abs_premium = median(abs_premium_bps, na.rm = TRUE)
  ), by = .(asset, date)]
  p_nav <- ggplot(nav_daily_fig, aes(x = date, y = median_abs_premium, linetype = asset)) +
    geom_line() +
    geom_vline(xintercept = CFG$REG_DATE, linetype = 3) +
    labs(title = "Absolute ETP price-NAV deviation", x = NULL, y = "Median absolute premium/discount (bps)", linetype = "Underlying") +
    theme_minimal(base_size = 11)
  ggsave(file.path(DIR$figs, "figure7_nav_deviation.png"), p_nav, width = 8.5, height = 5.0, dpi = 320)
}

# ------------------------------------------------------------------------------
# 25. EXCEL WORKBOOK
# ------------------------------------------------------------------------------

wb <- createWorkbook()

addWorksheet(wb, "ETP_manifest")
writeData(wb, "ETP_manifest", universe_manifest)

addWorksheet(wb, "Eligibility")
writeData(wb, "Eligibility", eligibility)

addWorksheet(wb, "PrePost")
writeData(wb, "PrePost", summary_prepost)

addWorksheet(wb, "Baseline_DiD")
writeData(wb, "Baseline_DiD", baseline_results_dt)

addWorksheet(wb, "EventStudy")
writeData(wb, "EventStudy", event_results_dt)

addWorksheet(wb, "BTC_ETH")
writeData(wb, "BTC_ETH", asset_results_dt)

addWorksheet(wb, "Stress")
writeData(wb, "Stress", stress_results_dt)

addWorksheet(wb, "Matching")
writeData(wb, "Matching", match_map)

if (exists("matched_results") && length(matched_results)) {
  addWorksheet(wb, "Matched_DiD")
  writeData(wb, "Matched_DiD", rbindlist(matched_results, fill = TRUE))
}

addWorksheet(wb, "HHI")
writeData(wb, "HHI", concentration)

addWorksheet(wb, "Pretrend")
writeData(wb, "Pretrend", pretrend_tests)

addWorksheet(wb, "WildCluster")
writeData(wb, "WildCluster", wild_boot_results)

addWorksheet(wb, "MatchBalance")
writeData(wb, "MatchBalance", matching_balance)

addWorksheet(wb, "UnderlyingAdj")
writeData(wb, "UnderlyingAdj", underlying_adjusted_dt)

addWorksheet(wb, "FundAge")
writeData(wb, "FundAge", fund_age_results_dt)

addWorksheet(wb, "SunAb_ATT")
writeData(wb, "SunAb_ATT", sa_att_dt)

addWorksheet(wb, "ConcentrationITS")
writeData(wb, "ConcentrationITS", hhi_its_results)

if (nrow(nav_results_dt)) {
  addWorksheet(wb, "NAV")
  writeData(wb, "NAV", nav_results_dt)
}

saveWorkbook(
  wb,
  file.path(DIR$out, "Crypto_ETP_InKind_MarketQuality_results.xlsx"),
  overwrite = TRUE
)

# ------------------------------------------------------------------------------
# 25B. CLUSTERED-VCOV PSD REPAIR AUDIT
# ------------------------------------------------------------------------------
vcov_diagnostics <- c(common = baseline_models, event = event_models,
                      operational = impl_models, sunab = sa_models)
vcov_details <- rbindlist(lapply(names(vcov_diagnostics), function(nm) {
  audit_covariance(vcov_diagnostics[[nm]], nm)
}), fill = TRUE)
write_csv_safe(vcov_details, file.path(DIR$csv, "review_covariance_diagnostics.csv"))
vcov_psd_audit <- if (length(.RUNTIME_AUDIT$vcov_psd)) {
  unique(rbindlist(.RUNTIME_AUDIT$vcov_psd, fill = TRUE), by = c("model", "context", "message"))
} else {
  data.table(event_id = integer(), model = character(), context = character(), message = character())
}
vcov_psd_repair_count <- nrow(vcov_psd_audit)
write_csv_safe(vcov_psd_audit, file.path(DIR$csv, "vcov_psd_repair_audit.csv"))

# ------------------------------------------------------------------------------
# 26. PUBLICATION AUDIT
# ------------------------------------------------------------------------------

primary_pretrend_p <- pretrend_tests[outcome == primary_outcome, p_value][1L]
primary_pretrend_status <- pretrend_tests[outcome == primary_outcome, status][1L]
max_matched_smd <- suppressWarnings(max(abs(matching_balance[stage == "matched", smd]), na.rm = TRUE))
if (!is.finite(max_matched_smd)) max_matched_smd <- NA_real_
wild_primary_ok <- any(
  wild_boot_results$model == paste0("baseline_", primary_outcome) &
    grepl("^ok", wild_boot_results$status) &
    is.finite(wild_boot_results$p_value_wild)
)
primary_wild_status <- wild_boot_results[
  model == paste0("baseline_", primary_outcome),
  status
][1L]
if (!length(primary_wild_status) || is.na(primary_wild_status)) {
  primary_wild_status <- "missing"
}
cache_coverage_ok <- all(
  cache_coverage[mandatory_factor == TRUE, end_coverage_ok]
)
yahoo_nonmandatory_failures <- yahoo_download_audit[
  mandatory_factor == FALSE & download_ok == FALSE, .N
]
nav_models_ok <- nav_available && nrow(nav_results_dt) > 0L &&
  all(c("nav_abs_premium", "nav_abs_tracking") %in% unique(nav_results_dt$model))
matched_reuse_primary_ok <- FALSE
if (length(matched_reuse_results)) {
  tmp_reuse <- rbindlist(matched_reuse_results, fill = TRUE)
  matched_reuse_primary_ok <- any(
    tmp_reuse$model == paste0("matched_reuse_weighted_", primary_outcome) &
      tmp_reuse$term == "pair_post" & is.finite(tmp_reuse$estimate)
  )
}

implementation_audit <- crypto_manifest[, .(
  symbol, asset, sponsor, include_main, exclusion_reason,
  in_kind_effective_date, implementation_confidence,
  implementation_evidence, implementation_source_url
)]
write_csv_safe(implementation_audit, file.path(DIR$csv, "implementation_date_audit.csv"))
evidence_audit <- merge(implementation_audit, source_bounded_cash_only(), by = "symbol", all.x = TRUE)
evidence_audit[, first_use_date := as.Date(NA)]
write_csv_safe(evidence_audit, file.path(DIR$csv, "review_operational_evidence.csv"))

audit <- rbindlist(list(
  data.table(
    check = "Frozen study end date",
    pass = CFG$END_DATE == as.Date("2026-09-18"),
    detail = as.character(CFG$END_DATE)
  ),
  data.table(
    check = "Regulatory event date",
    pass = CFG$REG_DATE == as.Date("2025-07-29"),
    detail = as.character(CFG$REG_DATE)
  ),
  data.table(
    check = "Yahoo mandatory-factor frozen-end coverage",
    pass = cache_coverage_ok,
    detail = paste0(
      "mandatory covered=",
      sum(cache_coverage[mandatory_factor == TRUE, end_coverage_ok]), "/",
      nrow(cache_coverage[mandatory_factor == TRUE]),
      "; max allowed staleness days=", CFG$CACHE_MAX_STALE_DAYS
    )
  ),
  data.table(
    check = "Yahoo non-mandatory symbol availability",
    pass = yahoo_nonmandatory_failures == 0L,
    detail = paste0(
      "failed non-mandatory symbols=", yahoo_nonmandatory_failures,
      if (yahoo_nonmandatory_failures > 0L) {
        paste0("; ", paste(
          yahoo_download_audit[
            mandatory_factor == FALSE & download_ok == FALSE, symbol
          ],
          collapse = ","
        ))
      } else ""
    )
  ),
  data.table(
    check = "V2 frozen requested crypto universe",
    pass = setequal(
      crypto_manifest[include_main == TRUE, symbol],
      expected_main_crypto
    ) && !"CETH" %in% universe_manifest$symbol,
    detail = paste0(
      "requested main crypto=", length(expected_main_crypto),
      "; CETH excluded ex ante because Yahoo Finance OHLCV was unavailable in the audited V1 run."
    )
  ),
  data.table(
    check = "Stable publication universe",
    pass = !"DEFI" %in% panel$symbol,
    detail = "Structurally changing Hashdex DEFI/NCIQ product excluded from the stable single-asset panel."
  ),
  data.table(
    check = "No duplicate raw symbol-date rows",
    pass = quality_raw[, sum(n_duplicate_dates)] == 0L,
    detail = paste0("duplicates=", quality_raw[, sum(n_duplicate_dates)])
  ),
  data.table(
    check = "Eligible crypto ETP count >= 8",
    pass = uniqueN(panel[cohort == "CRYPTO", symbol]) >= 8L,
    detail = paste0("n=", uniqueN(panel[cohort == "CRYPTO", symbol]))
  ),
  data.table(
    check = "Eligible control ETP count >= 3",
    pass = uniqueN(panel[cohort == "CONTROL", symbol]) >= 3L,
    detail = paste0("n=", uniqueN(panel[cohort == "CONTROL", symbol]))
  ),
  data.table(
    check = "Primary endpoint hierarchy fixed",
    pass = identical(primary_outcome, "ar_spread_5_bps") && length(secondary_outcomes) == 3L,
    detail = paste0("primary=", primary_outcome, "; secondary=", paste(secondary_outcomes, collapse = ","))
  ),
  data.table(
    check = "Primary baseline model estimated",
    pass = !is.null(baseline_models[[primary_outcome]]),
    detail = paste0("model=baseline_", primary_outcome)
  ),
  data.table(
    check = "Dynamic event-study estimated",
    pass = nrow(event_results_dt) > 0L,
    detail = paste0("coefficients=", nrow(event_results_dt))
  ),
  data.table(
    check = "Primary pre-trend covariance and test status documented",
    pass = grepl("^(asymptotic_chi_square|unstable_raw_covariance)$", primary_pretrend_status),
    detail = paste0("status=", primary_pretrend_status, "; p=", signif(primary_pretrend_p, 5))
  ),
  data.table(
    check = "No joint evidence of primary pre-trends at configured alpha",
    pass = is.finite(primary_pretrend_p) && primary_pretrend_p > CFG$PRETREND_ALPHA,
    detail = paste0("p=", signif(primary_pretrend_p, 5), "; alpha=", CFG$PRETREND_ALPHA,
                    ". Non-rejection is not interpreted as proof of parallel trends.")
  ),
  data.table(
    check = "Wild-cluster bootstrap for primary effect",
    pass = wild_primary_ok || !CFG$PUBLICATION_MODE,
    detail = if (wild_primary_ok) {
      paste0("Webb-weight wild cluster bootstrap completed; status=", primary_wild_status)
    } else {
      paste0("Unavailable/failed; status=", primary_wild_status,
             "; required for publication mode.")
    }
  ),
  data.table(
    check = "Clustered VCOV PSD repair diagnostic",
    pass = vcov_psd_repair_count == 0L,
    detail = paste0("unique model/context PSD repairs=", vcov_psd_repair_count,
                    ". Repairs are retained and audited; wild-cluster bootstrap is the few-cluster robustness layer.")
  ),
  data.table(
    check = "Matched-control common-support feasibility",
    pass = nrow(match_map[common_support == TRUE]) > 0L,
    detail = paste0(
      "common-support pairs=", nrow(match_map[common_support == TRUE]),
      ". Zero pairs means commodity controls do not overlap the crypto ETP pre-period ",
      "feature box; matching is then not estimated rather than extrapolated."
    )
  ),
  data.table(
    check = "Matching balance diagnostic",
    pass = is.finite(max_matched_smd) && max_matched_smd <= 0.25,
    detail = paste0("max |SMD|=", signif(max_matched_smd, 4), "; publication target <=0.25")
  ),
  data.table(
    check = "Control-reuse-weighted matching robustness",
    pass = matched_reuse_primary_ok,
    detail = if (matched_reuse_primary_ok) {
      "Primary matched DiD re-estimated with inverse control-reuse weights."
    } else {
      "Reuse-weighted primary matched estimate unavailable because usable common-support matches were not obtained."
    }
  ),
  data.table(
    check = "Crypto-specific underlying controls estimated",
    pass = nrow(underlying_adjusted_dt) > 0L,
    detail = "Strictly lagged BTC/ETH return and absolute-return exposures included with fund/date FE."
  ),
  data.table(
    check = "Young-fund maturation robustness estimated",
    pass = nrow(fund_age_results_dt) > 0L,
    detail = "Calendar fund age and crypto-specific time trend included."
  ),
  data.table(
    check = "Global and crypto-specific stress tests estimated",
    pass = nrow(stress_results_dt) > 0L && nrow(under_stress_results_dt) > 0L,
    detail = "Past-only VIX and underlying-crypto stress regimes both tested."
  ),
  data.table(
    check = "Staggered-adoption Sun-Abraham robustness",
    pass = nrow(sa_att_dt) > 0L || !CFG$PUBLICATION_MODE,
    detail = paste0("ATT rows=", nrow(sa_att_dt), "; dynamic rows=", nrow(sa_period_dt))
  ),
  data.table(
    check = "Formal concentration ITS/HAC models",
    pass = nrow(hhi_its_results) > 0L,
    detail = paste0("rows=", nrow(hhi_its_results))
  ),
  data.table(
    check = "Corporate-action retrieval/audit",
    pass = corporate_action_download_ok || !CFG$PUBLICATION_MODE,
    detail = paste0(
      "retrieval_ok=", corporate_action_download_ok,
      "; symbols=", nrow(corporate_action_download_audit),
      "; skipped_price_unavailable=",
      corporate_action_download_audit[status == "skipped_price_unavailable", .N],
      "; actions=", nrow(corporate_actions),
      "; extreme returns=", nrow(extreme_return_audit)
    )
  ),
  data.table(
    check = "Past-only stress threshold",
    pass = TRUE,
    detail = paste0(
      "VIX/underlying q=", CFG$STRESS_Q,
      "; lookback=", CFG$STRESS_LOOKBACK,
      "; state variables and thresholds use only information available before ETF date t"
    )
  ),
  data.table(
    check = "No blind winsorization",
    pass = TRUE,
    detail = "Extreme returns are flagged and retained; no automatic winsorization."
  ),
  data.table(
    check = "Fund-specific implementation dates never imputed",
    pass = TRUE,
    detail = "Unknown dates remain NA; medium/unknown dates are excluded from documentation-date analysis."
  ),
  data.table(
    check = "NAV coverage gate",
    pass = nav_available || !CFG$PUBLICATION_MODE,
    detail = paste0(
      "rows=", nrow(nav_panel),
      "; funds=", if (nrow(nav_panel)) uniqueN(nav_panel$symbol) else 0L,
      "; BTC funds=", if (nrow(nav_panel)) uniqueN(nav_panel[asset == "BTC", symbol]) else 0L,
      "; ETH funds=", if (nrow(nav_panel)) uniqueN(nav_panel[asset == "ETH", symbol]) else 0L,
      "; high-confidence implementation funds with adequate pre/post NAV=", nav_highconf_good,
      " (BTC=", nav_highconf_btc_good, ", ETH=", nav_highconf_eth_good, ")",
      "; input SHA-256=", if (nrow(nav_input_manifest)) nav_input_manifest$sha256[1L] else NA_character_
    )
  ),
  data.table(
    check = "NAV arbitrage-efficiency models estimated",
    pass = nav_models_ok || !CFG$PUBLICATION_MODE,
    detail = if (nav_models_ok) {
      "Absolute premium/discount and NAV-tracking models both estimated."
    } else {
      "NAV models incomplete/unavailable; publication mode requires both."
    }
  )
))

# Classify audit rows by consequence. Empirical outcomes/diagnostics are never
# used to decide whether the run itself is valid: they must be reported regardless
# of sign or significance. "critical" means a missing/corrupt input, failed required
# model/inference layer, or reproducibility breach.
diagnostic_checks <- c(
  "No joint evidence of primary pre-trends at configured alpha",
  "Clustered VCOV PSD repair diagnostic",
  "Matched-control common-support feasibility",
  "Matching balance diagnostic",
  "Control-reuse-weighted matching robustness",
  "Yahoo non-mandatory symbol availability"
)
audit[, gate_type := fifelse(check %in% diagnostic_checks, "diagnostic", "critical")]

write_csv_safe(audit, file.path(DIR$csv, "publication_audit.csv"))

# ------------------------------------------------------------------------------
# 27. CONFIG + SESSION + PACKAGE VERSIONS
# ------------------------------------------------------------------------------

capture.output(
  dput(CFG),
  file = file.path(DIR$logs, "config_dput.txt")
)

capture.output(
  sessionInfo(),
  file = file.path(DIR$logs, "sessionInfo.txt")
)

pkg_versions <- data.table(
  package = c(required_pkgs, optional_pkgs),
  installed = vapply(
    c(required_pkgs, optional_pkgs),
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
)
pkg_versions[, version := vapply(package, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) return(NA_character_)
  as.character(utils::packageVersion(p))
}, character(1))]

write_csv_safe(
  pkg_versions,
  file.path(DIR$csv, "package_versions.csv")
)

renv_lock_written <- FALSE
if (CFG$WRITE_RENV_LOCK && requireNamespace("renv", quietly = TRUE)) {
  rr <- try(
    renv::snapshot(
      lockfile = file.path(DIR$logs, "renv.lock"),
      packages = unique(c(required_pkgs, optional_pkgs)),
      repos = getOption("repos"),
      prompt = FALSE,
      force = TRUE
    ),
    silent = TRUE
  )
  renv_lock_written <- !inherits(rr, "try-error") && file.exists(file.path(DIR$logs, "renv.lock"))
}

# renv is generated after the main audit block, so append its reproducibility gate
# here and rewrite the audit before final hashing/reporting.
audit <- rbind(
  audit,
  data.table(
    check = "renv lockfile reproducibility",
    pass = renv_lock_written || !CFG$PUBLICATION_MODE,
    detail = if (renv_lock_written) {
      "renv.lock written successfully."
    } else if (CFG$PUBLICATION_MODE) {
      "renv.lock missing/failed; publication mode requires it."
    } else {
      "Development run: renv.lock optional."
    }
  ),
  fill = TRUE
)
audit[is.na(gate_type) | gate_type == "", gate_type := "critical"]
audit_file <- file.path(DIR$csv, "publication_audit.csv")
write_csv_safe(audit, audit_file)

if (is.function(full_run$bootstrap_ci_check)) {
  message("[3/3] Webb confidence interval audit")
  ci_file <- full_run$bootstrap_ci_check(audit_file,
    output_file = file.path(DIR$csv, "bootstrap_ci_check.csv"))
  checked_ci <- fread(ci_file)
  recovered_ci <- sum(checked_ci$ci_check == "recovered_by_shifted_inversion")
  unavailable_ci <- sum(!is.finite(checked_ci$ci_low_checked) | !is.finite(checked_ci$ci_high_checked))
  audit <- rbind(audit, data.table(
    check = "Wild bootstrap confidence intervals audited",
    pass = unavailable_ci == 0L,
    detail = paste0("rows=", nrow(checked_ci), "; recovered=", recovered_ci,
      "; unavailable=", unavailable_ci, ". See bootstrap_ci_check.csv."),
    gate_type = "diagnostic"
  ))
  write_csv_safe(audit, audit_file)
}

# ------------------------------------------------------------------------------
# 28. OUTPUT MANIFEST WITH SHA-256 HASHES
# ------------------------------------------------------------------------------

# Write a concise machine-readable README before hashing.
readme_lines <- c(
  "Crypto_ETP_InKind_MarketQuality_v2_2_2_FULL",
  paste0("Version: ", CFG$VERSION),
  paste0("Seed: ", CFG$SEED),
  paste0("Sample: ", CFG$SAMPLE_START, " to ", CFG$END_DATE),
  paste0("Primary regulatory date: ", CFG$REG_DATE),
  "",
  "FROZEN V2 UNIVERSE",
  "19 Yahoo-supported U.S. spot crypto ETPs + 6 commodity-ETP controls.",
  "CETH is excluded ex ante because Yahoo Finance returned no OHLCV history in the audited V1 run.",
  "DEFI remains a documented manifest exclusion because of structural product/ticker/strategy changes.",
  "",
  "PRIMARY DESIGN",
  "Crypto ETPs vs commodity-ETP controls; fund and date fixed effects.",
  "Primary endpoint: five-day past-aligned Abdi-Ranaldo spread proxy (bps).",
  "Secondary outcomes: Amihud, Corwin-Schultz, and dollar volume; range volatility is robustness-only.",
  "",
  "ROBUSTNESS",
  "Dynamic event study + formal joint pre-trend test; BTC vs ETH; legacy/mini/new funds;",
  "strictly lagged past-only VIX and crypto-specific stress; fund-level documentation dates;",
  "Sun-Abraham staggered adoption; wild-cluster bootstrap; matching balance/common support;",
  "strictly lagged underlying-market controls; fund-age/trend controls; placebo dates; alternative windows;",
  "formal HHI/Top-3 ITS-HAC tests; corporate-action audit; alternative liquidity measures.",
  "",
  "NAV",
  paste0("NAV measurement source: ", CFG$NAV_INPUT_MODE),
  "The full run uses issuer-reported price/NAV ratios documented in nav/nav_source_manifest.csv.",
  "The standalone levels route accepts data_external/nav_history.csv with ticker,date,nav.",
  "NAV models report ratios and log returns in decimal units. Cohort contrasts report basis points.",
  "Publication mode applies BTC/ETH and implementation-window coverage criteria.",
  "",
  "INTERPRETATION",
  "The regulatory-date design is not described as a perfectly unanticipated causal shock.",
  "Common-date coefficients are described as post-transition differences/associations where appropriate.",
  "Document dates measure neither operational readiness nor first use.",
  "ETHA had no signed in-kind AP agreement as of 2025-08-05. See nav_check for omission checks."
)

writeLines(
  readme_lines,
  file.path(DIR$out, "README_results.txt")
)

files_to_hash <- list.files(
  DIR$out,
  recursive = TRUE,
  full.names = TRUE
)
files_to_hash <- files_to_hash[
  basename(files_to_hash) != "output_manifest_sha256.csv"
]

out_root_norm <- normalizePath(DIR$out, winslash = "/", mustWork = TRUE)
files_norm <- normalizePath(files_to_hash, winslash = "/", mustWork = FALSE)
root_prefix <- paste0(out_root_norm, "/")
relative_files <- ifelse(
  startsWith(files_norm, root_prefix),
  substring(files_norm, nchar(root_prefix) + 1L),
  basename(files_norm)
)

manifest_hash <- data.table(
  file = relative_files,
  bytes = file.info(files_to_hash)$size,
  sha256 = vapply(files_to_hash, sha256_file, character(1))
)

write_csv_safe(
  manifest_hash,
  file.path(DIR$out, "output_manifest_sha256.csv")
)

# ------------------------------------------------------------------------------
# 29. FINAL CONSOLE REPORT
# ------------------------------------------------------------------------------

audit_all_pass <- all(audit$pass)
audit_critical_pass <- all(audit[gate_type == "critical", pass])
n_diagnostic_flags <- audit[gate_type == "diagnostic" & pass == FALSE, .N]

cat("\n",
    "============================================================\n",
    "Crypto ETP In-Kind Market Quality execution summary\n",
    "============================================================\n",
    "Version: ", CFG$VERSION, "\n",
    "Seed: ", CFG$SEED, "\n",
    "Sample end: ", as.character(CFG$END_DATE), "\n",
    "Regulatory event: ", as.character(CFG$REG_DATE), "\n",
    "Eligible crypto ETPs: ", uniqueN(panel[cohort == "CRYPTO", symbol]), "\n",
    "Eligible controls: ", uniqueN(panel[cohort == "CONTROL", symbol]), "\n",
    "Funds with retained document dates: ",
      uniqueN(panel[high_conf_implementation == TRUE, symbol]), "\n",
    "Publication mode: ", CFG$PUBLICATION_MODE, "\n",
    "Yahoo mandatory-factor coverage: ", cache_coverage_ok, "\n",
    "Yahoo non-mandatory failures: ", yahoo_nonmandatory_failures, "\n",
    "NAV publication coverage: ", nav_available, "\n",
    "NAV models complete: ", nav_models_ok, "\n",
    "Primary pretrend p-value: ", signif(primary_pretrend_p, 5), "\n",
    "Wild bootstrap primary available: ", wild_primary_ok, "\n",
    "Wild bootstrap primary status: ", primary_wild_status, "\n",
    "Unique clustered-VCOV PSD repair diagnostics: ", vcov_psd_repair_count, "\n",
    "Max matched |SMD|: ", signif(max_matched_smd, 4), "\n",
    "Reuse-weighted matching available: ", matched_reuse_primary_ok, "\n",
    "Sun-Abraham ATT rows: ", nrow(sa_att_dt), "\n",
    "renv lock written: ", renv_lock_written, "\n",
    "Output directory: ", DIR$out, "\n",
    "Critical publication gates: ", if (audit_critical_pass) "PASS" else "FAIL", "\n",
    "Empirical diagnostic flags: ", n_diagnostic_flags, "\n",
    "All audit rows passing: ", if (audit_all_pass) "YES" else "NO",
    " (", sum(audit$pass), "/", nrow(audit), ")\n",
    "============================================================\n",
    sep = "")

if (!audit_critical_pass) {
  msg <- paste0(
    "One or more CRITICAL publication gates did not pass. Inspect ",
    file.path(DIR$csv, "publication_audit.csv"), "."
  )
  if (CFG$PUBLICATION_MODE) {
    stop("PUBLICATION_MODE=true: ", msg)
  } else {
    warning(msg)
  }
} else if (n_diagnostic_flags > 0L) {
  warning(
    n_diagnostic_flags,
    " empirical diagnostic flag(s) require reporting/interpretation; ",
    "the run remains valid. Inspect publication_audit.csv."
  )
}

invisible(list(
  config = CFG,
  manifest = universe_manifest,
  eligibility = eligibility,
  panel = panel,
  baseline_models = baseline_models,
  event_models = event_models,
  pretrend_tests = pretrend_tests,
  wild_boot_results = wild_boot_results,
  matching_balance = matching_balance,
  sunab_models = sa_models,
  audit = audit,
  publication_audit_pass = audit_all_pass,
  publication_critical_gates_pass = audit_critical_pass,
  empirical_diagnostic_flags = n_diagnostic_flags,
  output_dir = DIR$out
))
