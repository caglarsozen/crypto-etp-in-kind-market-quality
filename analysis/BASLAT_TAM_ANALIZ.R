#!/usr/bin/env Rscript
# Entry point for the complete Crypto ETP revision.

previous_run_dirs <- function(root) {
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  dirs <- dirs[grepl("^out_crypto_etp_inkind_v2_2_(1_REVISION|2_FULL)($|_)", basename(dirs))]
  dirs[order(file.info(dirs)$mtime, decreasing = TRUE)]
}

choose_project_root <- function(bundle_dir) {
  requested <- Sys.getenv("CRYPTO_ETP_DATA_ROOT")
  if (nzchar(requested)) return(normalizePath(requested, winslash = "/", mustWork = TRUE))

  user_profile <- Sys.getenv("USERPROFILE")
  downloads <- if (nzchar(user_profile)) file.path(user_profile, "Downloads") else character()
  roots <- unique(c(downloads, getwd(), dirname(bundle_dir), bundle_dir))
  roots <- unique(normalizePath(roots[dir.exists(roots)], winslash = "/", mustWork = TRUE))
  score <- vapply(roots, function(root) {
    snapshots <- file.path(previous_run_dirs(root), "rds", "yahoo_raw_frozen.rds")
    price_cache <- list.files(file.path(root, "data_cache", "yahoo"), pattern = "\\.rds$")
    100L * any(file.exists(snapshots)) + sum(!endsWith(price_cache, "_actions.rds"))
  }, numeric(1))
  roots[which.max(score)]
}

find_verified_yahoo_snapshot <- function(project_dir) {
  for (prior in previous_run_dirs(project_dir)) {
    path <- file.path(prior, "rds", "yahoo_raw_frozen.rds")
    manifest_file <- file.path(prior, "output_manifest_sha256.csv")
    if (!file.exists(path) || !file.exists(manifest_file)) next
    manifest <- tryCatch(utils::read.csv(manifest_file, colClasses = "character"),
      error = function(e) NULL)
    if (is.null(manifest) || !all(c("file", "bytes", "sha256") %in% names(manifest))) next
    row <- manifest[!is.na(manifest$file) & manifest$file == "rds/yahoo_raw_frozen.rds", ]
    if (nrow(row) != 1L || !identical(row$bytes, as.character(file.info(path)$size))) next
    sha256 <- digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
    if (identical(sha256, row$sha256)) return(path)
  }
  NULL
}

verify_run_manifest <- function(root) {
  manifest <- utils::read.csv(file.path(root, "output_manifest_sha256.csv"), colClasses = "character")
  paths <- file.path(root, manifest$file)
  sizes <- file.info(paths)$size
  if (!nrow(manifest) || anyNA(sizes) || any(as.character(sizes) != manifest$bytes)) {
    stop("A file is missing or has a different size. See output_manifest_sha256.csv.")
  }
  checksums <- vapply(paths, function(path) {
    digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
  }, character(1), USE.NAMES = FALSE)
  if (!identical(checksums, manifest$sha256)) stop("An output failed the SHA-256 check.")
  nrow(manifest)
}

run_complete_analysis <- function(bundle_dir) {
  code_files <- file.path(bundle_dir, c("BASLAT_TAM_ANALIZ.R", "01_Ana_Analiz.R",
    "02_NAV_Analizi.R", "03_Bootstrap_CI_Kontrol.R"))
  if (!all(file.exists(code_files))) {
    stop("Extract the entire ZIP and keep all four R files in the same folder.")
  }
  project_dir <- choose_project_root(bundle_dir)
  output <- file.path(project_dir, "out_crypto_etp_inkind_v2_2_2_FULL")
  if (file.exists(output)) {
    stamp <- format(Sys.time(), "%Y%m%dT%H%M%S")
    output <- tempfile(paste0(basename(output), "_", stamp, "_"), tmpdir = project_dir)
  }
  if (!dir.create(output)) stop("Could not create the new results folder: ", output)
  message("Project folder: ", project_dir)
  message("Full results folder: ", output)

  previous_dir <- setwd(project_dir)
  on.exit(setwd(previous_dir), add = TRUE)
  previous_options <- options()
  on.exit(options(previous_options), add = TRUE)
  env_keys <- c("PUBLICATION_MODE", "REQUIRE_NAV", "REFRESH_DATA", "DOWNLOAD_CORP_ACTIONS",
    "WRITE_RENV_LOCK", "TZ")
  previous_env <- Sys.getenv(env_keys, unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(previous_env)[is.na(previous_env)])
    saved <- as.list(previous_env[!is.na(previous_env)])
    if (length(saved)) do.call(Sys.setenv, saved)
  }, add = TRUE)
  Sys.setenv(PUBLICATION_MODE = "true", REQUIRE_NAV = "true", REFRESH_DATA = "false",
    DOWNLOAD_CORP_ACTIONS = "true", WRITE_RENV_LOCK = "true", TZ = "UTC")

  modules <- new.env(parent = globalenv())
  sys.source(code_files[3L], envir = modules)
  sys.source(code_files[4L], envir = modules)
  message("[1/3] Official NAV premium and discount histories")
  nav_dir <- modules$run_crypto_etp_nav(project_dir, file.path(output, "nav"))

  snapshot <- find_verified_yahoo_snapshot(project_dir)
  if (is.null(snapshot)) message("Reading the per-symbol cache and downloading missing Yahoo data.")
  code_sha256 <- vapply(code_files, function(path) {
    digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
  }, character(1), USE.NAMES = FALSE)
  utils::write.csv(data.frame(file = basename(code_files), sha256 = code_sha256),
    file.path(output, "code_manifest_sha256.csv"), row.names = FALSE)

  message("[2/3] Main analysis with 9,999 Webb bootstrap draws")
  analysis_env <- new.env(parent = globalenv())
  analysis_env$.crypto_etp_run <- list(output_dir = output,
    issuer_nav_file = file.path(nav_dir, "nav_daily.csv"), yahoo_snapshot = snapshot,
    bootstrap_ci_check = modules$check_bootstrap_ci)
  result <- source(code_files[2L], local = analysis_env)$value
  verified <- verify_run_manifest(result$output_dir)
  message("FULL ANALYSIS COMPLETE")
  message("Verified output files: ", verified)
  message("Results: ", result$output_dir)
  invisible(result$output_dir)
}

launcher_path <- function() {
  for (frame in rev(sys.frames())) {
    path <- get0("ofile", envir = frame, inherits = FALSE)
    if (is.character(path) && length(path) == 1L &&
        identical(basename(path), "BASLAT_TAM_ANALIZ.R")) {
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    }
  }
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg)) return(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/", mustWork = TRUE))
  normalizePath("BASLAT_TAM_ANALIZ.R", winslash = "/", mustWork = TRUE)
}

run_complete_analysis(dirname(launcher_path()))
