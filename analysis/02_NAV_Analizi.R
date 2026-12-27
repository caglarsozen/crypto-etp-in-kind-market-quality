#!/usr/bin/env Rscript
# Issuer-reported daily premiums and discounts for six funds.
# implementation_date denotes a document marker. For ETHA, 31 July is
# registration effectiveness. Its in-kind AP agreement date is unknown.
# Called by BASLAT_TAM_ANALIZ.R before the main analysis.
# The frozen sample is 2025-01-02 through 2026-09-18.

run_crypto_etp_nav <- function(project_dir, output_dir) {
  packages <- c("data.table", "digest", "jsonlite")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    utils::install.packages(missing, repos = "https://cloud.r-project.org")
  }
  stopifnot(all(vapply(packages, requireNamespace, logical(1), quietly = TRUE)))
  suppressPackageStartupMessages(library(data.table))
  previous_options <- options(timeout = max(120, getOption("timeout", 60)))
  on.exit(options(previous_options), add = TRUE)

  sample_start <- as.Date("2025-01-02")
  sample_end <- as.Date("2026-09-18")
  july <- as.Date("2025-07-31")
  november <- as.Date("2025-11-20")
  cash_only_through <- as.Date("2025-09-30")
  window_days <- 40L
  reference_days <- 10L

  project_dir <- normalizePath(project_dir, winslash = "/", mustWork = TRUE)
  cache_dir <- file.path(project_dir, "data_cache", "issuer_premium_20260918")
  if (!dir.exists(cache_dir) && !dir.create(cache_dir, recursive = TRUE)) {
    stop("Cannot create issuer data folder: ", cache_dir)
  }

  # The dates and evidence are the six corresponding rows of the frozen manifest.
  sec <- "https://www.sec.gov/Archives/edgar/data/"
  bitwise_notice <- paste0("https://bitwiseinvestments.com/newsroom/",
    "bitwises-bitcoin-and-ether-etps-to-offer-in-kind-creations-and-redemptions")
  funds <- data.table(
    ticker = c("IBIT", "ETHA", "BITB", "ETHW", "HODL", "ETHV"),
    asset = rep(c("BTC", "ETH"), 3L),
    sponsor = rep(c("BlackRock", "Bitwise", "VanEck"), each = 2L),
    implementation_date = rep(c(july, november), c(4L, 2L)),
    cash_only_through = c(rep(as.Date(NA_character_), 4L), rep(cash_only_through, 2L)),
    implementation_url = c(
      paste0(sec, "1980994/999999999525002418/9999999995-25-002418-index.htm"),
      paste0(sec, "2000638/999999999525002420/9999999995-25-002420-index.html"),
      rep(bitwise_notice, 2L),
      paste0(sec, "1838028/000183802825000020/hodl-20251120.htm"),
      paste0(sec, "1860788/000186078825000012/ethv-20251120.htm")
    ),
    cash_evidence_url = c(rep(NA_character_, 4L),
      paste0(sec, "1838028/000093041325003438/c114208_10q-ixbrl.htm"),
      paste0(sec, "1860788/000093041325003439/c114209_10q-ixbrl.htm"))
  )

  capture <- function(pattern, text, description) {
    hit <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1L]]
    if (length(hit) != 2L) stop("Cannot read ", description, " from issuer page.")
    hit[[2L]]
  }

  parse_ishares <- function(page) {
    props <- regmatches(page, gregexpr('componentprops="[^\"]*"', page, perl = TRUE))[[1L]]
    props <- props[grepl("premiumDiscountChartData", props, fixed = TRUE)]
    if (length(props) != 1L) stop("iShares daily Premium/Discount chart was not found.")
    encoded <- substr(props, nchar('componentprops="') + 1L, nchar(props) - 1L)
    entities <- c("&quot;" = '"', "&lt;" = "<", "&gt;" = ">", "&#39;" = "'",
      "&#x27;" = "'", "&amp;" = "&")
    for (entity in names(entities)) {
      encoded <- gsub(entity, entities[[entity]], encoded, fixed = TRUE)
    }
    chart <- jsonlite::fromJSON(encoded)$containersByNameMap[["premium-discount-chart"]]
    series <- chart$dataPointsByNameMap$premiumDiscountChartData
    data.table(date = as.Date(as.character(series$asOfDate), "%Y%m%d"),
      signed_premium_bps = 100 * as.numeric(series$value))
  }

  parse_bitwise <- function(page) {
    script_pattern <- '(?s)<script(?:\\s+[^>]*)?>\\s*self\\.__next_f\\.push\\((.*?)\\)\\s*;?\\s*</script>'
    parts <- regmatches(page, gregexpr(script_pattern, page, perl = TRUE))[[1L]]
    payloads <- lapply(parts, function(part) {
      payload <- capture(script_pattern, part, "Bitwise fund-page data")
      Filter(is.character, jsonlite::fromJSON(payload, simplifyVector = FALSE))
    })
    page_data <- paste(unlist(payloads, use.names = FALSE), collapse = "")
    series_pattern <- '"premiumDiscount"\\s*:\\s*\\{[^{}]*?"chart"\\s*:\\s*(\\[[^\\]]*\\])'
    series <- jsonlite::fromJSON(capture(series_pattern, page_data,
      "Bitwise daily Premium/Discount chart"))
    data.table(date = as.Date(series$label, "%Y-%m-%d"),
      signed_premium_bps = as.numeric(series$basisPoints))
  }

  parse_vaneck <- function(page) {
    chart_input <- function(id) {
      tag <- capture(paste0('(<input\\b[^>]*\\bid="', id, '"[^>]*>)'), page, id)
      capture('\\bvalue="([^"]*)"', tag, id)
    }
    if (!identical(chart_input("hdnDaysTitle"), "%")) stop("Unexpected VanEck chart units.")
    chart <- chart_input("hdnSeriesData")
    points <- regmatches(chart, gregexpr('Date\\.UTC\\(\\d{4},\\d{1,2},\\d{1,2}\\),\\(-?\\d+(?:\\.\\d+)?\\)',
      chart, perl = TRUE))[[1L]]
    values <- strcapture('Date\\.UTC\\((\\d+),(\\d+),(\\d+)\\),\\((-?\\d+(?:\\.\\d+)?)\\)',
      points, proto = list(year = integer(), month = integer(), day = integer(), value = double()),
      perl = TRUE)
    data.table(date = as.Date(sprintf("%04d-%02d-%02d", values$year, values$month + 1L, values$day)),
      signed_premium_bps = 100 * values$value)
  }

  ishares <- "https://www.ishares.com/us/products/"
  sources <- data.table(
    ticker = funds$ticker[1:4],
    file = paste0(funds$ticker[1:4], ".html"),
    url = c(paste0(ishares, "333011/ishares-bitcoin-trust-etf"),
      paste0(ishares, "337614/ishares-ethereum-trust-etf"),
      "https://bitbetf.com/", "https://ethwetf.com/"),
    input_unit = c("percent", "percent", "basis points", "basis points"),
    expected_start = sample_start,
    expected_end = sample_end
  )
  quarters <- data.table(
    label = c("2025", "2026-Q1", "2026-Q2", "2026-Q3"),
    slug = c("Last%20CY", "2026-Q1", "2026-Q2", "2026-Q3"),
    from = as.Date(c("2025-01-01", "2026-01-01", "2026-04-01", "2026-07-01")),
    through = as.Date(c("2025-12-31", "2026-03-31", "2026-06-30", "2026-09-30"))
  )
  for (symbol in c("HODL", "ETHV")) {
    sources <- rbind(sources, quarters[, .(ticker = symbol,
      file = paste0(symbol, "_", label, ".html"),
      url = paste0("https://www.vaneck.com/us/en/PremiumDiscountChart.aspx?tkr=",
        symbol, "&qtr=", slug), input_unit = "percent",
      expected_start = from, expected_end = through)])
  }

  source_files <- file.path(cache_dir, sources$file)
  source_data <- lapply(seq_len(nrow(sources)), function(index) {
    source <- sources[index]
    path <- source_files[index]
    is_vaneck <- source$ticker %in% c("HODL", "ETHV")
    parser <- switch(source$ticker, IBIT = parse_ishares, ETHA = parse_ishares,
      BITB = parse_bitwise, ETHW = parse_bitwise, HODL = parse_vaneck, ETHV = parse_vaneck)
    downloaded <- !file.exists(path)
    reading <- path
    if (downloaded) {
      reading <- tempfile(tmpdir = cache_dir, fileext = ".html")
      on.exit(unlink(reading), add = TRUE)
      message("Downloading ", source$file)
      status <- utils::download.file(source$url, reading, method = "libcurl", mode = "wb", quiet = TRUE,
        headers = c("User-Agent" = "Mozilla/5.0"))
      if (status != 0L) stop("Download failed for ", source$url)
    }
    page <- paste(readLines(reading, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    series <- parser(page)
    if (!nrow(series) || anyNA(series$date) || anyDuplicated(series$date) ||
        any(!is.finite(series$signed_premium_bps)) || any(series$signed_premium_bps <= -1e4)) {
      stop("Invalid daily premiums or dates in ", source$file)
    }
    if (min(series$date) > source$expected_start || max(series$date) < source$expected_end) {
      stop("Issuer page lacks the frozen period for ", source$ticker, ": ", source$url)
    }
    if (is_vaneck && !setequal(series$date, seq(source$expected_start, source$expected_end, by = "day"))) {
      stop("Unexpected date range for ", source$file)
    }
    if (downloaded && !file.rename(reading, path)) stop("Could not retain issuer source ", source$file)
    series[, `:=`(ticker = source$ticker, source_file = source$file)]
  })

  # The four market-session charts must agree. VanEck also plots intervening
  # non-trading dates. Join them to this verified session calendar without filling gaps.
  daily <- rbindlist(source_data)[date >= sample_start & date <= sample_end]
  calendar <- sort(daily[ticker == "IBIT", date])
  if (length(calendar) != 429L || any(as.POSIXlt(calendar)$wday %in% c(0L, 6L)) ||
      !all(vapply(c("ETHA", "BITB", "ETHW"), function(symbol) {
        setequal(daily[ticker == symbol, date], calendar)
      }, logical(1)))) {
    stop("Issuer charts no longer agree on the 429-session frozen calendar.")
  }
  daily <- merge(daily[date %in% calendar], funds, by = "ticker", all.x = TRUE)
  daily[, session := match(date, calendar)]
  setorder(daily, ticker, session)
  if (anyDuplicated(daily, by = c("ticker", "date"))) stop("Duplicate ticker-date rows.")
  daily[, abs_premium_bps := abs(signed_premium_bps)]
  daily[, abs_tracking_gap_bps := {
    log_ratio <- log1p(signed_premium_bps / 1e4)
    fifelse(session - shift(session) == 1L, 1e4 * abs(log_ratio - shift(log_ratio)), NA_real_)
  }, by = ticker]

  coverage <- daily[, .(source_files = paste(unique(source_file), collapse = "; "),
    first_date = min(date), last_date = max(date), sessions = .N,
    missing_sessions = length(calendar) - .N,
    pre_implementation = sum(date < implementation_date),
    post_implementation = sum(date > implementation_date),
    tracking_sessions = sum(is.finite(abs_tracking_gap_bps))),
    by = .(ticker, asset, sponsor, implementation_date)]
  if (nrow(coverage) != nrow(funds) || any(coverage$pre_implementation < 20L) ||
      any(coverage$post_implementation < 20L)) {
    stop("Insufficient issuer data before or after the fund document date.")
  }

  outcomes <- c("abs_premium_bps", "signed_premium_bps", "abs_tracking_gap_bps")
  measurements <- melt(daily, id.vars = c("ticker", "asset", "sponsor", "date", "session"),
    measure.vars = outcomes, variable.name = "outcome", value.name = "value", variable.factor = FALSE)
  measurements <- measurements[is.finite(value)]
  # Tracking uses two price/NAV ratios. The first pure post difference is day +2.
  measurements[, pure_post_day := fifelse(outcome == "abs_tracking_gap_bps", 2L, 1L)]

  compare_july <- function(omitted_sponsor) {
    event_index <- match(july, calendar)
    last_date <- calendar[event_index + window_days]
    eligible <- funds[sponsor != omitted_sponsor]
    early <- eligible[implementation_date == july]
    donors <- eligible[!is.na(cash_only_through) & cash_only_through >= last_date &
      implementation_date > last_date]
    sample <- measurements[abs(session - event_index) <= window_days]
    sample[, event_day := session - event_index]
    sample <- sample[event_day < 0L | event_day >= pure_post_day]
    details <- list()
    series <- list()
    for (underlying in c("BTC", "ETH")) {
      early_ids <- early[asset == underlying, ticker]
      donor_ids <- donors[asset == underlying, ticker]
      days <- sample[asset == underlying & ticker %in% c(early_ids, donor_ids), .(
        early_funds = sum(ticker %in% early_ids), cash_funds = sum(ticker %in% donor_ids),
        early_mean_bps = mean(value[ticker %in% early_ids]),
        cash_mean_bps = mean(value[ticker %in% donor_ids])), by = .(date, event_day, outcome)]
      days <- days[early_funds == length(early_ids) & cash_funds == length(donor_ids)]
      setorder(days, date)
      if (length(early_ids) && length(donor_ids)) {
        days[, raw_gap_bps := early_mean_bps - cash_mean_bps]
        days[, reference_gap_bps := mean(tail(raw_gap_bps[event_day < 0L], reference_days)), by = outcome]
        days[, centered_gap_bps := raw_gap_bps - reference_gap_bps]
        series[[underlying]] <- days[is.finite(centered_gap_bps)][, asset := underlying]
      }
      for (endpoint in outcomes) {
        d <- days[outcome == endpoint]
        n_pre <- d[event_day < 0L, .N]
        n_post <- d[event_day > 0L, .N]
        supported <- length(early_ids) && length(donor_ids) && n_pre >= reference_days && n_post > 0L
        status <- if (supported) "descriptive_same_asset_comparison" else "insufficient_comparison_support"
        details[[length(details) + 1L]] <- data.table(asset = underlying, outcome = endpoint,
          omitted_sponsor = omitted_sponsor, event_date = july,
          window_first = calendar[event_index - window_days], window_last = last_date,
          early_tickers = paste(early_ids, collapse = ", "), cash_tickers = paste(donor_ids, collapse = ", "),
          early_funds = length(early_ids), cash_funds = length(donor_ids),
          pre_sessions = if (supported) n_pre else 0L, post_sessions = if (supported) n_post else 0L,
          reference_sessions = if (supported) reference_days else 0L,
          reference_gap_bps = if (supported) d$reference_gap_bps[1L] else NA_real_,
          mean_post_centered_gap_bps = if (supported) d[event_day > 0L, mean(centered_gap_bps)] else NA_real_,
          status = status)
      }
    }
    list(summary = rbindlist(details), event_days = rbindlist(series))
  }

  baseline <- compare_july("None")
  if (any(baseline$summary$status != "descriptive_same_asset_comparison")) {
    stop("Incomplete common event-window support for the July comparison.")
  }
  sensitivity <- rbindlist(lapply(sort(unique(funds$sponsor)), function(sponsor) {
    compare_july(sponsor)$summary
  }))
  individual <- merge(measurements, funds[, .(ticker, implementation_date)], by = "ticker")
  individual[, event_day := session - match(implementation_date, calendar)]
  before_after <- individual[abs(event_day) <= window_days & (event_day < 0L | event_day >= pure_post_day),
    .(pre_sessions = sum(event_day < 0L), post_sessions = sum(event_day > 0L),
      pre_mean_bps = mean(value[event_day < 0L]), post_mean_bps = mean(value[event_day > 0L])),
    by = .(ticker, asset, sponsor, implementation_date, outcome)]
  before_after[, `:=`(post_minus_pre_bps = post_mean_bps - pre_mean_bps,
    comparison_status = fifelse(implementation_date == november,
      "no_documented_cash_only_comparison", "within_fund_descriptive_change"))]

  sources[, `:=`(bytes = file.info(source_files)$size,
    sha256 = vapply(source_files, function(path) digest::digest(path, algo = "sha256", file = TRUE,
      serialize = FALSE), character(1)))]
  output <- output_dir
  if (!dir.create(output)) stop("Cannot create NAV output folder: ", output)
  daily_export <- daily[, .(ticker, asset, sponsor, date, signed_premium_bps,
    abs_premium_bps, abs_tracking_gap_bps, source_file)]
  tables <- list(nav_source_manifest = sources, nav_implementation_manifest = funds,
    nav_daily = daily_export, nav_coverage = coverage, nav_july_comparison = baseline$summary,
    nav_july_event_days = baseline$event_days, nav_july_sponsor_sensitivity = sensitivity,
    nav_fund_before_after = before_after)
  for (name in names(tables)) fwrite(tables[[name]], file.path(output, paste0(name, ".csv")))
  writeLines(c(capture.output(sessionInfo()), "", "Issuer-reported premiums and discounts",
    "All outcomes use basis points. The ratio remains on the issuer's price and valuation basis.",
    "VanEck reports premiums to the nearest basis point. Issuer market-price definitions may differ.",
    "Tracking gap is the absolute daily change in log price/NAV on consecutive trading sessions.",
    "July compares fixed same-asset fund groups with equal fund weights over +/-40 sessions.",
    "Its post mean subtracts the average group gap over the last ten common pre-event sessions.",
    "November changes describe each fund before and after its document date.",
    "ETHA belongs to the July registration cohort. Its operational date is unknown."),
    file.path(output, "nav_run_notes.txt"))

  message("NAV complete. ", nrow(daily_export), " fund-days across ", nrow(coverage),
    " funds. Output folder: ", normalizePath(output, winslash = "/"))
  print(baseline$summary[outcome == "abs_premium_bps", .(asset, early_tickers, cash_tickers,
    pre_sessions, post_sessions, mean_post_centered_gap_bps)])
  invisible(output)
}
