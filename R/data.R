
source_urls <- c(
  real = "https://storage.dosm.gov.my/gdp/gdp_qtr_real_sa_demand.csv",
  nominal = "https://storage.dosm.gov.my/gdp/gdp_qtr_nominal_demand.csv",
  prices = "https://storage.dosm.gov.my/cpi/cpi_2d.csv",
  exchange = "https://storage.data.gov.my/finsector/exr/monthly.csv",
  foreign_gdp = "https://fred.stlouisfed.org/graph/fredgraph.csv?id=GDPC1",
  foreign_cpi = "https://fred.stlouisfed.org/graph/fredgraph.csv?id=CPIAUCSL",
  foreign_rate = "https://fred.stlouisfed.org/graph/fredgraph.csv?id=FEDFUNDS",
  opr = "https://api.bnm.gov.my/public/opr"
)
source_files <- c(paste0(names(source_urls)[1:7], ".csv"), "opr.json")
names(source_files) <- names(source_urls)

extension_urls <- c(finance="https://storage.data.gov.my/publicadmin/federal_finance_qtr.csv",
  revenue="https://storage.data.gov.my/publicadmin/federal_finance_qtr_revenue.csv",
  operating="https://storage.data.gov.my/publicadmin/federal_finance_qtr_oe.csv",
  development="https://storage.data.gov.my/publicadmin/federal_finance_qtr_de.csv",
  debt="https://storage.data.gov.my/publicadmin/federal_finance_qtr_debt_mat.csv",
  employment="https://storage.dosm.gov.my/labour/lfs_qtr.csv",
  investment="https://storage.dosm.gov.my/gdp/gdp_qtr_real_demand_sub.csv",
  real_nsa="https://storage.dosm.gov.my/gdp/gdp_qtr_real_demand.csv",
  fiscal_lookup="https://storage.data.gov.my/publicadmin/federal_finance_lookup.csv",
  gdp_lookup="https://storage.dosm.gov.my/gdp/gdp_lookup.csv")

bnm_opr_decisions_url <- "https://www.bnm.gov.my/opr-decision-and-statement"
bnm_opr_header <- c(Accept = "application/vnd.BNM.API.v1+json")

download_source_file <- function(url, target, key, headers = NULL) {
  status <- download.file(url, target, mode = "wb", headers = headers, quiet = TRUE)
  size <- file.info(target)$size
  if (status != 0 || is.na(size) || size == 0) stop("Source download failed: ", key)
}

opr_rows <- function(rows, rate_column, label) {
  if (!is.data.frame(rows) || !all(c("date", rate_column) %in% names(rows)) || !nrow(rows)) {
    stop(label, " has no decision dates and OPR levels.")
  }
  dates <- as.Date(as.character(rows[["date"]]), format = "%Y-%m-%d")
  rates <- suppressWarnings(as.numeric(as.character(rows[[rate_column]])))
  if (anyNA(dates) || any(!is.finite(rates)) || anyDuplicated(dates)) {
    stop(label, " contains invalid or duplicate OPR decisions.")
  }
  result <- data.frame(date = dates, opr = rates)
  result[order(result$date), , drop = FALSE]
}

read_opr_api <- function(path, allow_empty = FALSE) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Install jsonlite to read BNM's OPR API.")
  payload <- jsonlite::fromJSON(path)
  if (!is.list(payload) || !"data" %in% names(payload)) stop("BNM OPR API response has no data field.")
  rows <- payload[["data"]]
  if (allow_empty && is.list(rows) && !length(rows)) {
    return(data.frame(date = as.Date(character()), opr = numeric()))
  }
  if (is.list(rows) && !is.data.frame(rows) && "date" %in% names(rows)) {
    rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  }
  rate_column <- if ("new_opr_level" %in% names(rows)) "new_opr_level" else "opr"
  opr_rows(rows, rate_column, "BNM OPR API response")
}

download_opr <- function(staging, first_quarter, last_day) {
  bundle <- file.path("data", "bnm_opr_history.csv")
  rows <- NULL
  if (file.exists(bundle)) {
    rows <- opr_rows(read.csv(bundle), "opr", "Bundled BNM decision history")
    if (last_day <= max(rows$date)) {
      write.csv(rows, file.path(staging, "opr.csv"), row.names = FALSE)
      return(list(url = bnm_opr_decisions_url, file = basename(bundle)))
    }
  }
  first_year <- if (is.null(rows)) max(2004L, as.integer(format(first_quarter, "%Y")) - 1L) else
    as.integer(format(max(rows$date), "%Y"))
  last_year <- as.integer(format(last_day, "%Y"))
  if (first_year > last_year) stop("The sample predates the start of BNM's OPR decision history.")
  urls <- paste0(source_urls[["opr"]], "/year/", seq.int(first_year, last_year))
  target <- file.path(staging, "opr-response.json")
  on.exit(unlink(target), add = TRUE)
  updates <- lapply(urls, function(url) {
    download_source_file(url, target, paste("BNM OPR", basename(url)), bnm_opr_header)
    read_opr_api(target, allow_empty = TRUE)
  })
  merged <- unique(do.call(rbind, c(list(rows), updates)))
  if (!nrow(merged)) stop("BNM did not return any OPR decision history for the selected sample.")
  rows <- opr_rows(merged, "opr", "Combined BNM decision history")
  write.csv(rows, file.path(staging, "opr.csv"), row.names = FALSE)
  list(url = paste(c(if (file.exists(bundle)) bnm_opr_decisions_url, urls), collapse = " | "),
       file = if (file.exists(bundle)) basename(bundle) else NA_character_)
}

next_snapshot_path <- function(snapshot, date = Sys.Date()) {
  if (!file.exists(snapshot)) return(snapshot)
  dated <- file.path(dirname(snapshot), paste0(basename(snapshot), "-", format(date, "%Y-%m-%d")))
  candidate <- dated
  suffix <- 1L
  while (file.exists(candidate)) {
    suffix <- suffix + 1L
    candidate <- paste0(dated, "-", suffix)
  }
  candidate
}

download_sources <- function(snapshot, opr_csv = NULL) {
  if (file.exists(snapshot)) {
    stop("The download folder already exists: ", snapshot, ". Choose a different folder.")
  }
  dir.create(dirname(snapshot), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile("source-", tmpdir = dirname(snapshot))
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  old <- options(timeout = max(120, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  for (key in setdiff(names(source_urls), "opr")) {
    target <- file.path(staging, source_files[[key]])
    download_source_file(source_urls[[key]], target, key)
  }
  dir.create(file.path(staging,"extension"))
  for (key in names(extension_urls)) download_source_file(extension_urls[[key]],
    file.path(staging,"extension",paste0(key,".csv")),key)
  write.csv(data.frame(series=names(extension_urls),url=unname(extension_urls),
    downloaded_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
    md5=unname(tools::md5sum(file.path(staging,"extension",paste0(names(extension_urls),".csv"))))),
    file.path(staging,"extension","download-manifest.csv"),row.names=FALSE)
  as_of <- Sys.Date()
  urls <- source_urls
  supplied <- setNames(rep(NA_character_, length(urls)), names(urls))
  if (is.null(opr_csv)) {
    real <- read.csv(file.path(staging, source_files[["real"]]))
    dates <- released_real_gdp(real, as_of)$date
    last_day <- seq(max(dates), by = "quarter", length.out = 2L)[2] - 1
    opr <- download_opr(staging, min(dates), last_day)
    urls[["opr"]] <- opr$url
    supplied[["opr"]] <- opr$file
  } else {
    if (!file.copy(opr_csv, file.path(staging, "opr.csv"))) stop("Cannot copy the OPR CSV.")
    urls[["opr"]] <- bnm_opr_decisions_url
    supplied[["opr"]] <- basename(opr_csv)
  }
  data <- prepare_data(staging, as_of)
  write.csv(data.frame(key = names(urls), url = unname(urls),
                       downloaded_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
                       supplied_file = unname(supplied)),
            file.path(staging, "manifest.csv"), row.names = FALSE)
  if (file.exists(snapshot) || !file.rename(staging, snapshot)) {
    stop("Could not save the completed download to ", snapshot, ". Choose another folder and retry.")
  }
  invisible(prepare_data(snapshot, as_of))
}

quarter_start <- function(date) {
  date <- as.Date(date)
  month <- as.integer(format(date, "%m"))
  as.Date(sprintf("%s-%02d-01", format(date, "%Y"), (month - 1) %/% 3 * 3 + 1))
}

quarter_label <- function(date) {
  paste0(format(date, "%Y"), " Q", (as.integer(format(date, "%m")) - 1) %/% 3 + 1)
}

quarterly <- function(date, value, end = FALSE) {
  date <- as.Date(date)
  good <- !is.na(date) & is.finite(value)
  date <- date[good]
  value <- value[good]
  if (anyDuplicated(date)) stop("Duplicate monthly dates in source data.")
  groups <- split(seq_along(date), format(quarter_start(date), "%Y-%m-%d"))
  data.frame(date = as.Date(names(groups), format = "%Y-%m-%d"),
             value = vapply(groups, function(index) {
               month <- as.integer(format(date[index], "%m"))
               if (end) {
                 last <- index[month %% 3L == 0L]
                 if (!length(last)) return(NA_real_)
                 return(value[last[which.max(date[last])]])
               }
               if (length(unique(month)) != 3L) return(NA_real_)
               mean(value[index])
             }, numeric(1)))
}

observed <- function(data, date, value) {
  if (anyDuplicated(data[[date]])) stop("Duplicate quarterly dates in source data.")
  data.frame(date = as.Date(data[[date]]), value = as.numeric(data[[value]]))
}

released_real_gdp <- function(real, as_of) {
  gdp <- observed(subset(real, series == "abs" & type == "e0"), "date", "value")
  gdp <- gdp[is.finite(gdp$value) & !is.na(gdp$date) & gdp$date < quarter_start(as_of), ]
  if (nrow(gdp) < 21L) stop("Too few released quarterly GDP observations.")
  gdp
}

snapshot_files_available <- function(paths) {
  info <- file.info(paths)
  !is.na(info$size) & !info$isdir & info$size > 0
}

quarter_opr <- function(snapshot, dates, as_of) {
  local <- file.path(snapshot, "opr.csv")
  rows <- if (snapshot_files_available(local)) opr_rows(read.csv(local), "opr", "opr.csv") else
    read_opr_api(file.path(snapshot, "opr.json"))
  rows <- rows[rows$date <= as_of, , drop = FALSE]
  if (!nrow(rows) || min(rows$date) > max(dates)) {
    stop("The OPR file has no usable history for the GDP sample. Download a fresh data snapshot.")
  }
  next_dates <- seq(min(dates), by = "quarter", length.out = length(dates) + 1L)[-1L]
  vapply(seq_along(dates), function(j) {
    days <- seq(dates[j], next_dates[j] - 1, by = "day")
    index <- findInterval(as.numeric(days), as.numeric(rows$date))
    if (any(index == 0L) || max(days) > as_of) return(NA_real_)
    mean(rows$opr[index])
  }, numeric(1))
}

prepare_data <- function(snapshot, as_of = Sys.Date()) {
  if (!dir.exists(snapshot)) {
    stop("Snapshot folder not found: ", snapshot, ". Enter the folder containing the saved data files.")
  }
  required <- unname(source_files[names(source_files) != "opr"])
  missing <- required[!snapshot_files_available(file.path(snapshot, required))]
  if (!any(snapshot_files_available(file.path(snapshot, c("opr.csv", "opr.json"))))) {
    missing <- c(missing, "opr.csv or opr.json")
  }
  if (length(missing)) {
    stop("Snapshot ", snapshot, " is incomplete. Missing or empty: ",
         paste(missing, collapse = ", "), ". Choose a completed snapshot or download the series.")
  }
  read_source <- function(key) read.csv(file.path(snapshot, source_files[[key]]), na.strings = c("", ".", "NA"))
  as_of <- as.Date(as_of)
  real <- read_source("real")
  # Provider currency names are uppercase; normalise names at ingestion.
  nominal <- read_source("nominal")
  prices <- read_source("prices")
  exchange <- read_source("exchange")
  names(exchange) <- tolower(names(exchange))
  if (!"usd" %in% names(exchange)) stop("Exchange-rate source has no USD column.")
  if (!all(c("e0", "e2") %in% real$type) || !all(c("e0", "e2") %in% nominal$type)) {
    stop("Could not locate DOSM GDP (e0) and government final consumption (e2).")
  }
  fred <- function(key, code, monthly = TRUE) {
    d <- read_source(key)
    date <- intersect(c("observation_date", "DATE"), names(d))
    if (length(date) != 1L || !(code %in% names(d))) stop("Unexpected FRED columns for ", code)
    if (monthly) quarterly(d[[date]], as.numeric(d[[code]])) else observed(d, date, code)
  }
  real_gdp <- released_real_gdp(real, as_of)
  dates <- seq(min(real_gdp$date), max(real_gdp$date), by = "quarter")
  get <- function(series) series$value[match(dates, series$date)]
  gdp <- get(real_gdp)
  gov <- get(observed(subset(real, series == "abs" & type == "e2"), "date", "value"))
  if (!"e1" %in% real$type) stop("DOSM private final consumption (e1) is missing from real.csv.")
  private_consumption <- get(observed(subset(real, series == "abs" & type == "e1"), "date", "value"))
  ngdp <- get(observed(subset(nominal, series == "abs" & type == "e0"), "date", "value"))
  ngov <- get(observed(subset(nominal, series == "abs" & type == "e2"), "date", "value"))
  prices <- subset(prices, division == "overall")
  exchange <- subset(exchange, indicator == "end")
  cpi <- get(quarterly(prices$date, prices$index))
  fx <- get(quarterly(exchange$date, exchange$usd, end = TRUE))
  foreign_gdp <- get(fred("foreign_gdp", "GDPC1", monthly = FALSE))
  foreign_cpi <- get(fred("foreign_cpi", "CPIAUCSL"))
  foreign_rate <- get(fred("foreign_rate", "FEDFUNDS"))
  log_growth <- function(x) {
    if (any(x <= 0, na.rm = TRUE)) stop("A level series contains nonpositive values.")
    c(NA_real_, 100 * diff(log(x)))
  }
  extension <- if(dir.exists(file.path(snapshot,"extension")))file.path(snapshot,"extension") else file.path("data", "extension")
  labour <- read.csv(file.path(extension, "employment.csv"))
  employment <- get(observed(labour, "date", "lf_employed"))
  employment <- employment * 1000 # DOSM publishes thousands of persons.
  investment <- get(observed(subset(real, series == "abs" & type == "e3"), "date", "value"))
  nsa <- read.csv(file.path(extension, "real_nsa.csv"))
  nsa_gdp <- get(observed(subset(nsa, series == "abs" & type == "e0"), "date", "value"))
  deflator <- ngdp / nsa_gdp

  result <- data.frame(date = dates, gdp = log_growth(gdp), cpi = log_growth(cpi),
             opr = quarter_opr(snapshot, dates, as_of), fx = log_growth(fx), gov = log_growth(gov),
             foreign_gdp = log_growth(foreign_gdp), foreign_cpi = log_growth(foreign_cpi),
             foreign_rate = foreign_rate, pc_growth = log_growth(private_consumption),
             investment_growth = log_growth(investment), employment_growth = log_growth(employment),
             deflator = log_growth(deflator), employment_persons = employment, real_gdp_sa = gdp,
             real_gdp_nsa = nsa_gdp, deflator_index = deflator,
             nominal_investment = get(observed(subset(nominal, series == "abs" & type == "e3"), "date", "value")),
             nominal_gdp = ngdp, nominal_gov = ngov)
  attr(result,"extension_directory") <- extension
  result
}

estimation_window <- function(data, start, end) {
  data[data$date >= as.Date(start) & data$date <= as.Date(end), , drop = FALSE]
}

observable_counts <- function(data) {
  vapply(data[observables], function(series) sum(is.finite(series)), integer(1))
}

training_data <- function(data, end = max(data$date), start = min(data$date), parameters = default_parameters(), pandemic_scale = 4, cpi_seasonal = c("none", "quarter_means")) {
  cpi_seasonal <- match.arg(cpi_seasonal)
  extension_directory <- attr(data,"extension_directory")
  if(is.null(extension_directory))extension_directory <- "data/extension"
  data <- estimation_window(data, start, end)
  data <- data[order(data$date), ]
  if (nrow(data) < 20L || anyDuplicated(data$date) ||
      !all(data$date == seq(min(data$date), max(data$date), by = "quarter"))) {
    stop("Estimation needs at least 20 consecutive quarterly rows.")
  }
  counts <- observable_counts(data)
  if (counts[["gdp"]] < 16L) {
    stop("Real GDP growth has ", counts[["gdp"]],
         " available quarters in this window. Select a window with at least 16 GDP observations.")
  }
  if (counts[["pc_growth"]] < 16L) stop("Consumption-observed model needs at least 16 private consumption growth observations.")
  if (any(counts[c("investment_growth", "employment_growth", "deflator")] < 16L)) stop("Version 2 requires at least 16 observations for investment, employment and the GDP deflator.")
  x <- as.matrix(data[observables])
  x[!is.finite(x)] <- NA_real_
  group <- as.integer(format(data$date, "%m")) %/% 3L + 1L
  season <- vapply(1:4, function(q) mean(x[group == q, "cpi"], na.rm = TRUE), numeric(1))
  has_cpi_season <- all(is.finite(season))
  # Short-sample quarter means confound tax, fuel-price and pandemic events with seasonality.
  # Keep published headline inflation unadjusted by default. Legacy adjustment is explicit.
  cpi_season <- if (cpi_seasonal == "quarter_means" && has_cpi_season) season - mean(season) else numeric(4L)
  x[, "cpi"] <- x[, "cpi"] - cpi_season[group]
  # A predeclared pandemic window changes variance, while every observation is retained.
  pandemic <- data$date >= as.Date("2020-04-01") & data$date <= as.Date("2021-10-01")
  scales <- ifelse(pandemic, pandemic_scale, 1)
  center <- vapply(seq_along(observables), function(j) {
    good <- is.finite(x[, j])
    if (!any(good)) return(NA_real_)
    weighted.mean(x[good, j], 1 / scales[good]^2)
  }, numeric(1))
  names(center) <- observables
  center[counts == 0L] <- NA_real_
  good <- is.finite(data$nominal_gov) & is.finite(data$nominal_gdp) & data$nominal_gdp > 0
  if (sum(good) < 16L) stop("Insufficient nominal GDP and government consumption to anchor the fiscal share.")
  parameters["share_g"] <- sum(data$nominal_gov[good]) / sum(data$nominal_gdp[good])
  parameters["share_i"] <- sum(data$nominal_investment[good]) / sum(data$nominal_gdp[good])
  if (parameters["share_g"] + parameters["share_i"] + parameters["share_x"] >= .95) stop("Expenditure weights leave insufficient domestic consumption.")
  fiscal_main <- read.csv(file.path(extension_directory,"finance.csv"))
  fiscal_oe <- read.csv(file.path(extension_directory,"operating.csv"))
  fiscal_rev <- read.csv(file.path(extension_directory,"revenue.csv"))
  anchor_share <- function(rows, date_key = "date") {
    ix <- match(data$date, as.Date(rows[[date_key]]));v <- rows$value[ix]
    ok <- is.finite(v) & is.finite(data$nominal_gdp) & data$nominal_gdp > 0
    if (sum(ok)<16L) stop("Insufficient quarterly fiscal observations for Version 2 calibration.")
    sum(v[ok])/sum(data$nominal_gdp[ok])
  }
  parameters["share_de"] <- anchor_share(subset(fiscal_main, variable == "spending_de_gross"))
  parameters["share_transfers"] <- anchor_share(subset(fiscal_oe, object == "subsidies_sa"))
  parameters["share_directtax"] <- anchor_share(subset(fiscal_rev, category == "tax_direct" & variable == "total"))
  real_rate <- center[["opr"]] / 4 - center[["cpi"]]
  if (is.finite(real_rate) && real_rate > 0) parameters["beta"] <- exp(-real_rate / 100)
  list(y = sweep(x, 2L, center), center = center, season = cpi_season,
       shock_scale = scales, pandemic_scale = pandemic_scale,
       calibration_version = "2026-12-version2-capital-employment-fiscal", seasonal_method = cpi_seasonal,
       raw = data, parameters = parameters, counts = counts, conditioning_observables = observables, has_cpi_season = has_cpi_season)
}
