# Fetch and aggregate the second set of external regressors (province panel).
# Run once: Rscript src/prepare_regressors2.R
# Writes monthly CSVs under data/regressors/.
suppressMessages(library(jsonlite))
out <- "data/regressors"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
ym <- function(d) as.integer(format(as.Date(d), "%Y%m"))

# Province seat coordinates (provincial capitals / city halls).
prov <- data.frame(
  unit_code = c("KR-11","KR-26","KR-27","KR-28","KR-29","KR-30","KR-31","KR-41",
                "KR-42","KR-43","KR-44","KR-45","KR-46","KR-47","KR-48","KR-49"),
  ko = c("서울","부산","대구","인천","광주","대전","울산","경기",
         "강원","충북","충남","전북","전남","경북","경남","제주"),
  lat = c(37.566,35.180,35.871,37.456,35.160,36.351,35.539,37.275,
          37.885,36.635,36.659,35.820,34.816,36.576,35.238,33.499),
  lon = c(126.978,129.075,128.601,126.705,126.851,127.385,129.311,127.009,
          127.730,127.491,126.673,127.109,126.463,128.505,128.692,126.531))

# 1. Province COVID cases and deaths (cumulative daily, coronaboard_kr; KDCA press releases).
cb <- read.csv("https://raw.githubusercontent.com/jooeungen/coronaboard_kr/master/kr_regional_daily.csv",
               fileEncoding = "UTF-8")
cb$date <- as.Date(as.character(cb$date), "%Y%m%d")
cb <- cb[cb$region %in% prov$ko, ]
cb <- cb[order(cb$region, cb$date), ]
cb$month <- ym(cb$date)
# Month-end cumulative -> monthly new; cumulative series are monotone apart from corrections.
last <- aggregate(cbind(confirmed, death) ~ region + month, cb, function(x) max(x, na.rm = TRUE))
last <- last[order(last$region, last$month), ]
last$new_cases <- ave(last$confirmed, last$region, FUN = function(x) pmax(diff(c(0, x)), 0))
last$new_deaths <- ave(last$death, last$region, FUN = function(x) pmax(diff(c(0, x)), 0))
last$unit_code <- prov$unit_code[match(last$region, prov$ko)]
# Coronaboard starts 2020-02-17; earlier months (31 cases nationally) are zero.
write.csv(last[last$month <= 202212, c("unit_code","month","new_cases","new_deaths")],
          file.path(out, "province_covid_monthly.csv"), row.names = FALSE)

# 2. Province weather, daily 2014-2022 (Open-Meteo ERA5 archive).
w <- fromJSON(paste0("https://archive-api.open-meteo.com/v1/archive?latitude=",
  paste(prov$lat, collapse = ","), "&longitude=", paste(prov$lon, collapse = ","),
  "&start_date=2014-01-01&end_date=2022-12-31",
  "&daily=temperature_2m_mean,temperature_2m_max,precipitation_sum&timezone=Asia%2FSeoul"),
  simplifyVector = FALSE)
wx <- do.call(rbind, lapply(seq_along(w), function(i) {
  d <- w[[i]]$daily
  data.frame(unit_code = prov$unit_code[i], date = unlist(d$time),
             tmean = as.numeric(sapply(d$temperature_2m_mean, function(v) if (is.null(v)) NA else v)),
             tmax = as.numeric(sapply(d$temperature_2m_max, function(v) if (is.null(v)) NA else v)),
             prcp = as.numeric(sapply(d$precipitation_sum, function(v) if (is.null(v)) NA else v)))
}))
wx$month <- ym(wx$date)
wm <- aggregate(cbind(tmean, prcp) ~ unit_code + month, wx, mean)
wm$rain_days <- aggregate(prcp ~ unit_code + month, wx, function(x) sum(x >= 1))$prcp
wm$hot_days <- aggregate(tmax ~ unit_code + month, wx, function(x) sum(x >= 33))$tmax
wm$prcp <- wm$prcp * 1  # daily mean mm
write.csv(wm, file.path(out, "province_weather_monthly.csv"), row.names = FALSE)

# 3. Province PM2.5 (Open-Meteo CAMS air quality; hourly -> monthly mean and bad-air days).
aq <- fromJSON(paste0("https://air-quality-api.open-meteo.com/v1/air-quality?latitude=",
  paste(prov$lat, collapse = ","), "&longitude=", paste(prov$lon, collapse = ","),
  "&start_date=2020-01-01&end_date=2022-12-31&hourly=pm2_5&timezone=Asia%2FSeoul"),
  simplifyVector = FALSE)
pm <- do.call(rbind, lapply(seq_along(aq), function(i) {
  h <- aq[[i]]$hourly
  data.frame(unit_code = prov$unit_code[i], time = unlist(h$time),
             pm25 = as.numeric(sapply(h$pm2_5, function(v) if (is.null(v)) NA else v)))
}))
pm$date <- substr(pm$time, 1, 10)
pmd <- aggregate(pm25 ~ unit_code + date, pm, mean)
pmd$month <- ym(pmd$date)
pmm <- aggregate(pm25 ~ unit_code + month, pmd, mean)
pmm$bad_air_days <- aggregate(pm25 ~ unit_code + month, pmd, function(x) sum(x > 35))$pm25
write.csv(pmm, file.path(out, "province_pm25_monthly.csv"), row.names = FALSE)

# 4. OxCGRT policy sub-indicators, Korea and Taiwan, daily -> monthly mean.
ox <- read.csv("https://raw.githubusercontent.com/OxCGRT/covid-policy-dataset/main/data/OxCGRT_compact_national_v1.csv",
               check.names = FALSE)
ox <- ox[ox$CountryCode %in% c("KOR","TWN"), ]
keep <- c("C1M_School closing","C2M_Workplace closing","C3M_Cancel public events",
          "C4M_Restrictions on gatherings","C5M_Close public transport","C6M_Stay at home requirements",
          "C7M_Restrictions on internal movement","C8EV_International travel controls",
          "E1_Income support","E2_Debt/contract relief","H1_Public information campaigns",
          "H2_Testing policy","H3_Contact tracing","H6M_Facial Coverings","H7_Vaccination policy",
          "H8M_Protection of elderly people","StringencyIndex_Average","ContainmentHealthIndex_Average",
          "EconomicSupportIndex")
ox$month <- as.integer(substr(ox$Date, 1, 6))
om <- aggregate(ox[keep], ox[c("CountryCode","month")], mean, na.rm = TRUE)
names(om) <- c("country_code", "month", "C1","C2","C3","C4","C5","C6","C7","C8","E1","E2",
                "H1","H2","H3","H6","H7","H8","stringency","containment_health","economic_support")
write.csv(om[om$month <= 202212, ], file.path(out, "oxcgrt_subindicators_monthly.csv"), row.names = FALSE)

# 5. Markets and prices from FRED (monthly means).
fred <- function(id) {
  d <- read.csv(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id), na.strings = c(".", ""))
  names(d) <- c("date", "value")
  d$month <- ym(d$date)
  d <- aggregate(value ~ month, d, mean)
  d$series <- id
  d[d$month >= 201401 & d$month <= 202212, ]
}
ids <- c(krw_usd = "DEXKOUS", brent = "DCOILBRENTEU", kospi = "SPASTT01KRM661N",
         kr_unemp = "LRHUTTTTKRM156S", kr_rate = "IRSTCI01KRM156N")
fr <- do.call(rbind, lapply(names(ids), function(n) { d <- fred(ids[[n]]); d$name <- n; d }))
write.csv(fr, file.path(out, "fred_markets_monthly.csv"), row.names = FALSE)

cat("done\n")
for (f in list.files(out, pattern = "province|oxcgrt|fred", full.names = TRUE))
  cat(f, nrow(read.csv(f)), "rows\n")
