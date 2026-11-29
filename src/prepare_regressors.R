# Downloads and aggregates the external monthly regressors used by src/regression.R.
# Run from the repository root: Rscript src/prepare_regressors.R
# Hand-coded inputs (no download): data/regressors/relief_payments.csv (official programme
# dates, sources in the file) and data/regressors/lunar_new_year.csv.
dir <- "data/regressors"
tmp <- tempfile("regressors"); dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

# OECD consumer confidence (amplitude adjusted, long-term average = 100), Korea only;
# Taiwan is not an OECD member. Korea's series is derived from the Bank of Korea CCSI.
cci_url <- "https://sdmx.oecd.org/public/rest/data/OECD.SDD.STES,DSD_STES@DF_CLI,4.1/KOR.M.CCICP...AA...H?startPeriod=2014-01&endPeriod=2022-12&format=csvfile"
cci <- read.csv(cci_url)
cci <- data.frame(country = "Korea", month = as.integer(sub("-", "", cci$TIME_PERIOD)), cci = cci$OBS_VALUE)
cci <- cci[order(cci$month), ]
stopifnot(nrow(cci) == 108L, !anyDuplicated(cci$month), all(is.finite(cci$cci)))
write.csv(cci, file.path(dir, "consumer_confidence_korea_oecd.csv"), row.names = FALSE)

# Google COVID-19 Community Mobility Reports, national rows, monthly means of daily values
# (Feb 2020 – Oct 2022). Used only as a validation outcome, never as a control.
zip <- file.path(tmp, "mobility.zip")
download.file("https://www.gstatic.com/covid19/mobility/Region_Mobility_Report_CSVs.zip", zip, mode = "wb", quiet = TRUE)
files <- grep("^202[0-2]_(KR|TW)_Region", unzip(zip, list = TRUE)$Name, value = TRUE)
unzip(zip, files = files, exdir = tmp)
m <- do.call(rbind, lapply(file.path(tmp, files), read.csv))
blank <- function(x) is.na(x) | x == ""
m <- m[blank(m$sub_region_1) & blank(m$metro_area), ]
places <- grep("_percent_change_from_baseline$", names(m), value = TRUE)
m$month <- as.integer(format(as.Date(m$date), "%Y%m"))
long <- do.call(rbind, lapply(places, function(p) {
  key <- list(country = m$country_region, month = m$month)
  a <- aggregate(list(mean_pct = m[[p]]), key, mean, na.rm = TRUE)
  n <- aggregate(list(days = is.finite(m[[p]])), key, sum)
  data.frame(merge(a, n), place = sub("_percent_change_from_baseline", "", p))
}))
long$country[long$country == "South Korea"] <- "Korea"
stopifnot(setequal(long$country, c("Korea", "Taiwan")), !anyDuplicated(long[c("country", "month", "place")]))
write.csv(long[order(long$country, long$place, long$month), ], file.path(dir, "google_mobility_national_monthly.csv"), row.names = FALSE)
cat("Wrote", nrow(cci), "consumer-confidence months and", nrow(long), "mobility rows.\n")
