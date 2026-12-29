#=========================================================
# Job postings data
#
# Indeed job postings indices downloaded from FRED
# (seasonally adjusted, 1 February 2020 = 100).
#
# Each daily value is a 7-day trailing average, so the value on
# a Saturday covers that Sunday-Saturday week. Weekly values are
# therefore Saturday values. Monthly values are averages of the
# daily values within each calendar month.
#
# A free FRED API key is required. Store it once in the .Renviron
# file as FRED_API_KEY=your_key and restart R.
#
# Required packages:
# install.packages(c("fredr","dplyr","tidyr","purrr","tibble",
#                    "lubridate","ggplot2"))
#=========================================================

library(fredr)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(lubridate)
library(ggplot2)

base_dir <- "D:/AI_jobs_SO_R1"
save_dir <- file.path(base_dir, "Job_postings")
dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(save_dir)) stop("Could not create ", save_dir, ". Check that drive D: is available.")
cat("Saving to:", save_dir, "\n")

api_key <- Sys.getenv("FRED_API_KEY")
if (api_key == "") stop("FRED_API_KEY was not found. Add it to the .Renviron file and restart R.")
fredr_set_key(api_key)

#---------------------------------------------------------
# 1. Series
#---------------------------------------------------------
fred_series <- tribble(
  ~var_name,             ~label,                       ~series_id,
  "Indeed_US_Overall",   "US: overall",                "IHLIDXUS",
  "Indeed_SoftwareDev",  "US: software development",   "IHLIDXUSTPSOFTDEVE",
  "Indeed_CustService",  "US: customer service",       "IHLIDXUSTPCUSTSERV",
  "Indeed_Accounting",   "US: accounting",             "IHLIDXUSTPACCO",
  "Indeed_Construction", "US: construction",           "IHLIDXUSTPCONS",
  "Indeed_Nursing",      "US: nursing",                "IHLIDXUSTPNURS",
  "Indeed_UK",           "UK: overall",                "IHLIDXGB",
  "Indeed_Canada",       "Canada: overall",            "IHLIDXCA",
  "Indeed_Australia",    "Australia: overall",         "IHLIDXAU"
)
us_vars      <- fred_series$var_name[1:6]
country_vars <- c("Indeed_US_Overall", "Indeed_UK", "Indeed_Canada", "Indeed_Australia")

#---------------------------------------------------------
# 2. Dates (all weeks run Sunday to Saturday)
#---------------------------------------------------------
data_start <- as.Date("2020-02-01")   # base date of the indices
data_end   <- as.Date("2026-12-11")   # last daily observation
long_start <- as.Date("2020-02-02")   # first week, long sample (Sunday)
main_start <- as.Date("2022-12-04")   # first week, main sample (Sunday)
week_last  <- as.Date("2026-11-29")   # last complete week (ends 5 December 2026)
month_last <- as.Date("2026-11-01")   # last complete month

#---------------------------------------------------------
# 3. Download daily data
#---------------------------------------------------------
with_retry <- function(f, what, tries = 3) {
  for (k in seq_len(tries)) {
    out <- tryCatch(f(), error = function(e) { message("  ", what, ": ", conditionMessage(e)); NULL })
    if (!is.null(out) && nrow(out) > 0) return(out)
    Sys.sleep(5 * k)
  }
  stop("Could not download ", what, ". Check the internet connection and the FRED key, then run again.")
}

get_fred_series <- function(series_id, var_name) {
  cat("Downloading:", var_name, "\n")
  with_retry(function() fredr(series_id = series_id, observation_start = data_start,
                              observation_end = data_end), var_name) %>%
    transmute(date = as.Date(date), var_name = !!var_name, value = as.numeric(value))
}
daily_long <- map2_dfr(fred_series$series_id, fred_series$var_name, get_fred_series)

series_info <- map2_dfr(fred_series$series_id, fred_series$var_name, function(id, v) {
  info <- with_retry(function() fredr_series(series_id = id), paste(v, "information"))
  tibble(var_name = v, series_id = id, title = info$title[1],
         fred_last_updated = as.character(info$last_updated[1]))
})

if (anyDuplicated(daily_long[, c("date", "var_name")]) > 0) stop("Duplicate dates were returned.")
if (any(daily_long$value <= 0, na.rm = TRUE)) stop("Non-positive index values were returned.")

daily <- tibble(date = seq(data_start, data_end, by = "day")) %>%
  left_join(daily_long %>% pivot_wider(names_from = var_name, values_from = value), by = "date") %>%
  select(date, all_of(fred_series$var_name))
if (anyNA(daily)) stop("Some daily values are missing. Run the script again later.")
write.csv(daily, file.path(save_dir, "Job_Postings_Daily.csv"), row.names = FALSE)

#---------------------------------------------------------
# 4. Weekly values (Saturday)
#---------------------------------------------------------
weekly_long <- tibble(week_start = seq(long_start, week_last, by = 7)) %>%
  mutate(week_end = week_start + 6) %>%
  left_join(daily, by = c("week_end" = "date"))
weekly_main <- weekly_long %>% filter(week_start >= main_start)
write.csv(weekly_long, file.path(save_dir, "Job_Postings_Weekly_Long.csv"), row.names = FALSE)
write.csv(weekly_main, file.path(save_dir, "Job_Postings_Weekly_Main.csv"), row.names = FALSE)

#---------------------------------------------------------
# 5. Monthly values (complete calendar months only)
#---------------------------------------------------------
monthly <- daily %>%
  mutate(month = floor_date(date, "month")) %>%
  filter(month <= month_last) %>%
  group_by(month) %>%
  summarise(across(all_of(country_vars), mean), .groups = "drop")
write.csv(monthly, file.path(save_dir, "Job_Postings_Monthly.csv"), row.names = FALSE)

#---------------------------------------------------------
# 6. Series information
#---------------------------------------------------------
series_info <- series_info %>%
  mutate(first_date = data_start, last_date = data_end, download_date = Sys.Date())
write.csv(series_info, file.path(save_dir, "Job_Postings_Series_Information.csv"), row.names = FALSE)

#---------------------------------------------------------
# 7. Graphs
#---------------------------------------------------------
save_png <- function(p, name, w = 9, h = 7) {
  ggsave(file.path(save_dir, name), p, width = w, height = h, dpi = 300, bg = "white")
}
plot_series <- function(d, date_col, vars, title, subtitle) {
  d %>% select(date = all_of(date_col), all_of(vars)) %>%
    pivot_longer(-date, names_to = "var_name", values_to = "value") %>%
    mutate(label = factor(var_name, levels = vars,
                          labels = fred_series$label[match(vars, fred_series$var_name)])) %>%
    ggplot(aes(date, value)) +
    geom_hline(yintercept = 100, colour = "grey75") +
    geom_line(colour = "#1F5A94", linewidth = 0.5) +
    facet_wrap(~ label, ncol = 2, scales = "free_y") +
    labs(title = title, subtitle = subtitle, x = NULL, y = "Index (1 February 2020 = 100)") +
    theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank())
}
save_png(plot_series(weekly_long, "week_end", us_vars, "US job postings on Indeed, weekly",
                     "Vertical scales differ"), "Fig_J1_US_Weekly_Long.png", h = 8)
save_png(plot_series(weekly_main, "week_end", us_vars, "US job postings on Indeed, weekly, from December 2022",
                     "Vertical scales differ"), "Fig_J2_US_Weekly_Main.png", h = 8)
save_png(plot_series(monthly, "month", country_vars, "Job postings on Indeed by country, monthly",
                     "Vertical scales differ"), "Fig_J3_Countries_Monthly.png", h = 6)

cat("\nWeeks: Main =", nrow(weekly_main), "| Long =", nrow(weekly_long), "| Months =", nrow(monthly), "\n")
cat("Finished. Files are in", save_dir, "\n")
