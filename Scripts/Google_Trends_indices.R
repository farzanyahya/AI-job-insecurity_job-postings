# ================================================================
# Google Trends indices
#
# Method:
#   - Each group is sent as up to five sub-groups in one request, so
#     Google puts them on the same scale and they can be added up
#   - Two weekly windows, each under five years, are joined at January
#     2022, so the main sample (from December 2022) contains no join
#   - "<1" is set to 0.5 (low but positive)
#   - Coverage is the share of periods above zero; the target is 80%
#
# How to run: Google Trends returns a random sample of searches, so
# run the whole script once a day on several days. Each day adds one
# repeat download, and the indices use the average of all repeats.
# If Google limits the requests, run the script again later the same
# day: finished downloads are kept in "raw_downloads".
#
# Required packages:
# install.packages(c("gtrendsR","dplyr","tidyr","purrr","tibble",
#                    "lubridate","ggplot2"))
# ================================================================

library(gtrendsR)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(lubridate)
library(ggplot2)

base_dir   <- "D:/AI_jobs_SO_R1"
trends_dir <- file.path(base_dir, "Google_trends")
cache_dir  <- file.path(trends_dir, "raw_downloads")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(cache_dir)) stop("Could not create ", cache_dir, ". Check that drive D: is available.")

MAX_REPEATS  <- 5      # stop collecting after this many days
min_coverage <- 0.80
RUN_DATE     <- format(Sys.Date())

# ------------------------------------------------------------
# 1. Locations and windows (all weeks run Sunday to Saturday)
# ------------------------------------------------------------
locations <- c(US = "US", UK = "GB", Canada = "CA", Australia = "AU", Worldwide = "")
redundancy_places <- c("UK", "Australia")

long_start <- as.Date("2020-02-02")   # Sunday
main_start <- as.Date("2022-12-04")   # Sunday
end_date   <- as.Date("2026-12-19")   # Saturday
join_date  <- as.Date("2022-01-02")   # Sunday; later weeks use window "new"
# Over five years, Google returns MONTHLY data. Complete months only.
month_first <- as.Date("2020-02-01")
month_main  <- as.Date("2022-12-01")
month_last  <- as.Date("2026-11-01")
windows <- tibble(window = c("new", "monthly", "old"),
                  start  = c(join_date, month_first, long_start),
                  end    = c(end_date, as.Date("2026-11-30"), as.Date("2024-12-28")))
if (Sys.Date() <= end_date) stop("The last sample week is not complete yet.")

# ------------------------------------------------------------
# 2. Term groups. Each line is one sub-group.
# ------------------------------------------------------------
terms <- list(
  AI_Specific = c(
    loss       = "AI job loss + AI job losses + AI layoffs + AI layoff + AI unemployment",
    replacing  = "AI replacing jobs + AI replacing job + jobs AI will replace + will AI replace me",
    taking     = "AI taking jobs + AI taking job + will AI take my job + will AI take jobs",
    safe_jobs  = "jobs AI can't replace"),
  # The unquoted automation terms are sent singly, so "-AI" clearly applies.
  # Google does not accept "-AI" after a quoted phrase, so "job automation"
  # may include a few searches that also mention AI.
  Technology_NonAI = c(
    robots_jobs     = "will robots take my job + robots take jobs + robots taking jobs + robots taking job",
    robots_workers  = "robots replacing workers + robots replacing humans + \"technological unemployment\"",
    job_automation  = "\"job automation\"",
    automation_loss = "automation job loss -AI",
    automation_repl = "automation replacing jobs -AI"),
  # "-AI" keeps searches for AI layoffs out of the general control
  General_Insecurity = c(
    layoffs    = "layoffs -AI",
    layoff     = "layoff -AI",
    security   = "\"job security\"",
    laid_off   = "getting laid off + losing my job + will I get laid off"),
  AI_Awareness = c(
    chatgpt    = "ChatGPT",
    ai         = "artificial intelligence",
    genai      = "generative AI"),
  Labour_Market_Adaptation = c(
    course     = "AI course + AI courses",
    certificate = "AI certification + AI certifications",
    skills     = "AI skills + AI skill",
    reskilling = "reskilling + upskilling")
)
# Extra sub-group for the UK and Australia only
redundancy_terms <- c(AI_Specific        = "AI redundancies + AI redundancy",
                      General_Insecurity = "redundancies + made redundant")

# ChatGPT is searched far more than the other awareness terms, so these
# are downloaded one by one and averaged as z-scores, not added up.
average_groups <- "AI_Awareness"
all_groups <- names(terms)
insecurity <- c("AI_Specific", "Technology_NonAI", "General_Insecurity")

subgroups_for <- function(place, group) {
  x <- terms[[group]]
  if (place %in% redundancy_places && group %in% names(redundancy_terms))
    x <- c(x, redundancy = redundancy_terms[[group]])
  x
}
stopifnot(all(nchar(c(unlist(terms), redundancy_terms)) <= 100), all(lengths(terms) <= 5))

# One row per request
requests <- expand_grid(window = windows$window, place = names(locations), group = all_groups) %>%
  filter(window != "monthly" | group %in% insecurity) %>%
  mutate(sub = map2(place, group, function(p, g) {
    s <- names(subgroups_for(p, g))
    if (g %in% average_groups) as.list(s) else list(s)
  })) %>%
  unnest(sub) %>%
  left_join(windows, by = "window")

# ------------------------------------------------------------
# 3. Data collection
# ------------------------------------------------------------
clean_hits <- function(h) {
  h <- as.character(h)
  ifelse(h == "<1", 0.5, suppressWarnings(as.numeric(h)))
}
request_file <- function(r, run_date) {
  tag <- if (length(r$sub[[1]]) == 1) r$sub[[1]] else "all"
  if (r$group == "Technology_NonAI") tag <- "v3"
  file.path(cache_dir, run_date, sprintf("%s__%s__%s__%s.rds", r$place, r$group, tag, r$window))
}

fetch_one <- function(r) {
  q <- subgroups_for(r$place, r$group)[r$sub[[1]]]
  res <- gtrends(keyword = unname(q), geo = locations[[r$place]],
                 time = paste(r$start, r$end), onlyInterest = TRUE)
  d <- res$interest_over_time
  if (is.null(d) || nrow(d) == 0) stop("No data returned by the query")
  d <- tibble(week_start = as.Date(d$date), keyword = d$keyword, hits = clean_hits(d$hits)) %>%
    mutate(sub = names(q)[match(keyword, unname(q))])
  if (anyNA(d$sub)) stop("Unexpected keyword labels returned")
  gaps <- as.numeric(diff(sort(unique(d$week_start))))
  if (r$window == "monthly") {
    if (length(gaps) == 0 || any(day(d$week_start) != 1) || any(gaps < 28))
      stop("Google did not return monthly data")
  } else if (length(gaps) == 0 || any(gaps != 7) || any(wday(d$week_start) != 1))
    stop("Google did not return Sunday-based weekly data")
  d %>% select(week_start, sub, hits)
}

existing_days <- list.dirs(cache_dir, recursive = FALSE, full.names = FALSE)
collect_today <- RUN_DATE %in% existing_days || length(existing_days) < MAX_REPEATS
problems <- tibble()

if (!collect_today) {
  cat("Already have", MAX_REPEATS, "repeat downloads. Only rebuilding the indices.\n")
} else {
  dir.create(file.path(cache_dir, RUN_DATE), showWarnings = FALSE)
  n_done <- 0; blocked <- 0; pending <- character(0); rejected <- character(0)
  for (i in seq_len(nrow(requests))) {
    r <- requests[i, ]
    f <- request_file(r, RUN_DATE)
    if (file.exists(f)) next
    if (r$group %in% rejected) {
      problems <- bind_rows(problems, tibble(place = r$place, group = r$group,
        sub = paste(r$sub[[1]], collapse = "/"), window = r$window,
        message = "Skipped: Google rejected this group earlier in the run"))
      next
    }
    label <- sprintf("%d/%d %s, %s, %s window", i, nrow(requests), r$place, r$group, r$window)
    err <- NULL
    for (k in 1:3) {
      out <- tryCatch(fetch_one(r), error = function(e) conditionMessage(e))
      if (is.data.frame(out)) { saveRDS(out, f); err <- NULL; break }
      err <- out
      if (grepl("No data returned", err)) break
      cat("  Attempt", k, "failed:", label, "|", err, "\n")
      Sys.sleep(60 * k)
    }
    if (!is.null(err) && grepl("No data returned", err)) {
      # Too few searches: record an empty answer so it is not repeated today
      saveRDS(tibble(week_start = as.Date(character()), sub = character(), hits = numeric()), f)
      cat("-- ", label, "| too few searches, recorded as no data\n"); blocked <- 0
    } else if (is.null(err)) {
      cat("OK ", label, "\n"); blocked <- 0
      # another group works, so the earlier failure was not a general block
      new_rejects <- setdiff(pending, r$group)
      if (length(new_rejects) > 0) {
        rejected <- union(rejected, new_rejects); pending <- setdiff(pending, new_rejects)
        cat("   Google rejects", paste(new_rejects, collapse = ", "), "- skipping it for this run\n")
      }
    } else {
      problems <- bind_rows(problems, tibble(place = r$place, group = r$group,
        sub = paste(r$sub[[1]], collapse = "/"), window = r$window, message = err))
      blocked <- blocked + 1; pending <- union(pending, r$group)
    }
    if (blocked >= 2) {
      cat("\nGoogle seems to be blocking requests. Stopping downloads for now.\n",
          "Wait a few hours, then run the script again today to continue.\n")
      break
    }
    n_done <- n_done + 1
    Sys.sleep(runif(1, 12, 20))
    if (n_done %% 10 == 0) Sys.sleep(runif(1, 45, 60))
  }
}
if (nrow(problems) > 0) {
  write.csv(problems, file.path(trends_dir, "Google_Download_Problems.csv"), row.names = FALSE)
  cat("\nSome requests failed. Run the script again later today:\n"); print(as.data.frame(problems))
} else unlink(file.path(trends_dir, "Google_Download_Problems.csv"))

# ------------------------------------------------------------
# 4. Read every saved download
# ------------------------------------------------------------
files <- list.files(cache_dir, pattern = "\\.rds$", recursive = TRUE, full.names = TRUE)
if (length(files) == 0) stop("Nothing downloaded yet. Try again later.")
raw <- map_dfr(files, function(f) {
  p <- strsplit(sub("\\.rds$", "", basename(f)), "__")[[1]]
  if (p[2] == "Technology_NonAI" && p[3] != "v3") return(NULL)
  readRDS(f) %>% mutate(place = p[1], group = p[2], window = p[4],
                        run_date = basename(dirname(f)))
})
if (nrow(raw) == 0) stop("Nothing usable downloaded yet. Try again later.")
no_data <- map_dfr(files, function(f) {
  if (nrow(readRDS(f)) > 0) return(NULL)
  p <- strsplit(sub("\\.rds$", "", basename(f)), "__")[[1]]
  tibble(run_date = basename(dirname(f)), place = p[1], group = p[2], window = p[4])
})
if (nrow(no_data) == 0) no_data <- tibble(run_date = character(), place = character(),
                                          group = character(), window = character())
write.csv(no_data, file.path(trends_dir, "Google_No_Data.csv"), row.names = FALSE)
write.csv(raw %>% rename(period_start = week_start), file.path(trends_dir, "Google_Raw_All_Repeats.csv"), row.names = FALSE)

n_expected <- nrow(requests)
runs <- tibble(run_date = sort(unique(basename(dirname(files))))) %>%
  mutate(requests_done = map_int(run_date, function(dd)
           sum(file.exists(map_chr(seq_len(n_expected), ~ request_file(requests[.x, ], dd))))),
         requests_expected = n_expected, complete = requests_done == n_expected)
write.csv(runs, file.path(trends_dir, "Google_Run_Log.csv"), row.names = FALSE)

# ------------------------------------------------------------
# 5. Series to build (main versions and sensitivity versions)
# ------------------------------------------------------------
versions <- tribble(
  ~series,                          ~group,               ~drop,
  "AI_Specific",                    "AI_Specific",        character(0),
  "Technology_NonAI",               "Technology_NonAI",   character(0),
  "General_Insecurity",             "General_Insecurity", character(0),
  "Labour_Market_Adaptation",       "Labour_Market_Adaptation", character(0),
  # without "jobs AI can't replace"
  "AI_Specific_no_safe_jobs",       "AI_Specific",        "safe_jobs",
  # same words in every country (no UK/Australia redundancy terms)
  "AI_Specific_common_terms",       "AI_Specific",        "redundancy",
  "General_common_terms",           "General_Insecurity", "redundancy",
  "General_no_layoffs",             "General_Insecurity", c("layoffs", "layoff")
)

zscore <- function(x) {
  v <- x[!is.na(x)]
  if (length(v) < 2 || sd(v) == 0) return(rep(NA_real_, length(x)))
  (x - mean(v)) / sd(v)
}
winsorize <- function(x, lower = 0.005, upper = 0.995) {
  if (all(is.na(x))) return(x)
  qs <- quantile(x, probs = c(lower, upper), na.rm = TRUE)
  pmin(pmax(x, qs[1]), qs[2])
}

# Volume of each series in each repeat
summed <- pmap_dfr(versions, function(series, group, drop) {
  g <- group; s <- series
  raw %>% filter(group == g, !sub %in% drop) %>%
    group_by(place, window, run_date, week_start) %>%
    summarise(hits = sum(hits), .groups = "drop") %>% mutate(series = s)
})
awareness <- raw %>% filter(group %in% average_groups) %>%
  transmute(place, window, run_date, week_start, hits, series = paste0("Awareness_", sub))
volume <- bind_rows(summed, awareness)

# Average over repeats
avg <- volume %>% group_by(place, series, window, week_start) %>%
  summarise(hits = mean(hits, na.rm = TRUE), n_repeats = n(), .groups = "drop")

# Join the windows: rescale the OLD window to the NEW one using their overlap
join_windows <- function(d) {
  new <- d %>% filter(window == "new"); old <- d %>% filter(window == "old")
  if (nrow(new) == 0) return(NULL)
  ov <- inner_join(new, old, by = "week_start", suffix = c("_new", "_old"))
  usable <- nrow(ov) > 0 && sum(ov$hits_old) > 0 && sum(ov$hits_new) > 0
  ratio <- if (usable) sum(ov$hits_new) / sum(ov$hits_old) else NA_real_
  r <- if (usable && sd(ov$hits_new) > 0 && sd(ov$hits_old) > 0) cor(ov$hits_new, ov$hits_old) else NA_real_
  joined <- new %>% select(week_start, hits)
  if (usable) joined <- bind_rows(old %>% filter(week_start < join_date) %>%
                                    transmute(week_start, hits = hits * ratio), joined)
  list(data = joined, audit = tibble(overlap_weeks = nrow(ov), scale_ratio = ratio,
                                     overlap_correlation = r))
}
keys <- avg %>% distinct(place, series)
joined_list <- pmap(keys, function(place, series) {
  p <- place; s <- series
  j <- join_windows(avg %>% filter(place == p, series == s))
  if (is.null(j)) return(NULL)
  list(data = j$data %>% mutate(place = p, series = s),
       audit = bind_cols(tibble(place = p, series = s), j$audit))
})
joined_list <- compact(joined_list)
if (length(joined_list) == 0) stop("The main window has not downloaded yet. Run again later.")
joined <- map_dfr(joined_list, "data")
write.csv(map_dfr(joined_list, "audit"),
          file.path(trends_dir, "Google_Window_Join_Audit.csv"), row.names = FALSE)

# ------------------------------------------------------------
# 6. Coverage: share of weeks above zero, averaged over repeats
# ------------------------------------------------------------
coverage <- bind_rows(
  volume %>% filter(window == "new", week_start >= main_start) %>% mutate(sample = "Main"),
  volume %>% filter((window == "new" & week_start >= join_date) |
                    (window == "old" & week_start < join_date)) %>% mutate(sample = "Long")) %>%
  mutate(n_weeks = as.numeric(end_date + 1 - if_else(sample == "Main", main_start, long_start)) / 7) %>%
  # monthly fallback, December 2022 to November 2026
  bind_rows(volume %>% filter(window == "monthly", week_start >= month_main, week_start <= month_last) %>%
              mutate(sample = "Monthly", n_weeks = length(seq(month_main, month_last, by = "month")))) %>%
  group_by(sample, place, series, n_weeks, week_start) %>%
  summarise(share = mean(hits > 0, na.rm = TRUE), .groups = "drop_last") %>%
  summarise(coverage = sum(share, na.rm = TRUE) / first(n_weeks), .groups = "drop") %>%
  select(-n_weeks) %>%
  # a location with no data at all is listed as 0%, not left out
  complete(sample, place = names(locations), series, fill = list(coverage = 0)) %>%
  filter(sample != "Monthly" | series %in% versions$series[versions$group %in% insecurity]) %>%
  mutate(passes_80 = coverage >= min_coverage) %>%
  arrange(sample, series, place)
write.csv(coverage, file.path(trends_dir, "Google_Coverage.csv"), row.names = FALSE)

# How much each sub-group contributes (same scale within a group)
shares <- raw %>%
  filter(window == "new", week_start >= main_start, !group %in% average_groups) %>%
  group_by(place, group, sub) %>% summarise(hits = sum(hits, na.rm = TRUE), .groups = "drop") %>%
  group_by(place, group) %>% mutate(share = if (sum(hits) > 0) hits / sum(hits) else NA_real_) %>%
  ungroup() %>% select(-hits)
write.csv(shares, file.path(trends_dir, "Google_Subgroup_Shares.csv"), row.names = FALSE)

# Agreement between repeat downloads (needs at least two days)
n_runs <- n_distinct(raw$run_date)
if (n_runs >= 2) {
  reliability <- volume %>% filter(window == "new", week_start >= main_start) %>%
    group_by(place, series) %>%
    group_modify(function(d, k) {
      w <- d %>% select(run_date, week_start, hits) %>%
        pivot_wider(names_from = run_date, values_from = hits)
      if (ncol(w) < 3) return(tibble(repeats = ncol(w) - 1L, mean_correlation = NA_real_))
      cc <- suppressWarnings(cor(w[, -1], use = "pairwise.complete.obs"))
      tibble(repeats = ncol(w) - 1L, mean_correlation = mean(cc[upper.tri(cc)], na.rm = TRUE))
    }) %>% ungroup()
  write.csv(reliability, file.path(trends_dir, "Google_Repeat_Agreement.csv"), row.names = FALSE)
}

# ------------------------------------------------------------
# 7. Indices: log1p, winsorise once, z-score within each sample
# ------------------------------------------------------------
main_cols  <- c(insecurity, "AI_Awareness", "Labour_Market_Adaptation")
sens_cols  <- setdiff(versions$series, main_cols)

build_sample <- function(sample_name, start) {
  grid <- expand_grid(place = names(locations), week_start = seq(start, end_date, by = 7))
  scored <- joined %>% filter(week_start >= start) %>%
    group_by(place, series) %>%
    mutate(z = zscore(winsorize(log1p(hits)))) %>% ungroup()
  aw <- scored %>% filter(startsWith(series, "Awareness_")) %>%
    left_join(coverage %>% filter(sample == sample_name), by = c("place", "series")) %>%
    filter(passes_80) %>%
    group_by(place, week_start) %>% summarise(z = mean(z, na.rm = TRUE), .groups = "drop") %>%
    group_by(place) %>% mutate(z = zscore(z)) %>% ungroup() %>% mutate(series = "AI_Awareness")
  wide <- bind_rows(scored %>% filter(!startsWith(series, "Awareness_")), aw) %>%
    select(place, week_start, series, z) %>%
    pivot_wider(names_from = series, values_from = z)
  out <- grid %>% left_join(wide, by = c("place", "week_start"))
  for (v in c(main_cols, sens_cols)) if (!v %in% names(out)) out[[v]] <- NA_real_
  out <- out %>%
    mutate(week_end = week_start + 6,
           covid_period = as.integer(week_end >= as.Date("2020-02-01") &
                                     week_start <= as.Date("2020-12-31")),
           # weeks touching 22 December to 2 January
           year_end = as.integer((month(week_end) == 12 & day(week_end) >= 22) |
                                 (month(week_start) == 12 & day(week_start) >= 22) |
                                 (month(week_start) == 1 & day(week_start) <= 2))) %>%
    select(place, week_start, week_end, all_of(c(main_cols, sens_cols)), covid_period, year_end)
  write.csv(out, file.path(trends_dir, paste0("Google_Index_", sample_name, ".csv")),
            row.names = FALSE)
  out
}
index_main <- build_sample("Main", main_start)
index_long <- build_sample("Long", long_start)

safe_cor <- function(d) suppressWarnings(cor(d, use = "pairwise.complete.obs"))
correlate <- function(changes) map_dfr(names(locations), function(p) {
  d <- index_main %>% filter(place == p) %>% arrange(week_start) %>% select(all_of(main_cols))
  if (changes) d <- d %>% mutate(across(everything(), ~ .x - lag(.x)))
  as_tibble(round(safe_cor(d), 3), rownames = "series") %>% mutate(place = p, .before = 1)
})
correlations <- correlate(FALSE)
correlations_changes <- correlate(TRUE)
write.csv(correlations, file.path(trends_dir, "Google_Correlations_Levels.csv"), row.names = FALSE)
write.csv(correlations_changes, file.path(trends_dir, "Google_Correlations_Weekly_Changes.csv"), row.names = FALSE)

# Monthly fallback index (three insecurity groups and their versions)
monthly_series <- versions$series[versions$group %in% insecurity]
index_monthly <- expand_grid(place = names(locations), series = monthly_series,
                             month = seq(month_main, month_last, by = "month")) %>%
  left_join(avg %>% filter(window == "monthly") %>% select(place, series, month = week_start, hits),
            by = c("place", "series", "month")) %>%
  group_by(place, series) %>% mutate(z = zscore(winsorize(log1p(hits)))) %>% ungroup() %>%
  select(-hits) %>% pivot_wider(names_from = series, values_from = z)
write.csv(index_monthly, file.path(trends_dir, "Google_Index_Monthly.csv"), row.names = FALSE)

# ------------------------------------------------------------
# 8. Graphs
# ------------------------------------------------------------
nice <- function(x) gsub("_", " ", gsub("NonAI", "(non-AI)", x))
place_levels <- names(locations)
save_png <- function(p, name, w = 9, h = 6)
  ggsave(file.path(trends_dir, name), p, width = w, height = h, dpi = 300, bg = "white")
base_theme <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom")
line_facets <- function(d, facet, title, ncol = 1) {
  ggplot(d, aes(week_start, z)) + geom_hline(yintercept = 0, colour = "grey75") +
    geom_line(colour = "#1F5A94", linewidth = 0.5, na.rm = TRUE) +
    facet_wrap(facet, ncol = ncol) +
    labs(title = title, x = NULL, y = "Standardised index") + base_theme
}
long_form <- function(d, cols) d %>% select(place, week_start, all_of(cols)) %>%
  pivot_longer(all_of(cols), names_to = "series", values_to = "z") %>%
  mutate(series = factor(nice(series), levels = nice(cols)),
         place = factor(place, levels = place_levels))

save_png(line_facets(long_form(index_main, main_cols) %>% filter(place == "US"), ~ series,
                     "US Google Trends indices, December 2022 to December 2026"),
         "Fig_G1_US_Groups_Main.png", h = 9)
save_png(line_facets(long_form(index_long, main_cols) %>% filter(place == "US"), ~ series,
                     "US Google Trends indices, February 2020 to December 2026"),
         "Fig_G2_US_Groups_Long.png", h = 9)
save_png(line_facets(long_form(index_main, "AI_Specific"), ~ place,
                     "AI-specific job insecurity by location (each scaled separately)"),
         "Fig_G3_AI_Specific_Locations.png", h = 9)

p4 <- long_form(index_main, insecurity) %>%
  ggplot(aes(week_start, z, colour = series)) +
  geom_line(linewidth = 0.45, na.rm = TRUE) + facet_wrap(~ place, ncol = 1) +
  scale_colour_manual(values = c("#C1440E", "#1F5A94", "#7A7A7A")) +
  labs(title = "Three job insecurity indices by location", x = NULL,
       y = "Standardised index", colour = NULL) + base_theme
save_png(p4, "Fig_G4_Three_Indices_Locations.png", h = 10)

coverage_plot <- function(which_sample, title) coverage %>% filter(sample == which_sample) %>%
  mutate(place = factor(place, levels = rev(place_levels)), series = nice(series)) %>%
  ggplot(aes(coverage, place, fill = passes_80)) + geom_col(width = 0.7) +
  geom_vline(xintercept = min_coverage, linetype = 2) +
  facet_wrap(~ series, ncol = 3) +
  scale_fill_manual(values = c(`TRUE` = "#1F5A94", `FALSE` = "#C1440E"),
                    labels = c(`TRUE` = "Meets 80%", `FALSE` = "Below 80%")) +
  scale_x_continuous(limits = c(0, 1), labels = function(x) paste0(100 * x, "%")) +
  labs(title = title,
       x = NULL, y = NULL, fill = NULL) + base_theme
save_png(coverage_plot("Main", "Share of weeks with usable search data, main sample"),
         "Fig_G5_Coverage_Weekly.png", w = 10, h = 8)
save_png(coverage_plot("Monthly", "Share of months with usable search data, December 2022 to November 2026"),
         "Fig_G7_Coverage_Monthly.png", w = 10, h = 7)
save_png(long_form(index_monthly %>% rename(week_start = month), "AI_Specific") %>%
           line_facets(~ place, "Monthly AI-specific job insecurity by location (each scaled separately)"),
         "Fig_G8_AI_Specific_Monthly.png", h = 9)

p6 <- shares %>% mutate(place = factor(place, levels = rev(place_levels)), sub = nice(sub)) %>%
  ggplot(aes(share, sub)) + geom_col(fill = "#1F5A94", width = 0.7, na.rm = TRUE) +
  facet_grid(group ~ factor(place, levels = place_levels), scales = "free_y", space = "free_y",
             labeller = labeller(group = function(x) gsub(" ", "\n", nice(x)))) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1),
                     labels = function(x) paste0(100 * x, "%")) +
  labs(title = "Which terms drive each group? Share of group search volume",
       x = NULL, y = NULL) + base_theme + theme(strip.text.y = element_text(angle = 0))
save_png(p6, "Fig_G6_Subgroup_Shares.png", w = 11, h = 7)

# ------------------------------------------------------------
# 9. Summary
# ------------------------------------------------------------
cat("\nRepeat downloads so far:\n"); print(as.data.frame(runs))
cat("\nCoverage (target 0.80). Main = weekly, Monthly = fallback:\n")
print(as.data.frame(coverage %>% filter(sample != "Long", series %in% insecurity) %>%
                      mutate(coverage = round(coverage, 3)) %>% select(-passes_80) %>%
                      pivot_wider(names_from = series, values_from = coverage)))
cat("\nUS correlations, levels:\n")
print(as.data.frame(correlations %>% filter(place == "US")))
cat("\nUS correlations, weekly changes:\n")
print(as.data.frame(correlations_changes %>% filter(place == "US")))
if (!all(runs$complete)) cat("\nNOTE: at least one day has missing requests, so treat these results as provisional.\n")
cat("\nFinished. Files are in", trends_dir, "\n")
