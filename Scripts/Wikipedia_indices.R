#=========================================================
# Wikipedia attention indices
#
# English Wikipedia page views by human readers worldwide,
# expressed per million total English Wikipedia views and
# added up to Sunday-Saturday weeks.
#
# Required packages:
# install.packages(c("pageviews","dplyr","tidyr","purrr","tibble",
#                    "lubridate","ggplot2"))
#=========================================================

library(pageviews)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(lubridate)
library(ggplot2)

base_dir <- "D:/AI_jobs_SO_R1"
save_dir <- file.path(base_dir, "Wikipedia")
dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(save_dir)) stop("Could not create ", save_dir, ". Check that drive D: is available.")
cat("Saving to:", save_dir, "\n")

#---------------------------------------------------------
# 1. Article classification
#---------------------------------------------------------
articles <- tribble(
  ~domain,                    ~article,
  "Technology_Mixed",         "Technological_unemployment",
  "Technology_Mixed",         "Automation",
  "Technology_Mixed",         "Robot_tax",
  "General_Insecurity",       "Unemployment",
  "General_Insecurity",       "Layoff",
  "General_Insecurity",       "Job_security",
  "General_Insecurity",       "Structural_unemployment",
  "AI_Awareness",             "Artificial_intelligence",
  "AI_Awareness",             "ChatGPT",
  "AI_Awareness",             "Machine_learning",
  "Labour_Market_Adaptation", "Retraining",
  "Labour_Market_Adaptation", "Digital_literacy",
  # Diagnostic only: mostly about workplace safety, not job loss
  "AI_Workplace_Diagnostic",  "Workplace_impact_of_artificial_intelligence"
)
all_domains <- unique(articles$domain)

#---------------------------------------------------------
# 2. Dates (all weeks run Sunday to Saturday)
#---------------------------------------------------------
long_start <- as.Date("2020-02-02")   # Sunday
main_start <- as.Date("2022-12-04")   # Sunday
end_date   <- as.Date("2026-12-19")   # Saturday
min_coverage <- 0.80

#---------------------------------------------------------
# 3. Download daily page views
#---------------------------------------------------------
get_views <- function(article, tries = 3) {
  for (k in seq_len(tries)) {
    x <- tryCatch(
      article_pageviews(project = "en.wikipedia", article = article,
                        user_type = "user",
                        start = long_start, end = end_date),
      error = function(e) { message("  ", article, ": ", conditionMessage(e)); NULL }
    )
    if (!is.null(x) && nrow(x) > 0) {
      return(x %>% transmute(date = as.Date(date), article = !!article,
                             views = as.numeric(views)))
    }
    Sys.sleep(5 * k)
  }
  NULL
}

views_list <- list()
for (a in articles$article) {
  cat("Downloading:", a, "\n")
  views_list[[a]] <- get_views(a)
  Sys.sleep(1)
}
failed <- setdiff(articles$article, names(views_list))
if (length(failed) > 0) {
  stop("These articles did not download: ", paste(failed, collapse = ", "),
       "\nCheck your internet connection and run the script again.")
}

daily_long <- bind_rows(views_list) %>%
  filter(date >= long_start, date <= end_date) %>%
  distinct(date, article, .keep_all = TRUE)
if (max(daily_long$date) < end_date) {
  stop("Wikipedia data currently end on ", max(daily_long$date),
       ". Run again once ", end_date, " is available.")
}

# Total English Wikipedia traffic (needed to scale the views)
get_total <- function() tryCatch(
  project_pageviews(project = "en.wikipedia", user_type = "user",
                    start = long_start, end = end_date) %>%
    transmute(date = as.Date(date), enwiki_total_views = as.numeric(views)),
  error = function(e) {
    message("  Total traffic: ", conditionMessage(e)); NULL
  })
total_views <- NULL
for (k in 1:3) {
  cat("Downloading: total English Wikipedia traffic\n")
  total_views <- get_total()
  if (!is.null(total_views) && nrow(total_views) > 0) break
  Sys.sleep(5 * k)
}
if (is.null(total_views) || nrow(total_views) == 0 || max(total_views$date) < end_date)
  stop("Total Wikipedia traffic did not download completely. Run the script again.")
total_views <- total_views %>% distinct(date, .keep_all = TRUE)

daily <- daily_long %>%
  pivot_wider(names_from = article, values_from = views) %>%
  arrange(date)
daily <- left_join(daily, total_views, by = "date")
write.csv(daily, file.path(save_dir, "Wikipedia_Daily_Views.csv"), row.names = FALSE)

#---------------------------------------------------------
# 4. Weekly totals (complete seven-day weeks only)
#---------------------------------------------------------
all_weeks <- tibble(week_start = seq(long_start, end_date, by = 7))

weekly_long <- daily_long %>%
  mutate(week_start = floor_date(date, "week", week_start = 7)) %>%
  group_by(article, week_start) %>%
  summarise(views = if (sum(!is.na(views)) == 7) sum(views) else NA_real_,
            .groups = "drop")

weekly <- all_weeks %>%
  left_join(weekly_long %>% pivot_wider(names_from = article, values_from = views),
            by = "week_start") %>%
  mutate(week_end = week_start + 6, .after = week_start)
weekly_total <- total_views %>%
  mutate(week_start = floor_date(date, "week", week_start = 7)) %>%
  group_by(week_start) %>%
  summarise(enwiki_total_views = if (sum(!is.na(enwiki_total_views)) == 7) sum(enwiki_total_views)
                                 else NA_real_, .groups = "drop")
weekly <- weekly %>% left_join(weekly_total, by = "week_start")
if (anyNA(weekly$enwiki_total_views))
  stop("Total Wikipedia traffic is missing for some weeks. Run the script again.")
write.csv(weekly, file.path(save_dir, "Wikipedia_Weekly_Views.csv"), row.names = FALSE)

# Views per million English Wikipedia views
share <- weekly %>%
  mutate(across(all_of(articles$article), ~ 1e6 * .x / enwiki_total_views)) %>%
  select(-enwiki_total_views)
write.csv(share, file.path(save_dir, "Wikipedia_Weekly_Views_Per_Million.csv"), row.names = FALSE)

# Limit one-week spikes. A week counts as a spike only if it stands
# above (or below) BOTH neighbouring weeks by more than 3 times the
# typical week-to-week change (log scale). It is lowered to that
# limit, not deleted. Rises lasting two weeks or more are untouched.
limit_spikes <- function(x, k = 3) {
  mid <- pmax(pmin(lag(x), lead(x)), pmin(x, pmax(lag(x), lead(x))))  # median of 3 weeks
  cap <- k * mad(diff(x), na.rm = TRUE)
  out <- ifelse(is.na(mid), x, pmin(pmax(x, mid - cap), mid + cap))
  out
}
# (plain log; one view is added so that a zero week cannot break it)
log_uncapped <- weekly %>%
  mutate(across(all_of(articles$article), ~ log(1e6 * (.x + 1) / enwiki_total_views))) %>%
  select(-enwiki_total_views)
log_capped   <- log_uncapped %>% mutate(across(all_of(articles$article), limit_spikes))
spikes <- map_dfr(articles$article, function(a) {
  hit <- which(abs(log_uncapped[[a]] - log_capped[[a]]) > 1e-9)
  tibble(article = rep(a, length(hit)), week_start = share$week_start[hit],
         views_per_million = exp(log_uncapped[[a]][hit]),
         limited_to = exp(log_capped[[a]][hit]))
})
write.csv(spikes, file.path(save_dir, "Wikipedia_Spikes_Limited.csv"), row.names = FALSE)

#---------------------------------------------------------
# 5. Build indices for one sample
#---------------------------------------------------------
zscore <- function(x) {
  valid <- x[!is.na(x)]
  if (length(valid) < 2 || sd(valid) == 0) return(rep(NA_real_, length(x)))
  (x - mean(valid)) / sd(valid)
}
group_scores <- function(w, coverage) {
  out <- w %>% select(week_start, week_end)
  for (d in all_domains) {
    vars <- coverage$article[coverage$domain == d & coverage$used]
    if (length(vars) == 0) { out[[d]] <- NA_real_; next }
    score <- rowMeans(sapply(vars, function(v) zscore(w[[v]])), na.rm = TRUE)
    out[[d]] <- zscore(ifelse(is.nan(score), NA_real_, score))
  }
  out
}

build_sample <- function(sample_name, start) {
  w <- log_capped %>% filter(week_start >= start)
  s <- share %>% filter(week_start >= start)
  coverage <- articles %>%
    mutate(sample = sample_name,
           coverage = map_dbl(article, ~ mean(!is.na(w[[.x]]))),
           mean_views_per_million = map_dbl(article, ~ mean(s[[.x]], na.rm = TRUE)),
           used = coverage >= min_coverage)
  uncapped <- group_scores(log_uncapped %>% filter(week_start >= start), coverage) %>%
    select(-week_end) %>% rename_with(~ paste0(.x, "_uncapped"), all_of(all_domains))
  index <- group_scores(w, coverage) %>%
    left_join(uncapped, by = "week_start") %>%
    mutate(covid_period = as.integer(week_end >= as.Date("2020-02-01") &
                                     week_start <= as.Date("2020-12-31")),
           # weeks touching 22 December to 2 January
           year_end = as.integer((month(week_end) == 12 & day(week_end) >= 22) |
                                 (month(week_start) == 12 & day(week_start) >= 22) |
                                 (month(week_start) == 1 & day(week_start) <= 2)))
  write.csv(index, file.path(save_dir, paste0("Wikipedia_Index_", sample_name, ".csv")),
            row.names = FALSE)
  list(index = index, coverage = coverage)
}
main <- build_sample("Main", main_start)
long <- build_sample("Long", long_start)

coverage_all <- bind_rows(main$coverage, long$coverage)
write.csv(coverage_all, file.path(save_dir, "Wikipedia_Coverage.csv"), row.names = FALSE)

corr <- cor(main$index[, all_domains], use = "pairwise.complete.obs")
corr_changes <- cor(apply(as.matrix(main$index[, all_domains]), 2, diff), use = "pairwise.complete.obs")
write.csv(round(corr, 3), file.path(save_dir, "Wikipedia_Correlations_Levels.csv"))
write.csv(round(corr_changes, 3), file.path(save_dir, "Wikipedia_Correlations_Weekly_Changes.csv"))

#---------------------------------------------------------
# 6. Graphs
#---------------------------------------------------------
nice <- function(x) gsub("_", " ", x)
save_png <- function(p, name, w = 9, h = 6) {
  ggsave(file.path(save_dir, name), p, width = w, height = h, dpi = 300, bg = "white")
}
plot_groups <- function(index, title) {
  index %>% select(week_start, all_of(all_domains)) %>%
    pivot_longer(-week_start, names_to = "group", values_to = "z") %>%
    mutate(group = factor(nice(group), levels = nice(all_domains))) %>%
    ggplot(aes(week_start, z)) +
    geom_hline(yintercept = 0, colour = "grey75") +
    geom_line(colour = "#1F5A94", linewidth = 0.5, na.rm = TRUE) +
    facet_wrap(~ group, ncol = 2) +
    labs(title = title, x = NULL, y = "Standardised index") +
    theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank())
}
save_png(plot_groups(main$index, "Wikipedia attention by group, December 2022 to December 2026"),
         "Fig_W1_Groups_Main.png", h = 7)
save_png(plot_groups(long$index, "Wikipedia attention by group, February 2020 to December 2026"),
         "Fig_W2_Groups_Long.png", h = 7)

p3 <- share %>% select(-week_end) %>%
  pivot_longer(-week_start, names_to = "article", values_to = "views") %>%
  mutate(article = nice(article)) %>%
  ggplot(aes(week_start, views)) +
  geom_line(colour = "#1F5A94", linewidth = 0.4, na.rm = TRUE) +
  facet_wrap(~ article, scales = "free_y", ncol = 3, labeller = label_wrap_gen(28)) +
  labs(title = "Weekly views of each article per million Wikipedia views (scales differ)", x = NULL, y = "Views per million (before limiting spikes)") +
  theme_bw(base_size = 10) + theme(panel.grid.minor = element_blank())
save_png(p3, "Fig_W3_Articles.png", w = 10, h = 10)

#---------------------------------------------------------
# 7. Summary
#---------------------------------------------------------
cat("\nWeeks: Main =", nrow(main$index), "| Long =", nrow(long$index), "\n")
cat("\nArticles left out because of coverage below 80%:\n")
print(as.data.frame(coverage_all %>% filter(!used) %>% select(sample, domain, article, coverage)))
cat("\nOne-week spikes limited, by article:\n"); print(as.data.frame(count(spikes, article)))
cat("\nCorrelations between groups, levels:\n"); print(round(corr, 2))
cat("\nCorrelations between groups, weekly changes:\n"); print(round(corr_changes, 2))
cat("\nFinished. Files are in", save_dir, "\n")
