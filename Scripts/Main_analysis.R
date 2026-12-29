#=========================================================
# Main analysis: online attention to AI job insecurity and job postings
#
# Weekly US sample: weeks starting 4 December 2022 to
# 29 November 2026 (Sunday to Saturday, 209 weeks).
#
# Input files (created by Google_Trends_indices.R,
# Wikipedia_indices.R and Job_postings.R):
#   Google_trends/Google_Index_Main.csv
#   Google_trends/Google_Index_Monthly.csv
#   Wikipedia/Wikipedia_Index_Main.csv
#   Job_postings/Job_Postings_Weekly_Main.csv
#   Job_postings/Job_Postings_Monthly.csv
#
# Transformations used in every model unless stated otherwise:
#   attention indices : weekly change (first difference)
#   job postings      : weekly growth, 100 x change in log
# All series are standardised before the connectedness models.
#
# Output folder: Main_analysis (Data, Tables, Figures,
# Appendix_Tables, Appendix_Figures)
#
# Required packages:
# install.packages(c("dplyr","tidyr","ggplot2","zoo","tseries","urca",
#                    "bootUR","vars","sandwich","lmtest","quantreg",
#                    "ConnectednessApproach"))
#=========================================================

library(tseries)
library(urca)
library(bootUR)
library(vars)
library(zoo)
library(sandwich)
library(lmtest)
library(quantreg)
library(ConnectednessApproach)
library(ggplot2)
library(tidyr)
library(dplyr)
options(progress_enabled = FALSE)

#=========================================================
# PART 0: Folders and settings
#=========================================================
base_dir     <- "D:/AI_jobs_SO_R1"
google_dir   <- file.path(base_dir, "Google_trends")
wiki_dir     <- file.path(base_dir, "Wikipedia")
postings_dir <- file.path(base_dir, "Job_postings")

output_base          <- file.path(base_dir, "Main_analysis")
data_dir             <- file.path(output_base, "Data")
tables_dir           <- file.path(output_base, "Tables")
figures_dir          <- file.path(output_base, "Figures")
appendix_tables_dir  <- file.path(output_base, "Appendix_Tables")
appendix_figures_dir <- file.path(output_base, "Appendix_Figures")
for (d in c(data_dir, tables_dir, figures_dir, appendix_tables_dir, appendix_figures_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(d)) stop("Could not create ", d, ". Check that the drive is available.")
}

set.seed(20260927)
LAST_WEEK    <- as.Date("2026-11-29")   # start of the last complete week
NFORE        <- 10                      # forecast horizon (weeks)
NLAG         <- 1                       # lag order
N_BOOT       <- 500                     # block-bootstrap replications
BLOCK_LENGTH <- 8                       # bootstrap block length (weeks)
MIN_SHIFT    <- 8                       # smallest shift in the chance benchmark (weeks)
QVAR_WINDOW  <- 104                     # rolling window for the quantile model (weeks)
MAX_HORIZON  <- 12                      # local projection horizon (weeks)
BURN_IN      <- 26                      # first weeks left out of TVP-VAR averages (start-up period)
TAUS         <- c(0.10, 0.50, 0.90)

sector_cols     <- c("SoftwareDev", "CustService", "Accounting", "Construction", "Nursing")
postings_cols   <- c("US_Overall", sector_cols)
attention_cols  <- c("AI_Specific", "General_Insecurity", "Technology_NonAI")
moderator_cols  <- c("AI_Awareness", "Labour_Market_Adaptation")
exposed_sectors <- c("SoftwareDev", "CustService", "Accounting")

nice <- c(AI_Specific = "AI job insecurity", General_Insecurity = "General job insecurity",
          Technology_NonAI = "Technology job insecurity (non-AI)",
          AI_Awareness = "AI awareness", Labour_Market_Adaptation = "Labour market adaptation",
          US_Overall = "US overall", SoftwareDev = "Software development",
          CustService = "Customer service", Accounting = "Accounting",
          Construction = "Construction", Nursing = "Nursing")

save_table <- function(x, dir, name) {
  write.csv(x, file.path(dir, paste0(name, ".csv")), row.names = FALSE)
  cat("Saved:", name, "\n")
}
save_figure <- function(p, dir, name, width = 9, height = 6) {
  ggsave(file.path(dir, paste0(name, ".png")), p, width = width, height = height, dpi = 300, bg = "white")
  cat("Saved:", name, "\n")
}
theme_set(theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank()))
blue <- "#1F5A94"; orange <- "#C8641E"; grey <- "grey55"

#=========================================================
# PART 1: Data, descriptive statistics, stationarity
#=========================================================
cat("\n========== PART 1: Data ==========\n")
read_input <- function(dir, name) {
  path <- file.path(dir, name)
  if (!file.exists(path)) stop("File not found: ", path)
  read.csv(path, stringsAsFactors = FALSE)
}
google_all <- read_input(google_dir, "Google_Index_Main.csv") %>%
  dplyr::mutate(week_start = as.Date(week_start)) %>% dplyr::select(-week_end)
google_us <- google_all %>% dplyr::filter(place == "US") %>%
  dplyr::select(week_start, dplyr::all_of(c(attention_cols, moderator_cols)),
                AI_No_Safe_Jobs = AI_Specific_no_safe_jobs, General_No_Layoffs = General_no_layoffs, year_end)
google_world <- google_all %>% dplyr::filter(place == "Worldwide") %>%
  dplyr::select(week_start, AI_Worldwide = AI_Specific)
wikipedia <- read_input(wiki_dir, "Wikipedia_Index_Main.csv") %>%
  dplyr::mutate(week_start = as.Date(week_start)) %>%
  dplyr::select(week_start, Wiki_General = General_Insecurity, Wiki_Technology = Technology_Mixed)
postings <- read_input(postings_dir, "Job_Postings_Weekly_Main.csv") %>%
  dplyr::mutate(week_start = as.Date(week_start)) %>% dplyr::select(-week_end)
names(postings) <- sub("^Indeed_", "", names(postings))

merged <- google_us %>%
  dplyr::inner_join(google_world, by = "week_start") %>%
  dplyr::inner_join(wikipedia, by = "week_start") %>%
  dplyr::inner_join(postings, by = "week_start") %>%
  dplyr::filter(week_start <= LAST_WEEK) %>%
  dplyr::arrange(week_start) %>%
  dplyr::rename(date = week_start)
if (anyNA(merged)) stop("Missing values in the merged weekly data.")
if (any(diff(merged$date) != 7)) stop("The merged weekly data are not consecutive weeks.")
cat("Merged weekly data:", nrow(merged), "weeks,", as.character(min(merged$date)), "to",
    as.character(max(merged$date)), "\n")

index_cols <- c(attention_cols, moderator_cols, "AI_No_Safe_Jobs", "General_No_Layoffs",
                "AI_Worldwide", "Wiki_General", "Wiki_Technology")
transformed <- merged %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(index_cols), ~ c(NA, diff(.x))),
                dplyr::across(dplyr::all_of(postings_cols), ~ c(NA, 100 * diff(log(.x))))) %>%
  dplyr::slice(-1)
save_table(merged, data_dir, "Weekly_Data_Levels")
save_table(transformed, data_dir, "Weekly_Data_Transformed")

# --- Descriptive statistics ---
describe <- function(df, cols, form) {
  do.call(rbind, lapply(cols, function(v) {
    x <- df[[v]]
    data.frame(variable = v, form = form, n = length(x), mean = mean(x), sd = sd(x), min = min(x),
               median = median(x), max = max(x), skewness = mean((x - mean(x))^3) / sd(x)^3,
               first_order_autocorrelation = cor(x[-1], x[-length(x)]))
  }))
}
main_cols <- c(attention_cols, moderator_cols, postings_cols)
table1 <- rbind(describe(merged, main_cols, "level"), describe(transformed, main_cols, "transformed")) %>%
  dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
save_table(table1, tables_dir, "Table01_Descriptive_Statistics")

# --- Correlations among the attention measures ---
cor_table <- function(df, form) {
  m <- cor(df[, c(attention_cols, moderator_cols, "Wiki_General", "Wiki_Technology")])
  data.frame(form = form, variable = rownames(m), round(m, 3), row.names = NULL)
}
save_table(rbind(cor_table(merged, "level"), cor_table(transformed, "weekly change")),
           tables_dir, "Table02_Correlations_Attention_Measures")

# --- Stationarity tests (ADF, DF-GLS, bootstrap ADF) ---
run_one_series <- function(x, var_name, form_label) {
  adf_r  <- suppressWarnings(adf.test(x, alternative = "stationary"))
  ers_r  <- ur.ers(x, type = "DF-GLS", model = "constant", lag.max = 8)
  boot_r <- tryCatch(boot_ur(matrix(x, ncol = 1), B = 1999, deterministics = "intercept"),
                     error = function(e) { message("Bootstrap ADF test not available: ", conditionMessage(e))
                                           list(statistic = NA_real_, p.value = NA_real_) })
  data.frame(variable = var_name, form = form_label,
             ADF_stat = round(as.numeric(adf_r$statistic), 3), ADF_p = round(as.numeric(adf_r$p.value), 4),
             DFGLS_stat = round(ers_r@teststat[1], 3), DFGLS_5pct_cv = round(ers_r@cval[2], 3),
             bootUR_stat = round(as.numeric(boot_r$statistic)[1], 3),
             bootUR_p = round(as.numeric(boot_r$p.value)[1], 4))
}
cat("Running stationarity tests...\n")
table3 <- do.call(rbind, lapply(main_cols, function(v) {
  lev <- if (v %in% postings_cols) log(merged[[v]]) else merged[[v]]
  rbind(run_one_series(lev, v, "level"), run_one_series(transformed[[v]], v, "transformed"))
}))
save_table(table3, tables_dir, "Table03_Stationarity_Tests")

# --- Series in levels and as modelled ---
long_format <- function(df, cols) {
  df %>% dplyr::select(date, dplyr::all_of(cols)) %>%
    tidyr::pivot_longer(-date, names_to = "series", values_to = "value") %>%
    dplyr::mutate(series = factor(nice[series], levels = nice[cols]))
}
fig_cols <- c(attention_cols, postings_cols)
save_figure(ggplot(long_format(merged, fig_cols), aes(date, value)) + geom_line(colour = blue) +
              facet_wrap(~ series, scales = "free_y", ncol = 3) +
              labs(x = NULL, y = NULL, title = "Attention indices and job postings, levels",
                   subtitle = "Attention: standardised index. Job postings: 1 February 2020 = 100"),
            figures_dir, "Figure01_Series_Levels", 11, 7)
save_figure(ggplot(long_format(transformed, fig_cols), aes(date, value)) + geom_line(colour = blue) +
              facet_wrap(~ series, scales = "free_y", ncol = 3) +
              labs(x = NULL, y = NULL, title = "Series as used in the models",
                   subtitle = "Attention: weekly change. Job postings: weekly growth (100 x change in log)"),
            figures_dir, "Figure02_Series_As_Modelled", 11, 7)

#=========================================================
# PART 2: Validation of the AI index
#=========================================================
cat("\n========== PART 2: Validation ==========\n")
# Announced US job cuts attributed to artificial intelligence, monthly
# from May 2023, when this reason was first tracked. Source: Challenger,
# Gray & Christmas, monthly job cut reports. Annual totals: 4,247 (2023),
# 12,742 (2024), 54,836 (2025) and 142,393 (January-November 2026).
# Only totals are published for June-November 2023 (197) and
# January-June 2025 (75); these are spread evenly over the months.
ai_job_cuts <- data.frame(
  month = seq(as.Date("2023-05-01"), as.Date("2026-11-01"), by = "month"),
  ai_cuts = c(3900, rep(197 / 6, 6), 150,
              381, 2, 0, 800, 0, 0, 0, 5943, 5616, 0, 0, 0,
              rep(75 / 6, 6), 10300, 0, 7000, 31039, 6280, 142,
              7624, 4680, 15341, 21490, 38579, 14029, 10970, 3462, 3961, 1265, 20992),
  exact_month = c(TRUE, rep(FALSE, 6), TRUE, rep(TRUE, 12), rep(FALSE, 6), rep(TRUE, 17)))

google_monthly <- read_input(google_dir, "Google_Index_Monthly.csv") %>% dplyr::mutate(month = as.Date(month))
validation <- google_monthly %>% dplyr::filter(place == "US") %>%
  dplyr::select(month, dplyr::all_of(attention_cols)) %>%
  dplyr::inner_join(ai_job_cuts, by = "month") %>%
  dplyr::mutate(log_ai_cuts = log1p(ai_cuts))
save_table(validation, data_dir, "Validation_AI_Job_Cuts")

validation_cor <- do.call(rbind, lapply(attention_cols, function(v) {
  z <- validation; e <- validation[validation$exact_month, ]
  data.frame(index = v,
             pearson_log_cuts = cor(z[[v]], z$log_ai_cuts),
             spearman = cor(z[[v]], z$ai_cuts, method = "spearman"),
             pearson_exact_months_only = cor(e[[v]], e$log_ai_cuts),
             pearson_monthly_changes = cor(diff(z[[v]]), diff(z$log_ai_cuts)),
             n_months = nrow(z), n_exact_months = nrow(e))
})) %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 3)))
save_table(validation_cor, tables_dir, "Table04a_Validation_Correlations")

hac_table <- function(fit, lag, terms = NULL) {
  ct <- lmtest::coeftest(fit, vcov = sandwich::NeweyWest(fit, lag = lag, prewhite = FALSE, adjust = TRUE))
  out <- data.frame(term = rownames(ct), estimate = ct[, 1], se = ct[, 2], t_stat = ct[, 3], p_value = ct[, 4],
                    row.names = NULL)
  if (!is.null(terms)) out <- out[out$term %in% terms, ]
  out
}
std <- function(x) as.numeric(scale(x))
v_std <- validation %>% dplyr::mutate(dplyr::across(dplyr::all_of(c(attention_cols, "log_ai_cuts")), std))
fit_v <- lm(log_ai_cuts ~ AI_Specific + General_Insecurity + Technology_NonAI, data = v_std)
table4b <- hac_table(fit_v, lag = 4) %>%
  dplyr::mutate(r_squared = summary(fit_v)$r.squared, n = nobs(fit_v),
                dplyr::across(where(is.numeric), ~ round(.x, 4)))
save_table(table4b, tables_dir, "Table04b_Validation_Regression")

val_long <- validation %>%
  dplyr::transmute(month, `AI job insecurity index` = std(AI_Specific),
                   `AI-attributed job cuts (log)` = std(log_ai_cuts)) %>%
  tidyr::pivot_longer(-month, names_to = "series", values_to = "value")
save_figure(ggplot(val_long, aes(month, value, colour = series)) + geom_line(linewidth = 0.8) +
              scale_colour_manual(values = c(blue, orange)) +
              labs(x = NULL, y = "Standardised value", colour = NULL,
                   title = "AI job insecurity index and announced AI-attributed job cuts, monthly") +
              theme(legend.position = "bottom"),
            figures_dir, "Figure03_Validation", 9, 5)

#=========================================================
# PART 3: Connectedness (TVP-VAR)
#=========================================================
cat("\n========== PART 3: TVP-VAR connectedness ==========\n")
# Series are standardised because the TVP-VAR prior depends on their units.
build_system <- function(attention, postings_names = sector_cols, df = transformed, standardise = TRUE) {
  m <- as.matrix(df[, c(attention, postings_names)])
  if (standardise) m <- scale(m)
  zoo(m[, , drop = FALSE], order.by = df$date)
}
run_tvpvar <- function(x, nlag = NLAG, nfore = NFORE, kappa = 0.99) {
  suppressMessages(ConnectednessApproach(
    x, nlag = nlag, nfore = nfore, model = "TVP-VAR", connectedness = "Time",
    VAR_config = list(TVPVAR = list(kappa1 = kappa, kappa2 = kappa, prior = "MinnesotaPrior", gamma = 0.1))))
}
# Constant-parameter VAR estimated by least squares
run_var <- function(x, nfore = NFORE) {
  k <- ncol(x); z <- embed(coredata(x), 2)
  fit <- lm(z[, 1:k] ~ z[, -(1:k)])
  nm <- list(colnames(x), colnames(x), as.character(index(x)[nrow(x)]))
  suppressMessages(TimeConnectedness(Phi = array(t(coef(fit)[-1, ]), c(k, k, 1)),
                                     Sigma = array(crossprod(resid(fit)) / nrow(z), c(k, k, 1), dimnames = nm),
                                     nfore = nfore, generalized = TRUE))
}
# Average TO, FROM, NET and TCI, without the start-up period of the TVP-VAR
drop_burn_in <- function(dca) {
  if (nrow(dca$NET) > 2 * BURN_IN) {
    keep <- (BURN_IN + 1):nrow(dca$NET)
    dca$CT <- dca$CT[, , keep]; dca$NPDC <- dca$NPDC[, , keep]
    for (v in c("TO", "FROM", "NET", "TCI")) dca[[v]] <- dca[[v]][keep, , drop = FALSE]
  }
  dca
}
extract_stats <- function(dca) {
  dca <- drop_burn_in(dca)
  vars <- colnames(dca$NET)
  data.frame(variable = c(rep(vars, 3), "TCI"),
             metric = c(rep(c("TO", "FROM", "NET"), each = length(vars)), "TCI"),
             value = c(colMeans(dca$TO), colMeans(dca$FROM), colMeans(dca$NET), mean(dca$TCI)))
}
moving_block_indices <- function(n, block_length) {
  starts <- sample(seq_len(n - block_length + 1), ceiling(n / block_length), replace = TRUE)
  as.vector(sapply(starts, function(s) s:(s + block_length - 1)))[seq_len(n)]
}
with_values <- function(x, m) { colnames(m) <- colnames(x); zoo(m, order.by = index(x)) }

# 95% block-bootstrap intervals, centred on the estimate
bootstrap_ci <- function(x, estimator, n_boot = N_BOOT) {
  point <- estimator(x); m <- coredata(x)
  draws <- replicate(n_boot, {
    r <- tryCatch(estimator(with_values(x, m[moving_block_indices(nrow(m), BLOCK_LENGTH), ]))$value,
                  error = function(e) rep(NA_real_, nrow(point)))
    r
  })
  dev <- draws - rowMeans(draws, na.rm = TRUE)
  point$ci_lower <- point$value + apply(dev, 1, quantile, 0.025, na.rm = TRUE)
  point$ci_upper <- point$value + apply(dev, 1, quantile, 0.975, na.rm = TRUE)
  point
}
# Chance benchmark: circular time shifts of the attention series, with
# job postings kept in place.
chance_benchmark <- function(x, estimator, attention) {
  point <- estimator(x); m <- coredata(x); n <- nrow(m)
  shifts <- MIN_SHIFT:(n - MIN_SHIFT)
  draws <- sapply(shifts, function(s) {
    mm <- m
    mm[, attention] <- m[c((s + 1):n, 1:s), attention]
    tryCatch(estimator(with_values(x, mm))$value, error = function(e) rep(NA_real_, nrow(point)))
  })
  p_one <- function(i) (1 + sum(draws[i, ] >= point$value[i], na.rm = TRUE)) / (1 + sum(!is.na(draws[i, ])))
  p_two <- function(i) {
    up <- p_one(i)
    lo <- (1 + sum(draws[i, ] <= point$value[i], na.rm = TRUE)) / (1 + sum(!is.na(draws[i, ])))
    min(1, 2 * min(up, lo))
  }
  point$chance_median <- apply(draws, 1, median, na.rm = TRUE)
  point$chance_lower  <- apply(draws, 1, quantile, 0.025, na.rm = TRUE)
  point$chance_upper  <- apply(draws, 1, quantile, 0.975, na.rm = TRUE)
  point$p_vs_chance   <- sapply(seq_len(nrow(point)), function(i)
    if (point$metric[i] == "NET") p_two(i) else p_one(i))
  point
}
infer <- function(x, estimator, attention, n_boot = N_BOOT) {
  dplyr::left_join(bootstrap_ci(x, estimator, n_boot),
                   chance_benchmark(x, estimator, attention) %>% dplyr::select(-value),
                   by = c("variable", "metric"))
}
round_df <- function(df, k = 3) dplyr::mutate(df, dplyr::across(where(is.numeric), ~ round(.x, k)))

lag_check <- VARselect(coredata(build_system("AI_Specific")), lag.max = 8, type = "const")
save_table(data.frame(criterion = names(lag_check$selection), lag = as.numeric(lag_check$selection)),
           appendix_tables_dir, "TableA01_Lag_Order_Selection")

# --- Separate system for each attention measure ---
tvp <- list(); inference <- list()
for (a in attention_cols) {
  cat("System:", a, "\n")
  x <- build_system(a)
  tvp[[a]] <- run_tvpvar(x)
  inference[[a]] <- rbind(
    infer(x, function(z) extract_stats(run_tvpvar(z)), a) %>% dplyr::mutate(model = "TVP-VAR"),
    infer(x, function(z) extract_stats(run_var(z)), a) %>% dplyr::mutate(model = "VAR")) %>%
    dplyr::mutate(system = a, .before = 1) %>% dplyr::relocate(model, .after = system)
}
all_inference <- do.call(rbind, inference)
save_table(round_df(all_inference), appendix_tables_dir, "TableA02_Connectedness_All_Variables")
table5 <- all_inference %>% dplyr::filter(variable == system | metric == "TCI") %>%
  dplyr::mutate(reliably_different_from_chance = p_vs_chance < 0.05)
save_table(round_df(table5), tables_dir, "Table05_Connectedness_By_Attention_Measure")

# --- Joint system: AI, general insecurity and AI awareness together ---
cat("System: joint\n")
joint_attention <- c("AI_Specific", "General_Insecurity", "AI_Awareness")
x_joint <- build_system(joint_attention)
tvp$Joint <- run_tvpvar(x_joint)
# Connectedness between each attention measure and the job postings only
to_postings <- function(dca, attention) {
  ct <- apply(drop_burn_in(dca)$CT, 1:2, mean) * 100
  do.call(rbind, lapply(attention, function(a) {
    to <- sum(ct[sector_cols, a]); from <- sum(ct[a, sector_cols])
    data.frame(variable = a, metric = c("TO", "FROM", "NET"), value = c(to, from, to - from))
  }))
}
joint_est <- function(z) to_postings(run_tvpvar(z), joint_attention)
table6 <- infer(x_joint, joint_est, joint_attention)
table6 <- rbind(table6 %>% dplyr::mutate(model = "TVP-VAR", .before = 1),
                infer(x_joint, function(z) to_postings(run_var(z), joint_attention), joint_attention) %>%
                  dplyr::mutate(model = "VAR", .before = 1))
save_table(round_df(table6), tables_dir, "Table06_Joint_System_Links_With_Postings")

# --- Full matrices ---
matrix_long <- function(dca, label) {
  ct <- apply(drop_burn_in(dca)$CT, 1:2, mean) * 100
  data.frame(system = label, receiving = rep(rownames(ct), ncol(ct)),
             shock_source = rep(colnames(ct), each = nrow(ct)), value = as.vector(ct))
}
full_matrices <- do.call(rbind, lapply(names(tvp), function(s) matrix_long(tvp[[s]], s)))
save_table(round_df(full_matrices), appendix_tables_dir, "TableA03_Full_Connectedness_Matrices")

# --- Connectedness figures ---
after_start <- transformed$date[-seq_len(BURN_IN)]
series_df <- function(dca, col) data.frame(date = after_start, value = as.numeric(col(drop_burn_in(dca))))
tci_series <- do.call(rbind, lapply(attention_cols, function(a)
  cbind(series_df(tvp[[a]], function(d) d$TCI), system = nice[[a]])))
net_series <- do.call(rbind, lapply(attention_cols, function(a)
  cbind(series_df(tvp[[a]], function(d) d$NET[, a]), system = nice[[a]])))
save_table(tci_series, data_dir, "TCI_Series")
save_table(net_series, data_dir, "NET_Series")
measure_colours <- setNames(c(blue, orange, grey), nice[attention_cols])
save_figure(ggplot(tci_series, aes(date, value, colour = system)) + geom_line(linewidth = 0.7) +
              scale_colour_manual(values = measure_colours) + expand_limits(y = 0) +
              labs(x = NULL, y = "TCI (%)", colour = NULL, title = "Total connectedness index over time") +
              theme(legend.position = "bottom"),
            figures_dir, "Figure04_TCI_Over_Time", 9, 5)
net_ai <- data.frame(date = after_start, drop_burn_in(tvp$AI_Specific)$NET) %>%
  tidyr::pivot_longer(-date, names_to = "series", values_to = "value") %>%
  dplyr::mutate(series = factor(nice[series], levels = nice[c("AI_Specific", sector_cols)]))
save_figure(ggplot(net_ai, aes(date, value)) + geom_hline(yintercept = 0, colour = grey) +
              geom_line(colour = blue) + facet_wrap(~ series, ncol = 2) +
              labs(x = NULL, y = "Net connectedness", title = "Net directional connectedness, AI system",
                   subtitle = "Below zero: the series receives more than it transmits"),
            figures_dir, "Figure05_Net_Connectedness_AI_System", 9, 8)
plot_connectedness_heatmap <- function(df, title) {
  ggplot(df %>% dplyr::mutate(receiving = factor(nice[receiving], levels = rev(unique(nice[receiving]))),
                              shock_source = factor(nice[shock_source], levels = unique(nice[shock_source]))),
         aes(shock_source, receiving, fill = value)) +
    geom_tile(colour = "white") + geom_text(aes(label = sprintf("%.1f", value)), size = 3) +
    scale_fill_gradient(low = "white", high = "#7BA7D0", name = "% of forecast\nerror variance") +
    labs(title = title, x = "Shock source", y = "Receiving variable") +
    theme(axis.text.x = element_text(angle = 40, hjust = 1), panel.grid = element_blank())
}
save_figure(plot_connectedness_heatmap(full_matrices %>% dplyr::filter(system == "AI_Specific"),
                                       "Pairwise connectedness, AI system"),
            figures_dir, "Figure06_Heatmap_AI_System", 8, 6)
bench <- table5 %>% dplyr::filter(metric != "TCI") %>%
  dplyr::mutate(system = factor(nice[system], levels = rev(nice[attention_cols])),
                metric = factor(metric, levels = c("TO", "FROM", "NET")))
save_figure(ggplot(bench, aes(y = system)) +
              geom_linerange(aes(xmin = chance_lower, xmax = chance_upper), colour = "grey80", linewidth = 6) +
              geom_point(aes(x = value), colour = blue, size = 3) +
              geom_vline(xintercept = 0, linetype = "dashed", colour = grey) +
              facet_grid(model ~ metric, scales = "free_x") +
              labs(x = "Connectedness with job postings", y = NULL,
                   title = "Estimated connectedness and the range expected by chance",
                   subtitle = "Point: estimate. Grey bar: 95% range when attention and postings are unrelated"),
            figures_dir, "Figure07_Estimates_And_Chance", 10, 5)
png(file.path(appendix_figures_dir, "FigureA01_Network_AI_System.png"), width = 8, height = 8, units = "in", res = 300)
tryCatch(suppressWarnings(PlotNetwork(drop_burn_in(tvp$AI_Specific), method = "NPDC")),
         error = function(e) message("Network plot not drawn: ", conditionMessage(e)))
invisible(dev.off())
cat("PART 3 complete.\n")

#=========================================================
# PART 4: Quantile connectedness
#=========================================================
cat("\n========== PART 4: Quantile connectedness ==========\n")
# Quantile VAR. With centre = TRUE the residual covariance is computed
# around the residual mean, which is not zero at outer quantiles.
# tau is one value for all equations, or one value per equation.
run_qvar <- function(x, tau, centre = TRUE, nfore = NFORE) {
  k <- ncol(x); tau <- rep(tau, length.out = k)
  z <- embed(coredata(x), 2)
  B <- NULL; Res <- NULL
  for (i in seq_len(k)) {
    fit <- suppressWarnings(rq(z[, i] ~ z[, -(1:k)], tau = tau[i], method = "fn"))
    B <- rbind(B, coef(fit)[-1]); Res <- cbind(Res, resid(fit))
  }
  if (centre) Res <- scale(Res, center = TRUE, scale = FALSE)
  nm <- list(colnames(x), colnames(x), as.character(index(x)[nrow(x)]))
  Q <- array(crossprod(Res) / nrow(Res), c(k, k, 1), dimnames = nm)
  suppressMessages(TimeConnectedness(Phi = array(B, c(k, k, 1)), Sigma = Q, nfore = nfore, generalized = TRUE))
}
tau_set <- list(all_0.10 = 0.10, all_0.50 = 0.50, all_0.90 = 0.90,
                postings_0.10 = c(0.50, rep(0.10, length(sector_cols))),
                postings_0.90 = c(0.50, rep(0.90, length(sector_cols))))
tau_label <- c(all_0.10 = "All equations at 0.10", all_0.50 = "All equations at 0.50",
               all_0.90 = "All equations at 0.90", postings_0.10 = "Postings at 0.10, attention at 0.50",
               postings_0.90 = "Postings at 0.90, attention at 0.50")
table7 <- do.call(rbind, lapply(c("AI_Specific", "General_Insecurity"), function(a) {
  x <- build_system(a)
  do.call(rbind, lapply(names(tau_set), function(s) {
    cat(" ", a, s, "\n")
    res <- infer(x, function(z) extract_stats(run_qvar(z, tau_set[[s]])), a)
    unc <- extract_stats(run_qvar(x, tau_set[[s]], centre = FALSE))
    res$value_not_centred <- unc$value
    res %>% dplyr::filter(variable == a | metric == "TCI") %>%
      dplyr::mutate(system = a, quantiles = tau_label[s], .before = 1)
  }))
}))
save_table(round_df(table7), tables_dir, "Table07_Quantile_Connectedness")

# --- Differences between the tails and the median (block bootstrap) ---
tail_difference <- function(z) {
  s <- lapply(c(0.10, 0.50, 0.90), function(t) extract_stats(run_qvar(z, t)))
  data.frame(variable = s[[1]]$variable, metric = rep(paste0(s[[1]]$metric), 1),
             low = s[[1]]$value - s[[2]]$value, high = s[[3]]$value - s[[2]]$value) %>%
    tidyr::pivot_longer(c(low, high), names_to = "tail", values_to = "value") %>%
    dplyr::mutate(metric = paste(metric, ifelse(tail == "low", "0.10 minus 0.50", "0.90 minus 0.50"))) %>%
    dplyr::select(variable, metric, value) %>% as.data.frame()
}
tail_test <- bootstrap_ci(build_system("AI_Specific"), tail_difference) %>%
  dplyr::filter(variable %in% c("AI_Specific", "TCI")) %>%
  dplyr::mutate(excludes_zero = ci_lower > 0 | ci_upper < 0)
save_table(round_df(tail_test), appendix_tables_dir, "TableA04_Tail_Minus_Median")

# --- Simulated independent series ---
sim <- do.call(rbind, lapply(TAUS, function(t) {
  r <- replicate(100, {
    z <- zoo(matrix(rnorm(208 * 6), 208, 6, dimnames = list(NULL, paste0("v", 1:6))), order.by = transformed$date[1:208])
    c(mean(run_qvar(z, t, FALSE)$TCI), mean(run_qvar(z, t, TRUE)$TCI))
  })
  data.frame(quantile = t, TCI_not_centred = mean(r[1, ]), TCI_centred = mean(r[2, ]))
}))
save_table(round_df(sim, 2), appendix_tables_dir, "TableA05_Simulation_Independent_Series")

save_figure(table7 %>% dplyr::filter(metric == "TCI", system == "AI_Specific", grepl("^All", quantiles)) %>%
              dplyr::select(quantiles, Centred = value, `Not centred` = value_not_centred) %>%
              tidyr::pivot_longer(-quantiles, names_to = "residuals", values_to = "TCI") %>%
              ggplot(aes(quantiles, TCI, fill = residuals)) + geom_col(position = position_dodge(0.75), width = 0.7) +
              geom_text(aes(label = sprintf("%.1f", TCI)), position = position_dodge(0.75), vjust = -0.4, size = 3.2) +
              scale_fill_manual(values = c(blue, "grey75")) +
              labs(x = NULL, y = "TCI (%)", fill = "Residuals",
                   title = "Total connectedness by quantile, AI system") + theme(legend.position = "bottom"),
            figures_dir, "Figure08_Quantile_TCI", 8, 5)

# --- Rolling quantile connectedness ---
x_ai <- build_system("AI_Specific")
ends <- QVAR_WINDOW:nrow(x_ai)
rolling <- do.call(rbind, lapply(TAUS, function(t) do.call(rbind, lapply(ends, function(e) {
  d <- run_qvar(x_ai[(e - QVAR_WINDOW + 1):e, ], t)
  data.frame(date = index(x_ai)[e], quantile = paste("Quantile", format(t, nsmall = 2)), TCI = mean(d$TCI),
             AI_NET = mean(d$NET[, "AI_Specific"]))
}))))
save_table(rolling, data_dir, "Rolling_Quantile_Connectedness")
save_figure(rolling %>% tidyr::pivot_longer(c(TCI, AI_NET), names_to = "measure", values_to = "value") %>%
              dplyr::mutate(measure = factor(measure, c("TCI", "AI_NET"),
                                             c("Total connectedness", "Net connectedness of AI job insecurity"))) %>%
              ggplot(aes(date, value, colour = quantile)) + geom_line() +
              facet_wrap(~ measure, scales = "free_y", ncol = 1) +
              scale_colour_manual(values = c(orange, blue, "grey45")) +
              labs(x = "Last week of the window", y = NULL, colour = NULL,
                   title = "Rolling quantile connectedness, 104-week windows") + theme(legend.position = "bottom"),
            appendix_figures_dir, "FigureA02_Rolling_Quantile_Connectedness", 9, 7)

# --- Quantile regressions ---
# The quantile refers to postings growth in each sector.
qr_data <- transformed %>% dplyr::mutate(dplyr::across(dplyr::all_of(c(attention_cols, moderator_cols)), std))
run_quantile_regression <- function(y_name, h, tau) {
  d <- qr_data %>%
    dplyr::transmute(y = dplyr::lead(.data[[y_name]], h), y_lag = dplyr::lag(.data[[y_name]], 1),
                     AI_Specific, General_Insecurity, AI_Awareness, year_end) %>% na.omit()
  est <- function(dd) coef(suppressWarnings(rq(y ~ ., tau = tau, data = dd)))["AI_Specific"]
  b <- est(d)
  draws <- replicate(N_BOOT, tryCatch(est(d[moving_block_indices(nrow(d), BLOCK_LENGTH), ]),
                                      error = function(e) NA_real_))
  se <- sd(draws, na.rm = TRUE)
  data.frame(outcome = y_name, horizon = h, quantile = tau, estimate = b, se = se,
             ci_lower = b - 1.96 * se, ci_upper = b + 1.96 * se, p_value = 2 * pnorm(-abs(b / se)), n = nrow(d),
             row.names = NULL)
}
cat("Quantile regressions...\n")
table8 <- do.call(rbind, lapply(postings_cols, function(y) do.call(rbind, lapply(0:1, function(h)
  do.call(rbind, lapply(TAUS, function(t) run_quantile_regression(y, h, t))))))) %>%
  dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH"))
save_table(round_df(table8, 4), tables_dir, "Table08_Quantile_Regressions")
cat("PART 4 complete.\n")

#=========================================================
# PART 5: Local projections
#=========================================================
cat("\n========== PART 5: Local projections ==========\n")
# Outcome: cumulative postings growth from week t-1 to week t+h (%).
# All attention changes are standardised, so an estimate is the
# association with a one-standard-deviation weekly change.
lp_data <- qr_data %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(c("AI_Specific", "General_Insecurity", "AI_Awareness")),
                              ~ dplyr::lag(.x, 1), .names = "{.col}_lag1"))
cumulative_growth <- function(y, h) {
  Reduce(`+`, lapply(0:h, function(j) dplyr::lead(y, j)))
}
lp_controls <- c("General_Insecurity", "AI_Awareness", "AI_Specific_lag1", "General_Insecurity_lag1",
                 "AI_Awareness_lag1", "y_lag1", "y_lag2", "year_end")
lp_frame <- function(sector, h) {
  lp_data %>% dplyr::mutate(sector = sector, y = cumulative_growth(.data[[sector]], h),
                            y_lag1 = dplyr::lag(.data[[sector]], 1), y_lag2 = dplyr::lag(.data[[sector]], 2))
}
run_lp <- function(sector, h, controls = lp_controls) {
  d <- lp_frame(sector, h) %>% dplyr::select(dplyr::all_of(c("y", "AI_Specific", controls))) %>% na.omit()
  fit <- lm(y ~ ., data = d)
  hac_table(fit, lag = max(4, h + 1), terms = intersect(c("AI_Specific", "General_Insecurity"), names(d))) %>%
    dplyr::mutate(outcome = sector, horizon = h, n = nrow(d), .before = 1)
}
lp_grid <- function(controls) do.call(rbind, lapply(postings_cols, function(s)
  do.call(rbind, lapply(0:MAX_HORIZON, function(h) run_lp(s, h, controls)))))
lp_results <- lp_grid(lp_controls) %>% dplyr::group_by(term) %>%
  dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH")) %>% dplyr::ungroup() %>%
  dplyr::mutate(ci_lower = estimate - 1.96 * se, ci_upper = estimate + 1.96 * se)
lp_simple <- lp_grid(c("AI_Specific_lag1", "y_lag1", "y_lag2", "year_end")) %>%
  dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH"))
save_table(round_df(lp_results, 4), appendix_tables_dir, "TableA06_Local_Projections_With_Controls")
save_table(round_df(lp_simple, 4), appendix_tables_dir, "TableA07_Local_Projections_Without_Controls")
count_sig <- function(df, model) df %>% dplyr::group_by(term, outcome) %>%
  dplyr::summarise(horizons = dplyr::n(), significant_5pct = sum(p_value < 0.05),
                   significant_after_BH = sum(p_adjusted_BH < 0.05), .groups = "drop") %>%
  dplyr::mutate(model = model, .before = 1)
save_table(rbind(count_sig(lp_results, "With controls"), count_sig(lp_simple, "Without attention controls")),
           tables_dir, "Table09_Local_Projection_Summary")
lp_plot <- lp_results %>% dplyr::filter(term == "AI_Specific") %>%
  dplyr::mutate(outcome = factor(nice[outcome], levels = nice[postings_cols]))
save_figure(ggplot(lp_plot, aes(horizon, estimate)) +
              geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = blue, alpha = 0.2) +
              geom_line(colour = blue, linewidth = 0.8) + geom_hline(yintercept = 0, linetype = "dashed") +
              facet_wrap(~ outcome, scales = "free_y") + scale_x_continuous(breaks = seq(0, MAX_HORIZON, 4)) +
              labs(x = "Weeks ahead", y = "Cumulative postings growth (%)",
                   title = "Job postings after a one-standard-deviation rise in AI job insecurity attention",
                   subtitle = "Local projections with controls; shaded area: 95% confidence interval"),
            figures_dir, "Figure09_Local_Projections", 10, 6)

# --- Difference between more and less AI-exposed sectors ---
# Sector fixed effects; Driscoll-Kraay standard errors.
run_exposure <- function(h) {
  d <- do.call(rbind, lapply(sector_cols, function(s) lp_frame(s, h))) %>%
    dplyr::mutate(exposed = as.numeric(sector %in% exposed_sectors)) %>%
    dplyr::select(date, sector, y, exposed, AI_Specific, dplyr::all_of(lp_controls)) %>% na.omit()
  fit <- lm(y ~ AI_Specific + AI_Specific:exposed + General_Insecurity + General_Insecurity:exposed + AI_Awareness +
              AI_Specific_lag1 + General_Insecurity_lag1 + AI_Awareness_lag1 + y_lag1 + y_lag2 + year_end +
              factor(sector), data = d)
  V <- sandwich::vcovPL(fit, cluster = d$sector, order.by = d$date, kernel = "Bartlett",
                        lag = max(4, h + 1), aggregate = TRUE)
  ct <- lmtest::coeftest(fit, vcov = V)[c("AI_Specific", "AI_Specific:exposed"), ]
  data.frame(horizon = h, term = c("Less exposed sectors", "Difference: more exposed sectors"),
             estimate = ct[, 1], se = ct[, 2], t_stat = ct[, 3], p_value = ct[, 4], n = nrow(d), row.names = NULL)
}
exposure <- do.call(rbind, lapply(0:MAX_HORIZON, run_exposure)) %>% dplyr::group_by(term) %>%
  dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH")) %>% dplyr::ungroup()
save_table(round_df(exposure, 4), tables_dir, "Table10_Exposed_Versus_Less_Exposed_Sectors")

# --- Interaction with AI awareness and labour market adaptation ---
run_interaction <- function(sector, moderator, h) {
  d <- lp_frame(sector, h) %>%
    dplyr::mutate(m = dplyr::lag(std(merged[[moderator]][-1]), 1)) %>%
    dplyr::select(dplyr::all_of(c("y", "AI_Specific", "m", lp_controls))) %>% na.omit()
  fit <- lm(y ~ . + AI_Specific:m, data = d)
  hac_table(fit, lag = max(4, h + 1), terms = "AI_Specific:m") %>%
    dplyr::mutate(outcome = sector, moderator = moderator, horizon = h, n = nrow(d), .before = 1)
}
interactions <- do.call(rbind, lapply(sector_cols, function(s) do.call(rbind, lapply(moderator_cols, function(m)
  do.call(rbind, lapply(0:MAX_HORIZON, function(h) run_interaction(s, m, h))))))) %>%
  dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH"))
save_table(round_df(interactions, 4), appendix_tables_dir, "TableA08_Interactions_With_Moderators")

# --- Connectedness series and the moderators ---
HAC_LAG <- floor(1.3 * sqrt(length(after_start)))
mod_data <- data.frame(date = transformed$date,TCI = as.numeric(tvp$AI_Specific$TCI), AI_NET = as.numeric(tvp$AI_Specific$NET[, "AI_Specific"]),
                       AI_Awareness = std(merged$AI_Awareness[-1]),
                       Labour_Market_Adaptation = std(merged$Labour_Market_Adaptation[-1]),
                       year_end = transformed$year_end) %>%
  dplyr::filter(date %in% after_start) %>% dplyr::select(-date)
run_connectedness_regression <- function(dep, form) {
  d <- mod_data
  if (form == "weekly changes") d <- data.frame(lapply(d, diff))
  fit <- lm(as.formula(paste(dep, "~ AI_Awareness + Labour_Market_Adaptation + year_end")), data = d)
  hac_table(fit, lag = HAC_LAG) %>%
    dplyr::mutate(dependent = dep, form = form, .before = 1) %>%
    dplyr::mutate(r_squared = summary(fit)$r.squared, hac_lag = HAC_LAG,
                  residual_autocorrelation = cor(resid(fit)[-1], resid(fit)[-nobs(fit)]),
                  ljung_box_p = Box.test(resid(fit), lag = 10, type = "Ljung-Box")$p.value, n = nobs(fit))
}
table11 <- do.call(rbind, lapply(c("TCI", "AI_NET"), function(y)
  rbind(run_connectedness_regression(y, "levels"), run_connectedness_regression(y, "weekly changes"))))
save_table(round_df(table11, 4), tables_dir, "Table11_Connectedness_And_Moderators")
cat("PART 5 complete.\n")

#=========================================================
# PART 6: Robustness of the main connectedness result
#=========================================================
cat("\n========== PART 6: Robustness ==========\n")
residualise <- function(df, cols, regressors) {
  for (v in cols) df[[v]] <- resid(lm(as.formula(paste(v, "~", paste(regressors, collapse = "+"))), data = df))
  df
}
limit_extremes <- function(x) pmin(pmax(x, quantile(x, 0.01)), quantile(x, 0.99))
tf <- transformed
tf$AI_Level      <- merged$AI_Specific[-1]
tf$General_Level <- merged$General_Insecurity[-1]
year_end_adjusted <- tf %>% dplyr::mutate(ye0 = year_end, ye1 = dplyr::lag(year_end, 1, default = 0),
                                          ye2 = dplyr::lag(year_end, 2, default = 0)) %>%
  residualise(c("AI_Specific", sector_cols), c("ye0", "ye1", "ye2"))
awareness_removed <- residualise(tf, "AI_Specific", moderator_cols)
limited <- tf %>% dplyr::mutate(dplyr::across(dplyr::all_of(c("AI_Specific", sector_cols)), limit_extremes))
half <- floor(nrow(tf) / 2)
sys <- function(a, df = tf, s = sector_cols) build_system(a, s, df)
checks <- list(
  list("Main model", "AI_Specific", sys("AI_Specific")),
  list("Without accounting", "AI_Specific", sys("AI_Specific", s = setdiff(sector_cols, "Accounting"))),
  list("Without 'jobs AI cannot replace' searches", "AI_No_Safe_Jobs", sys("AI_No_Safe_Jobs")),
  list("Worldwide AI index", "AI_Worldwide", sys("AI_Worldwide")),
  list("AI awareness and adaptation removed", "AI_Specific", sys("AI_Specific", awareness_removed)),
  list("Year-end weeks adjusted", "AI_Specific", sys("AI_Specific", year_end_adjusted)),
  list("Extreme values limited (1% and 99%)", "AI_Specific", sys("AI_Specific", limited)),
  list("Sample ends June 2026", "AI_Specific", sys("AI_Specific", tf[tf$date <= as.Date("2026-06-28"), ])),
  list("First half of the sample", "AI_Specific", sys("AI_Specific", tf[1:half, ])),
  list("Second half of the sample", "AI_Specific", sys("AI_Specific", tf[(half + 1):nrow(tf), ])),
  list("Two lags", "AI_Specific", sys("AI_Specific"), list(nlag = 2)),
  list("Forecast horizon 5 weeks", "AI_Specific", sys("AI_Specific"), list(nfore = 5)),
  list("Forecast horizon 20 weeks", "AI_Specific", sys("AI_Specific"), list(nfore = 20)),
  list("Faster parameter change (0.97)", "AI_Specific", sys("AI_Specific"), list(kappa = 0.97)),
  list("Constant-parameter VAR", "AI_Specific", sys("AI_Specific"), list(), run_var),
  list("Series not standardised", "AI_Specific", build_system("AI_Specific", standardise = FALSE)),
  list("AI index in levels", "AI_Level", sys("AI_Level")),
  list("General index in levels", "General_Level", sys("General_Level")),
  list("General index without layoffs", "General_No_Layoffs", sys("General_No_Layoffs")),
  list("Wikipedia: general insecurity", "Wiki_General", sys("Wiki_General")),
  list("Wikipedia: technology (mixed)", "Wiki_Technology", sys("Wiki_Technology")))
robustness <- do.call(rbind, lapply(checks, function(k) {
  cat(" ", k[[1]], "\n")
  opts <- if (length(k) > 3) k[[4]] else list()
  model <- if (length(k) > 4) k[[5]] else run_tvpvar
  est <- function(z) extract_stats(do.call(model, c(list(z), opts)))
  chance_benchmark(k[[3]], est, k[[2]]) %>% dplyr::filter(variable == k[[2]] | metric == "TCI") %>%
    dplyr::mutate(check = k[[1]], weeks = nrow(k[[3]]), .before = 1)
}))
save_table(round_df(robustness), appendix_tables_dir, "TableA09_Robustness_Connectedness")
table12 <- robustness %>% dplyr::filter(metric != "TCI") %>%
  dplyr::select(check, weeks, metric, value, chance_lower, chance_upper, p_vs_chance) %>%
  tidyr::pivot_wider(names_from = metric, values_from = c(value, chance_lower, chance_upper, p_vs_chance))
save_table(round_df(table12), tables_dir, "Table12_Robustness_Summary")
rob_plot <- robustness %>% dplyr::filter(metric == "NET") %>%
  dplyr::mutate(check = factor(check, levels = rev(unique(check))))
save_figure(ggplot(rob_plot, aes(y = check)) +
              geom_linerange(aes(xmin = chance_lower, xmax = chance_upper), colour = "grey80", linewidth = 4) +
              geom_point(aes(x = value), colour = blue, size = 2.5) +
              geom_vline(xintercept = 0, linetype = "dashed", colour = grey) +
              labs(x = "Net connectedness", y = NULL, title = "Net connectedness of attention across specifications",
                   subtitle = "Point: estimate. Grey bar: 95% range expected by chance"),
            figures_dir, "Figure10_Robustness_Net_Connectedness", 9, 7)
lp_no_accounting <- count_sig(lp_results %>% dplyr::filter(outcome != "Accounting") %>% dplyr::group_by(term) %>%
                                dplyr::mutate(p_adjusted_BH = p.adjust(p_value, method = "BH")) %>% dplyr::ungroup(),
                              "With controls, accounting excluded")
save_table(lp_no_accounting, appendix_tables_dir, "TableA10_Local_Projections_Without_Accounting")
cat("PART 6 complete.\n")

#=========================================================
# PART 7: Country-specific attention (monthly)
#=========================================================
cat("\n========== PART 7: Countries ==========\n")
country_names <- c(US = "US_Overall", UK = "UK", Canada = "Canada", Australia = "Australia")
postings_monthly <- read_input(postings_dir, "Job_Postings_Monthly.csv") %>% dplyr::mutate(month = as.Date(month))
names(postings_monthly) <- sub("^Indeed_", "", names(postings_monthly))
country_data <- do.call(rbind, lapply(names(country_names), function(p) {
  google_monthly %>% dplyr::filter(place == p) %>% dplyr::select(place, month, AI_Specific, General_Insecurity) %>%
    dplyr::inner_join(postings_monthly %>% dplyr::select(month, level = dplyr::all_of(country_names[[p]])), by = "month") %>%
    dplyr::arrange(month) %>%
    dplyr::mutate(AI_index = AI_Specific, AI_Specific = std(c(NA, diff(AI_Specific))),
                  General_Insecurity = std(c(NA, diff(General_Insecurity))), growth = c(NA, 100 * diff(log(level))),
                  growth_lag1 = dplyr::lag(growth, 1), growth_lead1 = dplyr::lead(growth, 1))
}))
save_table(country_data, data_dir, "Country_Monthly_Data")
country_cor <- country_data %>% dplyr::select(month, place, AI_index) %>%
  tidyr::pivot_wider(names_from = place, values_from = AI_index)
country_cor <- cor(country_cor[, names(country_names)])
save_table(data.frame(place = rownames(country_cor), round(country_cor, 3), row.names = NULL),
           appendix_tables_dir, "TableA11_AI_Index_Correlation_Between_Countries")
country_terms <- c("AI_Specific", "General_Insecurity")
run_country <- function(p, dep, lagged) {
  d <- country_data %>% dplyr::filter(place == p) %>%
    dplyr::select(y = dplyr::all_of(dep), lag_y = dplyr::all_of(lagged), dplyr::all_of(country_terms)) %>% na.omit()
  hac_table(lm(y ~ ., data = d), lag = 3, terms = country_terms) %>%
    dplyr::mutate(place = p, outcome = dep, n = nrow(d), .before = 1)
}
run_pooled <- function(dep, lagged) {
  d <- country_data %>% dplyr::select(place, month, y = dplyr::all_of(dep), lag_y = dplyr::all_of(lagged),
                                      dplyr::all_of(country_terms)) %>% na.omit()
  fit <- lm(y ~ lag_y + AI_Specific + General_Insecurity + factor(place), data = d)
  V <- sandwich::vcovPL(fit, cluster = d$place, order.by = d$month, kernel = "Bartlett", lag = 3, aggregate = TRUE)
  ct <- lmtest::coeftest(fit, vcov = V)[country_terms, ]
  data.frame(place = "Pooled (country fixed effects)", outcome = dep, n = nrow(d), term = country_terms,
             estimate = ct[, 1], se = ct[, 2], t_stat = ct[, 3], p_value = ct[, 4], row.names = NULL)
}
outcomes <- list(c("growth", "growth_lag1"), c("growth_lead1", "growth"))
table13 <- do.call(rbind, lapply(outcomes, function(o)
  rbind(do.call(rbind, lapply(names(country_names), function(p) run_country(p, o[1], o[2]))), run_pooled(o[1], o[2])))) %>%
  dplyr::mutate(outcome = ifelse(outcome == "growth", "Same month", "Next month"),
                p_adjusted_BH = p.adjust(p_value, method = "BH"))
save_table(round_df(table13, 4), tables_dir, "Table13_Country_Specific_Results")
save_figure(ggplot(country_data, aes(month, AI_index)) + geom_line(colour = blue) + facet_wrap(~ place) +
              labs(x = NULL, y = "Standardised index", title = "Country-specific AI job insecurity attention, monthly"),
            appendix_figures_dir, "FigureA03_Country_AI_Indices", 9, 6)

writeLines(capture.output(sessionInfo()), file.path(output_base, "Session_Information.txt"))
cat("\nFinished. Files are in", output_base, "\n")
