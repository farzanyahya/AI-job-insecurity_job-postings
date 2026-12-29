#=========================================================
# Word-ready tables, figures and appendices
#
# Reads the results saved by Main_analysis.R and creates three
# Word files in the folder Word_ready:
#   Main_tables.docx   Tables 1 to 8
#   Main_figures.docx  Figures 1 to 8
#   Appendices.docx    Appendices A1 to A18
# The figures are also saved as PNG files in Word_ready/Figures_PNG.
#
# Required packages:
# install.packages(c("dplyr","tidyr","ggplot2","sandwich","lmtest","zoo",
#                    "officer","flextable","ConnectednessApproach"))
#=========================================================

library(zoo)
library(sandwich)
library(lmtest)
library(ggplot2)
library(tidyr)
library(ConnectednessApproach)
library(officer)
library(flextable)
library(dplyr)
options(progress_enabled = FALSE)

base_dir    <- "D:/AI_jobs_SO_R1"
results_dir <- file.path(base_dir, "Main_analysis")
word_dir    <- file.path(base_dir, "Word_ready")
png_dir     <- file.path(word_dir, "Figures_PNG")
dir.create(png_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(png_dir)) stop("Could not create ", png_dir, ". Check that the drive is available.")

#=========================================================
# 1. Settings and functions
#=========================================================
FONT <- "Times New Roman"
sector_cols   <- c("SoftwareDev", "CustService", "Accounting", "Construction", "Nursing")
postings_cols <- c("US_Overall", sector_cols)
measures      <- c("AI_Specific", "General_Insecurity", "Technology_NonAI")
nice <- c(AI_Specific = "AI job insecurity", General_Insecurity = "General job insecurity",
          Technology_NonAI = "Technology job insecurity", AI_Awareness = "AI awareness",
          Labour_Market_Adaptation = "Labor market adaptation",
          Wiki_General = "General insecurity (Wikipedia)", Wiki_Technology = "Technology (Wikipedia)",
          US_Overall = "US overall", SoftwareDev = "Software development", CustService = "Customer service",
          Accounting = "Accounting", Construction = "Construction", Nursing = "Nursing", TCI = "TCI")

read_result <- function(folder, name) {
  path <- file.path(results_dir, folder, paste0(name, ".csv"))
  if (!file.exists(path)) stop("File not found: ", path, ". Run Main_analysis.R first.")
  read.csv(path, stringsAsFactors = FALSE)
}
num <- function(x, k = 3) {
  out <- formatC(round(x, k), format = "f", digits = k, big.mark = ",")
  out <- ifelse(grepl("^-0\\.?0*$", out), sub("-", "", out), out)
  ifelse(is.na(x), "", sub("-", "\u2212", out))
}
pval  <- function(p) ifelse(p < 0.001, "<0.001", num(p, 3))
stars <- function(p) ifelse(is.na(p), "", ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", ""))))
range_text <- function(lo, hi, k = 2) paste0("[", num(lo, k), ", ", num(hi, k), "]")

# Three-line table. The first column is left-aligned, the others centred.
# panels: rows holding a panel heading; lines: rows with a line above.
word_table <- function(df, widths, panels = NULL, lines = NULL, size = 10, labels = names(df)) {
  names(df) <- paste0("c", seq_along(df))
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  thick <- fp_border(color = "black", width = 1.5); thin <- fp_border(color = "black", width = 0.75)
  ft <- flextable(df) %>% set_header_labels(values = setNames(as.list(labels), names(df))) %>%
    border_remove() %>%
    font(fontname = FONT, part = "all") %>% fontsize(size = size, part = "all") %>%
    bold(part = "header") %>% align(align = "center", part = "all") %>%
    align(j = 1, align = "left", part = "all") %>% valign(valign = "center", part = "all") %>%
    padding(padding.top = 1, padding.bottom = 1, padding.left = 3, padding.right = 3, part = "all") %>%
    line_spacing(space = 1, part = "all") %>%
    hline_top(border = thick, part = "header") %>% hline_bottom(border = thin, part = "header") %>%
    hline_bottom(border = thick, part = "body")
  for (j in seq_along(df)) for (i in grep("[^*]\\*+$", df[[j]])) {
    ft <- flextable::compose(ft, i = i, j = j, value = as_paragraph(sub("\\*+$", "", df[[j]][i]),
                                                         as_sup(sub("^[^*]*", "", df[[j]][i]))))
  }
  for (p in panels) ft <- ft %>% merge_at(i = p, j = seq_along(df)) %>% italic(i = p) %>%
      align(i = p, align = "left", part = "body")
  for (l in lines) ft <- hline(ft, i = l - 1, border = thin, part = "body")
  ft %>% width(j = seq_along(df), width = widths) %>%
    set_table_properties(layout = "fixed", opts_word = list(split = FALSE))
}
txt <- function(text, size = 12, ...) ftext(text, fp_text(font.family = FONT, font.size = size, ...))
left_par <- fp_par(text.align = "left", padding.top = 6, padding.bottom = 3, keep_with_next = TRUE)
note_par <- fp_par(text.align = "justify", padding.top = 3)
new_doc  <- function() body_set_default_section(
  read_docx(), prop_section(page_size = page_size(width = 8.27, height = 11.69, orient = "portrait"),
                            page_margins = page_mar(top = 1, bottom = 1, left = 1, right = 1, gutter = 0)))
state <- new.env()
start_item <- function(doc) {
  if (state$first) state$first <- FALSE else doc <- body_add_break(doc)
  doc
}
add_note <- function(doc, note) body_add_fpar(doc, fpar(txt("Notes. ", 9, italic = TRUE), txt(note, 9), fp_p = note_par))
add_table_item <- function(doc, number, title, ft, note) {
  doc <- start_item(doc) %>%
    body_add_fpar(fpar(txt(paste0(number, ". "), bold = TRUE), txt(title), fp_p = left_par)) %>%
    body_add_flextable(ft, align = "left") %>% add_note(note)
  cat("Added:", number, "\n"); doc
}
add_figure_item <- function(doc, number, title, plot, note, height = 4, width = 6.27) {
  file <- file.path(png_dir, paste0(gsub(" ", "_", number), ".png"))
  ggsave(file, plot, width = width, height = height, dpi = 300, bg = "white")
  doc <- start_item(doc) %>%
    body_add_img(file, width = width, height = height) %>%
    body_add_fpar(fpar(txt(paste0(number, ". ", title), bold = TRUE), fp_p = left_par)) %>% add_note(note)
  cat("Added:", number, "\n"); doc
}
# Rows with the estimate, followed by rows with the value in parentheses
stack_rows <- function(label, est, below) {
  out <- NULL
  for (i in seq_along(label)) out <- rbind(out, c(label[i], est[i, ]), c("", below[i, ]))
  as.data.frame(out, stringsAsFactors = FALSE)
}
panel_row <- function(text, k) setNames(as.data.frame(t(c(text, rep("", k - 1))), stringsAsFactors = FALSE), paste0("V", 1:k))
as_v <- function(df) setNames(as.data.frame(df, stringsAsFactors = FALSE), paste0("V", seq_len(ncol(df))))
theme_set(theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey92"),
                                          legend.position = "bottom", plot.margin = margin(4, 14, 4, 4)))
blue <- "#1F5A94"; orange <- "#C8641E"; grey <- "grey55"
STAR_TEXT <- "*** p < 0.01, ** p < 0.05 and * p < 0.10."
ADJ_TEXT  <- "Significance levels use p-values adjusted for multiple testing (Benjamini-Hochberg): "

#=========================================================
# 2. Saved results
#=========================================================
descriptive  <- read_result("Tables", "Table01_Descriptive_Statistics")
correlations <- read_result("Tables", "Table02_Correlations_Attention_Measures")
stationarity <- read_result("Tables", "Table03_Stationarity_Tests")
val_cor      <- read_result("Tables", "Table04a_Validation_Correlations")
connected    <- read_result("Tables", "Table05_Connectedness_By_Attention_Measure")
joint        <- read_result("Tables", "Table06_Joint_System_Links_With_Postings")
quantiles    <- read_result("Tables", "Table07_Quantile_Connectedness")
quantile_reg <- read_result("Tables", "Table08_Quantile_Regressions")
exposure     <- read_result("Tables", "Table10_Exposed_Versus_Less_Exposed_Sectors")
moderators   <- read_result("Tables", "Table11_Connectedness_And_Moderators")
countries    <- read_result("Tables", "Table13_Country_Specific_Results")
lag_order    <- read_result("Appendix_Tables", "TableA01_Lag_Order_Selection")
matrices     <- read_result("Appendix_Tables", "TableA03_Full_Connectedness_Matrices")
tail_diff    <- read_result("Appendix_Tables", "TableA04_Tail_Minus_Median")
simulation   <- read_result("Appendix_Tables", "TableA05_Simulation_Independent_Series")
lp_full      <- read_result("Appendix_Tables", "TableA06_Local_Projections_With_Controls")
lp_simple    <- read_result("Appendix_Tables", "TableA07_Local_Projections_Without_Controls")
interactions <- read_result("Appendix_Tables", "TableA08_Interactions_With_Moderators")
robustness   <- read_result("Appendix_Tables", "TableA09_Robustness_Connectedness") %>%
  dplyr::mutate(check = sub("standardised", "standardized", check))
country_cor  <- read_result("Appendix_Tables", "TableA11_AI_Index_Correlation_Between_Countries")
levels_data  <- read_result("Data", "Weekly_Data_Levels") %>% dplyr::mutate(date = as.Date(date))
model_data   <- read_result("Data", "Weekly_Data_Transformed") %>% dplyr::mutate(date = as.Date(date))
validation   <- read_result("Data", "Validation_AI_Job_Cuts") %>% dplyr::mutate(month = as.Date(month))
tci_series   <- read_result("Data", "TCI_Series") %>% dplyr::mutate(date = as.Date(date))
rolling      <- read_result("Data", "Rolling_Quantile_Connectedness") %>% dplyr::mutate(date = as.Date(date))
country_data <- read_result("Data", "Country_Monthly_Data") %>% dplyr::mutate(month = as.Date(month))

#=========================================================
# 3. Main tables
#=========================================================
state$first <- TRUE
doc <- new_doc()

# --- Table 1 ---
panel_t1 <- function(f) {
  d <- descriptive %>% dplyr::filter(form == f); s <- stationarity %>% dplyr::filter(form == f)
  s <- s[match(d$variable, s$variable), ]
  as_v(data.frame(nice[d$variable], num(d$mean), num(d$sd), num(d$min), num(d$max),
                  paste0(num(s$ADF_stat), stars(ifelse(s$ADF_p <= 0.01, 0.009, s$ADF_p))),
                  paste0(num(s$DFGLS_stat), ifelse(s$DFGLS_stat < s$DFGLS_5pct_cv, "**", "")),
                  paste0(num(s$bootUR_stat), stars(s$bootUR_p))))
}
a <- panel_t1("level"); b <- panel_t1("transformed")
t1 <- rbind(panel_row("Panel A. Levels", 8), a, panel_row("Panel B. As used in the models", 8), b)
doc <- add_table_item(doc, "Table 1", "Descriptive statistics and stationarity tests",
  word_table(t1, c(1.62, .60, .58, .66, .64, .70, .70, .77), panels = c(1, nrow(a) + 2), lines = nrow(a) + 2, size = 9,
             labels = c("Variable", "Mean", "SD", "Min", "Max", "ADF", "DF-GLS", "Bootstrap ADF")),
  paste0("Weekly US data, ", sub("^0", "", format(min(levels_data$date), "%d %B %Y")), " to ", sub("^0", "", format(max(levels_data$date) + 6, "%d %B %Y")),
         " (", nrow(levels_data), " weeks). In Panel B, attention measures are weekly changes and job postings are weekly growth rates ",
         "(100 times the change in log). In Panel A, job postings are index values (1 February 2020 = 100) and their stationarity tests use logs. ",
         "The null hypothesis of each test is a unit root. ADF p-values of 0.01 or less are marked as significant at the 1% level. The DF-GLS test is compared with the 5% critical value only. ", STAR_TEXT))

# --- Table 2 ---
cor_vars <- c("AI_Specific", "General_Insecurity", "Technology_NonAI", "AI_Awareness", "Labour_Market_Adaptation",
              "Wiki_General", "Wiki_Technology")
panel_t2 <- function(f) {
  d <- correlations %>% dplyr::filter(form == f)
  m <- as.matrix(d[match(cor_vars, d$variable), cor_vars])
  o <- matrix(num(m, 3), nrow(m)); o[upper.tri(o)] <- ""
  as_v(data.frame(paste0("(", seq_along(cor_vars), ") ", nice[cor_vars]), o))
}
t2 <- rbind(panel_row("Panel A. Levels", 8), panel_t2("level"), panel_row("Panel B. Weekly changes", 8), panel_t2("weekly change"))
doc <- add_table_item(doc, "Table 2", "Correlations among the attention measures",
  word_table(t2, c(2.35, rep(.56, 7)), panels = c(1, 9), lines = 9, size = 9.5, labels = c("Measure", paste0("(", 1:7, ")"))),
  paste0("Pearson correlations of weekly US data (", nrow(levels_data), " weeks in levels, ", nrow(model_data),
         " weekly changes). Measures (1) to (5) come from Google Trends and measures (6) and (7) from Wikipedia page views."))

# --- Table 3 ---
std <- function(x) as.numeric(scale(x))
awareness_monthly <- levels_data %>% dplyr::mutate(month = as.Date(format(date + 3, "%Y-%m-01"))) %>%
  dplyr::group_by(month) %>% dplyr::summarise(AI_Awareness = mean(AI_Awareness), .groups = "drop")
val <- validation %>% inner_join(awareness_monthly, by = "month") %>% dplyr::arrange(month) %>%
  dplyr::mutate(trend = row_number(),
         across(c(AI_Specific, General_Insecurity, Technology_NonAI, AI_Awareness, trend, log_ai_cuts), std))
val_models <- list(c("AI_Specific", "General_Insecurity", "Technology_NonAI"), "AI_Awareness", c("AI_Specific", "AI_Awareness"),
                   c("AI_Specific", "General_Insecurity", "AI_Awareness"), c("AI_Specific", "trend"))
val_rows <- c("AI_Specific", "General_Insecurity", "Technology_NonAI", "AI_Awareness", "trend")
val_fits <- lapply(val_models, function(v) {
  fit <- lm(reformulate(v, "log_ai_cuts"), data = val)
  list(fit = fit, ct = coeftest(fit, vcov = NeweyWest(fit, lag = 4, prewhite = FALSE, adjust = TRUE)))
})
cell <- function(m, v, what) {
  ct <- val_fits[[m]]$ct
  if (!v %in% rownames(ct)) return("")
  if (what == "est") paste0(num(ct[v, 1]), stars(ct[v, 4])) else paste0("(", num(ct[v, 2]), ")")
}
est3 <- t(sapply(val_rows, function(v) sapply(1:5, cell, v = v, what = "est")))
se3  <- t(sapply(val_rows, function(v) sapply(1:5, cell, v = v, what = "se")))
t3b <- rbind(as_v(stack_rows(c(nice[val_rows[1:4]], "Time trend"), est3, se3)),
             as_v(rbind(c("Observations", sapply(val_fits, function(f) nobs(f$fit))),
                        c("R-squared", sapply(val_fits, function(f) num(summary(f$fit)$r.squared))))))
t3a <- as_v(cbind(nice[val_cor$index], num(val_cor$pearson_log_cuts), num(val_cor$spearman),
                  num(val_cor$pearson_exact_months_only), num(val_cor$pearson_monthly_changes), ""))
t3 <- rbind(panel_row("Panel A. Correlation with AI-attributed job cuts", 6),
            as_v(t(c("", "Pearson", "Spearman", "Exact months", "Monthly changes", ""))), t3a,
            panel_row("Panel B. Regressions of AI-attributed job cuts (log)", 6),
            as_v(t(c("", paste0("(", 1:5, ")")))), t3b)
doc <- add_table_item(doc, "Table 3", "Validation of the AI job insecurity index",
  word_table(t3, c(1.77, rep(.9, 5)), panels = c(1, 6), lines = c(3, 6, 8, nrow(t3) - 1), size = 10, labels = c("Variable", rep("", 5))),
  paste0("Monthly US data, May 2023 to November 2026. AI-attributed job cuts are the announced cuts reported by Challenger, Gray & Christmas, ",
         "used as log(1 + cuts); see Appendix A3. \"Exact months\" uses only the ", val_cor$n_exact_months[1],
         " months whose figure is not spread over several months. In Panel B all variables are standardized. AI awareness is the monthly average of the weekly measure; ",
         "its correlation with the AI job insecurity index is ", num(cor(val$AI_Specific, val$AI_Awareness), 2),
         ", so columns (3) and (4) should be read with care. Newey-West standard errors (four lags) are in parentheses. ", STAR_TEXT))

# --- Table 4 ---
panel_t4 <- function(m) {
  d <- connected %>% dplyr::filter(model == m) %>% dplyr::mutate(metric = factor(metric, c("TO", "FROM", "NET", "TCI")),
                                                   system = factor(system, measures)) %>% dplyr::arrange(system, metric)
  as_v(data.frame(ifelse(d$metric == "TO", nice[as.character(d$system)], ""), as.character(d$metric), num(d$value, 2),
                  range_text(d$ci_lower, d$ci_upper), range_text(d$chance_lower, d$chance_upper), pval(d$p_vs_chance)))
}
t4 <- rbind(panel_row("Panel A. Time-varying parameter VAR", 6), panel_t4("TVP-VAR"),
            panel_row("Panel B. Constant-parameter VAR", 6), panel_t4("VAR"))
doc <- add_table_item(doc, "Table 4", "Connectedness between attention measures and job postings",
  word_table(t4, c(1.8, .7, .8, 1.2, 1.25, .5), panels = c(1, 14), lines = 14, size = 9.5,
             labels = c("Attention measure", "Metric", "Estimate", "95% CI", "Chance range", "p")),
  paste0("Each attention measure is modeled in a separate system with job postings in five US sectors. TO is connectedness transmitted to the sectors, ",
         "FROM is connectedness received from them, NET is TO minus FROM and TCI is the total connectedness index. All values are percentages. ",
         "The 95% CI comes from a moving block bootstrap. The chance range holds 95% of the estimates obtained when the attention measure is shifted ",
         "in time, which removes any true link with job postings; p compares the estimate with this range."))

# --- Table 5 ---
q_order <- unique(quantiles$quantiles)
q_labels <- c("0.10", "0.50", "0.90", "0.10 (postings only)", "0.90 (postings only)")
panel_t5 <- function(sys) {
  d <- quantiles %>% dplyr::filter(system == sys)
  pick <- function(col, f) sapply(c("TO", "FROM", "NET", "TCI"), function(m)
    sapply(q_order, function(q) f(d[d$quantiles == q & d$metric == m, col])))
  est <- cbind(pick("value", function(x) num(x, 2)),
               sapply(q_order, function(q) num(d$value_not_centred[d$quantiles == q & d$metric == "TCI"], 2)))
  p <- cbind(pick("p_vs_chance", function(x) paste0("(", pval(x), ")")), "")
  as_v(stack_rows(q_labels, est, p))
}
t5 <- rbind(panel_row("Panel A. AI job insecurity", 6), panel_t5("AI_Specific"),
            panel_row("Panel B. General job insecurity", 6), panel_t5("General_Insecurity"))
doc <- add_table_item(doc, "Table 5", "Connectedness across quantiles",
  word_table(t5, c(1.65, .85, .85, .85, .85, 1.2), panels = c(1, 12), lines = 12, size = 10,
             labels = c("Quantile", "TO", "FROM", "NET", "TCI", "TCI, residuals not centered")),
  paste0("Quantile VAR estimates in percent. In the first three rows of each panel, all equations are estimated at the same quantile. ",
         "\"Postings only\" sets the quantile for the job postings equations and keeps the attention equation at the median. ",
         "In parentheses: p-values against the chance benchmark described in Table 4, not adjusted for multiple testing. ",
         "The last column shows the TCI when the residual covariance is not computed around the mean; Appendix A5 shows that this version ",
         "also gives high values for unrelated series."))

# --- Table 6 ---
mod_cols <- list(c("TCI", "levels"), c("TCI", "weekly changes"), c("AI_NET", "levels"), c("AI_NET", "weekly changes"))
mod_terms <- c("(Intercept)", "AI_Awareness", "Labour_Market_Adaptation", "year_end")
mod_pick <- function(f) t(sapply(mod_terms, function(tm) sapply(mod_cols, function(k)
  f(moderators[moderators$dependent == k[1] & moderators$form == k[2] & moderators$term == tm, ]))))
mod_stat <- function(col, f) sapply(mod_cols, function(k)
  f(moderators[moderators$dependent == k[1] & moderators$form == k[2], col][1]))
t6 <- rbind(as_v(t(c("", "Levels", "Changes", "Levels", "Changes"))),
            as_v(stack_rows(c("Constant", "AI awareness", "Labor market adaptation", "Year-end weeks"),
                            mod_pick(function(x) paste0(num(x$estimate), stars(x$p_value))),
                            mod_pick(function(x) paste0("(", num(x$se), ")")))),
            as_v(rbind(c("Observations", mod_stat("n", function(x) num(x, 0))), c("R-squared", mod_stat("r_squared", num)),
                       c("Residual autocorrelation", mod_stat("residual_autocorrelation", num)),
                       c("Ljung-Box p-value", mod_stat("ljung_box_p", pval)))))
doc <- add_table_item(doc, "Table 6", "AI awareness, labor market adaptation and connectedness",
  word_table(t6, c(2.1, rep(1, 4)), lines = c(2, 10), size = 10, labels = c("Variable", "TCI", "TCI", "NET", "NET")),
  paste0("The dependent variables are the weekly total connectedness index (TCI) and the net connectedness of AI job insecurity (NET) from the ",
         "time-varying parameter VAR. Columns headed \"Changes\" use weekly changes of all variables. The explanatory measures are standardized before ",
         "changes are taken. Newey-West standard errors (", moderators$hac_lag[1], " lags) are in parentheses. The strong residual autocorrelation in ",
         "levels means that the level estimates are not reliable evidence of a relationship. ", STAR_TEXT))

# --- Table 7 ---
lp_block <- function(d, hs, inline = FALSE, cols = postings_cols, key = "outcome") {
  get <- function(h, y) d[d$horizon == h & d[[key]] == y, ]
  est <- t(sapply(hs, function(h) sapply(cols, function(y) { r <- get(h, y)
    if (inline) paste0(num(r$estimate, 2), " (", num(r$se, 2), ")", stars(r$p_adjusted_BH))
    else paste0(num(r$estimate), stars(r$p_adjusted_BH)) })))
  if (inline) return(as_v(cbind(as.character(hs), est)))
  se <- t(sapply(hs, function(h) sapply(cols, function(y) paste0("(", num(get(h, y)$se), ")"))))
  as_v(stack_rows(paste(hs, ifelse(hs == 1, "week", "weeks")), est, se))
}
hs <- c(0, 4, 8, 12)
t7 <- rbind(panel_row("Panel A. AI job insecurity", 7), lp_block(lp_full %>% dplyr::filter(term == "AI_Specific"), hs),
            panel_row("Panel B. General job insecurity", 7), lp_block(lp_full %>% dplyr::filter(term == "General_Insecurity"), hs))
sector_labels <- c("US overall", "Software dev.", "Customer service", "Accounting", "Construction", "Nursing")
lp_n <- range(lp_full$n)
doc <- add_table_item(doc, "Table 7", "Local projections of job postings on AI job insecurity attention",
  word_table(t7, c(.87, rep(.9, 6)), panels = c(1, 10), lines = 10, size = 9.5, labels = c("Horizon", sector_labels)),
  paste0("Each estimate is the cumulative growth of job postings (%) from the week before to the stated number of weeks after a one-standard-deviation ",
         "weekly rise in the attention measure. Both measures enter the same regression, with AI awareness, lagged attention, two lags of postings growth ",
         "and a year-end indicator as controls. Observations range from ", lp_n[1], " to ", lp_n[2], ". Newey-West standard errors are in parentheses. ",
         ADJ_TEXT, STAR_TEXT, " All horizons are in Appendix A12."))

# --- Table 8 ---
places <- c("US", "UK", "Canada", "Australia", "Pooled (country fixed effects)")
panel_t8 <- function(o) {
  g <- function(tm, f) sapply(places, function(p) f(countries[countries$outcome == o & countries$place == p & countries$term == tm, ]))
  tm <- c("AI_Specific", "General_Insecurity")
  rbind(as_v(stack_rows(nice[tm], t(sapply(tm, g, f = function(x) paste0(num(x$estimate), stars(x$p_adjusted_BH)))),
                        t(sapply(tm, g, f = function(x) paste0("(", num(x$se), ")"))))),
        as_v(t(c("Observations", g("AI_Specific", function(x) x$n)))))
}
t8 <- rbind(panel_row("Panel A. Postings growth in the same month", 6), panel_t8("Same month"),
            panel_row("Panel B. Postings growth in the next month", 6), panel_t8("Next month"))
doc <- add_table_item(doc, "Table 8", "Country-specific attention and job postings",
  word_table(t8, c(1.87, rep(.88, 5)), panels = c(1, 7), lines = c(6, 7, 12), size = 10, labels = c("Variable", "US", "UK", "Canada", "Australia", "Pooled")),
  paste0("Monthly data, December 2022 to November 2026. Attention is measured separately in each country and enters as a standardized monthly change. ",
         "The outcome is monthly growth of overall job postings (%). All models include lagged postings growth; the pooled model adds country fixed effects. ",
         "Standard errors in parentheses are Newey-West (three lags) for single countries and Driscoll-Kraay for the pooled model. ", ADJ_TEXT, STAR_TEXT))
print(doc, target = file.path(word_dir, "Main_tables.docx"))

#=========================================================
# 4. Main figures
#=========================================================
state$first <- TRUE
doc <- new_doc()
fig_vars <- c(measures, postings_cols)
series_plot <- function(d) d %>% dplyr::select(date, all_of(fig_vars)) %>%
  pivot_longer(-date, names_to = "series", values_to = "value") %>%
  dplyr::mutate(series = factor(nice[series], levels = nice[fig_vars])) %>%
  ggplot(aes(date, value)) + geom_line(colour = blue, linewidth = 0.35) +
  facet_wrap(~ series, scales = "free_y", ncol = 3) + labs(x = NULL, y = NULL)
doc <- add_figure_item(doc, "Figure 1", "Attention indices and job postings in levels", series_plot(levels_data),
  "Weekly US data, December 2022 to December 2026. Attention measures are standardized indices from Google Trends. Job postings are Indeed indices (1 February 2020 = 100). Vertical scales differ.", 5)
doc <- add_figure_item(doc, "Figure 2", "Attention indices and job postings as used in the models", series_plot(model_data),
  "Attention measures are weekly changes. Job postings are weekly growth rates (100 times the change in log). Vertical scales differ.", 5)

two <- c("AI job insecurity index", "AI-attributed job cuts (log)")
f3 <- validation %>% dplyr::transmute(month, a = std(AI_Specific), b = std(log_ai_cuts)) %>% pivot_longer(-month) %>%
  dplyr::mutate(name = factor(name, c("a", "b"), two)) %>%
  ggplot(aes(month, value, colour = name)) + geom_line(linewidth = 0.6) +
  scale_colour_manual(values = c(blue, orange)) + labs(x = NULL, y = "Standardized value", colour = NULL)
doc <- add_figure_item(doc, "Figure 3", "AI job insecurity index and AI-attributed job cuts", f3,
  "Monthly US data, May 2023 to November 2026. Job cuts are announced cuts attributed to artificial intelligence by Challenger, Gray & Christmas, used as log(1 + cuts). For June to November 2023 and January to June 2025 only totals are published, which are spread evenly over the months. Both series are standardized.", 3.5)

short_names <- c("AI job insecurity", "General job insecurity", "Technology job insecurity")
f4 <- tci_series %>% dplyr::mutate(system = factor(sub(" \\(non-AI\\)", "", system), short_names)) %>%
  ggplot(aes(date, value, colour = system)) + geom_line(linewidth = 0.5) + expand_limits(y = 0) +
  scale_colour_manual(values = c(blue, orange, grey)) + labs(x = NULL, y = "TCI (%)", colour = NULL)
doc <- add_figure_item(doc, "Figure 4", "Total connectedness over time", f4,
  "Total connectedness index (TCI) from time-varying parameter VARs. Each line is a separate system with one attention measure and job postings in five US sectors. The first 26 weeks are left out because the model needs a start-up period.", 3.5)

f5 <- connected %>% dplyr::filter(metric != "TCI") %>%
  dplyr::mutate(system = factor(nice[system], rev(nice[measures])), metric = factor(metric, c("TO", "FROM", "NET")),
         model = ifelse(model == "VAR", "Constant VAR", "TVP-VAR"), model = factor(model, c("TVP-VAR", "Constant VAR"))) %>%
  ggplot(aes(y = system)) + geom_linerange(aes(xmin = chance_lower, xmax = chance_upper), colour = "grey80", linewidth = 4) +
  geom_point(aes(x = value), colour = blue, size = 2) + geom_vline(xintercept = 0, linetype = "dashed", colour = grey) +
  facet_grid(model ~ metric, scales = "free_x") + labs(x = "Connectedness with job postings (%)", y = NULL)
doc <- add_figure_item(doc, "Figure 5", "Estimated connectedness and the range expected by chance", f5,
  "Points are estimates from Table 4. Grey bars hold 95% of the estimates obtained when the attention measure is shifted in time, which removes any true link with job postings. An estimate inside the bar cannot be told apart from chance.", 3.5)

f6 <- quantiles %>% dplyr::filter(system == "AI_Specific", metric == "TCI", grepl("^All", quantiles)) %>%
  dplyr::transmute(q = sub("All equations at ", "", quantiles), `Residuals centered` = value, `Residuals not centered` = value_not_centred) %>%
  pivot_longer(-q) %>%
  ggplot(aes(q, value, fill = name)) + geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", value)), position = position_dodge(0.75), vjust = -0.4, size = 2.8) +
  scale_fill_manual(values = c(blue, "grey75")) + scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(x = "Quantile", y = "TCI (%)", fill = NULL)
doc <- add_figure_item(doc, "Figure 6", "Total connectedness by quantile, with and without the correction", f6,
  "Total connectedness index (TCI) from quantile VARs with AI job insecurity and job postings in five US sectors. All equations are estimated at the same quantile. The correction computes the residual covariance around the residual mean, which is not zero at outer quantiles.", 3.5)

lp_ai <- lp_full %>% dplyr::filter(term == "AI_Specific") %>% dplyr::mutate(outcome = factor(nice[outcome], nice[postings_cols]))
f7 <- ggplot(lp_ai, aes(horizon, estimate)) + geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = blue, alpha = 0.2) +
  geom_line(colour = blue, linewidth = 0.6) + geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
  facet_wrap(~ outcome, scales = "free_y") + scale_x_continuous(breaks = c(0, 4, 8, 12)) +
  labs(x = "Weeks ahead", y = "Cumulative postings growth (%)")
doc <- add_figure_item(doc, "Figure 7", "Job postings after a rise in AI job insecurity attention", f7,
  "Local projection estimates for a one-standard-deviation weekly rise in the AI job insecurity index, with the controls listed in Table 7. Shaded areas are 95% confidence intervals that are not adjusted for multiple testing. Vertical scales differ.", 4)

check_labels <- function(x) sub("Extreme values limited \\(1% and 99%\\)", "Extreme values limited", x)
f8 <- robustness %>% dplyr::filter(metric == "NET") %>% dplyr::mutate(check = factor(check_labels(check), rev(unique(check_labels(check))))) %>%
  ggplot(aes(y = check)) + geom_linerange(aes(xmin = chance_lower, xmax = chance_upper), colour = "grey80", linewidth = 3) +
  geom_point(aes(x = value), colour = blue, size = 1.6) + geom_vline(xintercept = 0, linetype = "dashed", colour = grey) +
  labs(x = "Net connectedness (%)", y = NULL)
doc <- add_figure_item(doc, "Figure 8", "Net connectedness across robustness checks", f8,
  "Points are net connectedness estimates of the attention measure. Grey bars show the 95% range expected by chance (see Table 4). The AI index in levels is not stationary, so that estimate should not be interpreted. Full results are in Appendix A16.", 5)
print(doc, target = file.path(word_dir, "Main_figures.docx"))

#=========================================================
# 5. Appendices
#=========================================================
state$first <- TRUE
doc <- new_doc()

# --- A1 and A2: search terms and articles ---
a1 <- as_v(rbind(
  c("AI job insecurity", "AI job loss + AI job losses + AI layoffs + AI layoff + AI unemployment"),
  c("", "AI replacing jobs + AI replacing job + jobs AI will replace + will AI replace me"),
  c("", "AI taking jobs + AI taking job + will AI take my job + will AI take jobs"),
  c("", "jobs AI can't replace"),
  c("", "AI redundancies + AI redundancy (UK and Australia only)"),
  c("General job insecurity", "layoffs -AI"), c("", "layoff -AI"), c("", "\"job security\""),
  c("", "getting laid off + losing my job + will I get laid off"),
  c("", "redundancies + made redundant (UK and Australia only)"),
  c("Technology job insecurity", "will robots take my job + robots take jobs + robots taking jobs + robots taking job"),
  c("", "robots replacing workers + robots replacing humans + \"technological unemployment\""),
  c("", "\"job automation\""), c("", "automation job loss -AI"), c("", "automation replacing jobs -AI"),
  c("AI awareness", "ChatGPT"), c("", "artificial intelligence"), c("", "generative AI"),
  c("Labor market adaptation", "AI course + AI courses"), c("", "AI certification + AI certifications"),
  c("", "AI skills + AI skill"), c("", "reskilling + upskilling")))
doc <- add_table_item(doc, "Appendix A1", "Google Trends search terms",
  word_table(a1, c(1.7, 4.57), lines = c(6, 11, 16, 19), size = 10, labels = c("Measure", "Search terms")) %>%
    align(j = 2, align = "left", part = "all"),
  "Each row is one request term. A plus sign means \"or\", a minus sign excludes searches with the word that follows, and quotation marks ask for the exact phrase. Terms within a measure are downloaded on one scale and added up, except for AI awareness, whose terms are standardized and averaged.")
a2 <- as_v(rbind(c("General insecurity", "Unemployment"), c("", "Layoff"), c("", "Job security"), c("", "Structural unemployment"),
                 c("Technology (mixed)", "Technological unemployment"), c("", "Automation"), c("", "Robot tax")))
doc <- add_table_item(doc, "Appendix A2", "Wikipedia articles",
  word_table(a2, c(2.5, 3.77), lines = 5, size = 10, labels = c("Measure", "Article")) %>% align(j = 2, align = "left", part = "all"),
  "Daily page views by human readers of English Wikipedia, relative to total English Wikipedia traffic. These measures are used only as robustness checks.")

# --- A3: job cuts ---
cuts <- validation %>% dplyr::mutate(year = format(month, "%Y"), m = as.integer(format(month, "%m")),
                              text = ifelse(exact_month, num(ai_cuts, 0), paste0(num(ai_cuts, 1), "\u2020")))
years <- c("2023", "2024", "2025", "2026")
a3 <- sapply(years, function(y) sapply(1:12, function(k) { v <- cuts$text[cuts$year == y & cuts$m == k]; if (length(v)) v else "\u2013" }))
a3 <- rbind(as_v(cbind(month.name, a3)),
            as_v(t(c("Total", sapply(years, function(y) num(sum(validation$ai_cuts[format(validation$month, "%Y") == y]), 0))))))
doc <- add_table_item(doc, "Appendix A3", "Announced job cuts attributed to AI, by month",
  word_table(a3, c(1.6, rep(1.1, 4)), lines = 13, size = 10, labels = c("Month", years)),
  "US job cuts announced by employers and attributed to artificial intelligence. Source: Challenger, Gray & Christmas, monthly job cut reports. This reason has been tracked since May 2023. Some monthly values are calculated from published year-to-date totals. \u2020 Only the total for June to November 2023 (197) and for January to June 2025 (75) is published; the total is spread evenly over the months.")

# --- A4 and A5 ---
a4 <- as_v(cbind(c(AIC = "Akaike (AIC)", HQ = "Hannan-Quinn (HQ)", SC = "Schwarz (SC)", FPE = "Final prediction error (FPE)")[sub("\\(n\\)", "", lag_order$criterion)],
                 lag_order$lag))
doc <- add_table_item(doc, "Appendix A4", "Lag order selection",
  word_table(a4, c(3, 1.5), size = 10, labels = c("Criterion", "Selected lag")),
  "VAR with AI job insecurity and job postings in five US sectors. Up to eight weekly lags were considered.")
a5 <- as_v(cbind(num(simulation$quantile, 2), num(simulation$TCI_not_centred, 2), num(simulation$TCI_centred, 2)))
doc <- add_table_item(doc, "Appendix A5", "Quantile connectedness in simulated unrelated series",
  word_table(a5, c(1.5, 2.2, 2.2), size = 10, labels = c("Quantile", "TCI, residuals not centered", "TCI, residuals centered")),
  "Average total connectedness index (%) over 100 simulations of six independent normal series with 208 observations. The true connectedness is zero.")

# --- A6 and A7 ---
ai_vars <- c("AI_Specific", sector_cols)
f_a6 <- matrices %>% dplyr::filter(system == "AI_Specific") %>%
  dplyr::mutate(receiving = factor(nice[receiving], rev(nice[ai_vars])), shock_source = factor(nice[shock_source], nice[ai_vars])) %>%
  ggplot(aes(shock_source, receiving, fill = value)) + geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.1f", value)), size = 2.8) + scale_fill_gradient(low = "white", high = "#7BA7D0") +
  labs(x = "Shock source", y = "Receiving variable") +
  theme(axis.text.x = element_text(angle = 35, hjust = 1), panel.grid = element_blank(), legend.position = "none")
doc <- add_figure_item(doc, "Appendix A6", "Pairwise connectedness, AI system", f_a6,
  "Average percentage of the forecast error variance of the row variable explained by the column variable, from the time-varying parameter VAR. The diagonal shows own effects.", 4.2)
x <- zoo(scale(as.matrix(model_data[, ai_vars])), order.by = model_data$date)
tvp <- suppressMessages(ConnectednessApproach(x, nlag = 1, nfore = 10, model = "TVP-VAR", connectedness = "Time",
  VAR_config = list(TVPVAR = list(kappa1 = 0.99, kappa2 = 0.99, prior = "MinnesotaPrior", gamma = 0.1))))
f_a7 <- data.frame(date = model_data$date, tvp$NET)[-(1:26), ] %>% pivot_longer(-date, names_to = "series") %>%
  dplyr::mutate(series = factor(nice[series], nice[ai_vars])) %>%
  ggplot(aes(date, value)) + geom_hline(yintercept = 0, colour = grey) + geom_line(colour = blue, linewidth = 0.4) +
  facet_wrap(~ series, ncol = 2) + labs(x = NULL, y = "Net connectedness (%)")
doc <- add_figure_item(doc, "Appendix A7", "Net connectedness over time, AI system", f_a7,
  "Net connectedness from the time-varying parameter VAR. Below zero, the series receives more than it transmits. The first 26 weeks are left out because the model needs a start-up period.", 5.5)

# --- A8 and A9 ---
panel_a8 <- function(m) {
  d <- joint %>% dplyr::filter(model == m)
  as_v(data.frame(ifelse(d$metric == "TO", nice[d$variable], ""), d$metric, num(d$value, 2), range_text(d$ci_lower, d$ci_upper),
                  range_text(d$chance_lower, d$chance_upper), pval(d$p_vs_chance)))
}
a8 <- rbind(panel_row("Panel A. Time-varying parameter VAR", 6), panel_a8("TVP-VAR"),
            panel_row("Panel B. Constant-parameter VAR", 6), panel_a8("VAR"))
doc <- add_table_item(doc, "Appendix A8", "Joint system with AI insecurity, general insecurity and AI awareness",
  word_table(a8, c(1.8, .7, .8, 1.2, 1.25, .5), panels = c(1, 11), lines = 11, size = 9.5,
             labels = c("Attention measure", "Metric", "Estimate", "95% CI", "Chance range", "p")),
  "The three attention measures and job postings in five US sectors are modeled together. Only links between each attention measure and the sectors are counted. Definitions follow Table 4.")
td <- tail_diff %>% dplyr::mutate(part = sub(" .*", "", metric), tail = sub("^[A-Z]+ ", "", metric))
a9 <- as_v(cbind(td$part, sub("minus", "\u2212", td$tail), num(td$value, 2), range_text(td$ci_lower, td$ci_upper)))
doc <- add_table_item(doc, "Appendix A9", "Differences between the tails and the median",
  word_table(a9, c(1.2, 1.8, 1.2, 1.8), size = 10, labels = c("Metric", "Quantiles", "Difference", "95% CI")),
  "Differences in quantile VAR estimates (percentage points) for the AI system. TO, FROM and NET refer to AI job insecurity. Confidence intervals come from a moving block bootstrap. None excludes zero.")

# --- A10 and A11 ---
f_a10 <- rolling %>% pivot_longer(c(TCI, AI_NET), names_to = "measure") %>%
  dplyr::mutate(measure = factor(measure, c("TCI", "AI_NET"), c("Total connectedness (%)", "Net connectedness of AI job insecurity (%)"))) %>%
  ggplot(aes(date, value, colour = quantile)) + geom_line(linewidth = 0.4) + facet_wrap(~ measure, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = c(orange, blue, "grey45")) + labs(x = "Last week of the window", y = NULL, colour = NULL)
doc <- add_figure_item(doc, "Appendix A10", "Rolling quantile connectedness", f_a10,
  "Quantile VARs estimated in rolling windows of 104 weeks (two years), with centered residuals. All equations are estimated at the same quantile.", 5)
qr_cell <- function(y, h, q, f) f(quantile_reg[quantile_reg$outcome == y & quantile_reg$horizon == h & abs(quantile_reg$quantile - q) < 1e-6, ])
qr_block <- function(h) {
  g <- function(f) t(sapply(c(.1, .5, .9), function(q) sapply(postings_cols, qr_cell, h = h, q = q, f = f)))
  as_v(stack_rows(c("0.10", "0.50", "0.90"), g(function(r) paste0(num(r$estimate), stars(r$p_adjusted_BH))),
                  g(function(r) paste0("(", num(r$se), ")"))))
}
a11 <- rbind(panel_row("Panel A. Same week", 7), qr_block(0), panel_row("Panel B. Next week", 7), qr_block(1))
doc <- add_table_item(doc, "Appendix A11", "Quantile regressions",
  word_table(a11, c(.87, rep(.9, 6)), panels = c(1, 8), lines = 8, size = 9.5, labels = c("Quantile", sector_labels)),
  paste0("Estimates for a one-standard-deviation weekly rise in the AI job insecurity index at quantiles of weekly postings growth in each sector (%). ",
         "Controls: general job insecurity, AI awareness, lagged postings growth and a year-end indicator. Block-bootstrap standard errors are in parentheses. ",
         ADJ_TEXT, STAR_TEXT))

# --- A12 to A15 ---
a12 <- rbind(panel_row("Panel A. AI job insecurity", 7), lp_block(lp_full %>% dplyr::filter(term == "AI_Specific"), 0:12, TRUE),
             panel_row("Panel B. General job insecurity", 7), lp_block(lp_full %>% dplyr::filter(term == "General_Insecurity"), 0:12, TRUE))
doc <- add_table_item(doc, "Appendix A12", "Local projections with controls, all horizons",
  word_table(a12, c(.57, rep(.95, 6)), panels = c(1, 15), lines = 15, size = 8.5, labels = c("Weeks", sector_labels)),
  paste0("Specification as in Table 7. Newey-West standard errors are in parentheses. ", ADJ_TEXT, STAR_TEXT,
         " Leaving out accounting does not make any estimate significant."))
a13 <- lp_block(lp_simple, 0:12, TRUE)
doc <- add_table_item(doc, "Appendix A13", "Local projections without attention controls",
  word_table(a13, c(.57, rep(.95, 6)), size = 8.5, labels = c("Weeks", sector_labels)),
  paste0("Estimates for AI job insecurity when general job insecurity and AI awareness are left out. Other controls and definitions as in Table 7. ",
         "Newey-West standard errors are in parentheses. ", ADJ_TEXT, STAR_TEXT))
int_block <- function(m) lp_block(interactions %>% dplyr::filter(moderator == m), 0:12, TRUE, sector_cols)
a14 <- rbind(panel_row("Panel A. AI job insecurity \u00d7 AI awareness", 6), int_block("AI_Awareness"),
             panel_row("Panel B. AI job insecurity \u00d7 labor market adaptation", 6), int_block("Labour_Market_Adaptation"))
doc <- add_table_item(doc, "Appendix A14", "Interactions with AI awareness and adaptation",
  word_table(a14, c(.67, rep(1.12, 5)), panels = c(1, 15), lines = 15, size = 9, labels = c("Weeks", sector_labels[-1])),
  paste0("Coefficients of the interaction between the weekly change in the AI job insecurity index and the lagged level of the moderator, both standardized. ",
         "Controls as in Table 7. Newey-West standard errors are in parentheses. ", ADJ_TEXT, STAR_TEXT))
ex <- lapply(c("Less exposed sectors", "Difference: more exposed sectors"), function(tm) exposure[exposure$term == tm, ])
ex_text <- function(d) paste0(num(d$estimate), " (", num(d$se), ")", stars(d$p_adjusted_BH))
a15 <- as_v(cbind(ex[[1]]$horizon, ex_text(ex[[1]]), ex_text(ex[[2]]), num(ex[[1]]$n, 0)))
doc <- add_table_item(doc, "Appendix A15", "More and less AI-exposed sectors",
  word_table(a15, c(.8, 1.9, 2.3, 1.2), size = 10, labels = c("Weeks", "Less exposed sectors", "Difference for more exposed sectors", "Observations")),
  paste0("Pooled local projections with sector fixed effects. More exposed sectors are software development, customer service and accounting; less exposed ",
         "sectors are construction and nursing. Controls as in Table 7. Driscoll-Kraay standard errors are in parentheses. ", ADJ_TEXT, STAR_TEXT))

# --- A16 to A18 ---
rob <- function(m, f) sapply(unique(robustness$check), function(k) f(robustness[robustness$check == k & robustness$metric == m, ]))
a16 <- as_v(cbind(unique(robustness$check), rob("TO", function(r) num(r$weeks, 0)),
                  sapply(c("TO", "FROM", "NET", "TCI"), function(m) rob(m, function(r) paste0(num(r$value, 2), " (", pval(r$p_vs_chance), ")")))))
doc <- add_table_item(doc, "Appendix A16", "Robustness checks, full results",
  word_table(a16, c(2.17, .5, .9, .9, .9, .9), size = 9, labels = c("Check", "Weeks", "TO", "FROM", "NET", "TCI")),
  paste0("Estimates in percent, with p-values against the chance benchmark (see Table 4) in parentheses. The p-values are not adjusted for multiple testing. ",
         "The AI index in levels is not stationary, so its estimates may reflect trends rather than a relationship."))
a17 <- as.matrix(country_cor[, -1]); a17 <- matrix(num(a17, 2), nrow(a17)); a17[upper.tri(a17)] <- ""
doc <- add_table_item(doc, "Appendix A17", "Correlations of the AI index between countries",
  word_table(as_v(cbind(country_cor$place, a17)), c(1.5, rep(1.1, 4)), size = 10, labels = c("Country", country_cor$place)),
  "Pearson correlations of the monthly AI job insecurity indices in levels, December 2022 to November 2026.")
f_a18 <- country_data %>% dplyr::mutate(place = factor(place, c("US", "UK", "Canada", "Australia"))) %>%
  ggplot(aes(month, AI_index)) + geom_line(colour = blue, linewidth = 0.5) + facet_wrap(~ place) + labs(x = NULL, y = "Standardized index")
doc <- add_figure_item(doc, "Appendix A18", "AI index by country", f_a18,
  "Monthly AI job insecurity index measured separately in each country from Google Trends, December 2022 to November 2026.", 4)
print(doc, target = file.path(word_dir, "Appendices.docx"))
cat("\nFinished. Files are in", word_dir, "\n")
