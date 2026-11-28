# =============================================================================
# 02_analysis.R  -  Exploratory data analysis + statistical tests
# Uses the clean tables from 01_clean.R. Methods follow the module's EDA lab:
# histogram/boxplot + skewness/kurtosis (variation), boxplot/t-test/ANOVA
# (continuous vs categorical), scatter + cor.test (continuous vs continuous),
# tile chart + chi-square (categorical vs categorical).
# =============================================================================
library(dplyr)
library(tidyr)
library(ggplot2)
library(e1071)
library(scales)

state  <- read.csv("data/clean/state_mortality.csv")
zone   <- read.csv("data/clean/zone_trend.csv")
change <- read.csv("data/clean/state_change_2013_2024.csv")
s24    <- filter(state, year == 2024)
dir.create("charts", showWarnings = FALSE)
save <- function(p, f) ggsave(file.path("charts", f), p, width = 8, height = 5, dpi = 120)

# ---- A. VARIATION: one variable at a time -----------------------------------
cat("\n== A. Under-5 mortality across 37 states, 2024 ==\n")
print(summary(s24$u5mr))
cat("SD:", round(sd(s24$u5mr), 1),
    " Skewness:", round(skewness(s24$u5mr), 2),
    " Kurtosis:", round(kurtosis(s24$u5mr), 2), "\n")
# Box-plot outlier rule (1.5 x IQR)
q <- quantile(s24$u5mr, c(.25, .75)); iqr <- diff(q)
cat("Outlier fences:", q[1] - 1.5 * iqr, "to", q[2] + 1.5 * iqr, "\n")
cat("Outliers:", s24$state[s24$u5mr < q[1] - 1.5 * iqr | s24$u5mr > q[2] + 1.5 * iqr], "\n")

save(ggplot(s24) + aes(u5mr) + geom_histogram(binwidth = 20, boundary = 0,
       fill = "#2b6cb0", colour = "white") +
       labs(title = "Distribution of state under-5 mortality, 2024",
            x = "Deaths per 1,000 live births", y = "Number of states") +
       theme_minimal(), "A1_histogram.png")

# Uncertainty: how wide are the state confidence intervals?
cat("CI width (all state-years):\n"); print(summary(state$ci_width))

# ---- B. CHANGE OVER TIME ----------------------------------------------------
cat("\n== B. Change 2013 -> 2024 ==\n")
print(zone %>% select(zone, year, u5mr) %>% pivot_wider(names_from = year, values_from = u5mr))
print(table(change$verdict))
# Paired test: did the average state improve? (same 37 states measured twice)
print(t.test(change$u5mr_2024, change$u5mr_2013, paired = TRUE))
print(wilcox.test(change$u5mr_2024, change$u5mr_2013, paired = TRUE, exact = FALSE))

# Relative gap between worst and best zone, per survey
gap <- zone %>% group_by(year) %>%
  summarise(worst = max(u5mr), best = min(u5mr),
            abs_gap = worst - best, ratio = round(worst / best, 2))
print(gap)

save(ggplot(zone) + aes(year, u5mr, colour = zone) + geom_line(linewidth = 1) +
       geom_point() + labs(title = "Under-5 mortality by zone, 2003-2024",
       x = "Survey year", y = "Deaths per 1,000 live births", colour = "Zone") +
       scale_colour_viridis_d(end = .9) + theme_minimal(), "B1_zone_trend.png")

# ---- C. CONTINUOUS vs CATEGORICAL: does geography matter? -------------------
cat("\n== C. Zone and region differences, 2024 ==\n")
print(s24 %>% group_by(zone) %>% summarise(n = n(), median = median(u5mr), mean = round(mean(u5mr))))
# Far North (NW+NE) vs the South: Welch two-sample t-test
fn_s <- filter(s24, region3 != "North Central")
print(t.test(u5mr ~ region3, data = fn_s))
# All six zones: one-way ANOVA + non-parametric check (small groups)
print(summary(aov(u5mr ~ zone, data = s24)))
print(kruskal.test(u5mr ~ zone, data = s24))

save(ggplot(s24) + aes(reorder(zone, -u5mr, median), u5mr) +
       geom_boxplot(fill = "#bee3f8", outlier.shape = NA) + geom_jitter(width = .1, alpha = .6) +
       labs(title = "State under-5 mortality by zone, 2024",
            x = NULL, y = "Deaths per 1,000 live births") + theme_minimal(),
     "C1_zone_boxplot.png")

# ---- D. CONTINUOUS vs CONTINUOUS --------------------------------------------
cat("\n== D. Correlations across states, 2024 ==\n")
# Do states that lose more newborns also lose more children aged 1-4?
print(cor.test(s24$nmr, s24$cmr))
# Where do the deaths happen? Share of under-5 deaths in the first month
s24$newborn_share <- round(100 * s24$nmr / s24$u5mr)
print(s24 %>% group_by(region3) %>%
        summarise(newborn_share = round(mean(newborn_share)),
                  child_1_4 = round(mean(deaths_child))))
print(cor.test(s24$u5mr, s24$newborn_share))
# Did worse-off states in 2013 improve more? (beware regression to the mean)
print(cor.test(change$u5mr_2013, change$change))

save(ggplot(s24) + aes(nmr, cmr, colour = region3) + geom_point(size = 3) +
       geom_smooth(aes(group = 1), method = "lm", se = TRUE, colour = "grey40") +
       labs(title = "Newborn vs child (1-4) mortality, by state, 2024",
            x = "Neonatal deaths per 1,000", y = "Child (1-4) deaths per 1,000",
            colour = NULL) + theme_minimal(), "D1_nmr_vs_cmr.png")

# ---- E. CATEGORICAL vs CATEGORICAL ------------------------------------------
cat("\n== E. Region x burden band, 2024 ==\n")
s24$high <- ifelse(s24$u5mr >= 100, "100+ (high)", "Under 100")
tab <- table(s24$region3, s24$high); print(tab)
print(suppressWarnings(chisq.test(tab)))
print(fisher.test(tab))   # exact test - better with small cell counts

# ---- F. DATA QUALITY SUMMARY ------------------------------------------------
cat("\n== F. Quality flags ==\n")
print(state %>% filter(quality_flag != "OK") %>% select(state, year, u5mr, pct_change_prev))
