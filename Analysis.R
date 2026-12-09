# =============================================================================
# 7COM1079 Team Research and Development Project
# Research question: Is there a difference in mean field goal percentage (FG%)
#                    between NBA centres and guards in the 2022-23 season?
# RQ type:           Difference in means between two groups
# Test:              Welch two-sample t-test (two-sided, alpha = 0.05)
# Packages:          tidyverse and base R only
# Run with:          Rscript Analysis.R > Rscript.log 2>&1
# =============================================================================

library(tidyverse)

# ---- 1. Load the data -------------------------------------------------------
nba_raw <- read_csv("nba_data_processed.csv", show_col_types = FALSE)

# ---- 2. Clean the data ------------------------------------------------------
# Drop fully blank rows (rows with no player name).
nba <- nba_raw %>% filter(!is.na(Player))

# Players traded mid-season appear once per team plus a season-total row
# (Tm == "TOT"). Keep only the season-total row for those players so that each
# player is counted once.
traded_players <- nba %>% filter(Tm == "TOT") %>% pull(Player)
nba <- nba %>% filter(!(Player %in% traded_players & Tm != "TOT"))

# Define the two groups: centres (C) versus guards (PG and SG).
# Players listed with dual positions (e.g. "PG-SG") are excluded so that
# group membership is unambiguous.
# Inclusion threshold: at least 20 games and 2 field goal attempts per game,
# which removes players whose FG% rests on very few shots.
fg_data <- nba %>%
  filter(Pos %in% c("C", "PG", "SG"), G >= 20, FGA >= 2, !is.na(`FG%`)) %>%
  mutate(Group = factor(if_else(Pos == "C", "Centre", "Guard"),
                        levels = c("Centre", "Guard")),
         FG_pct = `FG%` * 100)

cat("Players after cleaning (all positions):", n_distinct(nba$Player), "\n")
cat("Players in the analysis sample:", nrow(fg_data), "\n\n")

# ---- 3. Descriptive statistics ----------------------------------------------
summary_table <- fg_data %>%
  group_by(Group) %>%
  summarise(n      = n(),
            mean   = mean(FG_pct),
            sd     = sd(FG_pct),
            median = median(FG_pct),
            min    = min(FG_pct),
            max    = max(FG_pct),
            .groups = "drop")
cat("Descriptive statistics of FG% (%) by group:\n")
print(summary_table)
cat("\n")
write_csv(summary_table, "summary_table.csv")

# ---- 4. Visualisation -------------------------------------------------------
# Main plot: boxplot of FG% by group, with individual players overlaid
# and group means marked by a diamond.
box_plot <- ggplot(fg_data, aes(x = Group, y = FG_pct, fill = Group)) +
  geom_boxplot(width = 0.5, alpha = 0.6, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.45, size = 1.6, colour = "grey25") +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5,
               fill = "white", colour = "black") +
  scale_fill_manual(values = c(Centre = "#1f77b4", Guard = "#ff7f0e")) +
  labs(title = "Field goal percentage of NBA centres and guards, 2022-23",
       subtitle = "Players with at least 20 games and 2 FGA per game; diamond = group mean",
       x = "Player position group",
       y = "Field goal percentage (%)",
       fill = "Position group") +
  theme_minimal(base_size = 12)
ggsave("boxplot_fg_by_position.png", box_plot, width = 7, height = 5, dpi = 300)

# Supplementary plot: histogram of FG% for each group with a fitted normal
# curve, used to check the approximate normality assumed by the t-test.
binwidth <- 2.5
normal_curves <- fg_data %>%
  group_by(Group) %>%
  summarise(m = mean(FG_pct), s = sd(FG_pct), n = n(), .groups = "drop") %>%
  mutate(x = map2(m, s, ~ seq(25, 85, length.out = 300))) %>%
  unnest(x) %>%
  mutate(y = dnorm(x, m, s) * n * binwidth)

hist_plot <- ggplot(fg_data, aes(x = FG_pct, fill = Group)) +
  geom_histogram(binwidth = binwidth, boundary = 0, colour = "white", alpha = 0.8) +
  geom_line(data = normal_curves, aes(x = x, y = y), colour = "black",
            linewidth = 0.8, inherit.aes = FALSE) +
  facet_wrap(~ Group, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(Centre = "#1f77b4", Guard = "#ff7f0e")) +
  labs(title = "Distribution of field goal percentage by position group, 2022-23",
       subtitle = "Black line = normal curve with the group's mean and standard deviation",
       x = "Field goal percentage (%)",
       y = "Number of players",
       fill = "Position group") +
  theme_minimal(base_size = 12)
ggsave("histogram_fg_by_position.png", hist_plot, width = 7, height = 6, dpi = 300)

# ---- 5. Assumption checks ---------------------------------------------------
# Shapiro-Wilk test of normality for each group (base R).
cat("Shapiro-Wilk normality test, Centres:\n")
print(shapiro.test(fg_data$FG_pct[fg_data$Group == "Centre"]))
cat("Shapiro-Wilk normality test, Guards:\n")
print(shapiro.test(fg_data$FG_pct[fg_data$Group == "Guard"]))

# The group variances differ, so Welch's t-test (no equal-variance
# assumption) is used rather than the pooled-variance t-test.
cat("Ratio of variances (Centre / Guard):",
    round(var(fg_data$FG_pct[fg_data$Group == "Centre"]) /
          var(fg_data$FG_pct[fg_data$Group == "Guard"]), 3), "\n\n")

# ---- 6. Hypothesis test -----------------------------------------------------
# H0: mean FG% of centres = mean FG% of guards
# H1: mean FG% of centres != mean FG% of guards
t_result <- t.test(FG_pct ~ Group, data = fg_data,
                   alternative = "two.sided", var.equal = FALSE)
cat("Welch two-sample t-test of FG% by position group:\n")
print(t_result)

cat("Difference in means (Centre - Guard):",
    round(diff(rev(t_result$estimate)), 2), "percentage points\n")

# Effect size: Cohen's d using the pooled standard deviation (base R).
n_c  <- summary_table$n[summary_table$Group == "Centre"]
n_g  <- summary_table$n[summary_table$Group == "Guard"]
sd_c <- summary_table$sd[summary_table$Group == "Centre"]
sd_g <- summary_table$sd[summary_table$Group == "Guard"]
pooled_sd <- sqrt(((n_c - 1) * sd_c^2 + (n_g - 1) * sd_g^2) / (n_c + n_g - 2))
cohens_d  <- diff(rev(t_result$estimate)) / pooled_sd
cat("Cohen's d:", round(cohens_d, 2), "\n\n")

if (t_result$p.value < 0.05) {
  cat("Decision: p-value < 0.05, so the null hypothesis is rejected.\n")
} else {
  cat("Decision: p-value >= 0.05, so the null hypothesis is not rejected.\n")
}
