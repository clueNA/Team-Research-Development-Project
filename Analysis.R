# 7COM1079 Team Research and Development Project 
# Group: 25
# Dataset: DS003 - loan_data.csv (45,000 loan applications)
# RQ: Is there a difference in the proportions of approved and rejected loans
#     between applicants with a previous loan default on file and applicants
#     with no previous default?
# _____________________________________________________________________________

library(tidyverse)

loans <- read_csv("loan_data.csv", show_col_types = FALSE)

# Data quality checks: missing values and duplicate rows
cat("Missing values:", sum(is.na(loans)), "\n")
cat("Duplicate rows:", sum(duplicated(loans)), "\n")

# Recoded the two nominal variables as labelled factors
loans <- loans %>%
  mutate(
    default_history = factor(previous_loan_defaults_on_file,
                             levels = c("No", "Yes"),
                             labels = c("No previous default",
                                        "Previous default on file")),
    status = factor(loan_status,
                    levels = c(1, 0),
                    labels = c("Approved", "Rejected"))
  )

# 1. Contingency table
cont_table <- table(Default_history = loans$default_history,
                    Loan_status     = loans$status)
print(addmargins(cont_table))

# Row percentages: proportion approved / rejected within each group
print(round(prop.table(cont_table, margin = 1) * 100, 2))

# 2. Visualization: 100% stacked bar chart 
plot_data <- loans %>%
  count(default_history, status) %>%
  group_by(default_history) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

fig1 <- ggplot(plot_data, aes(x = default_history, y = pct, fill = status)) +
  geom_col(width = 0.55, colour = "white") +
  geom_text(data = filter(plot_data, n > 0),
            aes(label = paste0(round(pct, 1), "%\n(n = ",
                               format(n, big.mark = ","), ")")),
            position = position_stack(vjust = 0.5),
            colour = "white", fontface = "bold", size = 3.3) +
  scale_fill_manual(values = c("Approved" = "#1b9e77",
                               "Rejected" = "#c62828")) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 20)) +
  labs(title = "Figure 1. Loan approval status by previous loan default history",
       x = "Previous loan default on file",
       y = "Percentage of loan applications (%)",
       fill = "Loan status") +
  theme_minimal()
ggsave("fig1_status_by_default.png", fig1, width = 7, height = 4.6, dpi = 200)

# 3. Additional plot: approval rate by credit score band 
band_data <- loans %>%
  mutate(score_band = cut(credit_score,
                          breaks = c(-Inf, 580, 670, 740, Inf),
                          labels = c("Below 580", "580-669",
                                     "670-739", "740 and above"),
                          right = FALSE)) %>%
  group_by(score_band, default_history) %>%
  summarise(approval_rate = mean(loan_status) * 100, n = n(),
            .groups = "drop")

fig2 <- ggplot(band_data, aes(x = score_band, y = approval_rate,
                              fill = default_history)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = paste0(round(approval_rate, 1), "%")),
            position = position_dodge(width = 0.75), vjust = -0.4, size = 3) +
  scale_fill_manual(values = c("No previous default" = "#1b9e77",
                               "Previous default on file" = "#c62828")) +
  scale_y_continuous(limits = c(0, 80)) +
  labs(title = "Figure 2. Approval rate by credit score band and default history",
       x = "Credit score band (points)",
       y = "Loans approved (%)",
       fill = "Default history") +
  theme_minimal()
ggsave("fig2_approval_by_score_band.png", fig2, width = 7, height = 4.4, dpi = 200)

# 4. Hypothesis test
# Expected cell counts must all be >= 5 for the chi-square approximation
chi_res <- chisq.test(cont_table, correct = TRUE)
print(chi_res$expected)
print(chi_res)

# Equivalent two-proportion test of approval rates (same statistic, plus a
# 95% confidence interval for the difference in proportions)
approved <- cont_table[, "Approved"]
totals   <- rowSums(cont_table)
print(prop.test(x = approved, n = totals, correct = TRUE))

# Effect size: Cramer's V for a 2x2 table
cramers_v <- sqrt(unname(chi_res$statistic) / sum(cont_table))
cat("Cramer's V:", round(cramers_v, 3), "\n")

# Decision at alpha = 0.05
if (chi_res$p.value < 0.05) {
  cat("Reject H0: approval proportions differ by default history.\n")
} else {
  cat("Do not reject H0.\n")
}
