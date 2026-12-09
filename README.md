# Team-Research-Development-Project

## Hi everyone, I have done the initial presentation of our dataset and the lecturer has okayed it. So let's get to work. I intend doing the visualization and be ready to do the presentation next wee too. But if anyone else wants to, please carry on. I already shared the Research question slide on our Whatsapp group.

## Nice work, we now have a sound RQ to work on, hope we succeed to book a slot for visualisation presentation demo next week.



## Hi guys,just a reminder we have only one week left to submit our project hope we will be meeting on Wednesday to discuss our progress. 



# VISUALISATION:

## Hi guys, I have run Rscript for the visualisation, take out time and check if it meets all the standards mentioned in the briefing. I also created a contingency table of loan status by previous loan default history, I will show you guys tomorrow after class.

```r 
library(tidyverse)
loans <- read_csv("dataset/loan_data.csv", show_col_types = FALSE) %>%
  mutate(
    default_history = factor(previous_loan_defaults_on_file,
                             levels = c("No", "Yes"),
                             labels = c("No previous default",
                                        "Previous default on file")),
    status = factor(loan_status,
                    levels = c(1, 0),
                    labels = c("Approved", "Rejected"))
  )

#Figure 1: normalised (100%) stacked bar chart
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

print(fig1)
ggsave("fig1_status_by_default.png", fig1, width = 7, height = 4.6, dpi = 200)

#Figure 2: approval rate by credit score band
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

print(fig2)
ggsave("fig2_approval_by_score_band.png", fig2, width = 7, height = 4.4, dpi = 200)

# Good Caleb, I've written some codes too. I'll compare with yours when we meet today. Do you have image of your contingency table?
```


