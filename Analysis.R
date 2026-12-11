library(tidyverse)


dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables",  recursive = TRUE, showWarnings = FALSE)

# ---- 1. Load data ----
# The file is not UTF-8, so read it as latin1 to avoid encoding errors
reviews <- read_csv("data/McDonald_s_Reviews.csv",
                    locale = locale(encoding = "latin1"),
                    show_col_types = FALSE,
                    progress = FALSE)

cat("Rows and columns in raw data:", dim(reviews), "\n")

# ---- 2. Clean and prepare data ----
# - convert "1 star" / "5 stars" to a number
# - extract the two-letter state code from the store address
# - group ratings into Negative (1-2 stars) and Non-negative (3-5 stars)
reviews_clean <- reviews %>%
  mutate(
    stars = as.integer(str_extract(rating, "\\d")),
    state = str_match(store_address, ",\\s*([A-Z]{2})\\s+\\d{5}")[, 2],
    review_type = if_else(stars <= 2, "Negative (1-2 stars)",
                          "Non-negative (3-5 stars)")
  ) %>%
  filter(!is.na(stars))

cat("Reviews with no state in address (excluded):",
    sum(is.na(reviews_clean$state)), "\n")

# Keep only the two states in the research question
fl_tx <- reviews_clean %>%
  filter(state %in% c("FL", "TX")) %>%
  mutate(state = factor(state, levels = c("FL", "TX"),
                        labels = c("Florida", "Texas")),
         review_type = factor(review_type,
                              levels = c("Negative (1-2 stars)",
                                         "Non-negative (3-5 stars)")))

cat("Reviews used in analysis:", nrow(fl_tx), "\n")
cat("Stores used in analysis:", n_distinct(fl_tx$store_address), "\n\n")

# ---- 3. Supplementary table: contingency table ----
cont_table <- table(State = fl_tx$state, `Review type` = fl_tx$review_type)

cat("Contingency table (counts):\n")
print(addmargins(cont_table))

cat("\nRow proportions (share of each state's reviews):\n")
print(round(prop.table(cont_table, margin = 1), 3))

# Save the table with totals so it can be placed in the report
cont_df <- as.data.frame.matrix(addmargins(cont_table))
cont_df <- cbind(State = rownames(cont_df), cont_df)
write_csv(cont_df, "outputs/tables/contingency_table.csv")

# ---- 4. Main plot: proportion of negative vs non-negative reviews ----
plot_data <- fl_tx %>%
  count(state, review_type) %>%
  group_by(state) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup()

main_plot <- ggplot(plot_data,
                    aes(x = state, y = proportion, fill = review_type)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(proportion * 100, 1), "%\n(n = ", n, ")")),
            position = position_dodge(width = 0.8), vjust = -0.3, size = 3.5) +
  scale_y_continuous(limits = c(0, 0.8),
                     breaks = seq(0, 0.8, 0.1),
                     labels = function(x) paste0(x * 100, "%")) +
  scale_fill_manual(values = c("Negative (1-2 stars)" = "#c0392b",
                               "Non-negative (3-5 stars)" = "#2e86c1")) +
  labs(title = "McDonald's reviews by rating group in Florida and Texas",
       x = "State",
       y = "Proportion of reviews (%)",
       fill = "Review type") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave("outputs/figures/main_plot_proportions.png", main_plot,
       width = 8, height = 6, dpi = 300)

# ---- 5. Statistical test ----
# Compare the two rating groups across states using the 2x2 contingency table.
# Expected counts exceed 5 in this dataset. The test also assumes independent
# reviews, but reviews from the same store may be related.
chi_result <- chisq.test(cont_table)

cat("\nExpected counts:\n")
print(round(chi_result$expected, 1))

cat("\nChi-square test of independence:\n")
print(chi_result)

# Two-proportion test gives the same p-value and a confidence interval
# for the difference in proportions (Florida - Texas)
neg_counts <- cont_table[, "Negative (1-2 stars)"]
totals     <- rowSums(cont_table)
prop_result <- prop.test(neg_counts, totals)

cat("Two-sample test for equality of proportions:\n")
print(prop_result)

difference <- unname(prop_result$estimate[1] - prop_result$estimate[2])
cat(sprintf("Florida minus Texas negative review share: %.1f percentage points.\n",
            100 * difference))

# ---- 6. Decision ----
alpha <- 0.05
if (chi_result$p.value < alpha) {
  cat("Decision: p-value < 0.05, so H0 is rejected.\n")
} else {
  cat("Decision: p-value >= 0.05, so H0 is not rejected.\n")
}
