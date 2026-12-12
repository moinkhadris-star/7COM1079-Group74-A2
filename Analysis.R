library(tidyverse)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables",  recursive = TRUE, showWarnings = FALSE)

# ---- 1. Load data ----
# Read the supplied file as Latin-1 and recognise blank fields and NA markers.
reviews <- read_csv("data/McDonald_s_Reviews.csv",
                    locale = locale(encoding = "latin1"),
                    na = c("", "NA"),
                    show_col_types = FALSE,
                    progress = FALSE)

cat("Rows and columns in raw data:", dim(reviews), "\n")

# ---- 2. Check data quality and prepare the analysis sample ----
missing_counts <- reviews %>%
  summarise(across(everything(), ~ sum(is.na(.x) | str_trim(.x) == "")))
cat("\nMissing or blank fields by column (nonzero counts):\n")
print(missing_counts[, unlist(missing_counts) > 0])
cat("Exact duplicate rows:", sum(duplicated(reviews)), "\n")

# Assign each review a single inclusion or exclusion reason, in order.
reviews_checked <- reviews %>%
  mutate(
    address = str_trim(store_address),
    stars = as.integer(str_match(str_trim(rating), "^([1-5]) stars?$")[, 2]),
    state = str_match(address, ",\\s*([A-Z]{2})\\s+\\d{5}\\b")[, 2],
    eligibility = case_when(
      is.na(stars) ~ "Missing or invalid rating",
      is.na(state) ~ "State could not be identified",
      !state %in% c("FL", "TX") ~ "Other state",
      TRUE ~ "Included in Florida-Texas comparison"
    )
  )

cat("\nReview eligibility (mutually exclusive):\n")
print(count(reviews_checked, eligibility))
cat("Reviews with missing or invalid ratings:",
    sum(is.na(reviews_checked$stars)), "\n")
cat("Distinct address values among reviews with unidentified states:",
    n_distinct(reviews_checked$address[is.na(reviews_checked$state)],
               na.rm = TRUE), "\n")
cat("Unidentified-state reviews missing both coordinates:",
    sum(is.na(reviews_checked$state) & is.na(reviews_checked$latitude) &
        is.na(reviews_checked$longitude)), "\n")

fl_tx <- reviews_checked %>%
  filter(eligibility == "Included in Florida-Texas comparison") %>%
  mutate(state = factor(state, levels = c("FL", "TX"),
                        labels = c("Florida", "Texas")),
         review_type = if_else(stars <= 2, "Negative (1-2 stars)",
                               "Non-negative (3-5 stars)"),
         review_type = factor(review_type,
                              levels = c("Negative (1-2 stars)",
                                         "Non-negative (3-5 stars)")))

cat("Reviews used in analysis:", nrow(fl_tx), "\n")
cat("Stores used in analysis:", n_distinct(fl_tx$address), "\n")
cat("Sample coverage by state:\n")
print(summarise(group_by(fl_tx, state),
                stores = n_distinct(address), reviews = n()))

# Describe how much negative-review shares vary across sampled stores.
# Giving each store equal weight changes the descriptive denominator.
store_shares <- fl_tx %>%
  group_by(state, address) %>%
  summarise(negative_share = mean(stars <= 2), .groups = "drop")
store_summary <- store_shares %>%
  group_by(state) %>%
  summarise(
    lowest_pct = 100 * min(negative_share),
    highest_pct = 100 * max(negative_share),
    equal_store_mean_pct = 100 * mean(negative_share),
    .groups = "drop"
  ) %>%
  mutate(across(ends_with("_pct"), ~ round(.x, 1)))
cat("\nDescriptive negative-rating percentages across observed stores:\n")
print(store_summary)
cat("\n")

# ---- 3. Supplementary table: contingency table ----
cont_table <- table(State = fl_tx$state, `Review type` = fl_tx$review_type)

cat("Contingency table (counts):\n")
print(addmargins(cont_table))

cat("\nRow proportions (share of each state's reviews):\n")
print(round(prop.table(cont_table, margin = 1), 3))

# Save the table with totals so it can be placed in the report
cont_df <- as.data.frame.matrix(addmargins(cont_table))
rownames(cont_df)[nrow(cont_df)] <- "Total"
names(cont_df)[ncol(cont_df)] <- "Total"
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
  geom_text(aes(label = sprintf("%.1f%%\n(n = %s)", 100 * proportion,
                               format(n, big.mark = ",", trim = TRUE))),
            position = position_dodge(width = 0.8), vjust = -0.3, size = 4) +
  scale_y_continuous(limits = c(0, 1),
                     breaks = seq(0, 1, 0.2),
                     expand = expansion(mult = c(0, 0.02)),
                     labels = function(x) paste0(x * 100, "%")) +
  scale_fill_manual(values = c("Negative (1-2 stars)" = "#BC4B24",
                               "Non-negative (3-5 stars)" = "#245D82")) +
  labs(title = "McDonald's reviews by rating group in Florida and Texas",
       x = "State",
       y = "Proportion of reviews (%)",
       fill = "Rating category") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

ggsave("outputs/figures/main_plot_proportions.png", main_plot,
       width = 8, height = 4.8, dpi = 300, bg = "white")

# ---- 5. Statistical test ----
# Compare the two rating groups across states using the 2x2 contingency table.
# Expected counts exceed 5 in this dataset. The test also assumes independent
# reviews, but reviews from the same store may be related.
chi_result <- chisq.test(cont_table, correct = TRUE)

cat("\nExpected counts:\n")
print(round(chi_result$expected, 1))

cat("\nChi-square test of independence:\n")
print(chi_result)

# Two-proportion test gives the same p-value and a confidence interval
# for the difference in proportions (Florida - Texas)
neg_counts <- cont_table[, "Negative (1-2 stars)"]
totals     <- rowSums(cont_table)
prop_result <- prop.test(neg_counts, totals, conf.level = 0.95, correct = TRUE)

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
