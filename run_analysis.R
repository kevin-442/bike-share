source("bike_functions.R")

# settings
data_path <- "data/sample_bike.csv"
fleet_size <- 100
n_days <- 200
seed <- 1560

dir.create("results", showWarnings = FALSE)
set.seed(seed)

bikes <- read_csv(data_path, col_types = cols(.default = col_character())) %>%
  select(-1)

results <- simulate_requests(bikes, fleet_size, n_days)
write_csv(results, "results/daily_results.csv")

# mean and 95% CI for each placement
summary_table <- results %>%
  group_by(placement) %>%
  summarise(
    mean_requests = mean(total_requests),
    mean_served = mean(served),
    served_low = t.test(served)$conf.int[1],
    served_high = t.test(served)$conf.int[2],
    mean_unserved = mean(unhappy_customers),
    pct_served = 100 * mean(served / total_requests),
    .groups = "drop"
  )

# paired difference, since both placements use the same requests each day
paired <- results %>%
  select(day, placement, served) %>%
  pivot_wider(names_from = placement, values_from = served) %>%
  mutate(diff = optimal - equal)

diff_test <- t.test(paired$diff)

write_csv(summary_table, "results/summary_table.csv")
capture.output(diff_test, file = "results/paired_ttest.txt")
print(summary_table)
print(diff_test)

p <- ggplot(results, aes(placement, served, fill = placement)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Requests served per simulated day",
       x = "Placement", y = "Requests served")

ggsave("results/served_by_placement.png", p, width = 6, height = 4)