############################################################
# final_analysis.R  -  Medicaid-style claims analysis
############################################################

# Run this ONCE if you haven't already:
# install.packages(c("tidyverse", "lubridate", "scales"))

library(tidyverse)
library(lubridate)
library(scales)

set.seed(123)

# ---- 1. Generate synthetic Medicaid claims data ----

n_claims <- 5000L

patient_ids <- str_c(
  "P",
  str_pad(sample(1:1500, n_claims, replace = TRUE), 4, pad = "0")
)

states <- c("AZ", "CA", "NM", "UT", "CO", "NV")

icd10_codes <- c(
  "F84.0",  # Childhood autism
  "F84.5",  # Asperger's
  "F84.9",  # PDD, unspecified
  "F90.0",  # ADHD
  "F32.0",  # Mild depression
  "F41.1",  # Generalised anxiety
  "R62.5"   # Developmental delay
)

cpt_codes <- c(
  "97151", "97153", "97155",
  "99213", "90834", "96112"
)

service_dates <- sample(
  seq(ymd("2022-01-01"), ymd("2024-12-31"), by = "day"),
  n_claims,
  replace = TRUE
)

claims <- tibble(
  claim_id = str_c("C", str_pad(1:n_claims, 6, pad = "0")),
  patient_id = patient_ids,
  state = sample(
    states, n_claims, replace = TRUE,
    prob = c(0.4, 0.15, 0.1, 0.1, 0.1, 0.15)
  ),
  service_date = service_dates,
  icd10_code = sample(
    icd10_codes, n_claims, replace = TRUE,
    prob = c(0.25, 0.15, 0.15, 0.2, 0.1, 0.1, 0.05)
  ),
  cpt_code = sample(cpt_codes, n_claims, replace = TRUE),
  paid_amount = round(rlnorm(n_claims, meanlog = 4.5, sdlog = 0.6), 2)
) |>
  arrange(service_date) |>
  mutate(
    autism_related = icd10_code %in% c("F84.0", "F84.5", "F84.9"),
    year = year(service_date),
    month = floor_date(service_date, unit = "month")
  )

# Save data for later if needed
if (!dir.exists("data")) {
  dir.create("data")
}
write_csv(claims, "data/synthetic_medicaid_claims.csv")

# ---- 2. Cleaning & summaries ----

claims_clean <- claims |>
  filter(!is.na(paid_amount), paid_amount > 0)

overall_summary <- claims_clean |>
  summarise(
    n_claims = n(),
    n_patients = n_distinct(patient_id),
    total_spent = sum(paid_amount),
    avg_paid_per_claim = mean(paid_amount),
    median_paid_per_claim = median(paid_amount)
  )

cat("\n=== Overall summary ===\n")
print(overall_summary)

state_summary <- claims_clean |>
  group_by(state) |>
  summarise(
    n_claims = n(),
    n_patients = n_distinct(patient_id),
    total_spent = sum(paid_amount),
    avg_paid = mean(paid_amount),
    autism_claim_share = mean(autism_related),
    .groups = "drop"
  ) |>
  arrange(desc(total_spent))

cat("\n=== Summary by state ===\n")
print(state_summary)

icd_summary <- claims_clean |>
  group_by(icd10_code) |>
  summarise(
    n_claims = n(),
    total_spent = sum(paid_amount),
    avg_paid = mean(paid_amount),
    .groups = "drop"
  ) |>
  arrange(desc(n_claims))

cat("\n=== ICD-10 summary ===\n")
print(icd_summary)

monthly_trends <- claims_clean |>
  group_by(month, state) |>
  summarise(
    n_claims = n(),
    total_spent = sum(paid_amount),
    autism_claim_share = mean(autism_related),
    .groups = "drop"
  )

autism_summary <- claims_clean |>
  summarise(
    autism_spent = sum(paid_amount[autism_related]),
    non_autism_spent = sum(paid_amount[!autism_related])
  ) |>
  pivot_longer(
    everything(),
    names_to = "category",
    values_to = "total_spent"
  ) |>
  mutate(category = recode(
    category,
    autism_spent = "Autism-related claims",
    non_autism_spent = "Other claims"
  ))

# ---- 3. PLOTS (each printed directly) ----

# Plot 1: Monthly spending by state
print(
  monthly_trends |>
    ggplot(aes(x = month, y = total_spent, colour = state)) +
    geom_line(linewidth = 0.8, alpha = 0.8) +
    scale_y_continuous(labels = dollar_format()) +
    labs(
      title = "Monthly Medicaid Spending (Synthetic Data)",
      x = "Month",
      y = "Total paid amount (USD)",
      colour = "State"
    ) +
    theme_minimal()
)

# Plot 2: Top 10 ICD-10 codes by number of claims
print(
  icd_summary |>
    slice_max(n_claims, n = 10) |>
    ggplot(aes(x = reorder(icd10_code, n_claims), y = n_claims)) +
    geom_col(fill = "#3182bd") +
    coord_flip() +
    labs(
      title = "Top 10 ICD-10 Codes by Number of Claims",
      x = "ICD-10 code",
      y = "Number of claims"
    ) +
    theme_minimal()
)

# Plot 3: Autism vs non-autism spending
print(
  autism_summary |>
    ggplot(aes(x = category, y = total_spent, fill = category)) +
    geom_col(show.legend = FALSE) +
    scale_y_continuous(labels = dollar_format()) +
    labs(
      title = "Spending on Autism vs Other Claims",
      x = NULL,
      y = "Total paid amount (USD)"
    ) +
    theme_minimal()
)

