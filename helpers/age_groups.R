classify_age_groups <- function(age) {
  missing_age <- is.na(age) | age <= 0
  tibble(age = age) |>
    mutate(
      age_group = case_when(
        missing_age ~ 98,
        age < 25 ~ 1,
        age < 30 ~ 2,
        age < 35 ~ 3,
        age < 40 ~ 4,
        TRUE ~ 5
      ),
      age_group2 = case_when(
        missing_age ~ 98,
        age < 30 ~ 1,
        age < 40 ~ 2,
        TRUE ~ 3
      ),
      age_group = factor(
        age_group, levels = c(1:5, 98),
        labels = c("<25", "25-29", "30-34", "35-39", "40+", "Missing")
      ),
      age_group2 = factor(
        age_group2, levels = c(1:3, 98),
        labels = c("<30", "30-39", "40+", "Missing")
      )
    ) |>
    select(age_group, age_group2)
}
