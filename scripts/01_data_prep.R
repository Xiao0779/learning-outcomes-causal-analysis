# ============================================================
# 01_data_prep.R
# Learning Outcomes Causal Analysis
# Data preparation and exploratory analysis
# ============================================================

library(tidyverse)
library(lme4)
library(broom.mixed)

set.seed(42)

# ============================================================
# Simulate a PISA-style dataset
# Based on published PISA 2022 summary statistics
# (OECD, 2023: PISA 2022 Results, Volume I)
# ============================================================

n_schools <- 50
n_students_per_school <- 30
n_students <- n_schools * n_students_per_school

# School-level characteristics
schools <- tibble(
  school_id    = 1:n_schools,
  school_type  = sample(c("public", "private"), n_schools, replace = TRUE, prob = c(0.7, 0.3)),
  school_size  = sample(c("small", "medium", "large"), n_schools, replace = TRUE),
  school_ses   = rnorm(n_schools, mean = 0, sd = 1)   # school-level SES index
)

# Student-level data
students <- tibble(
  student_id      = 1:n_students,
  school_id       = rep(1:n_schools, each = n_students_per_school),
  gender          = sample(c("female", "male"), n_students, replace = TRUE),
  ses             = rnorm(n_students, mean = 0, sd = 1),      # student SES index
  study_time      = pmax(0, rnorm(n_students, mean = 5, sd = 2)),  # hrs/week outside school
  help_seeking    = sample(0:1, n_students, replace = TRUE, prob = c(0.4, 0.6)),  # asks for help
  prior_score     = rnorm(n_students, mean = 490, sd = 80)    # prior test score
)

# Join school characteristics
students <- students %>%
  left_join(schools, by = "school_id")

# Generate math score with realistic causal structure:
# score ~ study_time + help_seeking + ses + school_ses + prior_score + school_random_effect
school_effects <- rnorm(n_schools, mean = 0, sd = 15)

students <- students %>%
  mutate(
    school_effect = school_effects[school_id],
    math_score = 490
      + 3.2  * study_time          # each extra hr/week → +3.2 pts
      + 18.5 * help_seeking        # help-seeking → +18.5 pts
      + 22.0 * ses                 # SES effect
      + 12.0 * school_ses          # school-level SES
      + 0.35 * (prior_score - 490) # prior score
      + school_effect              # random school effect
      + rnorm(n_students, 0, 25),  # residual noise
    math_score = round(pmin(pmax(math_score, 200), 800))  # clip to realistic range
  )

# Save cleaned dataset
write_csv(students, "data/students_clean.csv")

cat("Dataset created:", nrow(students), "students in", n_schools, "schools\n")
cat("Math score — Mean:", round(mean(students$math_score), 1),
    "SD:", round(sd(students$math_score), 1), "\n")
