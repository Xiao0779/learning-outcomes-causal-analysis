# ============================================================
# 02_analysis.R
# Mixed-effects models: causal inference on learning outcomes
# ============================================================

library(tidyverse)
library(lme4)
library(lmerTest)
library(broom.mixed)

students <- read_csv("data/students_clean.csv")

# ============================================================
# Model 1: Baseline OLS (ignores school clustering)
# ============================================================
model_ols <- lm(
  math_score ~ study_time + help_seeking + ses + prior_score + school_type,
  data = students
)

# ============================================================
# Model 2: Random-intercept mixed-effects model
# Accounts for non-independence within schools
# ============================================================
model_re <- lmer(
  math_score ~ study_time + help_seeking + ses + prior_score + school_type
             + (1 | school_id),
  data = students,
  REML = TRUE
)

# ============================================================
# Model 3: Random-slopes model
# Study time effect allowed to vary by school
# ============================================================
model_rs <- lmer(
  math_score ~ study_time + help_seeking + ses + prior_score + school_type
             + (1 + study_time | school_id),
  data = students,
  REML = TRUE,
  control = lmerControl(optimizer = "bobyqa")
)

# ============================================================
# Model comparison
# ============================================================
cat("\n=== Model Comparison (AIC) ===\n")
cat("OLS:             AIC =", round(AIC(model_ols), 1), "\n")
cat("Random intercept: AIC =", round(AIC(model_re), 1), "\n")
cat("Random slopes:   AIC =", round(AIC(model_rs), 1), "\n")

# Intraclass Correlation Coefficient
icc_val <- as.data.frame(VarCorr(model_re))
total_var <- sum(icc_val$vcov)
icc <- icc_val$vcov[1] / total_var
cat("\nICC =", round(icc, 3),
    "— school clustering explains", round(icc * 100, 1), "% of variance\n")

# ============================================================
# Fixed effects summary
# ============================================================
cat("\n=== Fixed Effects (Random-Intercept Model) ===\n")
print(summary(model_re)$coefficients)

# Tidy output for plotting
fe_tidy <- tidy(model_re, effects = "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(term = recode(term,
    study_time       = "Study Time (hrs/week)",
    help_seeking     = "Help-Seeking Behavior",
    ses              = "Socioeconomic Status",
    prior_score      = "Prior Test Score",
    school_typepublic = "School Type (Public)"
  ))

write_csv(fe_tidy, "output/tables/fixed_effects.csv")
cat("\nFixed effects saved to output/tables/fixed_effects.csv\n")
