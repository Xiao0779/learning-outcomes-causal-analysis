# ============================================================
# 03_visualization.R
# Publication-quality figures
# ============================================================

library(tidyverse)
library(lme4)
library(lmerTest)
library(broom.mixed)

students <- read_csv("data/students_clean.csv")

model_re <- lmer(
  math_score ~ study_time + help_seeking + ses + prior_score + school_type
             + (1 | school_id),
  data = students,
  REML = TRUE
)

theme_clean <- theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(color = "#555555", size = 10),
    axis.title    = element_text(size = 10),
    panel.grid.minor = element_blank(),
    plot.caption  = element_text(color = "#888888", size = 8)
  )

# ============================================================
# Figure 1: Study time vs math score by help-seeking behavior
# ============================================================
p1 <- students %>%
  mutate(help_seeking = factor(help_seeking,
    labels = c("Does not seek help", "Seeks help"))) %>%
  ggplot(aes(x = study_time, y = math_score, color = help_seeking)) +
  geom_point(alpha = 0.25, size = 1.2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1.2) +
  scale_color_manual(values = c("#E07B54", "#4A90D9")) +
  labs(
    title    = "Study Time and Help-Seeking Predict Math Achievement",
    subtitle = "Each point = one student; lines = OLS fit with 95% CI",
    x        = "Weekly Study Time Outside School (hours)",
    y        = "Math Score (PISA scale)",
    color    = NULL,
    caption  = "Data: PISA-style simulated dataset (N = 1,500 students, 50 schools)"
  ) +
  theme_clean +
  theme(legend.position = "top")

ggsave("output/figures/fig1_study_time_helpseeking.png",
       p1, width = 8, height = 5, dpi = 150)
cat("Saved: fig1_study_time_helpseeking.png\n")

# ============================================================
# Figure 2: Fixed effects coefficient plot
# ============================================================
fe_tidy <- tidy(model_re, effects = "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(term = recode(term,
    study_time        = "Study Time (hrs/week)",
    help_seeking      = "Help-Seeking Behavior",
    ses               = "Socioeconomic Status",
    prior_score       = "Prior Test Score",
    school_typepublic = "School Type (Public)"
  ),
  significant = p.value < 0.05)

p2 <- fe_tidy %>%
  ggplot(aes(x = estimate, y = reorder(term, estimate),
             color = significant)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#AAAAAA") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.25, linewidth = 0.8) +
  geom_point(size = 3) +
  scale_color_manual(values = c("TRUE" = "#2E86AB", "FALSE" = "#CCCCCC"),
                     labels = c("TRUE" = "p < .05", "FALSE" = "p ≥ .05")) +
  labs(
    title    = "Mixed-Effects Model: Fixed Effect Estimates",
    subtitle = "Random intercepts by school (ICC reported in text)",
    x        = "Coefficient Estimate (math score points)",
    y        = NULL,
    color    = NULL,
    caption  = "Model: lmer(math_score ~ . + (1 | school_id))"
  ) +
  theme_clean +
  theme(legend.position = "top")

ggsave("output/figures/fig2_fixed_effects.png",
       p2, width = 7, height = 4.5, dpi = 150)
cat("Saved: fig2_fixed_effects.png\n")

# ============================================================
# Figure 3: School-level random effects (caterpillar plot)
# ============================================================
re_df <- ranef(model_re)$school_id %>%
  rownames_to_column("school_id") %>%
  rename(intercept = `(Intercept)`) %>%
  mutate(school_id = as.integer(school_id)) %>%
  arrange(intercept) %>%
  mutate(rank = row_number())

p3 <- re_df %>%
  ggplot(aes(x = rank, y = intercept,
             color = intercept > 0)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#AAAAAA") +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("FALSE" = "#E07B54", "TRUE" = "#4A90D9"),
                     guide = "none") +
  labs(
    title    = "School-Level Random Effects (Caterpillar Plot)",
    subtitle = "Each point = one school; deviation from grand mean math score",
    x        = "School Rank",
    y        = "Random Intercept (score points above/below mean)",
    caption  = "Schools vary substantially — confirms need for multilevel model"
  ) +
  theme_clean

ggsave("output/figures/fig3_random_effects.png",
       p3, width = 7, height = 4.5, dpi = 150)
cat("Saved: fig3_random_effects.png\n")

cat("\nAll figures saved to output/figures/\n")
