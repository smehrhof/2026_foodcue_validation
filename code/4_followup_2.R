##########################################################################
#################------------ FOLLOWUP STUDY ------------#################
##########################################################################

### In this script: 
# (0) Set up
# (1) Wanting and liking analysis
# (2) Realism analysis
# (3) AI detection analysis
# (4) Hunger sensitivity analysis
# (5) Realism and appetitive ratings

### (0) Set up -----------------------------------------------

# Load package
librarian::shelf(tidyverse, readxl, lme4, lmerTest, emmeans)

# source data
data <- readRDS("data/4_followup_2/dat.RDS") 

# Check number of images per participant
data %>% count(participant_id) %>% print(n = Inf)

# Demographics
demographics <- data %>%
  distinct(participant_id, age, gender)

# Descriptives
demographics %>%
  summarise(
    n = n(),
    mean_age = mean(age),
    sd_age = sd(age),
    age_range = paste(min(age), max(age), sep = "–")
  )

demographics %>% count(gender)

### (1) Wanting and liking analysis -----------------------------------------------

m_liking <- lmer(liking ~ image_source +
                   (1 | participant_id) + (1 | pair_id),
                 data = data)

# Wanting
m_wanting <- lmer(wanting ~ image_source +
                    (1 | participant_id) + (1 | pair_id),
                  data = data)

summary(m_liking)
summary(m_wanting)

# 95% confidence intervals for image source effects
confint(m_liking, parm = "image_sourcereal", method = "Wald")
confint(m_wanting, parm = "image_sourcereal", method = "Wald")

# plot

plot_data <- imap_dfr(
  list(Liking = m_liking, Wanting = m_wanting),
  function(m, name) {
    ci <- confint(m, parm = "image_sourcereal", method = "Wald")
    tibble(
      outcome = name,
      estimate = fixef(m)["image_sourcereal"],
      lower = ci[1],
      upper = ci[2]
    )
  }
)

ggplot(plot_data, aes(y = outcome)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_segment(aes(x = lower, xend = upper, yend = outcome),
               linewidth = 1) +
  geom_point(aes(x = estimate), size = 3) +
  labs(
    x = "Difference in rating (real − AI; 95% CI)",
    y = NULL
  ) +
  theme_classic(base_size = 13)


### (2) Realism analysis -----------------------------------------------

m_realism <- lmer(
  realism ~ image_source + (1 | participant_id) + (1 | pair_id),
  data = data
)

summary(m_realism)

# 95% confidence interval
confint(m_realism, parm = "image_sourcereal", method = "Wald")

library(emmeans)

realism_means <- as.data.frame(
  emmeans(m_realism, ~ image_source)
)

ggplot(realism_means, aes(x = image_source, y = emmean)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.1) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    x = "Image source",
    y = "Perceived realism (0–100)"
  ) +
  theme_classic(base_size = 13)

### (3) AI detection analysis -----------------------------------------------

m_origin <- lmer(
  origin ~ image_source + (1 | participant_id) + (1 | pair_id),
  data = data
)

summary(m_origin)

# 95% confidence interval
confint(m_origin, parm = "image_sourcereal", method = "Wald")

library(emmeans)

origin_means <- as.data.frame(
  emmeans(m_origin, ~ image_source)
)

ggplot(origin_means, aes(x = image_source, y = emmean)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.1) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    x = "Image source",
    y = "Perceived AI generation (0–100)"
  ) +
  theme_classic(base_size = 13)

### (4) Hunger sensitivity analysis -----------------------------------------------

# Hunger scaled per 10 points
data$hunger10 <- data$hunger / 10

# Models 
m_liking_h <- lmer(
  liking ~ hunger10 * image_source +
    (1 | participant_id) + (1 | pair_id),
  data = data
)

m_wanting_h <- lmer(
  wanting ~ hunger10 * image_source +
    (1 | participant_id) + (1 | pair_id),
  data = data
)

summary(m_liking_h)
summary(m_wanting_h)

### (5) Realism and appetitive ratings ----------------------------------

# differences in perceived realism between matched AI-generated and real food images were associated with differences in appetitive rating?
paired_data <- data %>%
  select(participant_id, pair_id, image_source,
         liking, wanting, realism) %>%
  pivot_wider(
    names_from = image_source,
    values_from = c(liking, wanting, realism)
  ) %>%
  mutate(
    realism_diff = realism_real - realism_AI,
    liking_diff = liking_real - liking_AI,
    wanting_diff = wanting_real - wanting_AI
  )

m_realism_liking <- lmer(
  liking_diff ~ realism_diff +
    (1 | participant_id) + (1 | pair_id),
  data = paired_data
)

m_realism_wanting <- lmer(
  wanting_diff ~ realism_diff +
    (1 | participant_id) + (1 | pair_id),
  data = paired_data
)

summary(m_realism_liking)
summary(m_realism_wanting)
