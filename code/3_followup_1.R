####################################################################################
#################------------ VALIDATING AI ESTIMATION ------------#################
####################################################################################

### In this script: 
# (0) Set up
# (1) Analysis

### (0) Set up -----------------------------------------------

data <- read_excel("data/3_followup_1/nutrition.xlsx") %>%
  mutate(across(matches("^(real|AI)_"),
                ~ as.numeric(str_replace(as.character(.x), ",", ".")))) %>%
  pivot_longer(
    matches("^(real|AI)_"),
    names_to = c(".value", "nutrient"),
    names_pattern = "(real|AI)_(.*)"
  )

### (1) Analysis -----------------------------------------------

# Agreement metrics
results <- data %>%
  group_by(nutrient) %>%
  summarise(
    MAE = mean(abs(AI - real)),
    RMSE = sqrt(mean((AI - real)^2)),
    bias = mean(AI - real),
    r = cor(AI, real),
    .groups = "drop"
  )

print(results)
