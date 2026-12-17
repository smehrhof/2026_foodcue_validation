# AI Nutritional Estimation and Stimulus Validation

This repository contains R scripts used to evaluate the accuracy of AI-derived nutritional estimates and validate a database of 160 AI-generated food images using participant ratings.

The complete database of 160 AI-generated food images, along with 60 non-food control images, is freely available through the University of Cambridge Apollo Repository:

https://repository.cam.ac.uk/handle/1810/408784

The repository provides the image stimuli, while this GitHub repository contains the corresponding validation data, nutritional estimates, and analysis code.

The repository includes the two original studies and two additional follow-up analyses:

1. **AI nutritional estimation:** Validation of AI-derived calorie and macronutrient estimates against reference nutritional values.
2. **Stimulus validation:** Behavioural validation of the 160 AI-generated food images using participant ratings.
3. **Follow-up 1:** Additional nutritional validation using 20 new photographs of real foods.
4. **Follow-up 2:** Direct comparison of AI-generated food images and conventional food photographs in a sample of 50 participants.

## Scripts

### 1. `AI_nutritional_estimation.R`

This script evaluates the accuracy of AI-derived estimates of nutritional content using the Food4Health (F4H) image database (Charbonnier et al., 2016; https://osf.io/cx7tp/files/osfstorage).

#### Required data

```text
data/
└── 1_ai_estimation/
    └── AI_macroestimate_test.xlsx
```

#### Required R packages

```r
librarian::shelf(
  tidyverse,
  readxl,
  patchwork
)
```

#### Output

```text
plots/
└── ai_estimation_plots.png
```

### 2. `stimuli_validation.R`

This script evaluates the behavioural validity of the AI-generated food-image database using participant ratings of liking, wanting, familiarity, perceived nutritional content, and self-reported hunger.

#### Required data

```text
data/
└── 2_stimuli_validation/
    ├── dat.RDS
    ├── prolific_dat.RDS
    └── nutrient_data.xlsx
```

#### Required R packages

```r
librarian::shelf(
  tidyverse,
  readxl,
  viridis,
  lme4,
  lmerTest,
  emmeans,
  patchwork,
  PupillometryR
)
```

#### Output

```text
plots/
└── stimuli_validation_plots.png
```

### 3. `3_followup_1.R`

This script conducts an additional validation of AI-derived nutritional estimates using 20 newly created photographs of real foods, independent of the F4H image database.

AI estimates of calorie and macronutrient content are compared against reference values obtained from food packaging or USDA FoodData Central. The analysis calculates mean absolute error (MAE), root mean squared error (RMSE), mean bias, and Pearson correlations.

#### Required data

```text
data/
└── 3_followup_1/
    └── nutrition.xlsx
```

### 4. `4_followup_2.R`

This script analyses data from an additional behavioural validation study (N = 50), directly comparing 28 AI-generated food images from our database with photographs of the same foods.

The analyses examine differences in liking, wanting, perceived realism, and AI-origin judgements. Additional exploratory analyses investigate associations with self-reported hunger and whether differences in perceived realism relate to differences in appetitive ratings.

#### Required data

```text
data/
└── 4_followup_2/
    └── dat.RDS
```

## Data and reproducibility

All scripts are located in the `code/` directory, with corresponding input data organized in numbered folders within `data/`.

AI-derived nutritional estimates are expressed in kcal/100 g for calories and g/100 g for macronutrients. Participant ratings are reported on the response scales used in the respective studies.

The analyses can be reproduced by running the corresponding R scripts using the supplied data files.