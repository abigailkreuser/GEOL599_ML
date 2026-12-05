### model building 
##  logistic regression 


## from proposal 
# Whale days, prey exposure, and effort in regional areas will be normalized...
# Test data will be separated using a stratified approach removing all rows associated with the same individuals.
# There is likely behavioral and health patterns associated with individuals, and separating all observations of the test data 
# individuals will help prevent data leakage. 
# Cross validation data will also be grouped by ID so that all data pertaining to one individual is contained in one-fold. 

# The baseline model will be a logistic regression with only the year, individual ID, monitoring effort to predict calving. 
# The primary model will be logistic regression with lasso regularization incorporate prey and regional space use, with additional models solely using regional space and prey exposure separately.
# Comparing these model iterations to the baseline model will show the added value of estimating space use and prey exposure. During the validation phase I will evaluate the features performance largely with sensitivity and
# F1 score because births will be rare. I will also evaluate ROC-AUC. After evaluation, if the regional areas are too small, I will use the broader latitudinal zones, and if the prey layers I plan on using do not perform as expected,
# I will use a simpler published prey layer that quantifies caloric content of prey distributions (Plourde et al. 2024).

# For model interpretation I will report the coefficients to identify important features. I will calculate uncertainty through resampling of individuals. Limitations of this project is that the number of calving
# events may be relatively small for machine learning. Effort and estimated space use in an area will be strongly correlated. I am missing data that would very informative like body condition and age. 



#Penguin inclass 5, log reg with tidy models 
library(tidyverse)
library(tidymodels)

tidymodels_prefer()
set.seed(453)

monthly_moms_with_effort_wide <- read.csv("data/processedData/moms/2026.12.01_monthly_moms_spaceUse_byPrey_withEffort.csv")
glimpse(monthly_moms_with_effort_wide)

#make response variable
#use to have "nursing" included, but that would more a post calf situation, not a prediction really 
#should pick up on it regardless 
monthly_moms_with_effort_wide$calve_or_noCalve  <- NA
monthly_moms_with_effort_wide$calve_or_noCalve[monthly_moms_with_effort_wide$yrs_from_calving ==0] <- "calved"
monthly_moms_with_effort_wide$calve_or_noCalve[monthly_moms_with_effort_wide$yrs_from_calving !=0] <- "did_not_calve"
#lost yearly days modeled... some where along the way

monthly_moms_with_effort_wide$calved_1YearLater <- NA
monthly_moms_with_effort_wide$calved_1YearLater[monthly_moms_with_effort_wide$yrs_from_calving ==-1] <- "calved"
monthly_moms_with_effort_wide$calved_1YearLater[monthly_moms_with_effort_wide$yrs_from_calving !=-1] <- "did_not_calve"

monthly_moms_with_effort_wide$calved_2YearsLater <- NA
monthly_moms_with_effort_wide$calved_2YearsLater[monthly_moms_with_effort_wide$yrs_from_calving ==-2] <- "calved"
monthly_moms_with_effort_wide$calved_2YearsLater[monthly_moms_with_effort_wide$yrs_from_calving !=-2] <- "did_not_calve"

monthly_moms_with_effort_wide$calved_3YearsLater <- NA
monthly_moms_with_effort_wide$calved_3YearsLater[monthly_moms_with_effort_wide$yrs_from_calving ==-3] <- "calved"
monthly_moms_with_effort_wide$calved_3YearsLater[monthly_moms_with_effort_wide$yrs_from_calving !=-3] <- "did_not_calve"

glimpse(monthly_moms_with_effort_wide)

library(dplyr)
library(tidyr)

# Select only the columns needed for modeling
monthly_selected <- monthly_moms_with_effort_wide %>%
  ungroup() %>%
  select(
    EGNo, szn_year,
    calved_1YearLater, calved_2YearsLater, calved_3YearsLater,
     month_name, area, #month sin and cosine will just make this more unbearable?? or I'm looking at a full year ?
    noPrey, calfin, ctyp, hyper, pseudo, salps, effort
  ) %>%
  distinct()  # Removes exact duplicate rows

dim(monthly_moms_with_effort_wide)
dim(monthly_selected)
duplicates <- monthly_selected %>%
  count(EGNo, szn_year, month_name, area) %>%
  filter(n > 1)

duplicates


annual_space_use <- monthly_selected %>%
  group_by(
    EGNo, szn_year, area,
    calved_1YearLater,
    calved_2YearsLater,
    calved_3YearsLater
  ) %>%
  summarise(
    across(
      c(effort, noPrey, calfin, ctyp, hyper, pseudo, salps),
      ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

annual_individual_data <- annual_space_use %>%
  pivot_wider(
    id_cols = c(
      EGNo, szn_year,
      calved_1YearLater,
      calved_2YearsLater,
      calved_3YearsLater
    ),
    names_from = area,
    values_from = c(effort, noPrey, calfin, ctyp, hyper, pseudo, salps),
    names_glue = "{.value}_{area}"
  )

dim(annual_individual_data)

# creates 1500 columnssssss 
# individual_year_data <- monthly_selected %>%
#   pivot_wider(
#     id_cols = c(
#       EGNo, szn_year,
#       calved_1YearLater, calved_2YearsLater, calved_3YearsLater
#     ),
#     names_from = c(month_name, area),
#     values_from = c(
#       noPrey, calfin, ctyp, hyper, pseudo, salps, effort
#     ),
#     names_glue = "{.value}_{month_name}_{area}"
#   )

# dim(individual_year_data)
# glimpse(individual_year_data) #I'll come back and remove areas if I should... 
# dat <- individual_year_data %>%
#   select(where(~ !is.numeric(.x) || !all(is.na(.x) | .x == 0)))
# dim(dat) #removes 500 columns ?? which 500 who knows 

## I think I should remove whales with more than a -6 year till calving, it drops below 100, and I think that wi 
#I'm going to do 10 because that could encompass plenty of bad years, -6 could be a future look 
table(monthly_moms_with_effort_wide$yrs_from_calving)

#one_year_prior_modeledDays
head(monthly_moms_with_effort_wide)
annual_individual_data <- annual_individual_data %>%
  mutate(calved_1YearLater = case_when(is.na(calved_1YearLater) & szn_year <2022 ~ "did_not_calve",
                                        !is.na(calved_1YearLater) ~ calved_1YearLater),
        calved_2YearsLater = case_when(is.na(calved_2YearsLater) & szn_year <2021 ~ "did_not_calve",
                                        !is.na(calved_2YearsLater) ~ calved_2YearsLater),
        calved_3YearsLater = case_when(is.na(calved_3YearsLater) & szn_year <2020 ~ "did_not_calve",
                                        !is.na(calved_3YearsLater) ~ calved_3YearsLater)
)

glimpse(annual_individual_data)
## should probably remove individuals now?? 
dat <- annual_individual_data

moms_split <- group_initial_split(
  dat,
  group = EGNo,
  prop = 0.75
)

train_data <- training(moms_split)
test_data  <- testing(moms_split)
dim(train_data)
dim(test_data)
length(unique(test_data$EGNo))
length(unique(train_data$EGNo))

train_data %>%
  count(calved_1YearLater) %>%
  mutate(proportion = n / sum(n))
test_data %>%
  count(calved_1YearLater) %>%
  mutate(proportion = n / sum(n))

train_data %>%
  count(calved_2YearsLater) %>%
  mutate(proportion = n / sum(n))
test_data %>%
  count(calved_2YearsLater) %>%
  mutate(proportion = n / sum(n))

train_data %>%
  count(calved_3YearsLater) %>%
  mutate(proportion = n / sum(n))

test_data %>%
  count(calved_3YearsLater) %>%
  mutate(proportion = n / sum(n))
#14-10% of the training data are calving events, training and test proportion match

 train_data <-  train_data %>%
   select(!starts_with("salps"))
#### 
## Three one year prior recipes 
train_data_1Year_prior <- train_data %>%
  select(!c(calved_2YearsLater, calved_3YearsLater))
#glimpse(train_data_1Year_prior)

train_data_1Year_noPrey <- train_data_1Year_prior %>%
  select(calved_1YearLater, EGNo, szn_year, starts_with("effort"), starts_with("noPrey"))
#glimpse(train_data_1Year_noPrey)
one_year_prior_noPrey_recipe <- recipe(calved_1YearLater ~ .,
  data = train_data_1Year_noPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #chatGPT says to tell the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 


train_data_1Year_allPrey_and_NoPrey <- train_data_1Year_prior 
#glimpse(train_data_1Year_allPrey_and_NoPrey)
one_year_allPrey_and_NoPrey_recipe  <- recipe(calved_1YearLater ~ .,
  data = train_data_1Year_allPrey_and_NoPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 


train_data_1Year_allPrey <- train_data_1Year_prior %>%
  select(!starts_with("noPrey"))
one_year_allPrey_recipe <- recipe(calved_1YearLater ~ .,
  data = train_data_1Year_allPrey) %>%
  update_role(EGNo, new_role = "ID") %>%
  step_zv(all_predictors()) %>%#tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 


## Three two year prior recipes 
train_data_2Years_prior <- train_data %>%
  select(!c(calved_1YearLater, calved_3YearsLater))
#glimpse(train_data_2Years_prior)

train_data_2Years_noPrey <- train_data_2Years_prior %>%
  select(calved_2YearsLater, EGNo, szn_year, starts_with("effort"), starts_with("noPrey"))
#glimpse(train_data_2Years_noPrey)
two_year_prior_noPrey_recipe <- recipe(calved_2YearsLater ~ .,
  data = train_data_2Years_noPrey) %>%
  update_role(EGNo, new_role = "ID") %>% 
  step_zv(all_predictors()) %>%#chatGPT says to tell the recipe that EGNo identifies individuals and should not be used as a predictor.
step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 


train_data_2Years_allPrey_and_NoPrey <- train_data_2Years_prior 
#glimpse(train_data_2Years_allPrey_and_NoPrey)
two_year_allPrey_and_NoPrey_recipe  <- recipe(calved_2YearsLater ~ .,
  data = train_data_2Years_allPrey_and_NoPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 


train_data_2Years_allPrey <- train_data_2Years_prior %>%
  select(!starts_with("noPrey"))
two_year_allPrey_recipe <- recipe(calved_2YearsLater ~ .,
  data = train_data_2Years_allPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 


## Three three year prior recipes 
train_data_3Years_prior <- train_data %>%
  select(!c(calved_1YearLater, calved_2YearsLater))
#glimpse(train_data_3Years_prior)

train_data_3Years_noPrey <- train_data_3Years_prior %>%
  select(calved_3YearsLater, EGNo, szn_year, starts_with("effort"), starts_with("noPrey"))
#glimpse(train_data_3Years_noPrey)
three_year_prior_noPrey_recipe <- recipe(calved_3YearsLater ~ .,
  data = train_data_3Years_noPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #chatGPT says to tell the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 


train_data_3Years_allPrey_and_NoPrey <- train_data_3Years_prior 
#glimpse(train_data_3Years_allPrey_and_NoPrey)
three_year_allPrey_and_NoPrey_recipe  <- recipe(calved_3YearsLater ~ .,
  data = train_data_3Years_allPrey_and_NoPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 


train_data_3Years_allPrey <- train_data_3Years_prior %>%
  select(!starts_with("noPrey"))
three_year_allPrey_recipe <- recipe(calved_3YearsLater ~ .,
  data = train_data_3Years_allPrey) %>%
  update_role(EGNo, new_role = "ID") %>% #tells the recipe that EGNo identifies individuals and should not be used as a predictor.
step_zv(all_predictors()) %>%
  step_normalize(all_numeric_predictors()) # i think everything is in days, but so many 0s 
## might need to do something about the df full of 0s... 



# Create a null model specification and a logistic regression specification.
# null_spec <- null_model() %>%
# set_engine("parsnip") %>%
# set_mode("classification")
#null model dumb 

logistic_spec <- logistic_reg() %>%
set_engine("glm") %>%
set_mode("classification")


# logistic_workflows

#ONE YEAR PRIOR
logistic_workflow_1Year_NoPrey <- workflow() %>%
add_recipe(one_year_prior_noPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_1Year_allPrey_and_NoPrey <- workflow() %>%
add_recipe(one_year_allPrey_and_NoPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_1Year_allPrey <- workflow() %>%
add_recipe(one_year_allPrey_recipe) %>%
add_model(logistic_spec)


#TWO YEARS PRIOR
logistic_workflow_2Years_NoPrey <- workflow() %>%
add_recipe(two_year_prior_noPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_2Years_allPrey_and_NoPrey <- workflow() %>%
add_recipe(two_year_allPrey_and_NoPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_2Years_allPrey <- workflow() %>%
add_recipe(two_year_allPrey_recipe) %>%
add_model(logistic_spec)


#THREE YEARS PRIOR
logistic_workflow_3Years_NoPrey <- workflow() %>%
add_recipe(three_year_prior_noPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_3Years_allPrey_and_NoPrey <- workflow() %>%
add_recipe(three_year_allPrey_and_NoPrey_recipe) %>%
add_model(logistic_spec)

logistic_workflow_3Years_allPrey <- workflow() %>%
add_recipe(three_year_allPrey_recipe) %>%
add_model(logistic_spec)




workflow_list <- list(
  "1Year_NoPrey" = logistic_workflow_1Year_NoPrey,
  "1Year_allPrey_and_NoPrey" = logistic_workflow_1Year_allPrey_and_NoPrey,
  "1Year_allPrey" = logistic_workflow_1Year_allPrey,
  "2Years_NoPrey" = logistic_workflow_2Years_NoPrey,
  "2Years_allPrey_and_NoPrey" = logistic_workflow_2Years_allPrey_and_NoPrey,
  "2Years_allPrey" = logistic_workflow_2Years_allPrey,
  "3Years_NoPrey" = logistic_workflow_3Years_NoPrey,
  "3Years_allPrey_and_NoPrey" = logistic_workflow_3Years_allPrey_and_NoPrey,
  "3Years_allPrey" = logistic_workflow_3Years_allPrey
)


set.seed(453)

folds <- group_vfold_cv(
  train_data,
  group = EGNo,
  v = 5
)

# Binary outcome must be a factor.
# ROC-AUC and PR-AUC treat its first level as the event.
classification_metrics <- metric_set(
  sens, roc_auc, pr_auc, accuracy, bal_accuracy
)

fit_evaluate <- function(wf, folds) {
  fit_resamples(
    wf,
    resamples = folds,
    metrics = classification_metrics,
    control = control_resamples(save_pred = TRUE)
  )
}

cv_results <- purrr::map(
  workflow_list,
  fit_evaluate,
  folds = folds
)

# Combined comparison table
cv_metrics <- purrr::imap_dfr(
  cv_results,
  ~ collect_metrics(.x) %>% mutate(model = .y, .before = 1)
)

cv_metrics %>%
  select(model, .metric, mean, std_err) %>%
  arrange(.metric, desc(mean))%>%
  print(n=45)


#removing metadata that would cause leakage 
collect_notes(cv_results[["1Year_allPrey_and_NoPrey"]])

preds <- collect_predictions(cv_results[["1Year_allPrey_and_NoPrey"]])

preds %>%
  summarise(
    across(
      starts_with(".pred_"),
      ~ mean(.x < 1e-6 | .x > 1 - 1e-6, na.rm = TRUE),
      .names = "{.col}_fraction_extreme"
    ),
    .pred_class = NULL
  )








# Replace with your chosen model
chosen_model <- "3Years_allPrey"

final_result <- last_fit(
  workflow_list[[chosen_model]],
  split = moms_split,
  metrics = classification_metrics
)

collect_metrics(final_result)
test_predictions <- collect_predictions(final_result)
fitted_workflow <- extract_workflow(final_result)


one_year_prior_noPrey 
one_year_allPrey_and_NoPrey
one_year_allPrey


cv_metrics %>%
+   select(model, .metric, mean, std_err) %>%
+   arrange(.metric, desc(mean)) %>%
  print(n=36)
