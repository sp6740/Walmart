library(tidymodels)
library(tidyverse)
library(vroom)
library(dplyr)
library(discrm)
library(DataExplorer)
library(lubridate)
library(themis)
library(embed)

train <- vroom("train.csv")
test <- vroom("test.csv")
features <- vroom("features.csv")

features <- features %>%
  mutate(across(c(MarkDown1, MarkDown2, MarkDown3, MarkDown4, MarkDown5), ~replace(., is.na(.), 0))) %>%
  mutate(TotalMarkdown = rowSums(across(c(MarkDown1, MarkDown2, MarkDown3, MarkDown4, MarkDown5)))) %>%
  mutate(MarkdownFlag = if_else(TotalMarkdown > 0, 1, 0))

## Impute Missing CPI and Unemployment
feature_recipe <- recipe(~., data=features) %>%
  step_mutate(DecDate = decimal_date(Date)) %>%
  step_impute_bag(CPI, Unemployment,
                  impute_with = imp_vars(DecDate, Store))
imputed_features <- juice(prep(feature_recipe))

train <- train %>%
  mutate(id = paste(Store,Dept,Date, sep="_"))

newtrain <- left_join(train, imputed_features, by = c("Store", "Date"))

## Choose a store-dept
store <- 1
dept <- 1

## Filter data down to just that store-dept
data_subset <- newtrain %>%
  filter(Store==store, Dept==dept)




my_recipe <- recipe(~., data = datasubset) %>%
  step_date(Date, features="doy") %>%
  step_range(Date_doy, min=0, max=pi) %>%
  step_mutate(sinDOY=sin(Date_doy), cosDOY=cos(Date_doy)) %>%
  update_role(id, new_role = "id variable") %>%
  step_lencode_glm(all_nominal_predictors(), outcome = vars(type)) %>%
  step_normalize(all_numeric_predictors())
prep <- prep(my_recipe)
baked <- bake(prep, new_data = NULL)

# penalized linear regression model?

## Fit a Linear Regression using data_subset

logRegModel <- logistic_reg() %>% #Type of model
  set_engine("glm")
# 
# ## Put into a workflow here
logReg_workflow <- workflow() %>%
  add_recipe(my_recipe) %>%
  add_model(logRegModel)



# nb_model <- naive_Bayes(Laplace=tune(), smoothness=tune()) %>%
#   set_mode("classification") %>%
#   set_engine("naivebayes") # install discrim library for the naiveb



wal_workflow <- workflow() %>%
  add_recipe(my_recipe) %>%
  add_model(logRegModel)

# tuning_grid <- grid_regular(mtry(range = c(1, ncol(train)-1)), min_n(), levels = 5)

# tuning_grid <- grid_regular(Laplace(range = c(0, 2)), smoothness(range = c(.1, 1)), levels = 5)

folds <- vfold_cv(train, v = 5, repeats=1)

CV_results <- wal_workflow %>%
  tune_grid(resamples=folds,
            grid=tuning_grid,
            metrics=metric_set(roc_auc))

bestTune <- CV_results %>%
  select_best()



final_wf <- wal_workflow %>%
  finalize_workflow(bestTune) %>%
  fit(data=newtrain)

preds <- predict(final_wf, new_data = test, type = "class")


kaggle_submission <- preds %>%
  bind_cols(test %>% select(id)) %>%
  select(id, .pred_class) %>%
  rename(type = .pred_class)

vroom_write(x=kaggle_submission, file="./walmartsubmission.csv", delim=",")

