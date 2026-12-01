#
# This is a Plumber API. You can run the API by clicking
# the 'Run API' button above.
#
# Find out more about building APIs with Plumber here:
#
#    https://www.rplumber.io/
#
# finalproject_SM.R

library(plumber)
library(tidyverse)
library(tidymodels)
library(readxl)
library(lubridate)

# I'm going to start by reading in the data and processing it as was done in the .qmd file.  Since this process has already been completed, I'm going to exclude my reasonsings behind what was done and copy the exact same processes.
store_data <- read_excel("US Superstore data.xls")

store_parsed <- store_data |>
  mutate(
    `Order Date` = as.Date(`Order Date`),
    `Ship Date` = as.Date(`Ship Date`),
    `Postal Code` = as.character(`Postal Code`),
    `Ship Mode` = as.factor(`Ship Mode`),
    Segment = as.factor(Segment),
    State = as.factor(State),
    Region = as.factor(Region),
    Category = as.factor(Category),
    `Sub-Category` = as.factor(`Sub-Category`)
  )

set.seed(3)

store_split <- initial_split(store_parsed, prop = 0.7)
store_training <- training(store_split)
store_test <- testing(store_split)

store_cv_folds <- vfold_cv(store_training, 5)

# As the regression tree model was found to be the best fit, I'm going to include the process of creating that model, but not in the comparison to the random forest model.  No notes have been included in this process as they are detailed in the rendered github site.
model_rec <- recipe(Profit ~ Discount + `Sub-Category` + Segment, data = store_training) |>
  step_dummy(`Sub-Category`, Segment) |>
  step_normalize(Discount)

tree_mod <- decision_tree(tree_depth = tune(),
                          min_n = 20,
                          cost_complexity = tune()) |>
  set_engine("rpart") |>
  set_mode("regression")

tree_wkf <- workflow() |>
  add_recipe(model_rec) |>
  add_model(tree_mod)

tree_grid <- grid_regular(cost_complexity(),
                          tree_depth(),
                          levels = c(10,5))

tree_fit <- tree_wkf |>
  tune_grid(resamples = store_cv_folds,
            grid = tree_grid,
            metrics = metric_set(rmse))

tree_best_param <- select_best(tree_fit, metric = "rmse")

tree_final_wkf <- tree_wkf |>
  finalize_workflow(tree_best_param)

final_model <- tree_final_wkf |>
  fit(store_parsed)

#* @apiTitle ST558 Fall 2026 Final Project API

# Model predictors
#* Take in predictors used in model
#* @param discount How much of a discount the consumer received on the order
#* @param subcategory What sub-category the product that the consumer ordered is part of
#* @param segment The consumer's market segment
#* @get /pred
function(discount = 0.1562, subcategory = 'Binders', segment = 'Consumer') {
  prediction <- predict(final_model, new_data = store_parsed)
  print(prediction)
}

# Example call 1: http://localhost:8000/pred?
# Example call 2: http://localhost:8000/pred?
# Example call 3: http://localhost:8000/pred?

# Create the info endpoint
#* Return name and link to rendered GitHub page
#* @put /info
function() {
  return("Sofia Mariano, https://samariano00.github.io/ST558_finalproject_SM/finalproject_SM.html")
}
