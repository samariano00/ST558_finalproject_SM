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
store_data <- read_excel("US_Superstore_data.xls")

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

# As the random forest model was found to be the best fit, I'm going to include the process of creating that model, but not in the comparison to the regression tree model.  No notes have been included in this process as they are detailed in the rendered github site.
model_rec <- recipe(Profit ~ Discount + Sales + Segment + Category, data = store_training) |>
  step_dummy(Segment, Category) |>
  step_normalize(Discount, Sales)

rand_mod <- rand_forest(mtry = tune()) |>
  set_engine("ranger", importance = "impurity") |>
  set_mode("regression")

rand_wkf <- workflow() |>
  add_recipe(model_rec) |>
  add_model(rand_mod)

rand_fit <- rand_wkf |>
  tune_grid(resamples = store_cv_folds,
            grid = 10)

rand_fit |>
  collect_metrics() |>
  filter(.metric == "rmse") |>
  arrange(mean)

rand_best_param <- select_best(rand_fit, metric = "rmse")

rand_final_wkf <- rand_wkf |>
  finalize_workflow(rand_best_param)

final_model <- rand_final_wkf |>
  generics::fit(store_parsed)

#* @apiTitle ST558 Fall 2026 Final Project API

# Model predictors
#* Take in predictors used in model
#* @param discount How much of a discount the consumer received on the order (must be between 0 and 1)
#* @param sales How much the consumer paid for the order
#* @param category What category the product that the consumer ordered is part of
#* @param segment The consumer's market segment
#* @get /pred
function(discount = 0.1562, sales = 229.858, category = 'Office Supplies', segment = 'Consumer') {
  num_dis <- as.numeric(discount)
  num_sales <- as.numeric(sales)
  newdata <- data.frame(`Discount` = num_dis, `Sales` = num_sales, `Category` = category, `Segment` = segment)
  prediction <- predict(final_model, new_data = newdata)
  print(prediction)
}

# Example call 1: http://127.0.0.1:42414/pred?discount=0.5&sales=700&category=Furniture&segment=Corporate
# Example call 2: http://127.0.0.1:42414/pred?discount=0&sales=3000&category=Technology&segment=Home%20Office
# Example call 3: http://127.0.0.1:42414/pred?discount=0.75&sales=15&category=Office%20Supplies&segment=Consumer

# Create the info endpoint
#* Return name and link to rendered GitHub page
#* @put /info
function() {
  return("Sofia Mariano, https://samariano00.github.io/ST558_finalproject_SM/finalproject_SM.html")
}
