################################################################################
# Title:       API.R
# Purpose:     Setting up the API I will use in the Docker image to allow 
#              my model to be called through.
# Author:      Michael Costello
# Date:        26 November 2026
################################################################################

# 0. Grab packages and get ready to run.
library(plumber)
library(tidyverse)
library(tidymodels)
library(ranger)


# 1. Starting by pulling in my dataset, NHANES. 
NHANES <- read.csv("data/NHANES_EnergyDrinks_BP_ages18-29.csv", na.strings = c("", "NA")) |>
  select(-Cycle, -RecallDays) |>
  mutate(across(c(Sex, EnergyDrink), as.factor)) |>
  tidyr::drop_na(Pulse)

#NHANES |> summarise(across(everything(), \(x) sum(is.na(x))))


# 2. Set defaults for each value. These will be means/modes for numeric/categorical vars, respectively.
get_mode <- function(dsvar) {
  unqvar <- unique(na.omit(dsvar))
  unqvar[which.max(tabulate(match(dsvar, unqvar)))]
}
default_age         <- round(mean(NHANES$Age), 0)
default_caffeine    <- round(mean(NHANES$Caffeine_mg), 0)
default_diastolic   <- round(mean(NHANES$Diastolic_BP), 0)
default_pulse       <- round(mean(NHANES$Pulse), 0)

default_sex         <- as.character(get_mode(NHANES$Sex))
default_energydrink <- as.character(get_mode(NHANES$EnergyDrink))


# 3. Set up the model I'm passing through from my Project3.qmd file investigation
final_rec <- recipe(
  Systolic_BP ~ Diastolic_BP + Pulse + Age + Sex + EnergyDrink + Caffeine_mg,
  data = NHANES) |>
  step_dummy(all_nominal_predictors())


# 4. Tinker with model paramters to match the best model I created in the QMD file.:
final_spec <- rand_forest(mtry = 4, min_n = 25, trees = 500) |>
  set_engine("ranger") |>
  set_mode("regression")

  # Final Workflow
set.seed(10122015)
final_fit <- workflow() |>
  add_recipe(final_rec) |>
  add_model(final_spec) |>
  fit(data = NHANES)


# 5. Set up the main API function
#* @apiTitle Michael's ST 558 Landing Page
#* @apiDescription Project 3 API Assignment Page

#* Predict systolic BP
#* @param age Patient's age:
#* @param sex Patient's sex (use Male of Female with capital letter):
#* @param energydrink Did the patient take an energy drink? (Yes, No):
#* @param caffeine Mgs of caffeine taken by patient:
#* @param diastolic Patient's diastolic BP:
#* @param pulse Patient's pulse rate:

#* @get /pred
function(
    #Inupt default values
    age = default_age,
    sex = default_sex,
    energydrink = default_energydrink,
    caffeine = default_caffeine,
    diastolic = default_diastolic,
    pulse = default_pulse
) {
  #Create values that I can feed into the model
  prediction_NHANES <- tibble(
    Age = round(as.numeric(age), 0),
    Caffeine_mg = round(as.numeric(caffeine), 0),
    Diastolic_BP = round(as.numeric(diastolic), 0),
    Pulse = round(as.numeric(pulse), 0),
    Sex = as.character(sex),
    EnergyDrink = as.character(energydrink)
  )
  
  pred <- predict(final_fit, new_data = prediction_NHANES)
  
  list(
    predicted_systolic_bp = round(pred$.pred, 2),
    inputs_used = prediction_NHANES
  )
}
#http://localhost:8000/pred?parameter=num1&parameter=num2&...
#http://127.0.0.1:8000/pred?age=23&sex=Female&energydrink=No&caffeine=75&diastolic=69&pulse=73
#http://127.0.0.1:8000/pred?age=25&sex=Female&energydrink=Yes&caffeine=95&diastolic=60&pulse=82
#http://127.0.0.1:8000/pred?age=29&sex=Male&energydrink=Yes&caffeine=0&diastolic=69&pulse=60


# 6. Set up the who-and-where API
#* Tells about the API
#* @get /info
function(){
  list(
    name = "Michael Costello",
    website = "https://michael833.github.io/ST558Projects/"
  )
}
#http://localhost:8000/info
#http://127.0.0.1:8000/info


# 7. Set up the who-and-where API
#* View the regression tree plot
#* @serializer contentType list(type="image/png")
#* @get /tree
function(){
  img_path <- "Project3_files/figure-html/unnamed-chunk-8-1.png"
  readBin(img_path, "raw", n = file.info(img_path)$size)
}
#http://localhost:8000/tree
#http://127.0.0.1:31741/tree

# 8. Start the Plumber API server
#pr("API.R") |>
  #pr_run(host = "0.0.0.0", port = 8000)