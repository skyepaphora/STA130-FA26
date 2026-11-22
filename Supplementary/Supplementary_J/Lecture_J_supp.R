
library(tidyverse)
library(palmerpenguins)

# Prepare the data
penguins_data <- penguins |>
  drop_na(body_mass_g, flipper_length_mm,bill_length_mm)

# Randomly split into training (75%) and testing (25%)
set.seed(130)

train <- penguins_data |>
  slice_sample(prop = 0.75)

test <- penguins_data |>
  anti_join(train, by = c("body_mass_g", "flipper_length_mm",
                          "species", "island", "bill_length_mm",
                          "bill_depth_mm", "sex", "year"))

# Fit the model using only training data
model1 <- lm(body_mass_g ~ flipper_length_mm, data = train)
model2 <- lm(body_mass_g ~ flipper_length_mm+bill_length_mm, data = train)

# Calculate MSE on training data
train_mse1 <- mean((train$body_mass_g -
                     predict(model1, newdata = train))^2)

train_mse2 <- mean((train$body_mass_g -
                     predict(model2, newdata = train))^2)

train_mse1; train_mse2

# Calculate MSE on testing data
test_mse1 <- mean((test$body_mass_g -
                    predict(model1, newdata = test))^2)

test_mse2 <- mean((test$body_mass_g -
                    predict(model2, newdata = test))^2)

test_mse1; test_mse2
