
library(afcharts)
library(dplyr)
library(ggplot2)
library(janitor)
library(jsonlite)
library(readr)
library(readxl)
library(tidyr)


my_file <- "C:/Users/tb000087/Downloads/cereals (2).csv"

cereals_df <- read_csv(my_file, name_repair = janitor::make_clean_names)

data_types <- c("2025-06-17", "2025-JUN-16", "2025.5.19")

date_convertor <- function(date) {
  if (!is.na(as.Date(date))) {
    return(as.Date(date))
  } else {
    return ("Not a date I recognize")
  }
}
 
}


my_squared <- function(x) {
  x**2
}

df_test <- my_squared(2)

df_test <- map(my_numbers,my_squared)



cereals_df <- cereals_df %>% mutate(yield_squatred = map(yield, my_squared))


install.packages("purrr")

# Load the package
library(purrr)





cereals_df <- cereals_df |>
  pivot_longer(
    cols = -year,
    names_to = "cereal",
    values_to = "yield",

  ) 



test_df <- cereals_df |> mutate(yield_name, )



new_test <- cereals_df |>
  summarise(across(yield, mean),
            .by = cereal
  )

#use of an anonymous function

new_test <- cereals_df |>
  summarise(across(yield, \(x) mean(x, na.rm=TRUE)),
            .by = cereal
  )           
