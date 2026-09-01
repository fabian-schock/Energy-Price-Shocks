source("scripts/data/01_Script_GetEurostatData.R")

library(eurostat)
library(dplyr)
library(purrr)
library(callr)


#function get_year_safe was an idea by Gemini

# Eurostat-Codes for 27 EU Countries (Greece = EL)
eu27 <- c("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "EL", "ES", 
          "FI", "FR", "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", 
          "NL", "PL", "PT", "RO", "SE", "SI", "SK")

# Define time span
jahre <- as.character(2010:2024)


# Define a function with error handling and avoiding interaction
En_Input_2010_2024 <- r(function(eu27, jahre) {
  library(eurostat)
  library(purrr)
  library(dplyr)
  
  get_year_safe <- possibly(function(j) {
    get_eurostat(
      id = "naio_10_cp1610",
      filters = list(
        geo = eu27,
        TIME_PERIOD = j,
        unit = "MIO_EUR",
        stk_flow = "TOTAL",
        prd_ava = c("CPA_TOTAL", "CPA_B05", "CPA_B06", "CPA_C19", "CPA_D")
      ),
      cache = FALSE
    )
  }, otherwise = NULL)
  
  map_dfr(jahre, get_year_safe)
}, args = list(eu27 = eu27, jahre = jahre))



# Deleting Germany (NA)
En_Input_2010_2024 <- En_Input_2010_2024 %>%
  filter(geo != "DE")


# Getting Germany
Ger_Input <- get_eurostat(
    id = "naio_10_cp1700",
    filters = list(
      geo = "DE",
      unit = "MIO_EUR",
      stk_flow = "TOTAL",
      prd_ava = c("CPA_TOTAL", "CPA_B05", "CPA_B06", "CPA_C19", "CPA_D")
    ),
    cache = FALSE
)
