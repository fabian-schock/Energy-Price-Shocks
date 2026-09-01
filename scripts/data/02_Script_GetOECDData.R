library(data.table)
library(tidyverse)


# Data directory

data_dir <- "data/oecd raw"


# Find all CSV files

files <- list.files(
  path = data_dir,
  pattern = "\\.csv$",
  full.names = TRUE
)


#Dollar-Euro Exchange
usd_eur_prc <- usd_eur_raw |>
  rename(year = 'TIME PERIOD') |>
  select(-DATE)


# EU27

eu27 <- c(
  "AUT", "BEL", "BGR", "HRV", "CYP",
  "CZE", "DNK", "EST", "FIN", "FRA",
  "DEU", "GRC", "HUN", "IRL", "ITA",
  "LVA", "LTU", "LUX", "MLT", "NLD",
  "POL", "PRT", "ROU", "SVK", "SVN",
  "ESP", "SWE"
)



#Named Vector für das Mapping (ISO-3 -> Eurostat 2-Steller)
iso3_to_eurostat <- c(
  "AUT" = "AT", "BEL" = "BE", "BGR" = "BG", "CYP" = "CY", "CZE" = "CZ",
  "DEU" = "DE", "DNK" = "DK", "EST" = "EE", "FIN" = "FI", "FRA" = "FR",
  "GRC" = "EL", "HRV" = "HR", "HUN" = "HU", "IRL" = "IE", "ITA" = "IT",
  "LTU" = "LT", "LUX" = "LU", "LVA" = "LV", "MLT" = "MT", "NLD" = "NL",
  "POL" = "PL", "PRT" = "PT", "ROU" = "RO", "SVK" = "SK", "SVN" = "SI",
  "ESP" = "ES", "SWE" = "SE"
)



# Production sectors in the OECD table

oecd_sectors <- c(
  "A01", "A02", "A03",
  "B05", "B06", "B07", "B08", "B09",
  "C10T12", "C13T15", "C16", "C17_18", "C19",
  "C20", "C21", "C22", "C23", "C24A", "C24B",
  "C25", "C26", "C27", "C28", "C29", "C301",
  "C302T309", "C31T33",
  "D", "E", "F", "G",
  "H49", "H50", "H51", "H52", "H53",
  "I",
  "J58T60", "J61", "J62_63",
  "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T"
)


# Energy sectors and input rows

energy_sectors <- c(
"B05",
"B06",
"C19",
"D"
)



energy_rows <- paste0(
  "TTL_",
  energy_sectors
)


# Extract country from filename
# Example: BEL2010ttl.csv -> BEL

extract_country <- function(filename) {
  
  str_extract(
    basename(filename),
    "^[A-Z]{3}"
  )
}


# Extract year from filename
# Example: BEL2010ttl.csv -> 2010

extract_year <- function(filename) {
  
  as.integer(
    str_extract(
      basename(filename),
      "(?<=^[A-Z]{3})[0-9]{4}"
    )
  )
}


# Create file information table

file_info <- tibble(
  file = files,
  country = map_chr(files, extract_country),
  year = map_int(files, extract_year)
) %>%
  filter(
    year >= 2000,
    year <= 2022
  ) %>%
  arrange(
    country,
    year
  )


# Function to process one country-year table (written by Gemini)

process <- function(file, country, year) {
  
  # Load the OECD table
  
  dt <- fread(
    file,
    check.names = FALSE
  )
  
  
  # Rename the first column containing TTL_A01, TTL_B05, etc.
  
  setnames(
    dt,
    1,
    "row"
  )
  
  
  # Calculate energy expenditure
  # Sum B05 + B06 + C19 + D35 for each user sector
  
  energy_exp <- colSums(
    dt[
      row %in% energy_rows,
      ..oecd_sectors
    ]
  )
  
  
  # Calculate total intermediate inputs
  # Sum all intermediate input rows for each user sector
  
  intermediate_inputs <- colSums(
    dt[
      row %in% paste0("TTL_", oecd_sectors),
      ..oecd_sectors
    ]
  )
  
  
  # Create OECD sector-level result
  
  result <- tibble(
    sector_oecd = oecd_sectors,
    energy_exp = energy_exp,
    intermediate_inputs = intermediate_inputs
  ) %>%
    
    
    # Convert OECD sectors to NACE 1-digit sectors
    # Example: C10T12, C20, C24A -> C
    
    mutate(
      sector = substr(
        sector_oecd,
        1,
        1
      )
    ) %>%
    
    
    # Aggregate OECD sectors to NACE 1-digit sectors
    
    group_by(
      sector
    ) %>%
    
    summarise(
      energy_exp = sum(energy_exp),
      intermediate_inputs = sum(intermediate_inputs),
      .groups = "drop"
    ) %>%
    
    
    # Add country, year and energy share
    
    mutate(
      country = .env$country,
      year = .env$year,
      energy_share = energy_exp / intermediate_inputs
    ) %>%
    
    select(
      country,
      sector,
      year,
      energy_exp,
      intermediate_inputs,
      energy_share
    )
  
  
  return(result)
}


# Process all countries and years

energy_panel <- map_dfr(
  seq_len(nrow(file_info)),
  function(i) {
    process(
      file_info$file[i],
      file_info$country[i],
      file_info$year[i]
    )
  }
)


# Sort the final panel

energy_panel <- energy_panel %>%
  arrange(
    country,
    sector,
    year
  ) %>%
  filter(country %in% eu27)
<<<<<<< HEAD
=======

# Save the final dataset




## Add rows for "total" for each country
>>>>>>> 6f4e7e5586d4ce6e031b4efabe5491b55f48ac80




##Aggregate Service Sectors

service_sectors <- c("E", "G", LETTERS[9:20])

oecd_sectors <- energy_panel %>%
  
  mutate(
    sector = if_else(sector %in% service_sectors, "Services", sector)
  ) %>%
  
  group_by(country, year, sector) %>% 
  summarise(
    energy_expenses = sum(energy_exp, na.rm = TRUE),
    intermediate_expenses = sum(intermediate_inputs, na.rm = TRUE),
    energy_share = energy_expenses / intermediate_expenses,
    .groups = "drop"
  )

rm(energy_panel)
<<<<<<< HEAD
=======

oecd_sectors = oecd_sectors %>%
  mutate(year = as.integer(year)) %>%
  rename(en_exp_usd = energy_expenses) %>% 
  rename(int_exp_usd = intermediate_expenses) %>%
  left_join(usd_eur_prc,
            by = join_by(year)) %>%
  rename(xc = `US dollar/Euro ECB reference exchange rate (EXR.A.USD.EUR.SP00.A)`) %>%
  mutate(en_exp_eur = en_exp_usd / xc,
         int_exp_eur = int_exp_usd / xc) %>%
  select(-int_exp_usd, -en_exp_usd)
    


oecd_totals <- oecd_sectors %>%
  group_by(country, year) %>%
  summarise(
    sector = "Total",
    en_exp_eur = sum(en_exp_eur, na.rm = TRUE),
    int_exp_eur = sum(int_exp_eur, na.rm = TRUE),
    energy_share = en_exp_eur / int_exp_eur,
    .groups = "drop"
  )


oecd <- bind_rows(oecd_sectors, oecd_totals) %>%
  mutate(
    country = iso3_to_eurostat[country],
    year = as.integer(year)
  ) %>%
  arrange(country, year, sector) %>%
  select(-xc) %>%
  rename(En_Sh_OECD = energy_share)




write_csv(
  oecd,
  file.path(
    "data",
    "OECD_energy_panel_EU27_1995_2022.csv"
  )
)

saveRDS(
  oecd,
  file.path(
    "data",
    "OECD_energy_panel_EU27_1995_2022.rds"
  )
)

rm(oecd_sectors, oecd_totals)

>>>>>>> 6f4e7e5586d4ce6e031b4efabe5491b55f48ac80

oecd_sectors = oecd_sectors %>%
  mutate(year = as.integer(year)) %>%
  rename(en_exp_usd = energy_expenses) %>% 
  rename(int_exp_usd = intermediate_expenses) %>%
  left_join(usd_eur_prc,
            by = join_by(year)) %>%
  rename(xc = `US dollar/Euro ECB reference exchange rate (EXR.A.USD.EUR.SP00.A)`) %>%
  mutate(en_exp_eur = en_exp_usd / xc,
         int_exp_eur = int_exp_usd / xc) %>%
  select(-int_exp_usd, -en_exp_usd)
    


oecd_totals <- oecd_sectors %>%
  group_by(country, year) %>%
  summarise(
    sector = "Total",
    en_exp_eur = sum(en_exp_eur, na.rm = TRUE),
    int_exp_eur = sum(int_exp_eur, na.rm = TRUE),
    energy_share = en_exp_eur / int_exp_eur,
    .groups = "drop"
  )


oecd <- bind_rows(oecd_sectors, oecd_totals) %>%
  mutate(
    country = iso3_to_eurostat[country],
    year = as.integer(year)
  ) %>%
  arrange(country, year, sector) %>%
  select(-xc) %>%
  rename(En_Sh_OECD = energy_share)




write_csv(
  oecd,
  file.path(
    "data",
    "OECD_energy_panel_EU27_1995_2022.csv"
  )
)

saveRDS(
  oecd,
  file.path(
    "data",
    "OECD_energy_panel_EU27_1995_2022.rds"
  )
)

rm(oecd_sectors, oecd_totals)