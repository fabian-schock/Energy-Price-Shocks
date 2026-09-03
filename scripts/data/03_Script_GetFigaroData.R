library(eurostat)
library(tidyverse)
library(readr)
library(data.table)

# Definitionen
eu27_td <- c("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "EL", "ES", 
             "FI", "FR", "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", 
             "NL", "PL", "PT", "RO", "SE", "SI", "SK")

service_sectors <- c("E", "G", LETTERS[9:21])

# Verarbeitungsfunktion für einzelne TSV-Dateien
process_figaro <- function(file_path) {
  df <- read_tsv(file_path, show_col_types = FALSE)
  setDT(df)
  
  # 1. Extraktion & Filtern
  setnames(df, 1L, "key")
  df[, c("prd_use", "prd_ava", "c_dest") := tstrsplit(key, ",", fixed = TRUE)[c(2, 3, 4)]]
  df[, key := NULL]
  
  df <- df[c_dest %chin% eu27_td]
  df[, prd_use := substr(prd_use, 5L, 5L)]
  df <- df[prd_use %chin% LETTERS[1:21]]
  df <- df[!prd_ava %chin% c("B2A3G", "D1", "D21X31", "D29X39", "OP_RES", "OP_NRES")]
  
  # 2. Long-Format
  df <- melt(
    df,
    id.vars = c("prd_use", "prd_ava", "c_dest"),
    variable.name = "year",
    value.name = "value"
  )


  # 3. Aggregation mit 0,5-Gewichtung für CPA_B

  df <- df[
    ,
    .(
      energy = sum(
        fifelse(prd_ava == "CPA_B", as.numeric(value) * 0.5,
                fifelse(prd_ava %chin% c("CPA_C19", "CPA_D35"), as.numeric(value), 0)),
        na.rm = TRUE
      ),
      total = sum(as.numeric(value), na.rm = TRUE)
    ),
    by = .(prd_use, c_dest, year)
  ]
  
  # 4. Services aggregieren
  df <- df %>%
    rename(sector = prd_use, country = c_dest) %>%
    mutate(
      sector = if_else(sector %in% service_sectors, "Services", sector)
    ) %>%
    group_by(country, year, sector) %>%
    summarise(
      energy = sum(energy, na.rm = TRUE),
      total = sum(total, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      energy_share = if_else(total != 0, energy / total, NA_real_)
    )
  
  return(df)
}

# 5. Alle FIGARO-Dateien verarbeiten
figaro_files <- paste0("data/figaro raw/estat_naio_10_fcp_ip", 1:4, ".tsv")


figaro_sectors <- map_dfr(figaro_files, process_figaro) %>%
  mutate(year = as.integer(as.character(year))) %>%
  distinct()

# 6. Total-Zeilen pro Land und Jahr hinzufügen
figaro_totals <- figaro_sectors %>%
  group_by(country, year) %>%
  summarise(
    sector = "TOTAL",
    energy = sum(energy, na.rm = TRUE),
    total = sum(total, na.rm = TRUE),
    energy_share = if_else(total != 0, energy / total, NA_real_),
    .groups = "drop"
  )

figaro <- bind_rows(figaro_sectors, figaro_totals) %>%
  arrange(country, year, sector) %>%
  rename(En_Sh_FIGARO = energy_share)



# 7. Daten speichern
write_csv(figaro, "outputs/datasets/FIGARO_Energy_Panel_2010_2024.csv")
write_csv2(figaro, "outputs/datasets/ger_FIGARO_Energy_Panel_2010_2024.csv")

rm(figaro_sectors, figaro_totals)
