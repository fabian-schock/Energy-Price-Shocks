# --- Plausibilitätsprüfung: Direktvergleich OECD vs. FIGARO im Basisjahr 2015 ---

# 1. Nationale Ebene
check_2015_nat <- inner_join(
  output_national_factorial_decomposition_OECD |> as.data.frame() |> filter(as.numeric(as.character(year)) == 2015),
  output_national_factorial_decomposition_FIGARO |> as.data.frame() |> filter(as.numeric(as.character(year)) == 2015),
  by = c("country", "year"),
  suffix = c("_OECD", "_FIGARO")
) |> 
  mutate(
    diff_c_E   = abs(c_E_OECD - c_E_FIGARO),
    diff_c_M   = abs(c_M_OECD - c_M_FIGARO),
    diff_c_TFP = abs(c_TFP_OECD - c_TFP_FIGARO)
  )

cat("=== NATIONAL DECOMPOSITION (2015 OVERLAP) ===\n")
cat("Mittlere Abweichung c_E  :", round(mean(check_2015_nat$diff_c_E, na.rm = TRUE), 5), "\n")
cat("Mittlere Abweichung c_M  :", round(mean(check_2015_nat$diff_c_M, na.rm = TRUE), 5), "\n")
cat("Mittlere Abweichung c_TFP:", round(mean(check_2015_nat$diff_c_TFP, na.rm = TRUE), 5), "\n\n")

# 2. Sektorebene
check_2015_sec <- inner_join(
  output_sectoral_factorial_decomposition_OECD |> as.data.frame() |> filter(as.numeric(as.character(year)) == 2015),
  output_sectoral_factorial_decomposition_FIGARO |> as.data.frame() |> filter(as.numeric(as.character(year)) == 2015),
  by = c("country", "year", "sector"),
  suffix = c("_OECD", "_FIGARO")
) |> 
  mutate(
    diff_c_E   = abs(c_E_OECD - c_E_FIGARO),
    diff_c_M   = abs(c_M_OECD - c_M_FIGARO),
    diff_c_TFP = abs(c_TFP_OECD - c_TFP_FIGARO)
  )

cat("=== SECTORAL DECOMPOSITION (2015 OVERLAP) ===\n")
cat("Mittlere Abweichung c_E  :", round(mean(check_2015_sec$diff_c_E, na.rm = TRUE), 5), "\n")
cat("Mittlere Abweichung c_M  :", round(mean(check_2015_sec$diff_c_M, na.rm = TRUE), 5), "\n")
cat("Mittlere Abweichung c_TFP:", round(mean(check_2015_sec$diff_c_TFP, na.rm = TRUE), 5), "\n")


library(tidyverse)

# Funktion zur Berechnung von Durchschnittsbeiträgen und relativen Fehlern (2015)
calc_overlap_metrics <- function(df_oecd, df_figaro, group_vars = c("country", "year")) {
  
  # 1. Datensätze für 2015 zusammenführen
  merged <- inner_join(
    df_oecd %>% as.data.frame() %>% filter(as.numeric(as.character(year)) == 2015),
    df_figaro %>% as.data.frame() %>% filter(as.numeric(as.character(year)) == 2015),
    by = group_vars,
    suffix = c("_OECD", "_FIGARO")
  )
  
  # 2. In Langformat bringen für saubere Vektorberechnungen
  long <- merged %>%
    pivot_longer(
      cols = matches("^c_"),
      names_to = c("variable", "source"),
      names_pattern = "(c_.*)_(OECD|FIGARO)",
      values_to = "value"
    ) %>%
    pivot_wider(names_from = source, values_from = value)
  
  # 3. Kennzahlen berechnen
  summary_tbl <- long %>%
    group_by(variable) %>%
    summarise(
      mean_c_OECD   = mean(OECD, na.rm = TRUE),
      mean_c_FIGARO = mean(FIGARO, na.rm = TRUE),
      MAE           = mean(abs(FIGARO - OECD), na.rm = TRUE),
      # Relativer Fehler in % bezogen auf das durchschnittliche OECD-Niveau
      rel_error_pct = (MAE / abs(mean_c_OECD)) * 100,
      .groups = "drop"
    )
  
  return(summary_tbl)
}

# --- Anwendung ---

# 1. Nationale Ebene
metrics_national <- calc_overlap_metrics(
  output_national_factorial_decomposition_OECD,
  output_national_factorial_decomposition_FIGARO
)

# 2. Sektorebene
metrics_sectoral <- calc_overlap_metrics(
  output_sectoral_factorial_decomposition_OECD,
  output_sectoral_factorial_decomposition_FIGARO,
  group_vars = c("country", "year", "sector")
)

# Ergebnisse anzeigen
print("=== NATIONALE EBENE (2015) ===")
print(metrics_national)

print("=== SEKTOREBENE (2015) ===")
print(metrics_sectoral)