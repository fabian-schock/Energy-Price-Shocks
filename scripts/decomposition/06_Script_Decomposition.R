library(tidyverse)
library(plm)


ready_decomp <- read_csv("outputs/datasets/ready for decomposition.csv") %>%
  arrange(country, sector, year)

ready_decomp$panel_id <- paste(ready_decomp$country, ready_decomp$sector, sep = "_")

ready_decomp <- pdata.frame(ready_decomp, index =  c("panel_id", "year"))



#National factor decomposition --> OECD and FIGARO
national_factor_decomp <- ready_decomp |>
  filter(sector == "TOTAL",
         country != "CZ",
         as.integer(as.character(year)) > 2000)


 #OECD
n_f_d_O <- national_factor_decomp |>
  select(-s_K_F, -s_M_F, -s_E_F, -E_n_F, -M_n_F) |>
  filter(as.integer(as.character(year)) < 2023) |>
  mutate(g_M = (Q_n/M_n_O)*g_Q - (E_n_O/M_n_O)*g_E - (Y_n/M_n_O)*g_Y,
         g_A = g_Q - s_K_O * g_K - s_L * g_L - s_E_O * g_E - s_M_O * g_M) |>
  mutate(c_K = (Q_n / Y_n) * s_K_O * g_K,
         c_L = (Q_n / Y_n) * s_L * g_L,
         c_E = ((Q_n / Y_n) * s_E_O - (E_n_O/Y_n)) * g_E,
         c_M = ((Q_n / Y_n) * s_M_O - (M_n_O/Y_n)) * g_M,
         c_TFP = (Q_n / Y_n) * g_A)


output_national_factorial_decomposition_OECD <- n_f_d_O |>
  select(country, year, g_Y, c_K, c_L, c_E, c_M, c_TFP) |>
  mutate(check = c_K + c_L + c_E + c_M + c_TFP) |>
  mutate(check_dif = g_Y - check) |>
  filter(round(check_dif, 10) == 0)

cat(nrow(n_f_d_O), " = ", nrow(output_national_factorial_decomposition_OECD), "?\n")
print("Values add up! NAs got filtered out.")

output_national_factorial_decomposition_OECD <-
  output_national_factorial_decomposition_OECD |>
  select(country, year, g_Y, c_K, c_L, c_E, c_M, c_TFP)



#FIGARO
n_f_d_F <- national_factor_decomp |>
  select(-s_K_O, -s_M_O, -s_E_O, -E_n_O, -M_n_O) |>
  filter(as.integer(as.character(year)) > 2010) |>
  mutate(g_M = (Q_n/M_n_F)*g_Q - (E_n_F/M_n_F)*g_E - (Y_n/M_n_F)*g_Y,
         g_A = g_Q - s_K_F * g_K - s_L * g_L - s_E_F * g_E - s_M_F * g_M) |>
  mutate(c_K = (Q_n / Y_n) * s_K_F * g_K,
         c_L = (Q_n / Y_n) * s_L * g_L,
         c_E = ((Q_n / Y_n) * s_E_F - (E_n_F/Y_n)) * g_E,
         c_M = ((Q_n / Y_n) * s_M_F - (M_n_F/Y_n)) * g_M,
         c_TFP = (Q_n / Y_n) * g_A)


output_national_factorial_decomposition_FIGARO <- n_f_d_F |>
  select(country, year, g_Y, c_K, c_L, c_E, c_M, c_TFP) |>
  mutate(check = c_K + c_L + c_E + c_M + c_TFP) |>
  mutate(check_dif = g_Y - check) |>
  filter(round(check_dif, 10) == 0)

cat(nrow(n_f_d_F), " = ", nrow(output_national_factorial_decomposition_FIGARO), "?\n")
print("Values add up! NAs got filtered out.")

output_national_factorial_decomposition_FIGARO <-
  output_national_factorial_decomposition_FIGARO |>
  select(country, year, g_Y, c_K, c_L, c_E, c_M, c_TFP)






#National sector decomposition


sector_data <- ready_decomp |>
  as.data.frame() |> 
  filter(sector != "TOTAL", country != "CZ") |>
  select(country, year, sector, Y_r, g_Y) |>
  group_by(country, sector) |>
  mutate(Y_r_lag = dplyr::lag(Y_r, n = 1)) |>
  ungroup()


national_Y <- sector_data |>
  group_by(country, year) |>
  summarise(Y_national = sum(Y_r, na.rm = TRUE), .groups = "drop")

national_Y_lag <- sector_data |>
  group_by(country, year) |>
  summarise(Y_national_lag = sum(Y_r_lag, na.rm = TRUE), .groups = "drop")



output_national_sectoral_decomposition <- sector_data |>
  left_join(national_Y, by = c("country", "year")) |>
  left_join(national_Y_lag, by = c("country", "year")) |>
  filter(as.integer(as.character(year)) > 2000) |>
  mutate(c_Y_i = g_Y * ((Y_r_lag / Y_national_lag) + (Y_r / Y_national)) / 2) |>
  select(country, year, sector, c_Y_i) |>
  pivot_wider(
    names_from = sector,
    values_from = c_Y_i) |>
  left_join(national_factor_decomp |> 
              as.data.frame() |>
              select(country, year, g_Y),
              by = c("country", "year")) |>
  mutate(check = A + B + C + D + `F` + H + Services) |>
  mutate(dfl = g_Y / check) |>
  mutate(A = dfl * A,
         B = dfl * B,
         C = dfl * C,
         D = dfl * D,
         `F` = dfl * `F`,
         H = dfl * H,
         Services = dfl * Services) |>
  mutate(across(where(is.numeric), \(x) round(x, 4))) |>
  select(-check, -dfl) |>
  pdata.frame(index =  c("country", "year"))
  






#Sectoral factor decomposition --> OECD and FIGARO
sectoral_factor_decomp <- ready_decomp |>
  filter(sector != "TOTAL",
         country != "CZ")

#OECD
s_f_d_O <- sectoral_factor_decomp |>
  select(-s_K_F, -s_M_F, -s_E_F, -E_n_F, -M_n_F) |>
  filter(as.integer(as.character(year)) < 2023) |>
  mutate(g_M = (Q_n/M_n_O)*g_Q - (E_n_O/M_n_O)*g_E - (Y_n/M_n_O)*g_Y,
         g_A = g_Q - s_K_O * g_K - s_L * g_L - s_E_O * g_E - s_M_O * g_M) |>
  mutate(c_K = (Q_n / Y_n) * s_K_O * g_K,
         c_L = (Q_n / Y_n) * s_L * g_L,
         c_E = ((Q_n / Y_n) * s_E_O - (E_n_O/Y_n)) * g_E,
         c_M = ((Q_n / Y_n) * s_M_O - (M_n_O/Y_n)) * g_M,
         c_TFP = (Q_n / Y_n) * g_A)


output_sectoral_factorial_decomposition_OECD <- s_f_d_O |>
  select(country, year, sector, g_Y, c_K, c_L, c_E, c_M, c_TFP) |>
  mutate(check = c_K + c_L + c_E + c_M + c_TFP) |>
  mutate(check_dif = g_Y - check)

sum(output_sectoral_factorial_decomposition_OECD$check_dif > 0,0001)

output_sectoral_factorial_decomposition_OECD <- filter(output_sectoral_factorial_decomposition_OECD, round(check_dif, 10) == 0)


cat(nrow(s_f_d_O), " = ", nrow(output_sectoral_factorial_decomposition_OECD), "?\n")
print("Values add up! NAs got filtered out. DE Sector B had missing physical Energy Usage from 2003 - 2009")

output_sectoral_factorial_decomposition_OECD <-
  output_sectoral_factorial_decomposition_OECD |>
  select(country, year, sector, g_Y, c_K, c_L, c_E, c_M, c_TFP)



#FIGARO
s_f_d_F <- sectoral_factor_decomp |>
  select(-s_K_O, -s_M_O, -s_E_O, -E_n_O, -M_n_O) |>
  filter(as.integer(as.character(year)) > 2010) |>
  mutate(g_M = (Q_n/M_n_F)*g_Q - (E_n_F/M_n_F)*g_E - (Y_n/M_n_F)*g_Y,
         g_A = g_Q - s_K_F * g_K - s_L * g_L - s_E_F * g_E - s_M_F * g_M) |>
  mutate(c_K = (Q_n / Y_n) * s_K_F * g_K,
         c_L = (Q_n / Y_n) * s_L * g_L,
         c_E = ((Q_n / Y_n) * s_E_F - (E_n_F/Y_n)) * g_E,
         c_M = ((Q_n / Y_n) * s_M_F - (M_n_F/Y_n)) * g_M,
         c_TFP = (Q_n / Y_n) * g_A)


output_sectoral_factorial_decomposition_FIGARO <- s_f_d_F |>
  select(country, year, sector, g_Y, c_K, c_L, c_E, c_M, c_TFP) |>
  mutate(check = c_K + c_L + c_E + c_M + c_TFP) |>
  mutate(check_dif = g_Y - check) |>
  filter(round(check_dif, 10) == 0)

cat(nrow(s_f_d_F), " = ", nrow(output_sectoral_factorial_decomposition_FIGARO), "?\n")
print("Values add up! NAs got filtered out.")

output_sectoral_factorial_decomposition_FIGARO <-
  output_sectoral_factorial_decomposition_FIGARO |>
  select(country, year, sector, g_Y, c_K, c_L, c_E, c_M, c_TFP)

rm(n_f_d_F, n_f_d_O, national_factor_decomp, national_Y, national_Y_lag, ready_decomp, s_f_d_F, s_f_d_O, sector_data, sectoral_factor_decomp)


write.csv(output_national_sectoral_decomposition,
          file.path("outputs/decomposition",
                    "National Sector Decomposition.csv"))

write.csv(output_national_factorial_decomposition_FIGARO,
          file.path("outputs/decomposition",
                    "National Factor Decomposition FIGARO.csv"))

write.csv(output_national_factorial_decomposition_OECD,
          file.path("outputs/decomposition",
                    "National Factor Decomposition OECD.csv"))

write.csv(output_sectoral_factorial_decomposition_FIGARO,
          file.path("outputs/decomposition",
                    "Sector Decomposition FIGARO.csv"))

write.csv(output_sectoral_factorial_decomposition_OECD,
          file.path("outputs/decomposition",
                    "Sector Decomposition OECD.csv"))
