library(tidyverse)
library(plm)

#Read Data
complete_base <- read_csv("outputs/datasets/complete base.csv") %>%
  arrange(country, sector, year)


summary(complete_base$En_Sh_OECD)
summary(complete_base$En_Sh_FIGARO)

#Calculate E and M nominal (FIGARO vs. OECD)
complete <- complete_base |>
  mutate(E_n_F = QI_n * En_Sh_FIGARO,
         E_n_O = QI_n * En_Sh_OECD,
         M_n_F = QI_n - E_n_F,
         M_n_O = QI_n - E_n_O) |>
  select(-QI_n) |>
  rename(P_Oil_n = P_oil_n)


#Calculate Prices
complete <- complete |>
  mutate(P_E_n_F = E_n_F/E_phy,
         P_E_n_O = E_n_O/E_phy,
         P_E_r_F = P_E_n_F/P_Q,
         P_E_r_O = P_E_n_O/P_Q,
         P_Oil_r = P_Oil_n / P_Q,
         P_El_r = P_El_n / P_Q,
         P_G_r = P_G_n / P_Q)



#Panel
complete$panel_id <- paste(complete$country, complete$sector, sep = "_")
ready_decomp <- pdata.frame(complete, index = c("panel_id", "year"))

# Add growth rates
ready_decomp$g_Q <- diff(log(ready_decomp$Q_r))
ready_decomp$g_Y <- diff(log(ready_decomp$Y_r))
ready_decomp$g_K <- diff(log(ready_decomp$K))
ready_decomp$g_L <- diff(log(ready_decomp$L))
ready_decomp$g_E <- diff(log(ready_decomp$E_phy))


#Calculate Income Shares s (Törnqvist-Average)
ready_decomp$s_L   <- ((ready_decomp$D_n / ready_decomp$Q_n) + plm::lag(ready_decomp$D_n / ready_decomp$Q_n)) / 2

ready_decomp$s_E_F <- ((ready_decomp$E_n_F / ready_decomp$Q_n) + plm::lag(ready_decomp$E_n_F / ready_decomp$Q_n)) / 2
ready_decomp$s_E_O <- ((ready_decomp$E_n_O / ready_decomp$Q_n) + plm::lag(ready_decomp$E_n_O / ready_decomp$Q_n)) / 2

ready_decomp$s_M_F <- ((ready_decomp$M_n_F / ready_decomp$Q_n) + plm::lag(ready_decomp$M_n_F / ready_decomp$Q_n)) / 2
ready_decomp$s_M_O <- ((ready_decomp$M_n_O / ready_decomp$Q_n) + plm::lag(ready_decomp$M_n_O / ready_decomp$Q_n)) / 2


ready_decomp$s_K_F <- 1 - (ready_decomp$s_L + ready_decomp$s_E_F + ready_decomp$s_M_F)
ready_decomp$s_K_O <- 1 - (ready_decomp$s_L + ready_decomp$s_E_O + ready_decomp$s_M_O)




#Defining different data sets
complete <- ready_decomp |>
  filter(as.integer(as.character(year)) > 1999) |>
  filter(!(country == "RO" & year == 2003),
         !(country == "BG" & year == 2012),
         !(country == "HU" & year == 2007))

ready_decomp <- ready_decomp |>
  select(country, sector, year, g_Q, g_Y, g_K, g_L, g_E, s_K_F, s_K_O, s_L, s_E_F, s_E_O, s_M_F, s_M_O, Q_n, Y_n, Y_r, E_n_F, E_n_O, M_n_F, M_n_O) |>
  filter(as.integer(as.character(year)) > 1999) |>
  filter(!(country == "RO" & year == 2003),
         !(country == "BG" & year == 2012),
         !(country == "HU" & year == 2007))


write_csv(
  complete,
  file.path(
    "outputs/datasets",
    "complete dataset.csv"
  )
)

write_csv(
  ready_decomp,
  file.path(
    "outputs/datasets",
    "ready for decomposition.csv"
  )
)

rm(ready_decomp, complete_base)
