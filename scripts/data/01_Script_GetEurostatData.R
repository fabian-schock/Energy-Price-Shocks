#Libraries
library(eurostat)
library(tidyverse)
library(readxl)

clean_eurostat_cache()

# two digit - Eurostat-Codes for 27 EU Countries (Greece = EL)
eu27_td <- c("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "EL", "ES", 
          "FI", "FR", "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", 
          "NL", "PL", "PT", "RO", "SE", "SI", "SK")

#Define nace_level_1 (Idea by Gemini)
nace_level_1 <- c(
  "A", "B", "C", "D", "E", "F", "G", "H", "I", "J", 
  "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "TOTAL"
)


Q_QI_Y_raw <- get_eurostat(
  id = "nama_10_a64",
  filters = list(
    na_item = c("P1", "P2", "B1G"),
    unit = c("CP_MEUR", "CLV15_MEUR"),
    nace_r2 = nace_level_1
  )
) %>%
  select(-freq)


D_raw <- get_eurostat(
  id = "nama_10_a64",
  filters = list(
    na_item = c("D1"),
    unit = c("CP_MEUR"),
    nace_r2 = nace_level_1
  )
) %>%
  select(-freq)


K_raw <- get_eurostat(
  id = "nama_10_nfa_st",
  filters = list(
    asset10 = c("N11G"),
    unit = c("CLV15_MEUR"),
    nace_r2 = nace_level_1
  )
) %>%
  select(-freq)

#Check Republic randomly dropped out at 02/09


L_raw <- get_eurostat(
  id = "nama_10_a64_e",
  filters = list(
    na_item = "EMP_DC", 
    unit = "THS_HW",         
    nace_r2 = nace_level_1   
  )
) %>%
  select(-freq)


Pefa_raw <- get_eurostat(
  id = "env_ac_pefa04",
  filters = list(
    indic_pefa = "EPRD_ICNS", 
    nace_r2 = nace_level_1   
  )
) %>%
  select(-freq)


Manu_U_raw <- get_eurostat(
  id = "ei_bsin_q_r2",
  filters = list(
    indic = "BS-ICU-PC",
    s_adj = "NSA"
  )
) %>%
  select(-freq)


P_El_raw <- get_eurostat(
  id = "nrg_pc_205",
  filters = list(
    nrg_cons = "MWH20000-69999",
    tax = "X_TAX",
    currency = c("EUR")
  )
) %>%
  select(-freq)


P_G_raw <- get_eurostat(
  id = "nrg_pc_203",
  filters = list(
    nrg_cons = "GJ100000-999999",
    unit = "KWH",
    tax = "X_TAX",
    currency = c("EUR")
  )
) %>%
  select(-freq)


En_Int_raw <- get_eurostat(
  id = "nrg_ind_ei",
  filters = list(
    unit = "KGOE_TEUR"
  )
) |> filter(nrg_bal == "EI_GDP_CLV15") |>
  select(-freq)


nrg_bal_raw <- get_eurostat(
  id = "nrg_bal_c",
  filters = list(
    unit = "TJ",
    siec = "TOTAL",
    nrg_bal = c("FC_E", "FC_OTH_AF_E", "FC_OTH_FISH_E", "FC_IND_MQ_E", "FC_IND_E", "TI_EHG_E", "TI_GW_E", "NRG_EHG_E", "NRG_GW_E", "FC_IND_CON_E", "FC_TRA_E", "FC_OTH_CP_E", "FC_OTH_NSP_E")
    #Total, A, A, B, C (+B+H), D, F, H, Services
  )
) |>
  select(-freq)



Br_raw <- read_excel("data/RBRTEa.xls", sheet = 2, skip = 2)

  
usd_eur_raw = read_csv("data/ECB Data Portal_20260827104511.csv")

