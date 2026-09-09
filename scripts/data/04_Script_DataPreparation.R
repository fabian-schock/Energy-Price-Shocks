source("scripts/data/01_Script_GetEurostatData.R")
source("scripts/data/02_Script_GetOECDData.R")
source("scripts/data/03_Script_GetFigaroData.R")



#Define Service Aggregation
service_sectors <- c("E", "G", LETTERS[9:21])


#Process raw data sets (prepare for join)

Q_QI_Y_prc = Q_QI_Y_raw %>%
  mutate(
    # map names
    item_base = case_when(
      na_item == "P1"  ~ "Q",
      na_item == "P2"  ~ "QI",
      na_item == "B1G" ~ "Y",
      TRUE ~ na_item #bleibt sonst gleich
    ),
    # Suffix (CP = nominal, CLV = real)
    suffix = case_when(
      str_detect(unit, "^CP")  ~ "_n",
      str_detect(unit, "^CLV") ~ "_r",
      TRUE ~ "" #sonst kein suffix
    ),
    # change na_item
    na_item = paste0(item_base, suffix)
  ) %>%
  select(-item_base, -suffix, -unit) 


D_prc = D_raw |>
  mutate(na_item = "D_n") |>
  select(-unit) 


K_prc <- K_raw |>
  mutate(asset10 = "K") |>
  select(-unit) |>
  rename(na_item = asset10)


L_prc <- L_raw |>
  mutate(na_item = "L") |>
  select(-unit)


Manu_U_prc <- Manu_U_raw |>
  select(-indic, -s_adj) |>
  mutate(nace_r2 = "C")|>
  group_by(time = year(time), geo, nace_r2) |>
  summarize(values = mean(values)) |>
  mutate(na_item = "U", values = values/100) |>
  mutate(time = as.Date(time))


En_Int_prc <- En_Int_raw |>
  select(-unit, -nrg_bal) |>
  mutate(sector = "TOTAL", 
         time = year(time)) |>
  rename(Nat_En_Int = values,
         year = time,
         country = geo)



#----------



# aggregate energy balances

nrg_bal_aggr <- nrg_bal_raw %>%
  # 1. Erst ins Breitformat bringen, um zeilenübergreifend pro Jahr & Land zu rechnen
  pivot_wider(
    names_from = nrg_bal,
    values_from = values
  ) %>%
  
  # 2. Neue Spalten/Sektoren berechnen (NA-Werte sicherheitshalber mit 0 ersetzen)
  mutate(
    A = coalesce(FC_OTH_AF_E, 0) + coalesce(FC_OTH_FISH_E, 0),
    B = FC_IND_MQ_E,
    C = FC_IND_E - (coalesce(FC_IND_MQ_E, 0) + coalesce(FC_IND_CON_E, 0)),
    D = TI_EHG_E + TI_GW_E + NRG_EHG_E + NRG_GW_E,
    F_Sektor = FC_IND_CON_E, # "F" genannt (F_Sektor zur Vermeidung von Konflikten mit TRUE/FALSE)
    H = FC_TRA_E,
    Services = coalesce(FC_OTH_CP_E, 0) + coalesce(FC_OTH_NSP_E, 0),
    TOTAL = A + B + C + D + F_Sektor + H + Services
  ) %>%
  
  # 3. Nur die neu erstellten Sektoren und Gruppierungsvariablen behalten
  select(geo, time, A, B, C, D, F_Sektor, H, Services, TOTAL) %>%
  
  # 4. Wieder ins ursprüngliche Langformat umwandeln
  pivot_longer(
    cols = c(A, B, C, D, F_Sektor, H, Services, TOTAL),
    names_to = "nrg_bal",
    values_to = "values"
  ) %>%
  
  # 5. Spaltennamen für F wieder zurücksetzen
  mutate(nrg_bal = ifelse(nrg_bal == "F_Sektor", "F", nrg_bal)) %>%
  
  mutate(time = year(time)) %>%
  rename(sector = nrg_bal,
         E_phy = values,
         country = geo,
         year = time)



#-----------

#Prices

Br_prc <- Br_raw |>
  rename(year = Date) |>
  mutate(year = year(year)) |>
  filter(year >= 1999)
  

usd_eur_prc <- usd_eur_raw |>
  rename(year = 'TIME PERIOD') |>
  select(-DATE)


oil_calc <- left_join(Br_prc,  usd_eur_prc) |>
  mutate(P_oil_n = `Europe Brent Spot Price FOB (Dollars per Barrel)` / `US dollar/Euro ECB reference exchange rate (EXR.A.USD.EUR.SP00.A)`) |>
  select(-`Europe Brent Spot Price FOB (Dollars per Barrel)`, -`US dollar/Euro ECB reference exchange rate (EXR.A.USD.EUR.SP00.A)`)


P_El_prc <- P_El_raw |>
  select(-siec, -nrg_cons, -unit, -tax, -currency) |>
  filter(geo %in% eu27_td) |>
  rename(P_El_n = values, country = geo) |>
  group_by(country, year = year(time)) |>
  summarize(P_El_n = mean(P_El_n)) 


P_G_prc <- P_G_raw |>
  select(-siec, -nrg_cons, -unit, -tax, -currency) |>
  filter(geo %in% eu27_td) |>
  rename(P_G_n = values, country = geo) |>
  group_by(country, year = year(time)) |>
  summarize(P_G_n = mean(P_G_n))



lapply(list(D_prc$time, L_prc$time, K_prc$time, Q_QI_Y_prc$time, Manu_U_prc$time), class)


#Remove unnessecary objects
remove(D_raw, Pefa_raw, En_Int_raw, K_raw, L_raw, Manu_U_raw, Q_QI_Y_raw, 
       P_El_raw, P_G_raw, Br_raw, Br_prc, usd_eur_raw)



#Panel ohne Preise und Energy Set:

no_pr_nrg_long <- bind_rows(Q_QI_Y_prc, D_prc, K_prc, L_prc, Manu_U_prc) |>
  filter(
    year(time) > 1994,
    year(time) < 2025,
    geo %in% eu27_td
  )


no_pr_nrg_wide_aggr <- no_pr_nrg_long |>
  mutate(
    nace_r2 = if_else(nace_r2 %in% service_sectors, "Services", nace_r2)
  ) %>%
  
  group_by(geo, time, nace_r2, na_item) %>% 
  summarise(
    values = sum(values, na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = na_item,
    values_from = values
  ) |>
  filter(geo != "MT") |>
  mutate(time = year(time)) |>
  rename(country = geo, year = time, sector = nace_r2)
  

#Remove unnessecary objects
remove(D_prc, K_prc, L_prc, Manu_U_prc, Q_QI_Y_prc, 
file_info, nrg_bal_raw, no_pr_nrg_long, P_El_raw, P_G_raw, energy_panel)


#Add Prices

no_nrg_wide_aggr <- no_pr_nrg_wide_aggr |>
  left_join(P_El_prc, 
            by = join_by(year, country)) |>
  left_join(P_G_prc,
            by = join_by(year, country)) |>
  left_join(oil_calc,
            by = join_by(year))
  

remove(oil_calc, P_El_prc, P_G_prc, no_pr_nrg_wide_aggr)


wide_aggr <- no_nrg_wide_aggr |>
  left_join(nrg_bal_aggr,
            by = join_by(country, year, sector)) |>
  left_join(En_Int_prc,
            by = join_by(country, year, sector)) |>
  filter(year >= 2000)

remove(no_nrg_wide_aggr, En_Int_prc, nrg_bal_aggr)


wide_aggr[wide_aggr == 0] <- NA

#wide_aggr_noNAs <- wide_aggr |>
  #mutate(P_Y = Y_n / Y_r) |>
  #select(-QI_r) |>
  #mutate(Q_r = coalesce(Q_r, Q_n / P_Y))

wide_aggr_noNAs <- wide_aggr |>
  mutate(
    P_Y = Y_n / Y_r,
    P_Q = Q_n / Q_r
  ) |>
  # 1. Nationalen Gesamtwert P_Y pro Land & Jahr holen
  left_join(
    wide_aggr |> 
      mutate(P_Y = Y_n / Y_r) |> 
      filter(sector == "TOTAL") |> 
      select(country, year, P_Y_nat_total = P_Y),
    by = c("country", "year")
  ) |>
  # 2. EU-Gesamtdurchschnitt von P_Y pro Jahr holen
  left_join(
    wide_aggr |> 
      mutate(P_Y = Y_n / Y_r) |> 
      filter(sector == "TOTAL") |> 
      group_by(year) |> 
      summarise(P_Y_EU_total = mean(P_Y, na.rm = TRUE), .groups = "drop"),
    by = "year"
  ) |>
  # 3. Branchenspezifischen EU-Durchschnitt für P_Q berechnen
  group_by(sector, year) |>
  mutate(P_Q_EU_sector = mean(P_Q, na.rm = TRUE)) |>
  ungroup() |>
  # 4. Anpassen, zusammenführen und Q_r füllen
  mutate(
    P_Q_adj = P_Q_EU_sector * (P_Y_nat_total / P_Y_EU_total),
    P_Q     = coalesce(P_Q, P_Q_adj),
    Q_r     = coalesce(Q_r, Q_n / P_Q)
  ) |>
  select(-P_Q_EU_sector, -P_Y_nat_total, -P_Y_EU_total, -P_Q_adj)

remove(no_nrg_wide_aggr, En_Int_prc, nrg_bal_aggr)




complete_base <- wide_aggr_noNAs |>
  left_join(
    figaro |> select(year, country, sector, En_Sh_FIGARO),
    by = join_by(year, country, sector)
  ) |>
  left_join(
    oecd |> select(year, country, sector, En_Sh_OECD),
    by = join_by(year, country, sector)
  ) |>
  filter(!country %in% c("MT", "DK", "SE"))
  

write_csv(
  complete_base,
  file.path(
    "outputs/datasets",
    "complete base.csv"
  )
)

saveRDS(
  complete_base,
  file.path(
    "outputs/datasets",
    "complete base.rds"
  )
)
gc()