library(tidyverse)
library(plm)
library(sandwich)


#------------------
#Preparation
#------------------

sec_fac <- read_csv("outputs/decomposition/Sector Decomposition Combined.csv")

nat_fac <- read_csv("outputs/decomposition/National Factor Decomposition Combined.csv") |>
  mutate(sector = "TOTAL")

dc <- bind_rows(sec_fac, nat_fac)

rm(sec_fac, nat_fac)


oecd <- read_csv("outputs/datasets/complete dataset.csv") |>
  select(country, year, sector, P_E_r_O, E_n_O) |>
  rename(P_E_r = P_E_r_O,
         E_n = E_n_O) |>
  filter(as.integer(as.character(year)) < 2016)

figaro <- read_csv("outputs/datasets/complete dataset.csv") |>
  select(country, year, sector, P_E_r_F, E_n_F) |>
  rename(P_E_r = P_E_r_F,
         E_n = E_n_F) |>
  filter(as.integer(as.character(year)) >= 2016)

merge <- bind_rows(oecd, figaro) |>
  arrange(country, year, sector)

rm(oecd, figaro)



rest <- read_csv("outputs/datasets/complete dataset.csv") |>
  select(country, year, sector, P_Oil_r, P_El_r, P_G_r, Y_r, L, g_E, Nat_En_Int, E_phy)


others <- rest |>
  left_join(merge, by = join_by(country, year, sector))


reg_data <- dc |>
  left_join(others, by = join_by(country, year, sector)) |>
  mutate(
    year_num = as.integer(as.character(year)),
    shock_dummy  = if_else(year_num >= 2022, 1, 0),
    fin_cr_dummy = if_else(year_num %in% c(2008, 2009), 1, 0),
    covid_dummy  = if_else(year_num %in% c(2020, 2021), 1, 0),
    y2022  = if_else(year_num == 2022, 1, 0),
    y2023  = if_else(year_num == 2023, 1, 0),
    y2024  = if_else(year_num == 2024, 1, 0),
    cs_id        = interaction(country, sector, drop = TRUE) # Kombinierte Country-Sector ID
  )


reg_panel <- pdata.frame(reg_data, index = c("cs_id", "year"))

rm(merge, dc, rest, others)


reg_panel$g_P_E <- diff(log(reg_panel$P_E_r))
reg_panel$g_P_El <- diff(log(reg_panel$P_El_r))
reg_panel$g_P_G <- diff(log(reg_panel$P_G_r))
reg_panel$g_P_Oil <- diff(log(reg_panel$P_Oil_r))
reg_panel$g_E_n <- diff(log(reg_panel$E_n))


reg_panel$P_E_r <- NULL
reg_panel$P_El_r <- NULL
reg_panel$P_G_r <- NULL
reg_panel$P_Oil_r <- NULL
reg_panel$E_n <- NULL



# 1. Energieintensität für das Jahr 2015 pro Land und Sektor berechnen
sec_en_int_2015 <- reg_panel |>
  filter(sector != "TOTAL", as.integer(as.character(year)) == 2015) |>
  mutate(Sec_En_Int = E_phy / (Y_r * 100)) |>
  select(country, sector, Sec_En_Int)

# 2. Den fixierten 2015er-Wert an das gesamte Panel anspielen
sec_reg_panel <- reg_panel |>
  filter(sector != "TOTAL") |>
  left_join(sec_en_int_2015, by = c("country", "sector")) |>
  filter(sector != "D") |> pdata.frame(index = c("cs_id", "year"))

sec_reg_panel_D <- reg_panel |>
  filter(sector != "TOTAL") |>
  left_join(sec_en_int_2015, by = c("country", "sector")) |> pdata.frame(index = c("cs_id", "year"))


nat_reg_panel <- reg_panel |>
  filter(sector == "TOTAL") |>
  select(-sector) |> pdata.frame(index = c("country", "year"))

reg_panel <- reg_panel |> filter(sector != "D") |> pdata.frame(index = c("cs_id", "year"))
  


rm(sec_en_int_2015, reg_data)


#Visuals Theme
theme_decomposition <- function(base_size = 11, base_family = "sans") {
  theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    theme(
      # --- Titel & Untertitel ---
      plot.title = element_text(
        face = "bold", 
        size = rel(1.25), 
        color = "#132029", 
        margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        size = rel(0.9), 
        color = "#565C66", 
        margin = margin(b = 15)
      ),
      plot.caption = element_text(
        size = rel(0.75), 
        color = "#787E88", 
        hjust = 0, 
        margin = margin(t = 12)
      ),
      
      # --- Rasterlinien & Hintergrund ---
      panel.grid.major.x = element_blank(),             
      panel.grid.minor   = element_blank(),                     
      panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.4),
      panel.background   = element_rect(fill = "white", color = NA),
      plot.background    = element_rect(fill = "white", color = NA),
      
      # --- Achsen ---
      axis.title.x = element_text(
        size = rel(0.9), 
        face = "bold", 
        color = "#343A44", 
        margin = margin(t = 10)
      ),
      axis.title.y = element_text(
        size = rel(0.9), 
        face = "bold", 
        color = "#343A44", 
        angle = 90, 
        margin = margin(r = 10)
      ),
      axis.text = element_text(size = rel(0.85), color = "#454B55"),
      axis.ticks = element_blank(),
      
      # --- Legende ---
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_blank(),
      legend.text = element_text(size = rel(0.85), color = "#343A44"),
      legend.key.size = unit(0.9, "lines"),
      legend.box.margin = margin(t = 20),
      
      # --- Abstände außen ---
      plot.margin = margin(t = 15, r = 15, b = 15, l = 15)
    )
}
