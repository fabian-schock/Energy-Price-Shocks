prices <- read_csv("outputs/datasets/complete dataset.csv") |>
  select(country, year, P_El_r, P_G_r, P_Oil_r, P_El_n, P_G_n, P_Oil_n)

ready_decomp <- read_csv("outputs/datasets/ready for decomposition.csv") |>
  filter(country != "CZ")

complete_base <- read_csv("outputs/datasets/complete base.csv") |>
  filter(country != "CZ")


library(tidyverse)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)



#Theme Template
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

# Farbpalette definieren (monochrom ausgehend von #14233C)
energy_colors <- c(
  "Oil" = "#14233C", # Dunkelster Ton
  "Gas"         = "#3B5E8C", # Mittlerer Ton
  "Electricity"         = "#A5B9D0"  # Helles Blau/Schiefer
)


# Countries in data

available <- ready_decomp |>
  distinct(country) |>
  mutate(available = TRUE)


# EU map

eu_countries <- c(
  "AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI",
  "FR", "DE", "EL", "HU", "IE", "IT", "LV", "LT", "LU",
  "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE"
)

# Natural Earth country data
world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

# ISO-2 codes aus Natural Earth
eu_map <- world |>
  filter(iso_a2_eh %in% eu_countries) |>
  mutate(
    country = iso_a2_eh,
    available = country %in% (
      ready_decomp |>
        distinct(country) |>
        pull(country) |>
        str_trim() |>
        str_to_upper() |>
        recode(EL = "GR")
    )
  )


#-------------------
# Plots
# ------------------

#Available Countries
countries <- ggplot(eu_map) +
  geom_sf(
    data = world,
    fill = "#F7F7F7",
    color = "#D0D0D0",
    linewidth = 0.3
  ) +
  geom_sf(
    aes(fill = available),
    color = "white",
    linewidth = 0.4
  ) +
  scale_fill_manual(
    values = c(
      "TRUE" = "#14233C",
      "FALSE" = "#C0C0C0"
    ),
    name = NULL
  ) +
  coord_sf(
    xlim = c(-12, 35),
    ylim = c(34, 72),
    expand = FALSE
  ) +
  theme_void() 

ggsave(
  filename = "available countries.png",
  path = "outputs/visuals/descriptives",
  plot = countries,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)


#Prices
df_pr_r <- prices %>%
  filter(year >= 2015) %>%
  group_by(year) %>%
  summarise(
    Oil         = mean(P_Oil_n, na.rm = TRUE),
    Gas         = mean(P_G_n, na.rm = TRUE),
    Electricity = mean(P_El_n, na.rm = TRUE)
  ) %>%
  mutate(
    Oil         = (Oil / Oil[year == 2015]) * 100,
    Electricity = (Electricity / Electricity[year == 2015]) * 100,
    Gas         = (Gas / Gas[year == 2015]) * 100,
  ) %>%
  pivot_longer(
    cols = c(Oil, Gas, Electricity),
    names_to = "Energy_Source",
    values_to = "Index"
  )

pr_r <- ggplot(df_pr_r, aes(x = year, y = Index, color = Energy_Source)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = energy_colors) +
  scale_x_continuous(breaks = seq(2015, max(df_pr_r$year), by = 1)) +
  labs(
    title = "Real Energy Price Indices (2015 = 100)",
    x = "Year",
    y = "Price Index",
    color = "Energy Source",
    caption = "Data in outputs/datasets/complete dataset.csv"
  ) +
  theme_decomposition()

pr_r

ggsave(
  filename = "Energy Prices.png",
  path = "outputs/visuals/descriptives",
  plot = pr_r,
  width = 7,               
  height = 5,               
  units = "in",       
  dpi = 300                 
)


df_pr_n <- prices %>%
  filter(year >= 2015) %>%
  group_by(year) %>%
  summarise(
    Oil         = mean(P_Oil_n, na.rm = TRUE),
    Gas         = mean(P_G_n, na.rm = TRUE),
    Electricity = mean(P_El_n, na.rm = TRUE)
  ) %>%
  mutate(
    Electricity = (Electricity / Electricity[year == 2015]) * 100,
    Gas         = (Gas / Gas[year == 2015]) * 100,
    Oil         = (Oil / Oil[year == 2015]) * 100
  ) %>%
  pivot_longer(
    cols = c(Oil, Gas, Electricity),
    names_to = "Energy_Source",
    values_to = "Index"
  )

pr_n <- ggplot(df_pr_n, aes(x = year, y = Index, color = Energy_Source)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = energy_colors) +
  scale_x_continuous(breaks = seq(2015, max(df_plot$year), by = 1)) +
  labs(
    title = "Nominal Energy Price Indices (2015 = 100)",
    x = "Year",
    y = "Price Index",
    color = "Energy Source",
    caption = "Data in outputs/datasets/complete dataset.csv"
  ) +
  theme_decomposition()

pr_n


ready_decomp |> distinct(country) |> print(n=23)


#Physical Energy Input
E_Phy_Input <- complete_base %>%
  filter(year >= 2002, sector == "TOTAL") %>%
  ggplot(aes(x = year, y = E_phy)) +
  scale_y_continuous(
    labels = label_number(scale = 1e-6, suffix = "M") # 2.0M statt 2000000
  ) +
  annotate("rect", xmin = 2021, xmax = Inf, ymin = -Inf, ymax = Inf, fill = "#132029", alpha = 0.1) +
  stat_summary(fun = mean, geom = "line", color = "#E9C46A", linewidth = 1, na.rm = TRUE) +
  geom_vline(xintercept = 2021, linetype = "dashed", color = "#132029", linewidth = 0.8) +
  coord_cartesian(ylim = c(1000000, 2500000)) +
  labs(
    x = "Year",
    y = "Energy Input in TJ",
    title = "Physical Energy Input - Country Average",
    caption = "Data in outputs/datasets/complete base.csv"
  ) +
  theme_decomposition()

E_Phy_Input

ggsave(
  filename = "Physical Energy Input.png",
  path = "outputs/visuals/descriptives",
  plot = E_Phy_Input,
  width = 9,               
  height = 4.8,               
  units = "in",       
  dpi = 300                 
)
