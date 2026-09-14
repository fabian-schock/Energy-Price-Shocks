library(tidyverse)

#Color Template
sector_colors <- c(
  "A"        = "#2D6A4F", 
  "B"        = "#4A2E1A", 
  "C"        = "#708BAE", 
  "D"        = "#E9C46A", 
  "F"        = "#B34E22", 
  "H"        = "#4F5D65", 
  "Services" = "#14233C"
)


factor_colors <- c(
  "TFP"                     = "#2A9D8F",
  "Capital"                 = "#264653",
  "Labour"                  = "#E75F51",
  "Energy input"            = "#E9C46A",
  "Material/Services input" = "#F4A261"
)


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


#Source tables in long format
dc_nat_sec <- read_csv("outputs/decomposition/National Sector Decomposition.csv") %>%
  pivot_longer(
    cols = c("A", "B", "C", "D", "F", "H", "Services"),
    names_to = "sector",
    values_to = "contribution"
  ) %>%
  mutate(
    sector = factor(sector, levels = c("A", "B", "C", "D", "F", "H", "Services"))
  )


dc_sec_fac_FIGARO <- read_csv("outputs/decomposition/Sector Decomposition FIGARO.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )

dc_sec_fac_OECD <- read_csv("outputs/decomposition/Sector Decomposition OECD.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )

dc_sec_fac_comb <- read_csv("outputs/decomposition/Sector Decomposition Combined.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )


dc_nat_fac_FIGARO <- read_csv("outputs/decomposition/National Factor Decomposition FIGARO.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )

dc_nat_fac_OECD <- read_csv("outputs/decomposition/National Factor Decomposition OECD.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )

dc_nat_fac_comb <- read_csv("outputs/decomposition/National Factor Decomposition Combined.csv") %>%
  pivot_longer(
    cols = starts_with("c_"),
    names_to = "component",
    values_to = "contribution"
  ) %>%
  mutate(
    component = case_when(
      component == "c_TFP" ~ "TFP",
      component == "c_K"   ~ "Capital",
      component == "c_L"   ~ "Labour",
      component == "c_E"   ~ "Energy input",
      component == "c_M"   ~ "Material/Services input"
    ),
    component = factor(component, levels = c(
      "TFP", 
      "Capital", 
      "Labour", 
      "Energy input", 
      "Material/Services input"
    ))
  )


#===================================================
#Plots
#====================================================

#Factors National
#---------------

#Factor Timeline Germany 01-24
gd_de_fac <- ggplot((dc_nat_fac_comb |> filter(country == "DE")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Germany",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Factor Decomposition Combined.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_fac


ggsave(
  filename = "decomp_de_fac.png",
  path = "outputs/visuals/decomposition/national factor",
  plot = gd_de_fac,        # Wenn weggelassen, wird der letzte Plot genommen
  width = 10,               # Breite
  height = 6,               # Höhe
  units = "in",             # Einheiten: "in" (Inches), "cm" oder "mm"
  dpi = 300                 # 300 DPI für gestochen scharfe Bildqualität
)



#Factor Timeline Poland 01-24
gd_pl_fac <- ggplot((dc_nat_fac_comb |> filter(country == "PL")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Poland",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Factor Decomposition Combined.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_pl_fac


ggsave(
  filename = "decomp_pl_fac.png",
  path = "outputs/visuals/decomposition/national factor",
  plot = gd_pl_fac,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)



#Factor Timeline Avg 01-24
gd_avg_fac <- ggplot((dc_nat_fac_comb |> group_by(year, component) |>
                              summarise(contribution = mean(contribution, na.rm = TRUE), g_Y = mean(g_Y), .groups = "drop")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Country Average",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Factor Decomposition Combined.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_avg_fac

ggsave(
  filename = "decomp_EU_fac.png",
  path = "outputs/visuals/decomposition/national factor",
  plot = gd_avg_fac,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)


#Four Countries Factor Timeline
country_names <- c(
  "DE" = "Germany",
  "PL" = "Poland",
  "FR" = "France",
  "IT" = "Italy"
)

gd_4countries <- ggplot(
  dc_nat_fac_comb %>% 
    filter(country %in% c("DE", "PL", "FR", "IT")) %>% 
    mutate(
      year_num = as.numeric(as.character(year)),
      country_label = factor(country, levels = c("DE", "PL", "FR", "IT"), labels = country_names)
    ), 
  aes(x = year_num)
) +
  # Stacked Bars & Totallinie
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), 
    width = 0.6, 
    color = "black", 
    linewidth = 0.8
  ) +
  
  # Skalierung
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(as.numeric(as.character(dc_nat_fac_FIGARO$year)), na.rm = TRUE), 
      max(as.numeric(as.character(dc_nat_fac_FIGARO$year)), na.rm = TRUE), 
      by = 2
    )
  ) +
  
  # Faceting: 4 Länder nebeneinander (2x2 Grid ist meist am lesbarsten)
  facet_wrap(~ country_label, ncol = 2) +
  
  # Beschriftung
  labs(
    title = "Yearly growth decomposition by factor (Selected Countries)",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Factor Decomposition Combined.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  
  # Theme-Anpassungen speziell für Facets
  theme(
    strip.background = element_rect(fill = "#F3F4F6", color = NA),
    strip.text = element_text(face = "bold", size = rel(0.95), color = "#111111")
  ) +
  guides(fill = guide_legend(nrow = 1))

gd_4countries



#Sector Contributions National
#--------------------

#Europe Average
df_sec_avg <- dc_nat_sec %>%
  # Europa-Durchschnitt berechnen
  group_by(year, sector) %>%
  summarise(
    contribution = mean(contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  
  # Gesamtwachstum als Summe der sauberen Sektor-Durchschnitte
  group_by(year) %>%
  mutate(g_Y = sum(contribution)) %>%
  ungroup()

gd_sec_avg <- ggplot(df_sec_avg, aes(x = year)) +
  # Gestapelte Sektor-Balken
  geom_col(aes(y = contribution, fill = sector), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  
  # Querstrich für Gesamtwachstum (g_Y)
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y),
    width = 0.6, color = "red", linewidth = 0.6
  ) +
  
  scale_fill_manual(values = sector_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(df_sec_avg$year, na.rm = TRUE),
      max(df_sec_avg$year, na.rm = TRUE),
      by = 2
    )
  ) +
  labs(
    title = "Yearly growth decomposition by sector, Europe Average",
    subtitle = "Contribution by sector, line = total output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Sector Decomposition.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend(nrow = 1))

gd_sec_avg


ggsave(
  filename = "decomp_EU_sec.png",
  path = "outputs/visuals/decomposition/national sector",
  plot = gd_sec_avg,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)


#Germany
df_sec_de <- dc_nat_sec %>%
  filter(country == "DE") %>%
  group_by(year) %>%
  mutate(g_Y = sum(contribution, na.rm = TRUE)) %>%
  ungroup()

gd_sec_de <- ggplot(df_sec_de, aes(x = year)) +
  # Gestapelte Sektor-Balken
  geom_col(aes(y = contribution, fill = sector), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  
  # Querstrich für Gesamtwachstum (g_Y)
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y),
    width = 0.6, color = "red", linewidth = 0.6
  ) +
  
  scale_fill_manual(values = sector_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(df_sec_de$year, na.rm = TRUE),
      max(df_sec_de$year, na.rm = TRUE),
      by = 2
    )
  ) +
  labs(
    title = "Yearly growth decomposition by sector, Germany",
    subtitle = "Contribution by sector, line = total output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Sector Decomposition.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend(nrow = 1))

gd_sec_de





#Sectoral Factor Timeline/Single Year e.g. in DE
#-----------------------------------
#Germany
gd_de_2019 <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2019)), aes(x = sector)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Sectoral growth decomposition in Germany (2019)",
    subtitle = "Contribution by factor, line = total sector output growth",
    x = "Sector",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/Sector Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2019


gd_de_2022 <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2022)), aes(x = sector)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Sectoral growth decomposition in Germany (2022), FIGARO",
    subtitle = "Contribution by factor, line = total sector output growth",
    x = "Sector",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/Sector Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2022

ggsave(
  filename = "decomp_DE_fac_2022.png",
  path = "outputs/visuals/decomposition/sector factor",
  plot = gd_de_2022,
  width = 9,               
  height = 5,               
  units = "in",       
  dpi = 300                 
)


gd_de_2023_figaro <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2023)), aes(x = sector)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Sectoral growth decomposition in Germany (2023), FIGARO",
    subtitle = "Contribution by factor, line = total sector output growth",
    x = "Sector",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/Sector Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2023_figaro


gd_de_2024_figaro <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2024)), aes(x = sector)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Sectoral growth decomposition in Germany (2024), FIGARO",
    subtitle = "Contribution by factor, line = total sector output growth",
    x = "Sector",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/Sector Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2024_figaro


#regression in anderem script
