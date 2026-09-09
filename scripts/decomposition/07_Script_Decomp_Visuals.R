library(tidyverse)

#Color Template
sector_colors <- c(
  "A"        = "#2D6A4F", 
  "B"        = "#4A2E1A", 
  "C"        = "#457B9D", 
  "D"        = "#E9C46A", 
  "F"        = "#C66F29", 
  "H"        = "#4F5D65", 
  "Services" = "#000000"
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
        color = "#111111", 
        margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        size = rel(0.9), 
        color = "#555555", 
        margin = margin(b = 15)
      ),
      plot.caption = element_text(
        size = rel(0.75), 
        color = "#777777", 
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
        color = "#333333", 
        margin = margin(t = 10)
      ),
      axis.title.y = element_text(
        size = rel(0.9), 
        face = "bold", 
        color = "#333333", 
        angle = 90, 
        margin = margin(r = 10)
      ),
      axis.text = element_text(size = rel(0.85), color = "#444444"),
      axis.ticks = element_blank(),
      
      # --- Legende ---
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_blank(),
      legend.text = element_text(size = rel(0.85), color = "#333333"),
      legend.key.size = unit(0.9, "lines"),
      legend.box.margin = margin(t = 20),
      
      # --- Abstände außen ---
      plot.margin = margin(t = 15, r = 15, b = 15, l = 15)
    )
}


#Source tables in long format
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




#===================================================
#Plots
#====================================================

#General
#-------

#Factor Timeline Germany
gd_de_fac_figaro <- ggplot((dc_nat_fac_FIGARO |> filter(country == "DE")), aes(x = year)) +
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
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_fac_figaro



#Factor Timeline Poland
gd_pl_fac_figaro <- ggplot((dc_nat_fac_FIGARO |> filter(country == "PL")), aes(x = year)) +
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
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_pl_fac_figaro


#Factor Timeline Avg
gd_avg_fac <- ggplot((dc_nat_fac_FIGARO |> group_by(year, component) |>
                              summarise(contribution = mean(contribution, na.rm = TRUE), g_Y = mean(g_Y), .groups = "drop")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Unweighted Country Average",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_avg_fac


#Four Countries Factor Timeline
country_names <- c(
  "DE" = "Germany",
  "PL" = "Poland",
  "FR" = "France",
  "IT" = "Italy"
)

gd_4countries_figaro <- ggplot(
  dc_nat_fac_FIGARO %>% 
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
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  
  # Theme-Anpassungen speziell für Facets
  theme(
    strip.background = element_rect(fill = "#F3F4F6", color = NA),
    strip.text = element_text(face = "bold", size = rel(0.95), color = "#111111")
  ) +
  guides(fill = guide_legend(nrow = 1))

gd_4countries_figaro



#E Input Verlauf zeigen
gd_E_line <- ggplot(dc_nat_fac_FIGARO %>%
                      filter(component == "Energy input") %>% group_by(year, component) %>%
                      summarise(contribution = mean(contribution, na.rm = TRUE), .groups = "drop"), aes(x = year, y = contribution, color = component)) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(as.numeric(as.character(dc_nat_fac_FIGARO$year)), na.rm = TRUE), 
      max(as.numeric(as.character(dc_nat_fac_FIGARO$year)), na.rm = TRUE), 
      by = 2
    )
  ) +
  labs(
    title = "Energy Input Contribution over time (country average)",
    subtitle = "Average growth contributions from Energy inputs",
    x = "Year",
    y = "Contribution in PP (Mean)",
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv"
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_E_line




#Show comparison between Figaro and OECD
#---------------------------------------

#E Input Timeline
df_em_avg <- bind_rows(
  dc_nat_fac_FIGARO %>% mutate(source = "FIGARO"),
  dc_nat_fac_OECD   %>% mutate(source = "OECD")
) %>%
  filter(component == "Energy input") %>%
  group_by(source, year, component) %>%
  summarise(
    contribution = mean(contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(year_num = as.numeric(as.character(year)))

comp_colors <- c("FIGARO" = "#E9C46A", "OECD" = "#872659")

gd_all_inputs_line <- ggplot(df_em_avg, aes(x = year_num, y = contribution, color = source)) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = comp_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(df_em_avg$year_num), 
      max(df_em_avg$year_num), 
      by = 2
    )
  ) +
  labs(
    title = "Energy Input Contribution by Source (Country Average)",
    subtitle = "Comparing average FIGARO vs. OECD trajectories for Energy inputs",
    x = "Year",
    y = "Contribution in PP (Mean)",
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv & National Factor Decomposition OECD.csv",
    color = NULL
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_all_inputs_line


<<<<<<< HEAD
#Untereinander decomp zeigen ("in D verschieden aber sonst fast gleich)
=======
#Untereinander decomp zeigen
>>>>>>> 4880b0938dba0b9b7bc35bacf76f97ac333d79f9

#sector D Decomp-Unterschiede zeigen (danach?)
gd_de_2022_figaro <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2022)), aes(x = sector)) +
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

gd_de_2022_figaro


gd_de_2022_oecd <- ggplot((dc_sec_fac_OECD |> filter(country == "DE", year == 2022)), aes(x = sector)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Sectoral growth decomposition in Germany (2022), OECD",
    subtitle = "Contribution by factor, line = total sector output growth",
    x = "Sector",
    y = "Contribution in PP",
    caption = "Data in outputs/decomposition/Sector Decomposition OECD.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2022_oecd




#E Input Timeline
df_em_avg <- bind_rows(
  dc_nat_fac_FIGARO %>% mutate(source = "FIGARO"),
  dc_nat_fac_OECD   %>% mutate(source = "OECD")
) %>%
  filter(component == "Energy input") %>%
  group_by(source, year, component) %>%
  summarise(
    contribution = mean(contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(year_num = as.numeric(as.character(year)))

comp_colors <- c("FIGARO" = "#E9C46A", "OECD" = "#872659")

gd_all_inputs_line <- ggplot(df_em_avg, aes(x = year_num, y = contribution, color = source)) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = comp_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(df_em_avg$year_num), 
      max(df_em_avg$year_num), 
      by = 2
    )
  ) +
  labs(
    title = "Energy Input Contribution by Source (Country Average)",
    subtitle = "Comparing average FIGARO vs. OECD trajectories for Energy inputs",
    x = "Year",
    y = "Contribution in PP (Mean)",
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv & National Factor Decomposition OECD.csv",
    color = NULL
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_all_inputs_line


#Dataset Splice
df_e_spliced <- bind_rows(
  dc_nat_fac_OECD   %>% filter(as.numeric(as.character(year)) <= 2016) %>% mutate(source = "OECD (<=2016)"),
  dc_nat_fac_FIGARO %>% filter(as.numeric(as.character(year)) >= 2016) %>% mutate(source = "FIGARO (>=2016)")
) %>%
  filter(component == "Energy input") %>%
  group_by(source, year, component) %>%
  summarise(
    contribution = mean(contribution, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    year_num = as.numeric(as.character(year)),
    # Reihenfolge in der Legende festlegen
    source = factor(source, levels = c("OECD (<=2016)", "FIGARO (>=2016)"))
  )

spliced_colors <- c(
  "OECD (<=2016)"   = "#872659", # Lila
  "FIGARO (>=2016)" = "#E9C46A"  # Gelb
)

gd_e_spliced_line <- ggplot(df_e_spliced, aes(x = year_num, y = contribution, color = source, group = source)) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  
  # Farben & Achsen
  scale_color_manual(values = spliced_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(
    breaks = seq(
      min(df_e_spliced$year_num), 
      max(df_e_spliced$year_num), 
      by = 2
    )
  ) +
g
  labs(
    title = "Spliced Energy Input Contribution (Country Average)",
    subtitle = "Connecting OECD time series (up to 2016) with FIGARO (from 2016 onwards)",
    x = "Year",
    y = "Contribution in PP (Mean)",
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv & OECD.csv",
    color = NULL
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_e_spliced_line



#combined decomp zeigen, erklären dass für regressionen genutzt aber robustness checks mit figaro only

#regression in anderem script




#Sector Differences
#------------------

#National Sector Timeline (DIfferent Countries)

#Sectoral Factor Timeline e.g. in DE



#-----------------------------------
#Sectoral Details???? D ausschließen?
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


gd_de_2022_figaro <- ggplot((dc_sec_fac_FIGARO |> filter(country == "DE", year == 2022)), aes(x = sector)) +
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

gd_de_2022_figaro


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
