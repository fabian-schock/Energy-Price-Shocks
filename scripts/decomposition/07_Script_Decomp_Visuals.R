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
      panel.grid.major.x = element_blank(),                       # Keine vertikalen Linien
      panel.grid.minor   = element_blank(),                       # Keine Feinraster
      panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.4), # Dezente Y-Linien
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


#Tables in long format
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

# Plots

#Sector Factor Germany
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
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2022_oecd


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
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_2024_figaro


#Factor Timeline Germany
gd_de_fac_figaro <- ggplot((dc_nat_fac_FIGARO |> filter(country == "DE")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Germany (FIGARO)",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_fac_figaro



gd_de_fac_oecd <- ggplot((dc_nat_fac_OECD |> filter(country == "DE")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Germany (OECD)",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_de_fac_oecd


#Factor Timeline Poland
gd_pl_fac_figaro <- ggplot((dc_nat_fac_FIGARO |> filter(country == "PL")), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Poland (FIGARO)",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_pl_fac_figaro



gd_pl_fac_oecd <- ggplot((dc_nat_fac_OECD |> filter(country == "PL", as.integer(as.character(year)) > 2010)), aes(x = year)) +
  geom_col(aes(y = contribution, fill = component), width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_errorbar(
    aes(ymin = g_Y, ymax = g_Y), width = 0.6, color = "black", linewidth = 0.8) +
  scale_fill_manual(values = factor_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Yearly growth decomposition by factor, Poland (OECD)",
    subtitle = "Contribution by factor, line = total national output growth",
    x = "Year",
    y = "Contribution in PP",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_pl_fac_oecd




#Input Share comparison
# 1. Daten filtern, kombinieren und kennzeichnen
df_em_de <- bind_rows(
  dc_nat_fac_FIGARO %>% filter(country == "DE") %>% mutate(source = "FIGARO"),
  dc_nat_fac_OECD   %>% filter(country == "DE") %>% mutate(source = "OECD")
) %>%
  filter(component %in% c("Energy input", "Material/Services input"))

# 2. Plot: Gestapelte Inputs im Vergleich (FIGARO vs OECD)
gd_de_inputs_comp <- ggplot(df_em_de, aes(x = factor(year), y = contribution, fill = component)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  scale_fill_manual(values = factor_colors) +
  scale_x_discrete(
    breaks = seq(
      min(as.numeric(as.character(df_em_de$year))), 
      max(as.numeric(as.character(df_em_de$year))), 
      by = 2
    )
  ) +
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ source, ncol = 1) +  
  labs(
    title = "Intermediate Inputs Growth Contribution: FIGARO vs. OECD (Germany)",
    subtitle = "Direct comparison of Energy and Material/Services input contributions over time",
    x = "Year",
    y = "Contribution in PP",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend(nrow = 1))


gd_de_inputs_comp



# Line Comparison
comp_colors <- c("FIGARO" = "#1B2A4A", "OECD" = "#D46A29")

gd_de_inputs_line <- ggplot(df_em_de, aes(x = as.numeric(as.character(year)), y = contribution, color = source)) +
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = comp_colors) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(
    breaks = seq(
      min(as.numeric(as.character(df_em_de$year))), 
      max(as.numeric(as.character(df_em_de$year))), 
      by = 2
    )) +
  facet_wrap(~ component, ncol = 1, scales = "free_y") +
  labs(
    title = "Intermediate Inputs Contribution by Source (Germany)",
    subtitle = "Comparing FIGARO vs. OECD trajectories for Energy and Material/Services inputs",
    x = "Year",
    y = "Contribution in PP",
    color = NULL
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_de_inputs_line

