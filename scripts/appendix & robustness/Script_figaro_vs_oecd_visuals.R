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







#==============================================
#Plots
#==============================================

#E Input Contribution Verlauf zeigen (nur Figaro)
#----------------------------------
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

ggsave(
  filename = "Energy Contribution after 2011.png",
  path = "outputs/visuals/descriptives",
  plot = gd_E_line,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)



#Show comparison between Figaro and OECD
#---------------------------------------

#Germany Comparison
comp_colors <- c("FIGARO" = "#E9C46A", "OECD" = "#872659")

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
    caption = "Data in outputs/decomposition/National Factor Decomposition FIGARO.csv & National Factor Decomposition OECD.csv",
    x = "Year",
    y = "Contribution in PP",
    color = NULL
  ) +
  theme_decomposition() +
  guides(color = guide_legend(nrow = 1))

gd_de_inputs_line


#Europe Comparison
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


gd_two_datasets_line <- ggplot(df_em_avg, aes(x = year_num, y = contribution, color = source)) +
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

gd_two_datasets_line


ggsave(
  filename = "Energy Contribution - FIGARO vs. OECD.png",
  path = "outputs/visuals/descriptives",
  plot = gd_two_datasets_line,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)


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

ggsave(
  filename = "Energy Contribution - Merge.png",
  path = "outputs/visuals/descriptives",
  plot = gd_e_spliced_line,
  width = 10,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)




#Timelines, OECD and Figaro - several countries
#----------------------------------------------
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
    caption = "Data in outputs/decomposition/National Factor Decomposition OECD.csv",
    fill = NULL
  ) +
  theme_decomposition() +
  guides(fill = guide_legend())

gd_pl_fac_oecd





#sector D Decomp-Unterschiede zeigen
#-----------------------------------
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

ggsave(
  filename = "decomp_DE_fac_2022_FIGARO.png",
  path = "outputs/visuals/decomposition/sector factor",
  plot = gd_de_2022_figaro,
  width = 8,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)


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

ggsave(
  filename = "decomp_DE_fac_2022_OECD.png",
  path = "outputs/visuals/decomposition/sector factor",
  plot = gd_de_2022_oecd,
  width = 8,               
  height = 6,               
  units = "in",       
  dpi = 300                 
)
