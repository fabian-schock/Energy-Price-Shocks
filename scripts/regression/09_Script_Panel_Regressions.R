library(lmtest)
library(sjPlot)
library(modelsummary)
library(webshot2)

source("scripts/regression/08_Script_Reg_Preparation.R")

#-----------------------------
#Regressions
#-----------------------------


#Base Effects on g_Y
#-------------------

#Shock-Dummy
g_Y_dummy_no_controlls <- plm(g_Y ~ shock_dummy, 
                              data = reg_panel, model = "pooling")

tab_model(g_Y_dummy_no_controlls)



g_Y_dummy_fe_ind <- plm(g_Y ~ shock_dummy + fin_cr_dummy + covid_dummy, 
                        data = reg_panel, 
                        model = "within", 
                        effect = "individual")



g_Y_dummy_re <- plm(g_Y ~ shock_dummy + fin_cr_dummy + covid_dummy, 
                    data = reg_panel, model = "random")

phtest(g_Y_dummy_fe_ind, g_Y_dummy_re)

pbgtest(g_Y_dummy_re)
pcdtest(g_Y_dummy_re, test = "cd")

tab_model(g_Y_dummy_re)

tab_model(g_Y_dummy_fe_ind, g_Y_dummy_re,
          dv.labels = c("Fixed Effects", "Random Effects"),
          p.style = "stars",
          show.ci = FALSE,
          show.se = TRUE)


tab_model(g_Y_dummy_fe_ind, g_Y_dummy_re,
          vcov.fun = "vcovSCC",
          dv.labels = c("Fixed Effects", "Random Effects"),
          p.style = "stars",
          show.ci = FALSE,
          show.se = TRUE)

print("Wachstum während und nach Energiepreisschock 2PP kleiner als außerhalb der FInanz/Corona Krise!")



#Year Dummies
g_Y_year <- plm(g_Y ~ y2022 + y2023 + y2024 + fin_cr_dummy,
                data = reg_panel, model = "random", random.method = "nerlove")

g_Y_year_fe <- plm(g_Y ~ y2022 + y2023 + y2024 + fin_cr_dummy,
                data = reg_panel, model = "within")

phtest(g_Y_year_fe, g_Y_year)
pbgtest(g_Y_year)
pcdtest(g_Y_year, test = "cd")

tab_model(
  g_Y_year, 
  vcov.fun = "vcovSCC",
  title = "Random Effects Model"
)

p <- modelplot(g_Y_year, vcov = plm::vcovSCC) +
  theme_minimal() +
  labs(title = "Regressionskoeffizienten mit Driscoll-Kraay Standardfehlern") |>
  ggsave("outputs/panel regression/test2.png", plot = p, width = 7, height = 4, dpi = 300)


g_Y_year_d <- plm(g_Y ~ y2022 + y2023 + y2024 + fin_cr_dummy + covid_dummy,
                  data = sec_reg_panel_D, 
                  model = "random", 
                  random.method = "nerlove")


tab_model(g_Y_year_d)


#Calculated Prices, OUT
g_Y_P_no_controlls <- plm(g_Y ~ g_P_E, 
                          data = reg_panel, model = "pooling")

tab_model(g_Y_P_no_controlls)


g_Y_P_with_controlls  <- plm(g_Y ~ g_P_E + fin_cr_dummy + covid_dummy, 
                             data = reg_panel, model = "pooling")

tab_model(g_Y_P_with_controlls)



g_Y_P_lag <- plm(g_Y ~ lag(g_P_E, 1) + fin_cr_dummy, 
                 data = reg_panel, model = "random")



pbgtest(g_Y_P_lag)
pcdtest(g_Y_P_lag, test = "cd")

tab_model(g_Y_P_lag, vcov.fun = "vcovSCC")


g_Y_P_lag <- plm(g_Y ~ lag(g_P_E, 1), 
                 data = reg_panel, model = "within")


tab_model(g_Y_P_lag, vcov.fun = "vcovSCC")



g_Y_P_lag2 <- plm(g_Y ~ lag(g_P_E, 2), 
                  data = reg_panel, model = "random")


tab_model(g_Y_P_lag2)


g_Y_P_lag3 <- plm(g_Y ~ lag(g_P_E, 3), 
                  data = reg_panel, model = "random")


tab_model(g_Y_P_lag3)




#Gas

g_Y_gas_with_controlls  <- plm(g_Y ~ g_P_G + fin_cr_dummy + covid_dummy, 
                               data = reg_panel, model = "pooling")

tab_model(g_Y_gas_with_controlls)


g_Y_gas_re  <- plm(g_Y ~ g_P_G + fin_cr_dummy + covid_dummy, 
                   data = reg_panel, model = "random")
tab_model(g_Y_gas_re)


g_Y_gas_lag <- plm(g_Y ~ lag(g_P_G, 1), 
                   data = reg_panel, model = "random")

tab_model(g_Y_gas_lag, vcov.fun = "vcovSCC") ###


g_Y_gas_lag2 <- plm(g_Y ~ lag(g_P_G, 2), 
                    data = reg_panel, model = "random")

tab_model(g_Y_gas_lag2, vcov.fun = "vcovSCC") ###


g_Y_gas_lag_12 <- plm(g_Y ~ lag(g_P_G, 1) + lag(g_P_G, 2), 
                      data = reg_panel, model = "random")

tab_model(g_Y_gas_lag_12, vcov.fun = "vcovSCC")


g_Y_gas <- plm(g_Y ~ g_P_G, 
               data = reg_panel, model = "random")

tab_model(g_Y_gas, vcov.fun = "vcovSCC")




#Gas LP

lp_results <- data.frame()

for (h in 0:3) {
  
  data_h <- reg_panel %>%
    group_by(country, sector) %>%
    mutate(
      g_Y_h =  dplyr::lead(g_Y, h)
    ) %>%
    ungroup() %>%
    filter(!is.na(g_Y_h),
           !is.na(g_P_G))
  
  model_h <- plm(
    g_Y_h ~ g_P_G,
    data = data_h,
    model = "random",
    random.method = "nerlove"
  )
  
  coef_h <- coeftest(
    model_h,
    vcov = vcovSCC(model_h)
  )
  
  lp_results <- rbind(
    lp_results,
    data.frame(
      horizon = h,
      beta = coef_h["g_P_G", "Estimate"],
      se = coef_h["g_P_G", "Std. Error"],
      p_value = coef_h["g_P_G", "Pr(>|t|)"]
    )
  )
}

lp_results <- lp_results %>%
  mutate(
    lower = beta - 1.96 * se,
    upper = beta + 1.96 * se
  )

ggplot(lp_results, aes(x = horizon, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.2,
    fill = "#14233C"
  ) +
  geom_line(linewidth = 1.2,
            color = "#14233C") +
  labs(
    x = "Years after shock",
    y = "Estimated effect on output growth",
    title = "Dynamic effect of gas price growth on output growth",
    caption = "Data in outputs/panel regression/...",
  ) + 
  theme_decomposition()






#Oil
g_Y_oil <- plm(g_Y ~ g_P_Oil, 
               data = reg_panel, model = "random")


tab_model(g_Y_oil)



g_Y_oil_dummies <- plm(g_Y ~ g_P_Oil + fin_cr_dummy + covid_dummy, 
                       data = reg_panel, model = "random")


tab_model(g_Y_oil_dummies)



g_Y_oil_lag <- plm(g_Y ~ lag(g_P_Oil, 1) + fin_cr_dummy + covid_dummy, 
                   data = reg_panel, model = "random")


tab_model(g_Y_oil_lag)




g_Y_oil_lag2 <- plm(g_Y ~ lag(g_P_Oil, 2) + fin_cr_dummy + covid_dummy, 
                    data = reg_panel, model = "random")


tab_model(g_Y_oil_lag2)



g_Y_oil_lag3 <- plm(g_Y ~ lag(g_P_Oil, 3) + fin_cr_dummy + covid_dummy, 
                    data = reg_panel, model = "random")


tab_model(g_Y_oil_lag3)



g_Y_oil_lag_comb <- plm(g_Y ~ lag(g_P_Oil, 1) + lag(g_P_Oil, 2) + lag(g_P_Oil, 3) + fin_cr_dummy + covid_dummy, 
                        data = reg_panel, model = "random")


tab_model(g_Y_oil_lag_comb)



g_Y_oil_lag_01 <- plm(g_Y ~ g_P_Oil + lag(g_P_Oil, 1) + fin_cr_dummy + covid_dummy, 
                      data = reg_panel, model = "random")


tab_model(g_Y_oil_lag_01)




#Electricity
g_Y_El_lag_cont <- plm(g_Y ~ lag(g_P_El, 1) + fin_cr_dummy + covid_dummy, 
                       data = reg_panel, model = "random")


tab_model(g_Y_El_lag_cont)



g_Y_El_lag <- plm(g_Y ~ lag(g_P_El, 1), 
                  data = reg_panel, model = "random")


tab_model(g_Y_El_lag)




g_Y_El_lag2 <- plm(g_Y ~ lag(g_P_El, 2), 
                   data = reg_panel, model = "random")


tab_model(g_Y_El_lag2)


#Local Projection? Bzw. IRF?




#Base Effects on TFP
#-------------------
c_TFP_dummies <- plm(c_TFP ~ y2022 + y2023 + y2024, 
                     data = reg_panel, model = "random")

tab_model(c_TFP_dummies)


c_TFP_dummies_cont <- plm(c_TFP ~ y2022 + y2023 + y2024 + fin_cr_dummy, 
                          data = reg_panel, model = "pooling")

tab_model(c_TFP_dummies_cont) 


c_TFP_dummies_cont <- plm(c_TFP ~ y2022 + y2023 + y2024 + fin_cr_dummy, 
                          data = reg_panel, model = "random", random.method = "nerlove")

tab_model(c_TFP_dummies_cont)




c_TFP_gas_lag <- plm(c_TFP ~ lag(g_P_G, 1), 
                     data = reg_panel, model = "random")

tab_model(c_TFP_gas_lag)



c_TFP_gas_lag_cont <- plm(c_TFP ~ lag(g_P_G, 1) + fin_cr_dummy + covid_dummy, 
                          data = reg_panel, model = "random")

tab_model(c_TFP_gas_lag_cont)



c_TFP_gas_lag_comp <- plm(c_TFP ~ lag(g_P_G, 1) + lag(g_P_G, 2), 
                          data = reg_panel, model = "random")

tab_model(c_TFP_gas_lag_comp)




c_TFP_el_lag <- plm(c_TFP ~ lag(g_P_El, 1), 
                    data = reg_panel, model = "random", random.method = "nerlove")

tab_model(c_TFP_el_lag) ##



c_TFP_el_lag_cont <- plm(c_TFP ~ lag(g_P_El, 1) + fin_cr_dummy + covid_dummy, 
                         data = reg_panel, model = "random")

tab_model(c_TFP_el_lag_cont)




#Base Effects on g_E
#-------------------
g_E_dummies <- plm(g_E ~ y2022 + y2023 + y2024 , 
                   data = reg_panel, model = "random", random.method = "nerlove")

tab_model(g_E_dummies)



g_E_gas_lag <- plm(g_E ~ lag(g_P_G, 1), 
                   data = reg_panel, model = "random")

tab_model(g_E_gas_lag)



g_E_gas_lag_cont <- plm(g_E ~ lag(g_P_G, 1) + fin_cr_dummy + covid_dummy, 
                        data = reg_panel, model = "random")

tab_model(g_E_gas_lag_cont)



g_E_gas_complete <- plm(g_E ~ g_P_G + lag(g_P_G, 1) + lag(g_P_G, 2), 
                        data = reg_panel, model = "random", random.method = "nerlove")

tab_model(g_E_gas_complete)



#Base Effects on c_K
#-------------------
c_K_dummies <- plm(c_K ~ y2022 + y2023 + y2024 , 
                   data = reg_panel, model = "random")

tab_model(c_K_dummies)


c_K_gas_lag_comp <- plm(c_K ~ lag(g_P_G, 1) + lag(g_P_G, 2), 
                        data = reg_panel, model = "random")

tab_model(c_K_gas_lag_comp)


c_K_el_lag_comp <- plm(c_K ~ lag(g_P_El, 1) + lag(g_P_El, 2), 
                       data = reg_panel, model = "random")

tab_model(c_K_el_lag_comp)


c_K_oil_lag_comp <- plm(c_K ~ lag(g_P_Oil, 1) + lag(g_P_Oil, 2), 
                        data = reg_panel, model = "random")

tab_model(c_K_oil_lag_comp)



#Base Effects on g_E_n
#-------------------
g_E_n_dummies <- plm(g_E_n ~ y2022 + y2023 + y2024 , 
                     data = reg_panel, model = "random")

tab_model(g_E_n_dummies)


g_E_n_gas_lag_comp <- plm(g_E_n ~ lag(g_P_G, 1) + lag(g_P_G, 2), 
                          data = reg_panel, model = "random")

tab_model(g_E_n_gas_lag_comp)



g_E_n_el_lag_comp <- plm(g_E_n ~ lag(g_P_El, 1) + lag(g_P_El, 2), 
                         data = reg_panel, model = "within", effect = "twoways")

tab_model(g_E_n_el_lag_comp, vcov.fun = "vcovHC")

pbgtest(g_E_n_el_lag_comp)
pcdtest(g_E_n_el_lag_comp, test = "cd")



g_E_n_oil_lag_comp <- plm(g_E_n ~ lag(g_P_Oil, 1) + lag(g_P_Oil, 2), 
                          data = reg_panel, model = "random")

tab_model(g_E_n_oil_lag_comp)




#----------------------

#Interaction Effects
#-------------------
int_dummy <- plm(g_Y ~ shock_dummy*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                 data = sec_reg_panel, model = "within", effect = "individual")

tab_model(int_dummy) ##


int_dummy_r <- plm(g_Y ~ shock_dummy*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                   data = sec_reg_panel, model = "random")

tab_model(int_dummy_r) ##

phtest(int_dummy, int_dummy_r)




int_2023 <- plm(g_Y ~ y2023:Sec_En_Int, 
                data = sec_reg_panel, model = "within", effect = "individual")

int_2023_r <- plm(g_Y ~ y2023:Sec_En_Int, 
                  data = sec_reg_panel, model = "random")

phtest(int_2023, int_2023_r)


tab_model(int_2023_r)
tab_model(phtest(int_2023, int_2023_r))


int_years <- plm(g_Y ~ y2022*Sec_En_Int + y2023*Sec_En_Int + y2024*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                 data = sec_reg_panel, model = "random", random.method = "nerlove")

tab_model(int_years)


int_gas <- plm(g_Y ~ lag(g_P_G, 1)*Sec_En_Int + fin_cr_dummy + covid_dummy, 
               data = sec_reg_panel, model = "within", effect = "individual")

tab_model(int_gas)



#With D

int_dummy_D <- plm(g_Y ~ shock_dummy*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                   data = sec_reg_panel_D, model = "random")

tab_model(int_dummy_D) ##


int_2023_D <- plm(g_Y ~ y2023:Sec_En_Int + fin_cr_dummy + covid_dummy, 
                  data = sec_reg_panel_D, model = "within", effect = "individual")

tab_model(int_2023_D)

int_2022_D <- plm(g_Y ~ y2022:Sec_En_Int + fin_cr_dummy + covid_dummy, 
                  data = sec_reg_panel_D, model = "within", effect = "individual")

tab_model(int_2022_D)



int_years_D <- plm(g_Y ~ y2022*Sec_En_Int + y2023*Sec_En_Int + y2024*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                   data = sec_reg_panel_D, model = "within", effect = "individual")

tab_model(int_years_D)


int_years_D <- plm(g_Y ~ y2022*Sec_En_Int + y2023*Sec_En_Int + y2024*Sec_En_Int + fin_cr_dummy + covid_dummy, 
                   data = sec_reg_panel_D, model = "random", random.method = "nerlove")

tab_model(int_years_D)






#----------------------------------------------------------------

# Compare Manu and Services
data_sec_C <- sec_reg_panel |> 
  filter(sector == "C") |> pdata.frame(index = c("cs_id", "year"))
data_services <- sec_reg_panel |> 
  filter(sector == "Services") |> pdata.frame(index = c("cs_id", "year"))

fit_sec_C <- plm(g_Y ~ lag(g_P_G, 1) + fin_cr_dummy + covid_dummy,
                 data = data_sec_C, model = "random", random.method = "nerlove")

fit_services <- plm(g_Y ~ lag(g_P_G, 1) +  fin_cr_dummy + covid_dummy, 
                    data = data_services, model = "random",random.method = "nerlove")

tab_model(fit_sec_C, fit_services, 
          dv.labels = c("Manufacturing", "Services"),
          show.ci = FALSE, show.se = TRUE)



# With Multiple Lags
fit_sec_C_2 <- plm(g_Y ~ g_P_G + lag(g_P_G, 1) + lag(g_P_G, 2) + fin_cr_dummy + covid_dummy, 
                   data = data_sec_C, model = "random", random.method = "nerlove")

fit_services_2 <- plm(g_Y ~ g_P_G + lag(g_P_G, 1) + lag(g_P_G, 2) + fin_cr_dummy + covid_dummy, 
                      data = data_services, model = "random",random.method = "nerlove")

tab_model(fit_sec_C_2, fit_services_2, 
          dv.labels = c("Manufacturing", "Services"),
          show.ci = FALSE, show.se = TRUE)




# With Year Dummies
fit_sec_C_y <- plm(g_Y ~ y2022 + y2023 + y2024 + fin_cr_dummy + covid_dummy, 
                   data = data_sec_C, model = "random", random.method = "nerlove")

fit_services_y <- plm(g_Y ~ y2022 + y2023 + y2024 + fin_cr_dummy + covid_dummy, 
                      data = data_services, model = "random",random.method = "nerlove")

tab_model(fit_sec_C_y, fit_services_y, 
          dv.labels = c("Manufacturing", "Services"),
          show.ci = FALSE, show.se = TRUE)






#Alle Tabellen in Word Outputten:
#tab_model(..., ...,
         # dv.labels = c("..."),
         # p.style = "stars", show.ci = FALSE, show.se = TRUE,
          #file = "regressionsergebnisse.doc")
