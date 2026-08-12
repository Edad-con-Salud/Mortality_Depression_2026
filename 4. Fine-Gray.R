###### Fine Gray ######
# Load previous packages and fucntions
paquetes <- readRDS("RDS/paquetes.RDS"); paquetes()
save_pretty_graf <- readRDS("RDS/pretty_graf.RDS")
bbdd_long_final<- readRDS("RDS/bbdd_deaths_long.RDS")

# Create the Surv object for competing risks (0 = Alive, 1 = Circulatory System, 2 = Other Diseases)
bbdd_surv <- bbdd_long_final %>%
  mutate(causa_muerte_num = case_when(
    death_event == 0 ~ 0,
    causa_muerte == "Circulatory System" ~ 1,
    TRUE ~ 2),
    causa_muerte_num = factor(case_when(
      death_event == 0 ~ "Censored",
      causa_muerte == "Circulatory System" ~ "CVD",
      TRUE ~ "Other_Causes"
    ), levels = c("Censored", "CVD", "Other_Causes")),
    q1009_sex.x = factor(q1009_sex.x),
    q1009_sex.x = relevel(q1009_sex.x, ref = "Women")) %>% 
  rename(Depression = depre_tv,
         Age = q1011_age,
         Gender= q1009_sex.x,
          Highest_educational_level=  q1016_highest,
         Smoking = smoke,
         Alcohol = alcohol,
         Physical_Activity= physical,
         Chronic_conditions = condiciones_x)

 # If there are NAs in tstart, tstop, or the event, finegray will fail
bbdd_surv <- bbdd_surv %>% 
  filter(!is.na(tstart), !is.na(tstop), !is.na(causa_muerte_num))

# We execute the fine-gray models
#### CVD ####
df_fg_cvd <- finegray(Surv(tstart, tstop, causa_muerte_num) ~ ., 
                      data = bbdd_surv, 
                      etype = "CVD", id = ID_ECS) 

# Weighted Cox model (wpost = fgwt)
modelo_fg_cvd <- coxph(
  Surv(fgstart, fgstop, fgstatus) ~ Depression + Age + Gender + 
    Highest_educational_level + Smoking + Alcohol + Physical_Activity + Chronic_conditions,
  data = df_fg_cvd,
  weights = fgwt,
  id = ID_ECS
)

sum_cvd<-summary(modelo_fg_cvd)

#### Other ####
df_fg_others <- finegray(Surv(tstart, tstop, causa_muerte_num) ~ ., 
                         data = bbdd_surv,etype = "Other_Causes" , id = ID_ECS)


# Weighted Cox model (wpost = fgwt)
modelo_fg_others <- coxph(
  Surv(fgstart, fgstop, fgstatus) ~ Depression + Age + Gender + 
    Highest_educational_level + Smoking + Alcohol + Physical_Activity + Chronic_conditions,
  data = df_fg_others,
  weights = fgwt,
  id = ID_ECS
)

sum_no_cvd<-summary(modelo_fg_others)

# We extract sHR for the table
extraer_shr <- function(modelo) {
  s <- summary(modelo)
  res <- cbind.data.frame(
    Variable = rownames(s$coefficients),
    sHR_conf = paste0(round(s$conf.int[,1], 2), " (", 
                      round(s$conf.int[,3], 2), "-", 
                      round(s$conf.int[,4], 2), ")"),
    p_value = round(s$coefficients[,6], 3)
  )
  return(res)
}

# Final tables
tab_cvd <- extraer_shr(modelo_fg_cvd); tab_cvd
tab_others <- extraer_shr(modelo_fg_others); tab_others

export(tab_cvd, "Tablas/Depresion/FineGray_CVD_Dynamic.xlsx")
export(tab_others, "Tablas/Depresion/FineGray_Others_Dynamic.xlsx")

#### Assumptions ####
# Proportionality test for competitive risk (CVD)
test_fg_ph <- cox.zph(modelo_fg_cvd)
print(test_fg_ph)

ph_cvd_graf<-ggcoxzph(test_fg_ph)
grafico_final <- wrap_plots(ph_cvd_graf, ncol = 2)
ggsave("Tablas/Depresion/resultado_final_cvd.png", 
      plot = grafico_final, 
      width = 10, 
      height = 14, # Ajusta esto según cuántas variables tengas
      device = "png") # PDF suele manejar mejor el texto largo que PNG

export(round(test_fg_ph$table,4), "Tablas/Depresion/ph_CVD.xlsx")
save_pretty_graf(ph_cvd_graf, "Tablas/Depresion/graf_cvd.png")

# Proportionality test for competitive risk (Others)
test_fg_ph_other <- cox.zph(modelo_fg_others)
print(test_fg_ph_other)

ph_cvd_graf_other<-ggcoxzph(test_fg_ph_other)
grafico_final_other <- wrap_plots(ph_cvd_graf_other, ncol = 2)
ggsave("Tablas/Depresion/resultado_final_cvd_other.png", 
       plot = grafico_final_other, 
       width = 10, 
       height = 14, # Ajusta esto según cuántas variables tengas
       device = "png") # PDF suele manejar mejor el texto largo que PNG


export(round(test_fg_ph_other$table,4), "Tablas/Depresion/ph_other.xlsx")
# Multicollineality
vif_cvd<-vif(modelo_fg_cvd);vif_cvd
vif_other<-vif(modelo_fg_others); vif_other

vif_comp<-cbind(vif_cvd, vif_other)
export(round(vif_comp,4), "Tablas/Depresion/vif_comp.xlsx")
