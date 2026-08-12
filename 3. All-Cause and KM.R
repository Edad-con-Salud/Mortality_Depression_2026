# Create the All-cause Table and KM graph #

#####Database and functions####
paquetes <- readRDS("RDS/paquetes.RDS"); paquetes()
save_pretty_graf <- readRDS("RDS/pretty_graf.RDS")
bbdd_long_final_all <- readRDS("RDS/bbdd_deaths_long_all.RDS")

# Variable Preparation (Conversions from the Long Data Type)
bbdd_surv <- bbdd_long_final_all %>%
  mutate(
    bmi_2 = fct_collapse(bmi, "Normal BMI" = "Normal BMI", "Over BMI/Obesity" = c("Over BMI", "Obesity"), "Under BMI" = "Under BMI"),
    condiciones_x = fct_collapse(condiciones_x, 
                                 "No chronic conditions" = "Sin condiciones crónicas", 
                                 "One or more chronic conditions" = c("Una condición cronica", "2 o más condiciones crónicas")),
    q1009_sex = relevel(factor(q1009_sex.x), ref = "Women"),
    depre_tv = factor(depre_tv)
  ) %>%
  filter(!is.na(depre_tv))%>% 
  rename(Depression = depre_tv,
         Age = q1011_age,
         Gender= q1009_sex.x,
         Highest_educational_level=  q1016_highest,
         Smoking = smoke,
         Alcohol = alcohol,
         Physical_Activity= physical,
         Chronic_conditions = condiciones_x)

# Survey Design
depre_design_long <- svydesign(
  ids = ~ID_ECS, 
  weights = ~wpost_country.x, 
  data = bbdd_surv
)

####Fitting the all-cause Dynamic Cox Model (Time-Varying)####
#  We use Surv(tstart, tstop, event)
cox_depre_tv <- svycoxph(
  Surv(tstart, tstop, death_event == 1) ~ Depression + Age + Gender + 
    Highest_educational_level + Smoking + Alcohol + Physical_Activity + Chronic_conditions,
  design = depre_design_long
)


cox_summ <- summary(cox_depre_tv)
print(cox_summ)

# We generate the table for all-cause
sHR <- round(cox_summ$coefficients[, "exp(coef)"], 2)
sHR_lower <- round(cox_summ$conf.int[, "lower .95"], 2)
sHR_upper <- round(cox_summ$conf.int[, "upper .95"], 2)
sHR_conf <- paste(sHR, " (", sHR_lower, "-", sHR_upper, ")", sep = "")
p_value <- round(cox_summ$coefficients[, "Pr(>|z|)"], 3)

tabla_depre <- cbind.data.frame(Variable = rownames(cox_summ$coefficients), sHR_conf, p_value); tabla_depre
export(tabla_depre, "Tablas/Depresion/all_cox_long.xlsx")


####Kaplan-Meier####

# We fit a simple Cox model to the graph (using only the variable of interest)
fit_for_plot <- coxph(Surv(tstart, tstop, death_event == 1) ~ Depression, 
                      data = bbdd_surv, weights = wpost_country.x)

# We generate the fitted curves
new_df <- data.frame(Depression = levels(bbdd_surv$Depression))

rownames(new_df)<-levels(bbdd_surv$Depression)

fit_curves <- survfit(Surv(tstart, tstop, death_event == 1) ~ Depression, 
                      data = bbdd_surv, weights = wpost_country.x)

res_summary <- summary(fit_for_plot)

# We generate the cox summary table for the graph
hr_val <- round(res_summary$conf.int[1, "exp(coef)"], 2)
hr_lower <- round(res_summary$conf.int[1, "lower .95"], 2)
hr_upper <- round(res_summary$conf.int[1, "upper .95"], 2)
p_val <- round(res_summary$coefficients[1, "Pr(>|z|)"], 3)

etiqueta_hr <- paste0("HR: ", hr_val, " (95% CI: ", hr_lower, "-", hr_upper, "; ", "p-value = ", p_val, ")")

# Log-rank test
p_logrank <- res_summary$sctest["pvalue"]

p_label <- ifelse(p_logrank < 0.001, "Log-rank p-value < 0.001", 
                  paste0("Log-rank p-value = ", round(p_logrank, 3)))

# We generate the plot
graf <- ggsurvplot(
  fit_curves,
  data = bbdd_surv,
  legend.labs = levels(bbdd_surv$Depression),
  palette = c("#2E9FDF", "#E74C3C"),
  conf.int = TRUE,
  risk.table = TRUE,
  risk.table.height = 0.20,
  risk.table.col = "strata",
  xlim = c(0, 11),
  ylim = c(0, 1),
  break.time.by = 2,
  ggtheme = theme_bw(),
  xlab = "Years of follow-up",
  ylab = "Survival probability",
  tables.theme = theme_cleantable()
)

# Include the HR and log-rank
graf$plot <- graf$plot + 
  annotate("text", x = 1, y = 0.10, label = p_label, 
           hjust = 0, size = 4.5, fontface = "italic")

print(graf)

#save_pretty_graf(graf, "Tablas/Depresion/km_depre_dynamic.png")

####Assumptions of the model####
# Proportionality Test (Based on Schoenfeld residuals)
test_ph <- cox.zph(cox_depre_tv)
print(test_ph) 
plot(test_ph)
variables<-c("Depression", "Age", "Sex", "Highest", "Smoke", "Alcohol", "Physical", "Chronic conditions", "Global")
test_ph_x<-cbind(as.data.frame(variables), round(test_ph$table,4))
export(test_ph_x, "Tablas/Depresion/ph_all.xlsx")

# Influence Test (Outliears)
lineal_graf<-ggcoxdiagnostics(cox_depre_tv, type = "dfbeta",
                 linear.predictions = FALSE, ggtheme = theme_bw()); lineal_graf
print(lineal_graf)
save_pretty_graf(lineal_graf, "Tablas/Depresion/lineal_graf.png")

# Multicollinearity (VIF)
vif_total <- vif(cox_depre_tv)
print(vif_total)
export(round(vif_total,2), "Tablas/Depresion/vif_all.xlsx")
