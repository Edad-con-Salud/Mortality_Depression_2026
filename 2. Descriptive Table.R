####Descriptive table####
# We load the database and functions
paquetes <- readRDS("RDS/paquetes.RDS"); paquetes()
save_pretty_graf <- readRDS("RDS/pretty_graf.RDS")
bbdd_long_final_all <- readRDS("RDS/bbdd_deaths_long_all.RDS")

# Variable Preparation (Conversions from the Long Data Type)
bbdd_surv <- bbdd_long_final_all %>%
  mutate(
    bmi_2 = fct_collapse(bmi, "Normal BMI" = "Normal BMI", "Over BMI/Obesity" = c("Over BMI", "Obesity"), "Under BMI" = "Under BMI"),
    condiciones_2 = fct_collapse(condiciones_x, 
                                 "Sin condiciones crónicas" = "Sin condiciones crónicas", 
                                 "Una condición cronica o más" = c("Una condición cronica", "2 o más condiciones crónicas")),
    q1009_sex = relevel(factor(q1009_sex.x), ref = "Women"),#Ref woman
    depre_tv = factor(depre_tv)
  ) %>%
  filter(!is.na(depre_tv))


#### Descritptive database ####
bbdd_resumen <- bbdd_surv %>%
  group_by(ID_ECS) %>%
  mutate(ever_depressed = ifelse(any(depre_tv == "Depression"), "Yes", "No")) %>%
  filter(tstart == 0) %>% # Volvemos a 1 fila por persona
  ungroup()

depre_design_long_resumen <- svydesign(
  ids = ~ID_ECS, 
  weights = ~wpost_country.x, 
  data = bbdd_resumen)

library(effectsize);library(rcompanion); library(esc)
# Descriptive analyses----
# SWB
m_age<-svyby(formula = ~q1011_age, by = ~depre_tv, design = depre_design_long_resumen, FUN = svymean, na.rm=T)
m_age[,2]<-round(m_age[,2], 2)
# Sociodemographics
tab_sex<-table(bbdd_resumen$q1009_sex,bbdd_resumen$depre_tv)
por_sex1<-prop.table(tab_sex[,1])*100
por_sex2<-prop.table(tab_sex[,2])*100
tab_mari<-table(bbdd_resumen$q1012_mar_stat,bbdd_resumen$depre_tv)
por_mari1<-prop.table(tab_mari[,1])*100
por_mari2<-prop.table(tab_mari[,2])*100
tab_high<-table(bbdd_resumen$q1016_highest,bbdd_resumen$depre_tv)
por_high1<-prop.table(tab_high[,1])*100
por_high2<-prop.table(tab_high[,2])*100
# Covariates
tab_smoke<-table(bbdd_resumen$smoke,bbdd_resumen$depre_tv)
por_smoke1<-prop.table(tab_smoke[,1])*100
por_smoke2<-prop.table(tab_smoke[,2])*100
tab_alcoh<-table(bbdd_resumen$alcohol,bbdd_resumen$depre_tv)
por_alcoh1<-prop.table(tab_alcoh[,1])*100
por_alcoh2<-prop.table(tab_alcoh[,2])*100
tab_phys<-table(bbdd_resumen$physical,bbdd_resumen$depre_tv)
por_phys1<-prop.table(tab_phys[,1])*100
por_phys2<-prop.table(tab_phys[,2])*100
tab_bmi<-table(bbdd_resumen$bmi,bbdd_resumen$depre_tv)
por_bmi1<-prop.table(tab_bmi[,1])*100
por_bmi2<-prop.table(tab_bmi[,2])*100
tab_condiciones<-table(bbdd_resumen$condiciones_x,bbdd_resumen$depre_tv)
por_condiciones1<-prop.table(tab_condiciones[,1])*100
por_condiciones2<-prop.table(tab_condiciones[,2])*100


# Chi-square
prop_test_sex<-svychisq(~q1009_sex+depre_tv, design = depre_design_long_resumen);prop_test_sex#Sig
contingency_sex<-svytable(~q1009_sex+depre_tv, design = depre_design_long_resumen)
v_sex<-cramerV(contingency_sex)
prop_test_mari<-svychisq(~q1012_mar_stat+depre_tv, design = depre_design_long_resumen);prop_test_mari#Sig
contingency_mari<-svytable(~q1012_mar_stat+depre_tv, design = depre_design_long_resumen)
v_mari<-cramerV(contingency_mari)
prop_test_high<-svychisq(~q1016_highest+depre_tv, design = depre_design_long_resumen);prop_test_high#Sig
contingency_high<-svytable(~q1016_highest+depre_tv, design = depre_design_long_resumen)
v_high<-cramerV(contingency_high)
prop_test_smoke<-svychisq(~smoke+depre_tv, design = depre_design_long_resumen);prop_test_smoke#NO Sig
prop_test_alcohol<-svychisq(~alcohol+depre_tv, design = depre_design_long_resumen);prop_test_alcohol#Sig
contingency_alcohol<-svytable(~alcohol+depre_tv, design = depre_design_long_resumen)
v_alcohol<-cramerV(contingency_alcohol)
prop_test_physical<-svychisq(~physical+depre_tv, design = depre_design_long_resumen);prop_test_physical#Sig
contingency_phys<-svytable(~physical+depre_tv, design = depre_design_long_resumen)
v_phys<-cramerV(contingency_phys)
prop_test_bmi<-svychisq(~bmi+depre_tv, design = depre_design_long_resumen);prop_test_bmi#Sig
contingency_bmi<-svytable(~bmi+depre_tv, design = depre_design_long_resumen)
v_bmi<-cramerV(contingency_bmi)
prop_test_condiciones<-svychisq(~condiciones_x+depre_tv, design = depre_design_long_resumen);prop_test_condiciones#Sig
contingency_condiciones<-svytable(~condiciones_x+depre_tv, design = depre_design_long_resumen)
v_condiciones<-cramerV(contingency_condiciones)

# T-test
prop_test_age<-svyttest(q1011_age~depre_tv, design = depre_design_long_resumen);prop_test_age#Sig
t_value <- prop_test_age$statistic
df_value <- prop_test_age$parameter
g_hedges_edad<-t_to_d(t_value, df_value)
g_edad<-round(g_hedges_edad[1,1], 2)

#### Generate the descriptive table ####
# Vars names
nombres_tabla<-c("Age: Mean (SD)", "Sex (Men)", "Sex (Women)",  "Highest Level Education (Secondary or upper)", "Highest Level Education (Lower than Secondary)", "Smoke","Never smoke","Alcohol", "No alcohol", "Physical Activity (Low)","Physical Activity (Medium)","Physical Activity (High)","No chronic conditions", "One chronic condition", "Two or more chronic conditions")

# No depre baseline
table_no_depre<-rbind.data.frame(paste(m_age[1,2]," (", round((m_age[1,3]), 2), ")", sep = ""),
                                 paste(tab_sex[1,1]," (", round((por_sex1[1]), 2), ")", sep = ""),
                                 paste(tab_sex[2,1]," (", round((por_sex1[2]), 2), ")", sep = ""),
                                 paste(tab_high[1,1]," (", round((por_high1[1]), 2), ")", sep = ""),
                                 paste(tab_high[2,1]," (", round((por_high1[2]), 2), ")", sep = ""),
                                 paste(tab_smoke[1,1]," (", round((por_smoke1[1]), 2), ")", sep = ""),
                                 paste(tab_smoke[2,1]," (", round((por_smoke1[2]), 2), ")", sep = ""),
                                 paste(tab_alcoh[1,1]," (", round((por_alcoh1[1]), 2), ")", sep = ""),
                                 paste(tab_alcoh[2,1]," (", round((por_alcoh1[2]), 2), ")", sep = ""),
                                 paste(tab_phys[1,1]," (", round((por_phys1[1]), 2), ")", sep = ""),
                                 paste(tab_phys[2,1]," (", round((por_phys1[2]), 2), ")", sep = ""),
                                 paste(tab_phys[3,1]," (", round((por_phys1[3]), 2), ")", sep = ""),
                                 paste(tab_condiciones[1,1]," (", round((por_condiciones1[1]), 2), ")", sep = ""),
                                 paste(tab_condiciones[2,1]," (", round((por_condiciones1[2]), 2), ")", sep = ""), 
                                 paste(tab_condiciones[3,1]," (", round((por_condiciones1[3]), 2), ")", sep = ""));table_no_depre

# Depre baseline
table_depre_baseline<-rbind.data.frame(paste(m_age[2,2]," (", round((m_age[2,3]), 2), ")", sep = ""),
                                       paste(tab_sex[1,2]," (", round((por_sex2[1]), 2), ")", sep = ""),
                                       paste(tab_sex[2,2]," (", round((por_sex2[2]), 2), ")", sep = ""),
                                       paste(tab_high[1,2]," (", round((por_high2[1]), 2), ")", sep = ""),
                                       paste(tab_high[2,2]," (", round((por_high2[2]), 2), ")", sep = ""),
                                       paste(tab_smoke[1,2]," (", round((por_smoke2[1]), 2), ")", sep = ""),
                                       paste(tab_smoke[2,2]," (", round((por_smoke2[2]), 2), ")", sep = ""),
                                       paste(tab_alcoh[1,2]," (", round((por_alcoh2[1]), 2), ")", sep = ""),
                                       paste(tab_alcoh[2,2]," (", round((por_alcoh2[2]), 2), ")", sep = ""),
                                       paste(tab_phys[1,2]," (", round((por_phys2[1]), 2), ")", sep = ""),
                                       paste(tab_phys[2,2]," (", round((por_phys2[2]), 2), ")", sep = ""),
                                       paste(tab_phys[3,2]," (", round((por_phys2[3]), 2), ")", sep = ""),
                                       paste(tab_condiciones[1,2]," (", round((por_condiciones2[1]), 2), ")", sep = ""),
                                       paste(tab_condiciones[2,2]," (", round((por_condiciones2[2]), 2), ")", sep = ""),
                                       paste(tab_condiciones[3,2]," (", round((por_condiciones2[3]), 2), ")", sep = ""));table_depre_baseline




# X2 and T-test
m_diferences<-rbind.data.frame(prop_test_age$statistic[1], prop_test_sex$statistic,0, prop_test_high$statistic,0, prop_test_smoke$statistic,0,prop_test_alcohol$statistic, 0, prop_test_physical$statistic,0,0, prop_test_condiciones$statistic, 0, 0); m_diferences<-round(m_diferences, 2)

# g-hedges and v-cramer
efecctsize_table<-rbind.data.frame(g_edad,v_sex,0, v_high,0,0,0, 0,0, v_phys,0,0, v_condiciones,0,0); efecctsize_table<-round(efecctsize_table, 3)


#### We generate the table ####
tabla_def<-cbind.data.frame("Variables"=nombres_tabla, table_no_depre,table_depre_baseline, m_diferences, efecctsize_table)
names(tabla_def)[2]<-"No depression (N = 3715)";names(tabla_def)[3]<-"Depression (N = 463)";names(tabla_def)[4]<-"X^2/T-Test"; names(tabla_def)[5]<-"Effect size"

export(tabla_def, "Tablas/Depresion/descriptivos_new.xlsx")
