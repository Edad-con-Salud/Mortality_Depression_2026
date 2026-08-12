#### Functions ####
#We generate the supplementary functions
paquetes_death<-function(){
  library(xlsx)
  library(rJava)
  library(dplyr)
  library(rio)
  library(stringr)
  library(survival)
  library(survey)
  library(jskm)
  library(forcats)
  library(tidyr)
  library(emmeans)
  library(tidyverse)
  library(survminer)
  library(patchwork)
  library(jskm)
  library(car)
}
paquetes_death()

add_asterisk_to_df<-function(df, p_value_column) {#To add ** to pvalues
  df[[p_value_column]] <- ifelse(df[[p_value_column]] < 0.05, paste0(df[[p_value_column]], "*"),          as.numeric(df[[p_value_column]]))
  
  return((df))
}

save_pretty_graf<-function(table, name){#For safe graphs of KM
  ggsave(name, 
         plot = table,       
         width = 13,                  
         height = 10,               
         units = "in",              
         dpi = 300)                  
  
}
##### Import the data ####
# Databases
pwd <- askpass::askpass("Introduce la contraseña del archivo:")
bbdd_simple<-read.xlsx("Datasets/fichero.ANONIM.xlsx", sheetIndex = 1, password = pwd )
bbdd_complex<-read.xlsx("Datasets/fichero_INE.xlsx", sheetIndex = 1, password = pwd )

cie<-import("Datasets/CIE-10.xlsx")
bbdd_ecs<-import("Datasets/bbd_merged.dta")
bbdd_w1<-import("Datasets/rawdata_c2011_w1.dta")

# Import outcomes
weights_w1<-import("Datasets/weight_courage.dta")
weights_w1<-weights_w1%>%
  rename(ID_ECS=q0002_hhid)
cronic_db<-import("Outcome datasets/chronic_conditions_c11.dta")
cronic_db_s0<-import("Outcome datasets/chronic.dta")
cronic_db_s1<-import("Outcome datasets/chronic conditions_s1.sav")
cronic_db_s2<-import("Outcome datasets/chronics_s2.dta")
cronic_db_s3<-import("Outcome datasets/Outcome_chronicconditions_s3.dta")
cogni_db<-import("Outcome datasets/cognition.dta")
mobility_db<-import("Outcome datasets/mobility.dta")
well_being_db<-import("Outcome datasets/Well-being_scores.dta")
covar_db<-import("Outcome datasets/covariates.dta")
health_db<-import("Outcome datasets/health.dta")
lone_db<-import("Outcome datasets/scores_6300_6400_6600.dta")
qol_db<-import("Outcome datasets/QoL_scores.dta")
bbdd_depre_1<-import("Outcome datasets/depression_baseline_c11w1.dta")
bbdd_depre_2<-import("Outcome datasets/depression_ICD10_comp_c11w2.dta")
bbdd_depre_3<-import("Outcome datasets/depression_ICD10_comp_c11w3.dta")
bbdd_depre_4<-import("Outcome datasets/depression_ICD10_comp_c11w4.dta")
bbdd_depre_5<-import("Datasets/Depression_s1.dta")
bbdd_depre_6<-import("Datasets/Depression_s2.dta")
bbdd_depre_7<-import("Datasets/Depression_s3.dta")
all_mortality_db<-import("Outcome datasets/mortality_c2011_w1_w4_defv3.dta")

#### Generate time varying database ####
# Rewrite the CIE codes to merge with death database 
cie$Código<-gsub("\\.", "", cie$Código)

bbdd_def<-bbdd_simple%>%
  rename(Código=CAUSA)%>%
  rename(ID_ECS=ID)%>%
  left_join(y = cie, by = "Código")
bbdd_def<-bbdd_def[bbdd_def$ESTADO.VITAL==2,]
sum(is.na(bbdd_def$Descripción))

bbdd_def$Código_general<-bbdd_def$Código

# We select the type of disease based on its letter/code
bbdd_definitive <- bbdd_def %>%
  mutate(causa_muerte = case_when(
    str_starts(Código, "[AB]") ~ "Parasitary infection", # A00-B99
    str_starts(Código, "[C]") | str_starts(Código, "D291") ~ "Neoplasm", # C00-D49 & D291
    str_starts(Código, "D6") ~ "Blood/Hematopeyautics", # D50-D89 (solo D6 según el original)
    str_starts(Código, "E") ~ "Endocrine System", # E00-E89
    str_starts(Código, "F") ~ "Mental/Behaivoural", # F01-F99
    str_starts(Código, "G") ~ "Nervious System", # G00-G99
    str_starts(Código, "H") ~ "Eyes/Ear Disease", # H00-H59
    str_starts(Código, "I") ~ "Circulatory System", # I00-I99
    str_starts(Código, "J") ~ "Respiratory System", # J00-J99
    str_starts(Código, "K") ~ "Digestive System", # K00-K99
    str_starts(Código, "L") ~ "Skin", # L00-L99
    str_starts(Código, "M") ~ "Muscular", # M00-M99
    str_starts(Código, "N") ~ "Genitourinary", # N00-N99
    str_starts(Código, "P") ~ "Perinatal", # P00-P99
    str_starts(Código, "Q") ~ "Congenital", # Q00-Q99
    str_starts(Código, "R") ~ "Anormal", # R00-R99
    str_starts(Código, "[ST]") ~ "Trauma/venoms", # S00-T88
    str_starts(Código, "U") ~ "Special diseases", # U00-U85
    str_starts(Código, "[VWXY]") ~ "External causes", # V00-Y99
    str_starts(Código, "Z") ~ "Health Services"))%>% # Z00-Z99
  mutate(causa_muerte=fct_collapse(causa_muerte, 
                                   "Circulatory System" =   "Circulatory System"   ,
                                   "Mental/Behaivoural"="Mental/Behaivoural",
                                   "Nervious System"="Nervious System",
                                   "External causes"="External causes",
                                   "Neoplasm"="Neoplasm",
                                   "Others Diseases"=c("Special diseases" , "Respiratory System", "Parasitary infection", "Blood/Hematopeyautics","Endocrine System", "Skin", "Anormal", "Muscular", "Genitourinary", "Digestive System")))

# We merge databases of deaths and dates
summary(bbdd_definitive$causa_muerte)
ecs_merged<-left_join(bbdd_ecs, bbdd_definitive, by = "ID_ECS")
ecs_merged_deaths<-left_join(ecs_merged, all_mortality_db, by = "ID_ECS")
ecs_merged_deaths$FEHCA<-as.numeric(ecs_merged_deaths$FEHCA)


# Generate the variables "time_all" and "time", one for all-cause and other for competitive risk (INDEF and INE)
time_alive<-ecs_merged_deaths %>% 
  select("ID_ECS", "FEHCA", "q0006_date.x", "q0006_date_s1.x", "q0006_date_s2.x", "q0006_date_s3.x", "causa_muerte", "ESTADO.VITAL", "death", "death_date_INDEF")

# Time_all (INDEF)
time_alive$time_all<-time_alive$death_date_INDEF - time_alive$q0006_date.x

time_alive$time_all <- ifelse(is.na(time_alive$time_all) & !is.na(time_alive$q0006_date_s3.x),ecs_merged_deaths$q0006_date_s3.x- ecs_merged_deaths$q0006_date.x, time_alive$time_all )
time_alive$time_all <- ifelse(is.na(time_alive$time_all) & !is.na(time_alive$q0006_date_s2.x),ecs_merged_deaths$q0006_date_s2.x - ecs_merged_deaths$q0006_date.x, time_alive$time_all )
time_alive$time_all <- ifelse(is.na(time_alive$time_all) & !is.na(time_alive$q0006_date_s1.x), ecs_merged_deaths$q0006_date_s1.x - ecs_merged_deaths$q0006_date.x,  time_alive$time_all )
time_alive$time_all<-time_alive$time_all/365

time_alive<-time_alive
summary(time_alive$time_all)


# Time (INE)
time_alive$time<-time_alive$FEHCA - time_alive$q0006_date.x

time_alive$time <- ifelse(is.na(time_alive$time) & !is.na(time_alive$q0006_date_s3.x),ecs_merged_deaths$q0006_date_s3.x- ecs_merged_deaths$q0006_date.x, time_alive$time )
time_alive$time <- ifelse(is.na(time_alive$time) & !is.na(time_alive$q0006_date_s2.x),ecs_merged_deaths$q0006_date_s2.x - ecs_merged_deaths$q0006_date.x, time_alive$time )
time_alive$time <- ifelse(is.na(time_alive$time) & !is.na(time_alive$q0006_date_s1.x), ecs_merged_deaths$q0006_date_s1.x - ecs_merged_deaths$q0006_date.x,  time_alive$time )
time_alive$time<-time_alive$time/365
summary(time_alive$time)

time_alive<-time_alive%>%
  filter(time>=0)
summary(time_alive$time)

# We merge all
bbdd_deaths <- bbdd_w1 %>%
  inner_join(time_alive %>% select(ID_ECS, causa_muerte, time, time_all, death), by = "ID_ECS") %>%
  left_join(bbdd_def %>% select(ID_ECS, ESTADO.VITAL), by = "ID_ECS") %>%
  mutate(ESTADO.VITAL = ifelse(!is.na(ESTADO.VITAL) & ESTADO.VITAL == 2, 1, 0))

# We merge all outcomes in one df
base_data <- bbdd_deaths %>% 
  select(ID_ECS,time, time_all, ESTADO.VITAL, causa_muerte, q1011_age, q1012_mar_stat, q1016_highest)

inner_tables <- list(covar_db, health_db, weights_w1, qol_db, mobility_db, well_being_db)


left_tables <- list(
  bbdd_depre_1, weights_w1, bbdd_depre_2, bbdd_depre_3, bbdd_depre_4, bbdd_depre_5, bbdd_depre_6, bbdd_depre_7,
  lone_db, cogni_db, cronic_db_s0, cronic_db_s1, cronic_db_s2, 
  cronic_db_s3, cronic_db, all_mortality_db
)

step1 <- reduce(inner_tables, function(x, y) inner_join(x, y, by = "ID_ECS"), .init = base_data)

bbdd_final <- reduce(left_tables, function(x, y) left_join(x, y, by = "ID_ECS"), .init = step1)

bbdd_final <- bbdd_final %>%
  mutate(
    alcohol        = if_else(alcohol == 0, 0, 1),
    smoke          = if_else(smoke == 0, 0, 1),
    q1012_mar_stat = if_else(q1012_mar_stat %in% c(2, 3), 1, 0),
    q1016_highest  = if_else(q1016_highest %in% 0:3, 0, 1)
  ) %>%
  set_names(make.unique(names(.)))

# Muatate outcomes and remove NAs
bbdd_5_X<-bbdd_final%>%#Sociodemographics
  mutate(q1011_age_cat=cut(q1011_age,breaks=c(18, 50, 64, Inf),  labels= c("18-50", "51-65", "+65"), right=T))%>% #AGE
  mutate(q1009_sex.x=factor(q1009_sex.x, levels=c(1,2), labels= c("Men", "Women")))%>%#SEX
  mutate(q1012_mar_stat=factor(q1012_mar_stat, levels=c(0,1), labels= c("Married/Partner", "Live Alone")))%>%#Marital status
  mutate(q1016_highest=factor(q1016_highest, levels=c(0,1), labels= c("Secondary or Lower", "Higher than Secondary")))%>%#Covariates
  mutate(smoke=factor(smoke, levels=c(0,1), labels= c("No Smoke", "Smoke")))%>%
  mutate(alcohol=factor(alcohol, levels=c(0,1), labels= c("No alcohol", "alcohol")))%>%
  mutate(physical=factor(physical, levels=c(0,1,2), labels= c("High physical activity", "Moderate physical activity", "Low physical activity")))%>%
  mutate(bmi=factor(bmi, levels=c(0,1,2,3), labels= c("Normal BMI", "Over BMI", "Under BMI", "Obesity")))%>%
  mutate(causa_muerte=fct_explicit_na(causa_muerte,na_level =  "Alive"))%>% 
  mutate(hypertension_X=case_when(
    hypertension==1|hypertension_s1==1| hypertension_s2==1|hypertension_s3==1~1, TRUE~0
  ))%>%
  mutate(diabetes_X=case_when(
    diabetes==1|diab_s1==1| diab_2==1|diab_s3==1~1, TRUE~0
  ))%>%
  mutate(asthma_X=case_when(
    asthma==1|asthma_s1==1| asthma_s2==1|asthma_s3==1~1, TRUE~0
  ))%>%
  mutate(angina_X=case_when(
    angina==1|angina_s1==1| angina_s2==1|angina_s3==1~1, TRUE~0
  ))%>%
  mutate(arthritis_X=case_when(
    arthritis==1|arthritis_s1==1| arthritis_s2==1|arthritis_s3==1~1, TRUE~0
  ))%>% 
  mutate(hypertension_Y=case_when(
    hypertension_c11w1==1|hypertension_c11w2==1| hypertension_c11w3==1|hypertension_c11w4==1~1, TRUE~0
  ))%>%
  mutate(diabetes_Y=case_when(
    diab_c11w1==1|diab_c11w2==1| diab_c11w3==1|diab_c11w4==1~1, TRUE~0
  ))%>%
  mutate(asthma_Y=case_when(
    asthma_c11w1==1|asthma_c11w2==1| asthma_c11w3==1|asthma_c11w4==1~1, TRUE~0
  ))%>%
  mutate(angina_Y=case_when(
    angina_c11w1==1|angina_c11w2==1| angina_c11w3==1|angina_c11w4==1~1, TRUE~0
  ))%>%
  mutate(arthritis_Y=case_when(
    arthritis_c11w1==1|arthritis_c11w2==1| arthritis_c11w3==1|arthritis_c11w4==1~1, TRUE~0
  )) %>% 
  drop_na(time_all)
bbdd_5_X$condiciones<-rowSums(bbdd_5_X[,c("hypertension_X", "diabetes_X", "asthma_X", "angina_X", "arthritis_X" )])
bbdd_5_X$condiciones_baseline<-rowSums(bbdd_5_X[,c("hypertension", "diabetes", "asthma", "angina", "arthritis" )])
bbdd_5_X$condiciones_Y<-rowSums(bbdd_5_X[,c("hypertension_Y", "diabetes_Y", "asthma_Y", "angina_Y", "arthritis_Y" )])

bbdd_5_X$condiciones_Y<-ifelse(bbdd_5_X$condiciones_Y>=2,2,(bbdd_5_X$condiciones_Y))

bbdd_5_X<-bbdd_5_X%>%mutate(condiciones_Y_baseline=factor(condiciones_Y, levels = c(0,1,2), labels = c("Sin condiciones crónicas", "Una condición cronica", "2 o más condiciones crónicas")))

bbdd_5_X$condiciones_baseline<-ifelse(bbdd_5_X$condiciones_baseline>=2,2,(bbdd_5_X$condiciones_baseline))

bbdd_5_X<-bbdd_5_X%>%mutate(condiciones_x_baseline=factor(condiciones_baseline, levels = c(0,1,2), labels = c("Sin condiciones crónicas", "Una condición cronica", "2 o más condiciones crónicas")))

bbdd_5_X$condiciones<-ifelse(bbdd_5_X$condiciones>=2,2,(bbdd_5_X$condiciones))

bbdd_5_X<-bbdd_5_X%>%mutate(condiciones_x=factor(condiciones, levels = c(0,1,2), labels = c("Sin condiciones crónicas", "Una condición cronica", "2 o más condiciones crónicas")))

bbdd_6<-bbdd_5_X[, c("ID_ECS", "time","time_all", "ESTADO.VITAL","causa_muerte", "q1009_sex.x" ,"q1011_age","q1011_age_cat", "q1012_mar_stat", "q1016_highest","smoke", "alcohol", "physical", "bmi","condiciones","condiciones_x" ,"depression",  "positiveaffect", "negativeaffect", "qol_totalscore", "wpost_country.x", "hypertension", "diabetes", "asthma", "angina", "arthritis", "cognition", "mobility", "score_loneliness", "score_social_support","hypertension_c11w1", "diab_c11w1", "asthma_c11w1", "angina_c11w1", "arthritis_c11w1", "condiciones_x_baseline", "condiciones_Y_baseline", "death", "depression_pssjd_c11w1", "hypertension_X", "angina_X")]

#### Temporal models (time and time_all) ####
# From here on, we need to build two temporal models (one for all-cause mortality with N = 855 and another for specific causes with N = 379)
bbdd_base <- bbdd_6 %>%
  select(ID_ECS, time,time_all, ESTADO.VITAL, q1009_sex.x, q1011_age_cat, q1011_age,q1012_mar_stat, q1016_highest, smoke, alcohol, physical, bmi, wpost_country.x, condiciones_x, causa_muerte, death, hypertension_X, angina_X) %>%
  mutate(event = ifelse(ESTADO.VITAL == 1, 1, 0),
         event = ifelse(ESTADO.VITAL == 0 & death == 1, NA, event),
         event_all = ifelse(death == 1, 1, 0)) 

depre_long_events <- ecs_merged_deaths %>%
  select(ID_ECS, q0006_date.x, q0006_date_s1.x, q0006_date_s2.x, q0006_date_s3.x) %>%

  left_join(bbdd_5_X %>% select(ID_ECS, depression_pssjd_c11w1, 
                                depressionICD_intersurv_c11w2, 
                                depressionICD_intersurv_c11w3, 
                                depressionICD_intersurv_c11w4), by = "ID_ECS") %>%
# We calculated the relative time (in years) from the baseline for each visit
  mutate(
    t0 = 0,
    t1 = (q0006_date_s1.x - q0006_date.x) / 365,
    t2 = (q0006_date_s2.x - q0006_date.x) / 365,
    t3 = (q0006_date_s3.x - q0006_date.x) / 365
  )

#####ALL-CAUSE#####
# Survival time object
df_final_long_all <- tmerge(data1 = bbdd_base, data2 = bbdd_base, 
                        id = ID_ECS, death_event = event(time_all, event_all))

# We include depression as a time-varying covariate (tdc)
df_final_long_all <- tmerge(df_final_long_all, depre_long_events, id = ID_ECS,
                        depre_tv = tdc(t0, depression_pssjd_c11w1),
                        depre_tv = tdc(t1, depressionICD_intersurv_c11w2),
                        depre_tv = tdc(t2, depressionICD_intersurv_c11w3),
                        depre_tv = tdc(t3, depressionICD_intersurv_c11w4))

# Final cleaning
bbdd_long_final_all <- df_final_long_all %>%
  filter(!is.na(tstart)) %>%
  mutate(depre_tv = factor(depre_tv, levels = c(0, 1), labels = c("No Depression", "Depression")))

#####ESPECIFIC CAUSE#####
# Survival tiem object
df_final_long <- tmerge(data1 = bbdd_base, data2 = bbdd_base, 
                            id = ID_ECS, death_event = event(time, event))

# We include depression as a time-varying covariate (tdc)
df_final_long <- tmerge(df_final_long, depre_long_events, id = ID_ECS,
                            depre_tv = tdc(t0, depression_pssjd_c11w1),
                            depre_tv = tdc(t1, depressionICD_intersurv_c11w2),
                            depre_tv = tdc(t2, depressionICD_intersurv_c11w3),
                            depre_tv = tdc(t3, depressionICD_intersurv_c11w4))

# Final cleaning
bbdd_long_final <- df_final_long %>%
  filter(!is.na(tstart)) %>%
  mutate(depre_tv = factor(depre_tv, levels = c(0, 1), labels = c("No Depression", "Depression")))

# We save all
saveRDS(bbdd_long_final_all, "RDS/bbdd_deaths_long_all.RDS")
saveRDS(bbdd_long_final, "RDS/bbdd_deaths_long.RDS")
saveRDS(paquetes_death, "RDS/paquetes.RDS")
saveRDS(add_asterisk_to_df, "RDS/asterisk.RDS")
saveRDS(save_pretty_graf, "RDS/pretty_graf.RDS")
