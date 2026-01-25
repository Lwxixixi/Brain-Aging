# BAG Associations
# This script investigates the association of Brain Age Gap (BAG) with organ age gap, disease, mortality risk, proteins, and modifiable factors
# Workflow:
# 1. Associations of organ age gap on brain and cognition age gap
# 2. Brain age gaps in chronic diseases and deceased individuals
# 3. Brain age gaps predict mortality risk
# 4. Proteomic analysis of brain age gaps
# 5. Association of modifiable factors with brain age gaps
# 6. Trajectories of modifiable factors with brain age gaps

#=============================================================================
#1. Associations of organ age gap on brain and cognition age gap
#=============================================================================
library(lm.beta)
data_all<-read.csv("Data_Brain_Organ_predictions.csv")
data_female<-subset(data_all, Sex == 0) 
data_male<-subset(data_all, Sex == 1) 

######1.1 All population 
data_all$Sex<-factor(data_all$Sex)
for (col in 2:7){
  data_all[,col]<-scale(data_all[,col])
}

Brain_total<- c()
for (i in c(4:6)){
  fit<-lm(Brain_age_gap_resid~data_all[,i]+Sex+Age_attending_2,data=data_all)
  n_obs <- nobs(fit)
  Brain_total<- rbind(Brain_total, c(colnames(data_all)[i], "Brain_Total", coef(summary(fit))[2,], confint(fit)[2,c(1,2)], n_obs))
}
Brain_total <- data.frame(Brain_total)

Cognition_total<- c()
for (i in c(4:6)){
  fit<-lm(Cognition_age_gap_resid~data_all[,i]+Sex+Age_attending_2,data=data_all)
  n_obs <- nobs(fit)
  Cognition_total<- rbind(Cognition_total, c(colnames(data_all)[i], "Cognition_Total", coef(summary(fit))[2,], confint(fit)[2,c(1,2)], n_obs))
}
Cognition_total <- data.frame(Cognition_total)

######1.2 Female 
Brain_female <- lm(Brain_age_gap_resid~data_female[,i]+Age_attending_2,data=data_female)
Cognition_female <-lm(Cognition_age_gap_resid~data_female[,i]+Age_attending_2,data=data_female)

######1.3 Male
Brain_male <- lm(Brain_age_gap_resid~data_male[,i]+Age_attending_2,data=data_male)
Cognition_male <- lm(Cognition_age_gap_resid~data_male[,i]+Age_attending_2,data=data_male)

##Merge results
Brain<-c()
Brain<-rbind(Brain,
             Brain_total,
             Brain_female,
             Brain_male
)
write.csv(Brain,file="Regression_Brain_age_model_healthy.csv",row.names=FALSE)

Cognition<-c()
Cognition<-rbind(Cognition,
                 Cognition_total,
                 Cognition_female,
                 Cognition_male
)

write.csv(Cognition,file="Regression_Cognition_age_model_healthy.csv",row.names=FALSE)

#=============================================================================
#2.Brain age gaps in chronic diseases and deceased individuals
#=============================================================================
######4.1 18 disease categories
data_list <- list(
  list(data = dt1, response_var = "Anxiety_disorders", group_var = "Group1"),
  list(data = dt2, response_var = "Bipolar_disorder", group_var = "Group2"),
  list(data = dt3, response_var = "Cancer", group_var = "Group3"),
  list(data = dt4, response_var = "COPD", group_var = "Group4"),
  list(data = dt5, response_var = "Dementia_Parkinsonism", group_var = "Group5"),
  list(data = dt6, response_var = "Depression", group_var = "Group6"),
  list(data = dt7, response_var = "Diabetes", group_var = "Group7"),
  list(data = dt8, response_var = "Heart_failure", group_var = "Group8"),
  list(data = dt9, response_var = "Hypertension", group_var = "Group9"),
  list(data = dt10, response_var = "Liver_disease", group_var = "Group10"),
  list(data = dt11, response_var = "Ischaemic_HD", group_var = "Group11"),
  list(data = dt12, response_var = "Multiple_sclerosis", group_var = "Group12"),
  list(data = dt13, response_var = "Osteoarthritis", group_var = "Group13"),
  list(data = dt14, response_var = "Osteoporosis", group_var = "Group14"),
  list(data = dt15, response_var = "Renal_failure", group_var = "Group15"),
  list(data = dt16, response_var = "Respiratory_failure", group_var = "Group16"),
  list(data = dt17, response_var = "Schizophrenia", group_var = "Group17"),
  list(data = dt18, response_var = "Stroke", group_var = "Group18")
)

results <- list()
for (item in data_list) {
  data <- item$data
  response_var <- item$response_var
  group_var <- item$group_var
  fit <- t.test(as.formula(paste(response_var, "~", group_var)), data = data)
  n_disease <- sum(data[[group_var]] == "disease")
  n_healthy <- sum(data[[group_var]] == "healthy")
  sd_disease <- sd(data[[response_var]][data[[group_var]] == "disease"], na.rm = TRUE)
  sd_healthy <- sd(data[[response_var]][data[[group_var]] == "healthy"], na.rm = TRUE)
  result <- c(
    response_var, 
    fit$statistic, 
    fit$p.value, 
    fit$conf.int[1], 
    fit$conf.int[2], 
    fit$estimate[1], 
    fit$estimate[2],
    n_disease, 
    n_healthy,
    sd_disease, 
    sd_healthy
  )
  results[[length(results) + 1]] <- result
}
results_df <- do.call(rbind, results)

##calculate Cohen's d
data <- data.frame(results_df)
calculate_cohens_d <- function(t_value, n1, n2) {
  d <- t_value * sqrt((n1 + n2) / (n1 * n2))
  return(d)
}

t_value <- data$t.value
n1 <- data$N_Healthy
n2 <- data$N_Disease
t_value <- as.numeric(t_value)
n1 <- as.numeric(n1)
n2 <- as.numeric(n2)

Cohens_d <- calculate_cohens_d(t_value, n1, n2)
Cohens_d <- data.frame(Cohens_d)

Results <- cbind(data, Cohens_d)
write.csv(Results, "Results_brain_age_gap_single_disease.csv", row.names = FALSE)

######2.2 eight major system diseases
data_list <- list(
  list(data = dt1, response_var = "Abdominal", group_var = "Group1"),
  list(data = dt2, response_var = "Cancer", group_var = "Group2"),
  list(data = dt3, response_var = "Cardiovascular", group_var = "Group3"),
  list(data = dt4, response_var = "Endocrine", group_var = "Group4"),
  list(data = dt5, response_var = "Mental", group_var = "Group5"),
  list(data = dt6, response_var = "Musculoskeletal", group_var = "Group6"),
  list(data = dt7, response_var = "Nervous", group_var = "Group7"),
  list(data = dt8, response_var = "Pulmonary", group_var = "Group8")
)

results <- list()
for (item in data_list) {
  data <- item$data
  response_var <- item$response_var
  group_var <- item$group_var
  fit <- t.test(as.formula(paste(response_var, "~", group_var)), data = data)
  n_disease <- sum(data[[group_var]] == "disease")
  n_healthy <- sum(data[[group_var]] == "healthy")
  sd_disease <- sd(data[[response_var]][data[[group_var]] == "disease"], na.rm = TRUE)
  sd_healthy <- sd(data[[response_var]][data[[group_var]] == "healthy"], na.rm = TRUE)
  result <- c(
    response_var, 
    fit$statistic, 
    fit$p.value, 
    fit$conf.int[1], 
    fit$conf.int[2], 
    fit$estimate[1], 
    fit$estimate[2], 
    n_disease, 
    n_healthy,
    sd_disease,  
    sd_healthy  
  )
  results[[length(results) + 1]] <- result
}
results_df <- do.call(rbind, results)

##calculate Cohen's d
data <- data.frame(results_df)
calculate_cohens_d <- function(t_value, n1, n2) {
  d <- t_value * sqrt((n1 + n2) / (n1 * n2))
  return(d)
}

t_value <- data$t.value
n1 <- data$N_Healthy
n2 <- data$N_Disease
t_value <- as.numeric(t_value)
n1 <- as.numeric(n1)
n2 <- as.numeric(n2)

Cohens_d <- calculate_cohens_d(t_value, n1, n2)
Cohens_d <- data.frame(Cohens_d)

Results <- cbind(data, Cohens_d)
write.csv(Results, "Results_brain_age_gap_system_disease.csv", row.names = FALSE)

######2.3 Deceased individuals
data <-read.csv("Data_Brain_age_mortality.csv")
results <- data.frame(Group = character(),
                      Statistic = numeric(),
                      P_Value = numeric(),
                      Conf_Int_Lower = numeric(),
                      Conf_Int_Upper = numeric(),
                      Mean_Disease = numeric(),
                      Mean_Healthy = numeric(),
                      N_Disease = integer(),
                      N_Healthy = integer(),
                      SD_Disease = numeric(),
                      SD_Healthy = numeric(),
                      stringsAsFactors = FALSE)

fit <- t.test(age_gap_resid ~ group, data = data)
n_mortality <- sum(data$group == "mortality")
n_healthy <- sum(data$group == "healthy")
sd_mortality <- sd(data$group == "mortality", na.rm = TRUE)
sd_healthy <- sd(data$group == "healthy", na.rm = TRUE)
result <- c("Condition", fit$statistic, fit$p.value, fit$conf.int[1], fit$conf.int[2], 
            fit$estimate[1], fit$estimate[2], n_mortality, n_healthy, sd_mortality, sd_healthy)
results <- rbind(results, result)
write.csv(results, "Results_brain_age_gap_mortality.csv", row.names = FALSE)

#=============================================================================
#3.Brain age gaps predict mortality risk
#=============================================================================
library(survival)
data <-read.csv("Data_Brain_age_mortality.csv")
for (col in 4:14){
  data[,col]<-scale(data[,col])
}
data$Townsend_index <-scale(data$Townsend_index)
for (col in 15:37){
  data[,col]<-factor(data[,col])
}

##model 0
data0 <- data
cox_model0 <- coxph(Surv(t_death, Death_status) ~ true_age+Sex, data = data0)
summary_cox <- summary(cox_model0)
coef_table <- summary_cox$coefficients
coef_df <- as.data.frame(coef_table)

hr <- exp(coef_table[, "coef"])  
conf_int <- exp(confint(cox_model0))  
coef_df$HR_lower_95CI <- conf_int[, 1]
coef_df$HR_upper_95CI <- conf_int[, 2]
total_sample <- nrow(data0)  
total_events <- sum(data0$Death_status) 
write.csv(coef_df, file = "Cox_age_gap_mortality_m0.csv", row.names = TRUE)

##model 1
data1 <- data
cox_model1 <- coxph(Surv(t_death, Death_status) ~ age_gap_resid+true_age+Sex, data = data1)
summary_cox <- summary(cox_model1)
coef_table <- summary_cox$coefficients
coef_df <- as.data.frame(coef_table)
hr <- exp(coef_table[, "coef"])  
conf_int <- exp(confint(cox_model1)) 
coef_df$HR_lower_95CI <- conf_int[, 1]
coef_df$HR_upper_95CI <- conf_int[, 2]
used_data <- model.frame(cox_model1) 
actual_sample <- nrow(used_data) 
actual_events <- sum(used_data$Death_status) 
write.csv(coef_df, file = "Cox_age_gap_mortality_m1.csv", row.names = TRUE)

##model2
data2 <- data[complete.cases(data[, c(19:37)]), ]  
cox_model2 <- coxph(Surv(t_death, Death_status) ~ age_gap_resid+true_age+Sex+Cancer_2+Diabetes_2+
                      Dementia_2+Parkinsonism_2+Multiple_sclerosis_2+Hypertension_2+Ischaemic_HD_2+ 
                      Heart_failure_2+Stroke_2+COPD_2+Respiratory_failure_2+Iiver_disease_2+ 
                      Osteoarthritis_2+Osteoporosis_2+Renal_failure_2+Bipolar_disorder_2
                    +Depression_2+Anxiety_disorders_2, data = data2)
summary_cox <- summary(cox_model2)

##model3
data3 <- data[complete.cases(data[, c(18:38)]), ] 
cox_model3 <- coxph(Surv(t_death, Death_status) ~ age_gap_resid+true_age+Sex+Cancer_2+Diabetes_2+
                      Dementia_2+Parkinsonism_2+Multiple_sclerosis_2+Hypertension_2+Ischaemic_HD_2+ 
                      Heart_failure_2+Stroke_2+COPD_2+Respiratory_failure_2+Iiver_disease_2+ 
                      Osteoarthritis_2+Osteoporosis_2+Renal_failure_2+Bipolar_disorder_2
                    +Depression_2+Anxiety_disorders_2+Townsend_index+Ethnicity, data = data3)
summary_cox <- summary(cox_model3)

##model4
data4 <- data[complete.cases(data[, c(6:38)]), ] 
cox_model4 <- coxph(Surv(t_death, Death_status) ~ age_gap_resid+true_age+Sex+Cancer_2+Diabetes_2+
                      Dementia_2+Parkinsonism_2+Multiple_sclerosis_2+Hypertension_2+Ischaemic_HD_2+ 
                      Heart_failure_2+Stroke_2+COPD_2+Respiratory_failure_2+Iiver_disease_2+ 
                      Osteoarthritis_2+Osteoporosis_2+Renal_failure_2+Bipolar_disorder_2
                    +Depression_2+Anxiety_disorders_2+Townsend_index+Ethnicity+
                      Walkpace_2+Mean_SBP_2+Mean_Pulse_2+Carotid_IMT_2+Hand_strength_2+ 
                      WHR_2+BodyFat_Whole_2+Trunk_fat_mass_2+Leg_fat_mass_2+Arm_predict_mass_2+ 
                      Long_illness_2, data = data4)
summary_cox <- summary(cox_model4)

##calculate C-index
library(survcomp)
cindex0 <- concordance.index(predict(cox_model0), 
                             surv.time = data0$t_death, 
                             surv.event = data0$Death_status)

cindex1 <- concordance.index(predict(cox_model1), 
                             surv.time = data1$t_death, 
                             surv.event = data1$Death_status)

cindex2 <- concordance.index(predict(cox_model2), 
                             surv.time = data2$t_death, 
                             surv.event = data2$Death_status)

cindex3 <- concordance.index(predict(cox_model3), 
                             surv.time = data3$t_death, 
                             surv.event = data3$Death_status)

cindex4 <- concordance.index(predict(cox_model4), 
                             surv.time = data4$t_death, 
                             surv.event = data4$Death_status)

print(paste("C-index for model 0:", cindex0$c.index))
print(paste("C-index for model 1:", cindex1$c.index))
print(paste("C-index for model 2:", cindex2$c.index))
print(paste("C-index for model 3:", cindex3$c.index))
print(paste("C-index for model 4:", cindex4$c.index))

#=============================================================================
#4. Proteomic analysis of brain age gaps
#=============================================================================

######4.1 Association of proteins with brain age gaps
library(lm.beta)
data<-read.csv("Data_Brain_age_Proteomics.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)

result<- c()
for (i in 12:2934){
  fit<-lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Sex+Townsend_index,data=data)
  fit.std <- lm.beta(fit)
  result<- rbind(result, c(colnames(data)[i], coef(summary(fit.std))[2,]))
}
result <- data.frame(result)
write.csv(result,file="Regression_brain_age_proteomics.csv",row.names=FALSE)

######4.2 BAG related proteins predict dementia risk
library(survival)
df <-read.csv("Data_Proteomics_dementia.csv")
df1 <- df[, c(1,3,4,12:17,19,20,22)]
df2 <- df[, c("id", "ART3", "EGLN1", "IGF2R", "PLA2G15", "ADAMTSL2", "ADGRD1", "CDH2", 
              "CRIP2", "ACP5", "AGER", "CXCL17", "IL18R1", "LAMP3", "SCGB1A1", "TNFRSF6B", 
              "LILRA5", "ADM", "ANGPTL7", "CD36", "CPM", "FABP4", "GPD1", "IL6", "LEP", 
              "SELE", "TIMP4", "APLP1", "BCAN", "CA14", "CDH3", "KLK6", "LRRN1", "LRTM2", 
              "MOG", "NCAN", "NFASC", "NPTXR", "OMG", "OXT", "PGF", "PODXL2", "SEZ6L", 
              "SFRP1", "SLITRK1", "WFIKKN2")]
data <- merge(df1, df2, by = "id")
for (col in 13:57){
  data[,col]<-scale(data[,col])
}
data$Age_attending_0 <-scale(data$Age_attending_0)
data$Townsend_index <-scale(data$Townsend_index)
data$Mean_SBP_0 <-scale(data$Mean_SBP_0)
data$BMI_0 <-scale(data$BMI_0)
data$Sex <-factor(data$Sex)
for (col in 7:10){
  data[,col]<-factor(data[,col])
}

model_configs <- list(
  # model1
  list(
    name = "m1",
    adjust_vars = "+ Age_attending_0 + Sex + Townsend_index + Education_0 + Ethnicity",
    output_file = "Cox_Proteomics_dementia_m1.csv"
  ),
  # model2
  list(
    name = "m2",
    adjust_vars = "+ Age_attending_0 + Sex + Townsend_index + Education_0 + Ethnicity + Smoke_status_0 + Alcohol_frequency_0 + Mean_SBP_0 + BMI_0",
    output_file = "Cox_Proteomics_dementia_m2.csv"
  )
)

run_protein_cox <- function(data, model_config, protein_cols = 13:57) {
  results_list <- list()
  for (i in protein_cols) {
    protein_name <- colnames(data)[i]
    formula_str <- paste("Surv(t_Dementia, Dementia_status) ~ ", protein_name, model_config$adjust_vars)
    formula <- as.formula(formula_str)
    cox_model <- coxph(formula, data = data)
    summary_cox <- summary(cox_model)
    coef_table <- summary_cox$coefficients
    coef_df <- as.data.frame(coef_table)
    hr <- exp(coef_table[, "coef"])  
    conf_int <- exp(confint(cox_model))  
    coef_df$HR_lower_95CI <- conf_int[, 1]
    coef_df$HR_upper_95CI <- conf_int[, 2]
    coef_df <- coef_df[1, ] 
    coef_df$N_event <- summary_cox$nevent
    coef_df$N_total <- summary_cox$n
    coef_df$Protein <- protein_name
    results_list[[i - 12]] <- coef_df  # 保持原索引对应逻辑（i-12）
  }
  final_results <- do.call(rbind, results_list)
  final_results <- data.frame(final_results)
  write.csv(final_results, file = model_config$output_file, row.names = TRUE)
  return(final_results)
}

all_model_results <- list()
for (config in model_configs) {
  model_result <- run_protein_cox(data, config)
  all_model_results[[config$name]] <- model_result
}

######4.3 BAG related proteins predict mortality risk
df <-read.csv("Data_Proteomics_mortality.csv")
df1 <- df[, c(1,2,3,10:17,19:39)]
df2 <- df[, c("id", "ART3", "EGLN1", "IGF2R", "PLA2G15", "ADAMTSL2", "ADGRD1", "CDH2", 
              "CRIP2", "ACP5", "AGER", "CXCL17", "IL18R1", "LAMP3", "SCGB1A1", "TNFRSF6B", 
              "LILRA5", "ADM", "ANGPTL7", "CD36", "CPM", "FABP4", "GPD1", "IL6", "LEP", 
              "SELE", "TIMP4", "APLP1", "BCAN", "CA14", "CDH3", "KLK6", "LRRN1", "LRTM2", 
              "MOG", "NCAN", "NFASC", "NPTXR", "OMG", "OXT", "PGF", "PODXL2", "SEZ6L", 
              "SFRP1", "SLITRK1", "WFIKKN2")]
data <- merge(df1, df2, by = "id")
for (col in 33:77){
  data[,col]<-scale(data[,col])
}
data$Age_attending_0 <-scale(data$Age_attending_0)
data$Townsend_index <-scale(data$Townsend_index)
data$Mean_SBP_0 <-scale(data$Mean_SBP_0)
data$BMI_0 <-scale(data$BMI_0)
data$Sex <-factor(data$Sex)
for (col in 7:10){
  data[,col]<-factor(data[,col])
}
for (col in 13:32){
  data[,col]<-factor(data[,col])
}

model_configs <- list(
  # model1
  list(
    name = "m1",
    adjust_vars = "+ Age_attending_0 + Sex + Townsend_index + Education_0 + Ethnicity",
    output_file = "Cox_Proteomics_mortality_m1.csv"
  ),
  # model2
  list(
    name = "m2",
    adjust_vars = "+ Age_attending_0 + Sex + Townsend_index + Education_0 + Ethnicity + Smoke_status_0 + Alcohol_frequency_0 + Mean_SBP_0 + BMI_0",
    output_file = "Cox_Proteomics_mortality_m2.csv"
  ),
  # model3
  list(
    name = "m3",
    adjust_vars = "+ Age_attending_0 + Sex + Townsend_index + Education_0 + Ethnicity + Smoke_status_0 + Alcohol_frequency_0 + Mean_SBP_0 + BMI_0 + Cancer_0 + Diabetes_0 + Schizophrenia_0 + Bipolar_disorder_0 + Depression_0 + Anxiety_disorders_0 + Dementia_0 + Parkinsonism_0 + Multiple_sclerosis_0 + Hypertension_0 + Ischaemic_HD_0 + Heart_failure_0 + Stroke_0 + COPD_0 + Respiratory_failure_0 + Liver_disease_0 + Osteoarthritis_0 + Osteoporosis_0 + Renal_failure_0",
    output_file = "Cox_Proteomics_mortality_m3.csv"
  )
)

run_protein_mortality_cox <- function(data, model_config, protein_cols = 33:77) {
  results_list <- list() 
  for (i in protein_cols) {
    protein_name <- colnames(data)[i]
    formula_str <- paste("Surv(t_Death, Death_status) ~ ", protein_name, model_config$adjust_vars)
    formula <- as.formula(formula_str)
    cox_model <- coxph(formula, data = data)
    summary_cox <- summary(cox_model)
    coef_table <- summary_cox$coefficients
    coef_df <- as.data.frame(coef_table)
    hr <- exp(coef_table[, "coef"])  
    conf_int <- exp(confint(cox_model))  
    coef_df$HR_lower_95CI <- conf_int[, 1]
    coef_df$HR_upper_95CI <- conf_int[, 2]
    coef_df <- coef_df[1, ] 
    coef_df$N_event <- summary_cox$nevent
    coef_df$N_total <- summary_cox$n
    coef_df$Protein <- protein_name
    results_list[[i - 12]] <- coef_df
  }
  final_results <- do.call(rbind, results_list)
  final_results <- data.frame(final_results)
  write.csv(final_results, file = model_config$output_file, row.names = TRUE)
  return(final_results)
}

all_model_results <- list()
for (config in model_configs) {
  model_result <- run_protein_mortality_cox(data, config)
  all_model_results[[config$name]] <- model_result
}

#=============================================================================
#5.Association of modifiable factors with brain age gaps
#=============================================================================

######5.1 All modifiable factors
######5.1.1 Total
data<-read.csv("Data_Brain_age_modifiable_factors_total.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)

#Continuous variables
result1<-c()
for (i in 11:90){
  fit<-lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2,data=data)
  fit.std <- lm.beta(fit)
  result1<-rbind(result1,
                 c(colnames(data)[i], "0", coef(summary(fit.std))[2,]))
}
df1 <- data.frame(result1)

#Categorical variables
for (col in 91:167){
  data[,col]<-factor(data[,col])
}

result1 <- c()
result2 <- c()
for (i in 91:167) {
  fit <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2,data=data)
  fit.std <- lm.beta(fit)
  for (j in 2:length(levels(data[, i]))) {
    coef_summary <- coef(summary(fit.std))[j, c(1:5)]  # 获取系数、标准误和p值
    result1 <- rbind(result1, c(colnames(data)[i], coef_summary))
    result2 <- rbind(result2, levels(data[, i])[j])
  }
}
colnames(result2) <- "Levels"
result <- cbind(result1, result2)
df2 <- data.frame(result[,c(1,10,2,3,4,5,6)])

Results <- rbind(df1, df2)
write.csv(Results, file = "Regression_Brain_age_modifiable_factors_total.csv", row.names = FALSE)

######5.1.2 Female
data_female<-subeset(data, Sex == 0)
fit<-lm(Brain_age_gap_resid~data[,i]+Age_attending_2,data=data_female)

######5.1.3 Male
data_male<-subeset(data, Sex == 1)
fit<-lm(Brain_age_gap_resid~data[,i]+Age_attending_2,data=data_male)

######5.2 The top ten modifiable factors
######5.2.1 Total
df_all<-read.csv("Data_Brain_age_Factors_group_total.csv")

group_vars <- c("SBP_group_T2", "DBP_group_T2", "WHR_group_T2", "Arm_mass_group_T2", 
                "Arm_fatfree_group_T2", "Leg_fatfree_group_T2", "Leg_fat_group_T2", 
                "Body_fatfree_group_T2", "Beer_intake_group_T2", "Walkpace_group_T2") 
results <- data.frame(Group = character(),
                      Statistic = numeric(),
                      P_Value = numeric(),
                      Conf_Int_Lower = numeric(),
                      Conf_Int_Upper = numeric(),
                      Mean_Normal = numeric(),
                      Mean_Abnormal = numeric(),
                      N_Normal = integer(),
                      N_Abnormal = integer(),
                      stringsAsFactors = FALSE)
for (group_var in group_vars) {
  df_filtered <- df_all[complete.cases(df_all[[group_var]], df_all$Brain_age_gap_resid), ]
  fit <- t.test(Brain_age_gap_resid ~ df_filtered[[group_var]], data = df_filtered)
  n_normal <- sum(df_filtered[[group_var]] == "0", na.rm = TRUE)
  n_abnormal <- sum(df_filtered[[group_var]] == "1", na.rm = TRUE)
  result <- c(group_var, fit$statistic, fit$p.value, fit$conf.int[1], fit$conf.int[2], 
              fit$estimate[1], fit$estimate[2], n_normal, n_abnormal)
  results <- rbind(results, result)
}

#Calculate Cohen's d
calculate_cohens_d <- function(t_value, n1, n2) {
  d <- t_value / sqrt(n1 + n2)
  return(d)
}
t_value <- results$T_value
n1 <- results$N_Normal
n2 <- results$N_Abnormal

t_value <- as.numeric(t_value)
n1 <- as.numeric(n1)
n2 <- as.numeric(n2)
Cohens_d <- calculate_cohens_d(t_value, n1, n2)
Cohens_d <- data.frame(Cohens_d)

Results <- cbind(results, Cohens_d)
write.csv(Results, "All_T-test_age_gap_factors.csv", row.names = FALSE)

######5.2.2 Female:same as the total population
df_female<-read.csv("Data_Brain_age_Factors_group_female.csv")
group_vars <- c("SBP_group_T2", "DBP_group_T2", "WHR_group_T2", "Heel_BMD_group_T2", 
                "Walkpace_group_T2", "Red_wine_group_T2", "Coffee_group_T2", 
                "Sun_group_T2", "Confide_group_T2", "Employment_group_T2")

######5.2.3 Male: same as the total population
df_male<-read.csv("Data_Brain_age_Factors_group_male.csv")
group_vars <- c("BMI_group_T2", "WHR_group_T2", "Leg_fat_group_T2", "Arm_fat_group_T2", 
                "Body_fat_group_T2", "Trunk_fat_group_T2", "Leg_fat_per_group_T2", 
                "Arm_fat_per_group_T2", "Body_fat_per_group_T2", "Trunk_fat_per_group_T2")  

######5.3 Risk groups of modifiable factors
######5.3.1 Total
data<-read.csv("Data_Brain_age_Risk_group_total.csv")
data$Risk_group_T2<-factor(data$Risk_group_T2)

fit<-lm(Brain_age_gap_resid~Risk_group_T2+Sex+Age_attending_2,data=data)
coef_summary <- coef(summary(fit))[2:4, c(1:4)]
result1 <- data.frame(coef_summary)
result1$Group <- "Total"
write.csv(result1, file = "Regression_Brain_age_risk_groups_total.csv", row.names = FALSE)

######5.3.2 Female
data_female<-subeset(data, Sex == 0)
fit<-lm(Brain_age_gap_resid~Risk_group_T2+Age_attending_2,data=data_female)

######5.3.3 Male
data_male<-subeset(data, Sex == 1)
fit<-lm(Brain_age_gap_resid~Risk_group_T2+Age_attending_2,data=data_male)

#=============================================================================
#6.Trajectories of modifiable factors with brain age gaps
#=============================================================================

######6.1 Latent class growth analysis(LCGA)
library("lcmm")
library(ggplot2)
library(dplyr)

######8.1.1 Total population: including SBP, DBP, WHR, we take SBP as an example
##SBP
data_SBP<-read.csv("Data_SBP_healthy.csv")

# basic model
m1<-hlme(SBP~Time*Sex,subject='id',ng=1,data=data_SBP)
summarytable(m1)

#2 class
m2a<-hlme(SBP~Time*Sex,mixture=~Time, subject='id',          
          ng=2,data=data_SBP, B=m1)  
summary(m2a)
postprob(m2a)
summarytable(m2a)

p2<- plot(m2a,
          which = "fit",
          var.time = "Time",
          ylab = "SBP (mmHg)",
          xlab = "Time (years)",
          lwd = 1.2,
          legend.loc = "top", 
          cex = 0.75,        
          cex.axis = 0.9,   
          font.axis = 1,     
          cex.lab = 1,    
          font.lab = 2,     
          xlim = c(2, 12),  
          ylim = c(120, 180),  
          mgp = c(1.8, 0.6, 0),  
          main = " " 
)
p2

x<-m2a$pprob[,1:2]
newdata<-merge(data_SBP,x,by="id")
write.csv(newdata, file = "SBP_traj_long_healthy_2.csv", row.names = FALSE)

#3 class
m3a<-hlme(SBP~Time*Sex,mixture=~Time, subject='id',          
          ng=3,data=data_SBP,B=m1)  
summary(m3a)
postprob(m3a)
summarytable(m3a)

p3<- plot(m3a,
          which = "fit",
          var.time = "Time",
          ylab = "SBP (mmHg)",
          xlab = "Time (years)",
          lwd = 1.2,
          legend.loc = "top", 
          cex = 0.75,      
          cex.axis = 0.9,    
          font.axis = 1,     
          cex.lab = 1,     
          font.lab = 2,      
          xlim = c(2, 12),
          ylim = c(112, 205),  
          mgp = c(1.8, 0.6, 0),  
          main = " "
)
p3

x<-m3a$pprob[,1:2]
newdata<-merge(data_SBP,x,by="id")
write.csv(newdata, file = "SBP_traj_long_healthy_3.csv", row.names = FALSE)

#4 class
m4a<-hlme(SBP~Time*Sex,mixture=~Time, subject='id',          
          ng=4,data=data_SBP,B=m1)  
summary(m4a)
postprob(m4a)
summarytable(m4a)

p4 <- plot(m4a,
           which = "fit",
           var.time = "Time",
           ylab = "",      
           xlab = "",       
           lwd = 1.2,
           legend.loc = "",  
           cex = 0.75,      
           cex.axis = 0.9, 
           font.axis = 1,    
           cex.lab = 1,    
           font.lab = 2,   
           xlim = c(2, 12),  
           ylim = c(100, 190),
           mgp = c(1.8, 0.6, 0), 
           main = " ",      
           col = "blue",    
           axes = FALSE    
)

x<-m4a$pprob[,1:6]
newdata<-merge(data_SBP,x,by= "id")
write.csv(newdata, file = "SBP_traj_long_healthy_4.csv", row.names = FALSE)

#5 class
m5a<-hlme(SBP~Time*Sex,mixture=~Time, subject='id',          
          ng=5,data=data_SBP,B=m1)  
summary(m5a)
postprob(m5a)
summarytable(m5a)

p5<- plot(m5a,
          which = "fit",
          var.time = "Time",
          ylab = "SBP (mmHg)",
          xlab = "Time (years)",
          lwd = 1.2,
          legend.loc = "", 
          cex = 0.75,    
          cex.axis = 0.9,    
          font.axis = 1,     
          cex.lab = 1,     
          font.lab = 2,     
          xlim = c(2, 12),  
          ylim = c(100, 200), 
          mgp = c(1.8, 0.6, 0),  
          main = " " 
)
p5

x<-m5a$pprob[,1:2]
newdata<-merge(data_SBP,x,by="id")
write.csv(newdata, file = "SBP_traj_long_healthy_5.csv", row.names = FALSE)

######6.1.2 Female: including WHR and the frequency  of red wine intake, the method is the same as SBP
######6.1.3 Male: including BMI and leg fat mass, the method is the same as SBP

######6.2 Trajectory groups of modifiable factors with brain age gaps
######6.2.1 Total: taking SBP as an example
##SBP
data<-read.csv("Brain_age_SBP_traj_wide_healthy.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)
data$Walkpace_2<-factor(data$Walkpace_2)
for (col in 6:9){
  data[,col]<-factor(data[,col])
}

#model1
result1 <- c()
result2 <- c()
result3 <- c()
for (i in 6:9) {
  fit <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index,data=data)
  for (j in 2:length(levels(data[, i]))) {
    coef_summary <- coef(summary(fit))[j, c(1:4)] 
    result1 <- rbind(result1, c(colnames(data)[i], coef_summary))
    confint_values <- confint(fit)[j, c(1, 2)]  
    result2 <- rbind(result2, c(colnames(data)[i], confint_values))
    result3 <- rbind(result3, levels(data[, i])[j])
  }
}
colnames(result3) <- "Levels"
result <- cbind(result1, result2, result3)
m1 <- data.frame(result[,c(1,9,2,7,8,3,4,5)])
m1$Model <- "model1"

#model2
result1 <- c()
result2 <- c()
result3 <- c()
for (i in 6:9) {
  fit <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index+Walkpace_2+
              Leg_fat_percentage_2+WHR_2+BeerIntake_Weekly_2,data=data)
  for (j in 2:length(levels(data[, i]))) {
    coef_summary <- coef(summary(fit))[j, c(1:4)]  
    result1 <- rbind(result1, c(colnames(data)[i], coef_summary))
    confint_values <- confint(fit)[j, c(1, 2)] 
    result2 <- rbind(result2, c(colnames(data)[i], confint_values))
    result3 <- rbind(result3, levels(data[, i])[j])
  }
}
colnames(result3) <- "Levels"
result <- cbind(result1, result2, result3)
m2 <- data.frame(result[,c(1,9,2,7,8,3,4,5)])
m2$Model <- "model2"

Results <- rbind(m1, m2)
write.csv(Results, file = "Regression_Brain_age_SBP_traj_total.csv", row.names = FALSE)

##DBP
m1 <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index+Walkpace_2+Leg_fat_percentage_2+WHR_2+BeerIntake_Weekly_2,data=data) 

##WHR
m1 <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <- lm(Brain_age_gap_resid~data[,i]+Sex+Age_attending_2+Ethnicity+Townsend_index+Walkpace_2+Leg_fat_percentage_2+Mean_DBP_2+BeerIntake_Weekly_2,data=data)

######6.2.2 Female
##WHR
m1 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index+Walkpace_2+Mean_DBP_2+RedWineIntake_Weekly_2,data=data)

##Red Wine
m1 <-lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <-lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index+Walkpace_2+Mean_DBP_2+WHR_2,data=data)

######6.2.3 Male
##BMI
m1 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index+Leg_fat_mass_2+Mean_SBP_2+BeerIntake_Weekly_2,data=data)

##Leg fat mass
m1 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index,data=data)
m2 <- lm(Brain_age_gap_resid~data[,i]+Age_attending_2+Ethnicity+Townsend_index+BMI_2+Mean_SBP_2+BeerIntake_Weekly_2,data=data)

