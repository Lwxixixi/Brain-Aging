# Population_characteristics

# =============================================================================
#1.Characteristics of participants with multimodal brain imaging in instance 2 (2014-2020)
# =============================================================================
df <- read.csv("Data_Brain_healthy_disease.csv")

# Sample size
sample_size <- nrow(df)

# Age (mean ± sd)
age_mean <- mean(df$Age_attending_2, na.rm = TRUE)
age_sd <- sd(df$Age_attending_2, na.rm = TRUE)
age_summary <- paste0(round(age_mean, 2), " ± ", round(age_sd, 2))  

# Male (n, %)
male_count <- sum(df$Sex == 1, na.rm = TRUE)
male_percent <- round(male_count / sample_size * 100, 2)  
male_summary <- paste0(male_count, " (", male_percent, ")")

# Townsend index (mean ± sd)
townsend_mean <- mean(df$Townsend_index, na.rm = TRUE)
townsend_sd <- sd(df$Townsend_index, na.rm = TRUE)
townsend_summary <- paste0(round(townsend_mean, 2), " ± ", round(townsend_sd, 2))  

# Ethnicity (White, %)
white_count <- sum(df$Ethnicity == 1, na.rm = TRUE)
white_percent <- round(white_count / sample_size * 100, 2)  
white_summary <- paste0(white_percent)

# Output
result <- data.frame(
  Sample_size = sample_size,
  Age_mean_sd = age_summary,
  Male_n_percent = male_summary,
  Townsend_index_mean_sd = townsend_summary,
  Ethnicity_White_percent = white_summary
)

# =============================================================================
#2. Characteristics of participants in disease groups
# =============================================================================
diseases <- c("Nervous_disease", "Mental_disease", "Cardiovascular_disease", "Pulmonary_disease",
              "Musculoskeletal_disease", "Endocrine_disease", "Abdominal_disease", "Cancer_disease")

all_results <- list()

for (disease in diseases) {
  df_sub <- subset(df, df[[disease]] == 1)
  sample_size <- nrow(df_sub)
  
  # Age (mean ± sd)
  age_mean <- mean(df_sub$Age_attending_2, na.rm = TRUE)
  age_sd <- sd(df_sub$Age_attending_2, na.rm = TRUE)
  age_summary <- paste0(round(age_mean, 2), " ± ", round(age_sd, 2))
  
  # Male (n, %)
  male_count <- sum(df_sub$Sex == 1, na.rm = TRUE)
  male_percent <- round(male_count / sample_size * 100, 2)
  male_summary <- paste0(male_count, " (", male_percent, ")")
  
  # Townsend index (mean ± sd)
  townsend_mean <- mean(df_sub$Townsend_index, na.rm = TRUE)
  townsend_sd <- sd(df_sub$Townsend_index, na.rm = TRUE)
  townsend_summary <- paste0(round(townsend_mean, 2), " ± ", round(townsend_sd, 2))
  
  # Ethnicity (White, %)
  white_count <- sum(df_sub$Ethnicity == 1, na.rm = TRUE)
  white_percent <- round(white_count / sample_size * 100, 2)
  white_summary <- paste0(white_percent)
  
  # Output
  results <- data.frame(
    Disease = disease,
    Sample_size = sample_size,
    Age_mean_sd = age_summary,
    Male_n_percent = male_summary,
    Townsend_index_mean_sd = townsend_summary,
    Ethnicity_White_percent = white_summary
  )
  
  all_results[[disease]] <- result
}

final_result <- do.call(rbind, all_results)

# =============================================================================
#3. Characteristics of survival and died individuals
# =============================================================================
df <- read.csv("Data_Brain_mortality.csv")

##Survival
df_survive <- subset(df, Death_status == 0)
sample_size_survive <- nrow(df_survive)

age_mean_survive <- mean(df_survive$Age_attending_2, na.rm = TRUE)
age_sd_survive <- sd(df_survive$Age_attending_2, na.rm = TRUE)
age_summary_survive <- paste0(round(age_mean_survive, 2), " ± ", round(age_sd_survive, 2))

male_count_survive <- sum(df_survive$Sex == 1, na.rm = TRUE)
male_percent_survive <- round(male_count_survive / sample_size_survive * 100, 2)
male_summary_survive <- paste0(male_count_survive, " (", male_percent_survive, ")")

townsend_mean_survive <- mean(df_survive$Townsend_index, na.rm = TRUE)
townsend_sd_survive <- sd(df_survive$Townsend_index, na.rm = TRUE)
townsend_summary_survive <- paste0(round(townsend_mean_survive, 2), " ± ", round(townsend_sd_survive, 2))

white_count_survive <- sum(df_survive$Ethnicity == 1, na.rm = TRUE)
white_percent_survive <- round(white_count_survive / sample_size_survive * 100, 2)
white_summary_survive <- paste0(white_percent_survive)

# Output
result_survive <- data.frame(
  Sample_size = sample_size_survive,
  Age_mean_sd = age_summary_survive,
  Male_n_percent = male_summary_survive,
  Townsend_index_mean_sd = townsend_summary_survive,
  Ethnicity_White_percent = white_summary_survive
)

##Death
df_death <- subset(df, Death_status == 1)
sample_size_death <- nrow(df_death)

age_mean_death <- mean(df_death$Age_attending_2, na.rm = TRUE)
age_sd_death <- sd(df_death$Age_attending_2, na.rm = TRUE)
age_summary_death <- paste0(round(age_mean_death, 2), " ± ", round(age_sd_death, 2))

male_count_death <- sum(df_death$Sex == 1, na.rm = TRUE)
male_percent_death <- round(male_count_death / sample_size_death * 100, 2)
male_summary_death <- paste0(male_count_death, " (", male_percent_death, ")")

townsend_mean_death <- mean(df_death$Townsend_index, na.rm = TRUE)
townsend_sd_death <- sd(df_death$Townsend_index, na.rm = TRUE)
townsend_summary_death <- paste0(round(townsend_mean_death, 2), " ± ", round(townsend_sd_death, 2))

white_count_death <- sum(df_death$Ethnicity == 1, na.rm = TRUE)
white_percent_death <- round(white_count_death / sample_size_death * 100, 2)
white_summary_death <- paste0(white_percent_death)

# Output
result_death <- data.frame(
  Sample_size = sample_size_death,
  Age_mean_sd = age_summary_death,
  Male_n_percent = male_summary_death,
  Townsend_index_mean_sd = townsend_summary_death,
  Ethnicity_White_percent = white_summary_death
)

result <- rbind(result_survive, result_death)

# =============================================================================
#4. Characteristics of participants for protein-wide analysis
# =============================================================================
df <- read.csv("Data_Proteomics_total.csv")

##Participants without proteomics data
df0 <- subset(df, X_merge == 1)

# Sample size
sample_size <- nrow(df0)

# Age (mean ± sd)
age_mean <- mean(df0$Age_attending_2, na.rm = TRUE)
age_sd <- sd(df0$Age_attending_2, na.rm = TRUE)
age_summary <- paste0(round(age_mean, 2), " ± ", round(age_sd, 2))  

# Male (n, %)
male_count <- sum(df0$Sex == 1, na.rm = TRUE)
male_percent <- round(male_count / sample_size * 100, 2) 
male_summary <- paste0(male_count, " (", male_percent, ")")

# Townsend index (mean ± sd)
townsend_mean <- mean(df0$Townsend_index, na.rm = TRUE)
townsend_sd <- sd(df0$Townsend_index, na.rm = TRUE)
townsend_summary <- paste0(round(townsend_mean, 2), " ± ", round(townsend_sd, 2))  

# Ethnicity (White, %)
white_count <- sum(df0$Ethnicity == 1, na.rm = TRUE)
white_percent <- round(white_count / sample_size * 100, 2)  
white_summary <- paste0(white_percent)

# Output
result0 <- data.frame(
  Sample_size = sample_size,
  Age_mean_sd = age_summary,
  Male_n_percent = male_summary,
  Townsend_index_mean_sd = townsend_summary,
  Ethnicity_White_percent = white_summary
)

##Participants with proteomics data
df1 <- subset(df, X_merge == 3)

# Sample size
sample_size <- nrow(df1)

# Age (mean ± sd)
age_mean <- mean(df1$Age_attending_2, na.rm = TRUE)
age_sd <- sd(df1$Age_attending_2, na.rm = TRUE)
age_summary <- paste0(round(age_mean, 2), " ± ", round(age_sd, 2))  

# Male (n, %)
male_count <- sum(df1$Sex == 1, na.rm = TRUE)
male_percent <- round(male_count / sample_size * 100, 2)  
male_summary <- paste0(male_count, " (", male_percent, ")")

# Townsend index (mean ± sd)
townsend_mean <- mean(df1$Townsend_index, na.rm = TRUE)
townsend_sd <- sd(df1$Townsend_index, na.rm = TRUE)
townsend_summary <- paste0(round(townsend_mean, 2), " ± ", round(townsend_sd, 2)) 

# Ethnicity (White, %)
white_count <- sum(df1$Ethnicity == 1, na.rm = TRUE)
white_percent <- round(white_count / sample_size * 100, 2)  
white_summary <- paste0(white_percent)

# Output
result1 <- data.frame(
  Sample_size = sample_size,
  Age_mean_sd = age_summary,
  Male_n_percent = male_summary,
  Townsend_index_mean_sd = townsend_summary,
  Ethnicity_White_percent = white_summary
)

result <- rbind(result0, result1)
