# DTI-ALPS Associtions
# This script investigates the association of influencing factors and aging hallmarks with DTI-ALPS index.

#=============================================================================
#1.Associations of influencing factors with DTI-ALPS index
#=============================================================================
library(lm.beta)
data<-read.csv("Data_ALPS_factors.csv")

##Continuous variables
result1<-c()
for (i in 3:86){
  fit<-lm(tA1000_2~data[,i],data=data)
  fit.std <- lm.beta(fit)
  result1<-rbind(result1,
                 c(colnames(data)[i], "0", coef(summary(fit.std))[2,]))
}
Result1 <- data.frame(result1[,c(1,2,3,4,5,6,7)])

##Categorical variables
for (col in 87:165){
  data[,col]<-factor(data[,col])
}
result1 <- c()
result2 <- c()
for (i in 87:165) {
  fit <- lm(tA1000_2 ~ data[, i], data = data)
  fit.std <- lm.beta(fit)
  for (j in 2:length(levels(data[, i]))) {
    coef_summary <- coef(summary(fit.std))[j, c(1:4)]  
    result1 <- rbind(result1, c(colnames(data)[i], coef_summary))
    result2 <- rbind(result2, levels(data[, i])[j])
  }
}
colnames(result2) <- "Levels"
result <- cbind(result1, result2)
Result2 <- data.frame(result[,c(1,7,2,3,4,5,6)])

Results <- rbind(Result1,Result2)
write.csv(Results, file = "Regression_ALPS_factors.csv", row.names = FALSE)

#=============================================================================
#2.Associations of aging hallmarks with DTI-ALPS index
#=============================================================================
library(lm.beta)

######2.1 Associations of brain IDPs with DTI-ALPS index
data<-read.csv("Data_ALPS_brain_total.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)

out_GM<- c()
for (i in 6:170){
  fit<-lm(tA1000_2~data[,i]+Sex+Age_attending_2+Townsend_index+Ethnicity,data=data)
  fit.std <- lm.beta(fit)
  out_GM<- rbind(out_GM, c(colnames(data)[i], "GM", coef(summary(fit.std))[2,]))
}

out_WM<- c()
for (i in 171:269){
  fit<-lm(tA1000_2~data[,i]+Sex+Age_attending_2+Townsend_index+Ethnicity,data=data)
  fit.std <- lm.beta(fit)
  out_WM<- rbind(out_WM, c(colnames(data)[i], "WM", coef(summary(fit.std))[2,]))
}

out_FC<- c()
for (i in 270:479){
  fit<-lm(tA1000_2~data[,i]+Sex+Age_attending_2+Townsend_index+Ethnicity,data=data)
  fit.std <- lm.beta(fit)
  out_FC<- rbind(out_FC, c(colnames(data)[i], "FC", coef(summary(fit.std))[2,]))
}

out<-c()
out<-rbind(out,
           out_GM,
           out_WM,
           out_FC
)

out <- data.frame(out)
write.csv(out,file="Regression_ALPS_brain_total.csv",row.names=FALSE)

######2.2 Association of cognitive performance with DTI-ALPS index
data<-read.csv("Data_ALPS_cognition.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)
data$Education<-factor(data$Education)
data$Smoke<-factor(data$Smoke)

out_total<- c()
for (i in 3:16){
  fit<-lm(data[,i]~tA1000_2+Sex+Age+TDI+Ethnicity+Education+Smoke+SBP+WHR+logBrain+logWMH,data=data)
  fit.std <- lm.beta(fit)
  out_total<- rbind(out_total, c(colnames(data)[i], "Total", coef(summary(fit.std))[2,]))
}
out_total <- data.frame(out_total)
write.csv(out_total,file="Regression_ALPS_cognition.csv",row.names=FALSE)

######2.3 Association of Telomeres with DTI-ALPS index
data<-read.csv("Data_ALPS_Telomeres.csv")
data$Sex<-factor(data$Sex)
data$Ethnicity<-factor(data$Ethnicity)

result1<-c()
for (i in 6:8){
  fit<-lm(data[,i]~tA1000_2+Age_attending_2+Sex+Townsend_index+Ethnicity,data=data)
  result1<-rbind(result1,
                 c(colnames(data)[i],"ALPS", coef(summary(fit))[2,]))
}
result <- data.frame(result1)
write.csv(result,file="Regression_ALPS_Telomeres.csv",row.names=FALSE)
