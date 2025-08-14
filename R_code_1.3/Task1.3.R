library(lubridate)
library(dplyr)
library(psych)
library(VIM)

df1 <- read.csv("DATASET1.csv")
df2 <- read.csv("DATASET2.csv")
df3 <- read.csv("DATASET3.csv")

df2 %>% summarise_all(funs(sum(is.na(.)))) 

df3 <- df3 %>% mutate(disease = case_when(code == "DE119" ~ "Diabetes", 
                                          code == "DE780" ~ "Hypercholesterolemia",
                                          code == "DH911" ~ "AgeRelatedHearingLoss", 
                                          code == "DI109" ~ "EssentialHypertension", 
                                          code == "DM819" ~ "Osteoporosis", 
                                          code == "DR339" ~ "UrinaryRetention", 
                                          TRUE ~ "other"))

library(tidyr) 
df4 <- df3 %>% mutate(diag = 1) %>% select(ID, disease, diag) 

df5 <- spread(df4, disease, diag) 
df5[is.na(df5)] <- 0 

# merge two data frames by ID
total <- merge(df1,df2,by='ID', all.x = TRUE)
total_all <- merge(total,df5,by='ID', all.x = TRUE)

total_all <- total_all %>%
  mutate(
    AgeDiagnosis = year(as.period(interval(start = birthdate, end = prostdtfirst))),
    AgeMetastasis = if_else(metastasis == 1,
                                year(as.period(interval(start = birthdate, end = date_met))),
                                NA_real_)
  )

total_all

names(total_all)

total_all[c(18:23)][is.na(total_all[c(18:23)])] <- 0

total_all$urea[is.na(total_all$urea)] <- mean(total_all$urea, na.rm = TRUE)
total_all$albumin[is.na(total_all$albumin)] <- mean(total_all$albumin, na.rm = TRUE)
total_all$creatinine[is.na(total_all$creatinine)] <- mean(total_all$creatinine, na.rm = TRUE)
total_all$globulin[is.na(total_all$globulin)] <- mean(total_all$globulin, na.rm = TRUE)
total_all$monocyte[is.na(total_all$monocyte)] <- mean(total_all$monocyte, na.rm = TRUE)
total_all$lymphocyte[is.na(total_all$lymphocyte)] <- mean(total_all$lymphocyte, na.rm = TRUE)
total_all$thrombocyte[is.na(total_all$thrombocyte)] <- mean(total_all$thrombocyte, na.rm = TRUE)
total_all$erythrocyte[is.na(total_all$erythrocyte)] <- mean(total_all$erythrocyte, na.rm = TRUE)
total_all$psa[is.na(total_all$psa)] <- mean(total_all$psa, na.rm = TRUE)
total_all$coag_factor[is.na(total_all$coag_factor)] <- mean(total_all$coag_factor, na.rm = TRUE)



#Task 1.3.1

names(total_all)

bino <- glm(
  formula = metastasis ~ UrinaryRetention,
  data = total_all,
  family = "binomial"
)

# predictions for each patient with UrinaryRetention forced to 1 vs 0
p0 <- predict(bino, data.frame(UrinaryRetention = 0), type="response")
p1 <- predict(bino, data.frame(UrinaryRetention = 1), type="response") 



#Task 2

names(total_all)


df_strip <- glm(
  formula = metastasis ~ civil_status + cancer_family + AgeDiagnosis +
    monocyte + urea + lymphocyte + thrombocyte + erythrocyte +
    albumin + creatinine + globulin + psa + coag_factor +
    Diabetes + AgeRelatedHearingLoss +
    Hypercholesterolemia + EssentialHypertension +
    Osteoporosis + UrinaryRetention,
  data = total_all,
  family = "binomial"
)

#<- total_all[c( 5, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)]  #

summary(df_strip)


library(car)

vif(df_strip)


pca.model <- prcomp(total_all[8:17], center = TRUE, scale. = TRUE)

total_all$PC1 <- pca.model$x[, 1]
total_all$PC2 <- pca.model$x[, 2]
total_all$PC3 <- pca.model$x[, 3]

df_strip_2 <- glm(
  formula = metastasis ~ civil_status + cancer_family + AgeDiagnosis +
    PC1 + PC2 + PC3 + Diabetes + AgeRelatedHearingLoss +
    Hypercholesterolemia + EssentialHypertension +
    Osteoporosis + UrinaryRetention,
  data = total_all,
  family = "binomial"
)

summary(df_strip_2)

vif(df_strip_2)

#Task 3

df_matrix <- glm(
  formula = metastasis ~ cancer_family + AgeDiagnosis +
    PC1 + PC2 + PC3 + Diabetes + EssentialHypertension +
    Osteoporosis + UrinaryRetention,
  data = total_all,
  family = "binomial"
)

summary(df_matrix)

probabilities <- predict(df_matrix, new_data=totall_all, type="response")
predicted.classes <- ifelse(probabilities > 0.5, "1", "0")
predicted.classes <- as.factor(predicted.classes)

pred.results <- data.frame(total_all$metastasis, probabilities, predicted.classes)
making <- as.factor(total_all$metastasis)
library(caret)

confusionMatrix(data = predicted.classes, making)


#TASK 4

total_all$metastasis <- as.factor(total_all$metastasis)

train.control <- trainControl(method="cv", number=10, savePredictions=TRUE)

set.seed(123)
model <- train(metastasis ~ cancer_family + AgeDiagnosis + PC1 + PC2 + PC3 + Diabetes + AgeRelatedHearingLoss + Hypercholesterolemia + EssentialHypertension + Osteoporosis + UrinaryRetention, data = total_all, method = "glm", family = "binomial", trControl = train.control)
print(model) 


pred_fold <- model$pred

pred_fold$equal <- ifelse(pred_fold$pred == pred_fold$obs, 1,0)

library(dplyr) 
eachfold <- pred_fold %>% group_by(Resample) %>% summarise_at(vars(equal),list(Accuracy = mean))

eachfold

pred_fold <- model$pred




