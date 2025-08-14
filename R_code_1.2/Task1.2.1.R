library(lubridate)
library(dplyr)
library(psych)
library(VIM)

df1 <- read.csv("DATASET1.csv")
df2 <- read.csv("DATASET2.csv")
df3 <- read.csv("DATASET3.csv")

df2 %>% summarise_all(funs(sum(is.na(.)))) 

df3 <- df3 %>% mutate(disease = case_when(code == "DE119" ~ "diabetes UNS", 
                                          code == "DE780" ~ "Hypercholesterolemia",
                                          code == "DH911" ~ "Age-related hearing loss ", 
                                          code == "DI109" ~ "Essential hypertension", 
                                          code == "DM819" ~ "Osteoporosis UNS", 
                                          code == "DR339" ~ "Urinary retention UNS", 
                                          TRUE ~ "other"))

library(tidyr) 
df4 <- df3 %>% mutate(diag = 1) %>% select(ID, disease, diag) 
df5 <- spread(df4, disease, diag) 
df5[is.na(df5)] <- 0 

# merge two data frames by ID
total <- merge(df1,df2,by='ID', all.x = TRUE)
total_all <- merge(total,df5,by='ID', all.x = TRUE)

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


#Task 1
total_all$test_result <- ifelse(total_all$psa > 20, 1,0)

total_all$TP <- ifelse((total_all$metastasis == 1 & total_all$test_result == 1), 1, 0) 
total_all$FP <- ifelse((total_all$metastasis == 0 & total_all$test_result == 1), 1, 0) 
total_all$TN <- ifelse((total_all$metastasis == 0 & total_all$test_result == 0), 1, 0) 
total_all$FN <- ifelse((total_all$metastasis == 1 & total_all$test_result == 0), 1, 0) 
TP <- sum(total_all$TP)
FP <- sum(total_all$FP)
TN <- sum(total_all$TN)
FN <- sum(total_all$FN)

Sensitivity <- TP/(TP+FN)

Specificity <- TN/(TN+FP)

Accuracy <- (TP+TN)/(TP+TN+FP+FN)

#Task 3
library(OptimalCutpoints)

cutpoint.Youden <- optimal.cutpoints(X = "psa", status = "metastasis", tag.healthy = 0, methods = "Youden", data = total_all, pop.prev = NULL, control = control.cutpoints(), ci.fit = FALSE, conf.level = 0.95, trace = FALSE) 
summary(cutpoint.Youden) 
plot(cutpoint.Youden) 

#MaxEfficiency   #Youden

#Task 4

pca.model <- prcomp(total_all[8:17], center = TRUE, scale. = TRUE)

components <- pca.model$x[, 1:3]
summary(components)

summary(pca.model) 

library(dplyr)

total_all <- bind_cols(total_all, components)

write.csv(total_all, 'PCA_my.csv', row.names = FALSE) 

      