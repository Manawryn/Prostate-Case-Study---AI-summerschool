library(lubridate)
library(dplyr)
library(psych)
library(VIM)

df <- read.csv("DATASET3.csv")

summary(as.factor(df$code))

df2 <- df %>% mutate(disease = case_when(code == "DE119" ~ "diabetes UNS", 
                                         code == "DE780" ~ "Hypercholesterolemia",
                                         code == "DH911" ~ "Age-related-hearing loss ", 
                                         code == "DI109" ~ "Essential-hypertension", 
                                         code == "DM819" ~ "Osteoporosis-UNS", 
                                         code == "DR339" ~ "Urinary-retention UNS", 
                                         TRUE ~ "other"))

library(tidyr) 
df3 <- df2 %>% mutate(diag = 1) %>% select(ID, disease, diag) 
df4 <- spread(df3, disease, diag) 
df4[is.na(df4)] <- 0 
