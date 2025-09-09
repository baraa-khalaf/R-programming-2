install.packages("readxl")
library(readxl)
library(tidyverse)

gallstone_pre <- read_excel("Gallstone-dataset-uci.xlsx", col_names = T)

Gallstone_Aft1 <- gallstone_pre%>%
  mutate(Gender = case_when(
    Gender == 0 ~ "Male",
    Gender == 1 ~ "Female",
    TRUE ~ NA_character_),
  `Gallstone Status` = case_when(
    `Gallstone Status` == 0 ~ "None",
    `Gallstone Status` == 1 ~ "Present",
    TRUE ~ NA_character_),
  Comorbidity = case_when(
    Comorbidity == 0 ~ "No Comorbidity",
    Comorbidity == 1 ~ "1 Comorbidity",
    Comorbidity == 2 ~ "2 Comorbidities",
    Comorbidity == 3 ~ "Three or more",
    TRUE ~ NA_character_),
  `Coronary Artery Disease (CAD)` = case_when(
    `Coronary Artery Disease (CAD)` == 0 ~ "No",
    `Coronary Artery Disease (CAD)` == 1 ~ "Yes",
    TRUE ~ NA_character_),
  Hypothyroidism = case_when(
    Hypothyroidism == 0 ~ "No",
    Hypothyroidism == 1 ~ "Yes",
    TRUE ~ NA_character_),
  Hyperlipidemia = case_when(
    Hyperlipidemia == 0 ~ "No",
    Hyperlipidemia == 1 ~ "Yes",
    TRUE ~ NA_character_),
  `Diabetes Mellitus (DM)` = case_when(
    `Diabetes Mellitus (DM)` == 0 ~ "No",
    `Diabetes Mellitus (DM)` == 1 ~ "Yes",
    TRUE ~ NA_character_),
  `Hepatic Fat Accumulation (HFA)` = case_when(
    `Hepatic Fat Accumulation (HFA)` == 0 ~ "No",
    `Hepatic Fat Accumulation (HFA)` == 1 ~ "Grade 1 / mild",
    `Hepatic Fat Accumulation (HFA)` == 2 ~ "Grade 2 / moderate",
    `Hepatic Fat Accumulation (HFA)` == 3 ~ "Grade 3 / severe",
    `Hepatic Fat Accumulation (HFA)` == 4 ~ "Grade 4 / very severe",
    TRUE ~ NA_character_))

Gallstone_Aft1 <- Gallstone_Aft1 %>%
  rename(BMI = `Body Mass Index (BMI)`)

AvgBMI_AvgViscerFat_vs_Status <- Gallstone_Aft1 %>%
  group_by(`Gallstone Status`, Gender) %>%
  summarize(average_visceral_fat = mean(`Visceral Fat Area (VFA)`),
                                        average_BMI = mean(BMI))

AvgBMI_AvgViscerFat_vs_Status

library(ggplot2)            
ggplot(Gallstone_Aft1, aes(x = `Total Fat Content (TFC)`  , y = `Visceral Fat Area (VFA)`, colour = `Gender`))+
  geom_point() +
  facet_wrap(~ `Gallstone Status`)

ggplot(Gallstone_Aft1, aes(x = `Total Fat Content (TFC)`  , y = `Visceral Fat Area (VFA)`, colour = `Gallstone Status`))+
  geom_point() +
  facet_wrap(~ `Gender`)

Gallstone_Aft1 <- Gallstone_Aft1 %>%
  mutate( `BMI Category` = cut(`BMI`, c(0, 18.5, 24.9, 29.9, 34.9, 39.9, Inf),
                               labels = c("Underweight", "Normal Weight", "Overweight", "Obesity 1", "Obesity 2", "Obesity 3")))

Gallstone_Aft1 <- Gallstone_Aft1 %>% relocate(`BMI Category`, .after = BMI)

BMI_GallstoneStat_Grouped_for_TotFatCont <- Gallstone_Aft1 %>%
  group_by(`Gallstone Status`, `BMI Category`) %>%
  relocate(`BMI Category`, BMI, `Total Fat Content (TFC)`,.before = Age)%>%
  slice_max(`Total Fat Content (TFC)`, n = 10) %>%
  
  ggplot(aes(x =`Total Fat Content (TFC)`, y = BMI, color = `BMI Category`))+
  geom_point()+
  geom_smooth(method = "lm", se = F)

BMI_GallstoneStat_Grouped_for_TotFatCont

fisher.test(table(Gallstone_Aft1$`Gender`,factor(Gallstone_Aft1$`Coronary Artery Disease (CAD)`)))

table(Gallstone_Aft1$Gender == "Male" & Gallstone_Aft1$BMI > 29.9,factor(Gallstone_Aft1$`Coronary Artery Disease (CAD)`)) %>%
  fisher.test()
