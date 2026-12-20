#libraries
library(dplyr)
library(ggplot2)
library(patchwork)
library(readxl)
library(janitor)
library(here)
library(scales)
library(ggrepel)
library(stringr)
library(tidyr)
#datenloading
theaterDE <- read_excel(here("Angebotsanalyse_DTL_StaBLab_27.11.23.xlsx"),
                        skip = 0,
                        .name_repair = make_clean_names)
theaterCH <- read_excel("Angebotsanalyse_UK_CH_StaBLab_12.12.23.xlsx",
                        sheet = "Schweiz",
                        .name_repair = make_clean_names)
theaterUK <- read_excel("Angebotsanalyse_UK_CH_StaBLab_12.12.23.xlsx",
                        sheet = "England",
                        .name_repair = make_clean_names)
theaterCH <- theaterCH[1:387,]
theaterDE <- theaterDE[1:(nrow(theaterDE) - 1),]
keine.angabe <- c("Keine Angabe")

#saubere deutsche daten
theater1 <- theaterDE %>%
  mutate_all(~ ifelse(. %in% c("?", "–", " ", NA), keine.angabe, .)) %>%
  mutate(formatkategorie = trimws(formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("soziale Projekte und gesellschaftspolitisches Engagement", 
                                                         "Soziale Projekte und gesellschaftspolitisches Engagement"),
                                  "Soziale Projekte und gesellschaftspolitisches Engagement",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("produktionsbezogene Gesprächsformate", 
                                                         "Produktionsbezogene Gesprächsformate"),
                                  "produktionsbezogene Gesprächsformate",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("themenbezogene Gesprächsformate", 
                                                         "Themenbezogene Gesprächsformate"),
                                  "themenbezogene Gesprächsformate",
                                  formatkategorie),
         theaterform = ifelse(theaterform == "siehe Nr. 130", "Staatstheater", theaterform),
         entstehungsspielzeit = ifelse(entstehungsspielzeit == "2019/2020", "2019/20",
                                       ifelse(entstehungsspielzeit == "2020/2021", "2020/21",
                                              ifelse(entstehungsspielzeit == "2021/2022", "2021/22",
                                                     ifelse(entstehungsspielzeit == "2022/2023", "2022/23", keine.angabe)))))
datum <- as.Date(as.numeric(theater1$entstehungsmonat), origin = "1899-12-30")
theater1$entstehungsmonat <- datum
date <- as.Date(theater1$entstehungsmonat, format = "%Y-%m-%d")
month <- format(date, "%Y-%b")
theater1["month"] <- month
theater1$month <- as.Date(paste0(theater1$month, "-01"), "%Y-%b-%d")

dop.tform <- theater1 %>%
  filter(theaterform == "Stadttheater / Landestheater")
dop.tform <- dop.tform %>%
  mutate(theaterform = ifelse(theaterform %in% c("Stadttheater", 
                                                 "Stadttheater / Landestheater"), 
                              "Stadttheater", 
                              theaterform))
theater2 <- theater1 %>%
  mutate(theaterform = ifelse(theaterform %in% c("Landestheater", 
                                                 "Stadttheater / Landestheater"), 
                              "Landestheater", 
                              theaterform))
theater2 <- rbind(theater2, dop.tform)

#saubere englische daten
theateruk1 <- theaterUK %>%
  mutate(formatkategorie = trimws(formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("soziale Projekte und gesellschaftspolitisches Engagement", 
                                                         "Soziale Projekte und gesellschaftspolitisches Engagement"),
                                  "Soziale Projekte und gesellschaftspolitisches Engagement",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("produktionsbezogene Gesprächsformate", 
                                                         "Produktionsbezogene Gesprächsformate"),
                                  "produktionsbezogene Gesprächsformate",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("themenbezogene Gesprächsformate", 
                                                         "Themenbezogene Gesprächsformate"),
                                  "themenbezogene Gesprächsformate",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("?", "–", " ", NA), 
                                  keine.angabe, 
                                  formatkategorie),
         formatkategorie = ifelse(is.na(formatkategorie), 
                                  keine.angabe, 
                                  formatkategorie)) 
date <- as.Date(theateruk1$entstehungsmonat, format = "%Y-%m-%d")
month <- format(date, "%Y-%b")
theateruk1["month"] <- month
theateruk1$month <- as.Date(paste0(theateruk1$month, "-01"), "%Y-%b-%d")

#saubere swissdaten
theaterch1 <- theaterCH %>%
  mutate(formatkategorie = trimws(formatkategorie)) %>%
  mutate(formatkategorie = ifelse(formatkategorie %in% c("soziale Projekte und gesellschaftspolitisches Engagement", 
                                                         "Soziale Projekte und gesellschaftspolitisches Engagement"),
                                  "Soziale Projekte und gesellschaftspolitisches Engagement",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("produktionsbezogene Gesprächsformate", 
                                                         "Produktionsbezogene Gesprächsformate"),
                                  "produktionsbezogene Gesprächsformate",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("themenbezogene Gesprächsformate", 
                                                         "Themenbezogene Gesprächsformate"),
                                  "themenbezogene Gesprächsformate",
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie == "produktionsbezogene Gesprächsformate", 
                                  "produktionsbezogene Gesprächsformate", 
                                  formatkategorie),
         formatkategorie = ifelse(formatkategorie %in% c("?", "–", " ", NA), 
                                  keine.angabe, 
                                  formatkategorie),
         formatkategorie = ifelse(is.na(formatkategorie), 
                                  keine.angabe, 
                                  formatkategorie)) 
date <- as.Date(theaterch1$entstehungsmonat, format = "%Y-%m-%d")
month <- format(date, "%Y-%b")
theaterch1["month"] <- month
theaterch1$month <- as.Date(paste0(theaterch1$month, "-01"), "%Y-%b-%d")

#dulpicated values
duplicatedde <- theater1 %>%
  select(month, format_name, theaterform) %>%
  mutate(duplicated = ifelse(duplicated(month) & 
                               duplicated(theaterform) & 
                               duplicated(format_name) & 
                               format_name != keine.angabe & 
                               theaterform != keine.angabe, TRUE, FALSE)) %>%
  filter(duplicated == FALSE)

duplicateduk <- theateruk1 %>%
  select(month, format_name) %>%
  mutate(duplicated = ifelse(duplicated(month) & 
                               duplicated(format_name) & 
                               format_name != keine.angabe, TRUE, FALSE)) %>%
  filter(duplicated == FALSE)

duplicatedch <- theaterch1 %>%
  select(month, format_name) %>%
  mutate(duplicated = ifelse(duplicated(month) & 
                               duplicated(format_name) & 
                               format_name != keine.angabe, 
                             TRUE, FALSE)) %>%
  filter(duplicated == FALSE)

Sys.setlocale("LC_ALL", "de_DE.UTF-8")

#country Spalte adden
data1 <- theater1 %>%
  select(month,formatkategorie) %>%
  mutate(country = "Deutschland")
data2 <- theateruk1 %>%
  select(month,formatkategorie) %>%
  mutate(country = "England")
data3 <- theaterch1 %>%
  select(month,formatkategorie) %>%
  mutate(country = "Schweiz")

#datenkombinierung
data.full <- rbind(data1, data2, data3) %>%
  group_by(country) %>%
  mutate(country = factor(country, 
                          levels = c("Deutschland", 
                                     "England", 
                                     "Schweiz"))) %>%
  summarise(count = n())

#datenueberblick
pp <- ggplot(data.full, aes(country, count)) +
  geom_col() +
  theme_bw() +
  labs(x = "Land",
       y = "Anzahl an Aufführungen",
       title = "Anzahl der Daten") +
  ylim(0,3000) +
  theme(axis.title.x = element_text(size = 22),
        axis.title.y = element_text(size = 22),
        plot.title = element_text(size = 25),
        axis.text = element_text(size = 20))
pp
