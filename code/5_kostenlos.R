#zu deutsche zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")

#kostenlose Daten
kostenlosde <- theater1 %>%
  filter(str_detect(kostenpflichtig_kostenlos, "kostenlos")) %>%
  select(formatkategorie, month, kostenpflichtig_kostenlos, entstehungsspielzeit) %>%
  mutate(formatkategorie = trimws(formatkategorie),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA), 
                                       keine.angabe, 
                                       entstehungsspielzeit),
         formatkategorie = ifelse(formatkategorie %in% c("?", " ", "–", "_", NA), 
                                  keine.angabe, 
                                  formatkategorie),
         ueberkategorie = ifelse(formatkategorie %in% u1, 
                                 "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2,
                                        "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3,
                                               "Diskursformate",
                                               ifelse(formatkategorie %in% u4, 
                                                      "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5, 
                                                             "Medizinisches", 
                                                             formatkategorie))))),
         country = "Deutschland",
         ueberkategorie = factor(ueberkategorie, levels = c("Vorstellungsähnliche Formate",
                                                            "Audiovisuelle und Digitalformate",
                                                            "Partizipative Formate",
                                                            "Diskursformate",
                                                            "Medizinisches",
                                                            "Keine Angabe"))) %>%
  group_by(month, ueberkategorie, country) %>%
  summarise(anzahl = n())

kostenlosuk <- theateruk1 %>%
  filter(str_detect(kostenpflichtig_kostenlos, "kostenlos")) %>%
  select(formatkategorie, month, kostenpflichtig_kostenlos, entstehungsspielzeit) %>%
  mutate(formatkategorie = trimws(formatkategorie),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA), 
                                       keine.angabe, 
                                       entstehungsspielzeit),
         formatkategorie = ifelse(formatkategorie %in% c("?", " ", "–", "_", NA), 
                                  keine.angabe, 
                                  formatkategorie),
         ueberkategorie = ifelse(formatkategorie %in% u1, 
                                 "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2,
                                        "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3, 
                                               "Diskursformate",
                                               ifelse(formatkategorie %in% u4, 
                                                      "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5,
                                                             "Medizinisches", 
                                                             formatkategorie))))),
         country = "England") %>%
  group_by(month, ueberkategorie, country) %>%
  summarise(anzahl = n())

kostenlosch <- theaterch1 %>%
  filter(str_detect(kostenpflichtig_kostenlos, "kostenlos")) %>%
  select(formatkategorie, month, kostenpflichtig_kostenlos, entstehungsspielzeit) %>%
  mutate(formatkategorie = trimws(formatkategorie),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA),
                                       keine.angabe, 
                                       entstehungsspielzeit),
         formatkategorie = ifelse(formatkategorie %in% c("?", " ", "–", "_", NA),
                                  keine.angabe,
                                  formatkategorie),
         ueberkategorie = ifelse(formatkategorie %in% u1,
                                 "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2, 
                                        "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3,
                                               "Diskursformate",
                                               ifelse(formatkategorie %in% u4,
                                                      "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5,
                                                             "Medizinisches",
                                                             formatkategorie))))),
         country = "Schweiz") %>%
  group_by(month, ueberkategorie, country) %>%
  summarise(anzahl = n())

#datenkombinierung
kostenlosfull <- rbind(kostenlosde, kostenlosuk, kostenlosch)
kostenlosfull <- kostenlosfull %>%
  mutate(country = factor(country, levels = c("Deutschland", "England", "Schweiz")),
         ueberkategorie = factor(ueberkategorie, 
                                 levels = c("Vorstellungsähnliche Formate",
                                            "Audiovisuelle und Digitalformate",
                                            "Partizipative Formate",
                                            "Diskursformate",
                                            "Medizinisches",
                                            "Keine Angabe")))

#grafiken
#deutsche grafik
p5.3de <- ggplot(kostenlosde, aes(month, anzahl, fill = ueberkategorie)) + 
  geom_bar(position = "fill", stat = "identity") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y",  
               limits = c(as.Date("2020-02-01"), NA)) +
  scale_y_continuous(labels = percent_format()) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Überkategorien",
       title = "Die kostenlosen Formatkategorien") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country, nrow = 3) +
  guides(fill=guide_legend(nrow=2, byrow=TRUE))
p5.3de

p5.3ppver <- ggplot(kostenlosfull, aes(month, anzahl, 
                                       fill = ueberkategorie)) + 
  geom_bar(position = "fill", stat = "identity") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y",  
               limits = c(as.Date("2020-02-01"), NA)) +
  scale_y_continuous(labels = percent_format()) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Überkategorien",
       title = "Die kostenlosen Formatkategorien") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country, nrow = 3) +
  guides(fill=guide_legend(nrow = 2, byrow=TRUE))
p5.3ppver

#zusatzgrafiken
p5.3dez <- ggplot(kostenlosde, aes(month, anzahl, 
                                   fill = ueberkategorie)) + 
  geom_bar(position = "fill", stat = "identity") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  scale_y_continuous(labels = percent_format()) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Überkategorien",
       title = "Die kostenlosen Formatkategorien") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country, nrow = 3) +
  guides(fill=guide_legend(nrow=2, byrow=TRUE))
p5.3dez

p5.3dez1 <- ggplot(kostenlosde, aes(month, anzahl, 
                                   fill = ueberkategorie)) + 
  geom_col() +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anzahl an Aufführungen",
       fill = "Überkategorien",
       title = "Die kostenlosen Formatkategorien") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country, nrow = 3) +
  guides(fill=guide_legend(nrow=2, byrow=TRUE))
p5.3dez1
