#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#daten in SPZ 2019/20
neu.ent.theater1920 <- neu.entstehung %>%
  group_by(formatkategorie, month, theaterform, entstehungsspielzeit) %>%
  filter(entstehungsspielzeit == "2019/20") %>%
  summarise(Anzahl = n())
date2 <- as.Date(neu.ent.theater1920$month, format = "%Y-%m-%d")
month2 <- format(date2, "%b")
neu.ent.theater1920["month1920"] <- month2
#anteil der formatkategorien berechnen
new <- neu.ent.theater1920 %>%
  mutate(Anteil = (Anzahl / nrow(neu.ent.theater1920)) * 100) %>%
  group_by(theaterform, month1920) %>%
  slice(which.max(Anzahl)) %>%
  mutate(formatkategorie = factor(formatkategorie, 
                                  levels = c("künstlerisches Kurzvideo", 
                                             "Vorstellung", 
                                             "Parcours",
                                             "Liederabend")),
         theaterform = factor(theaterform, levels = c("Staatstheater",
                                                      "Landestheater", 
                                                      "Stadttheater", 
                                                      "Keine Angabe"))) %>%
  filter(theaterform != "Keine Angabe")

#grafik
p3.1 <- ggplot(new, aes(x = month1920, y = Anteil, fill = formatkategorie)) +
  geom_col(position = "dodge") +
  labs(x = "Monat",
       y = "Anteil der Neu-Entstehungen",
       fill = "Formatkategorie",
       title = "Die häufigste Neu-Entstehungen nach Theaterform 2019/20") +
  theme_bw() +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  facet_wrap(~ theaterform) +
  scale_x_discrete(limits = c("Mär", "Apr", "Mai", "Jun", "Jul", "Aug")) +
  scale_fill_manual(values = c("künstlerisches Kurzvideo" = "forestgreen",
                               "Liederabend"= "plum3", 
                               "Parcours" = "mediumorchid1", 
                               "Vorstellung" = "darkorchid4",
                               "Soziale Projekte und gesellschaftspolitisches Engagement" = "#09B26E"))
p3.1

#zusatzgrafik
new1 <- neu.ent.theater1920 %>%
  mutate(Anteil = (Anzahl / nrow(neu.ent.theater1920)) * 100) %>%
  group_by(theaterform, month1920) %>%
  slice(which.max(Anzahl)) %>%
  mutate(formatkategorie = factor(formatkategorie, 
                                  levels = c("künstlerisches Kurzvideo", 
                                             "Vorstellung", 
                                             "Parcours",
                                             "Liederabend",
                                             "Soziale Projekte und gesellschaftspolitisches Engagement")),
         theaterform = factor(theaterform, levels = c("Staatstheater",
                                                      "Landestheater", 
                                                      "Stadttheater", 
                                                      "Keine Angabe")))
p3z.1 <- ggplot(new1, aes(x = month1920, 
                          y = Anteil, 
                          fill = formatkategorie)) +
  geom_col(position = "dodge") +
  labs(x = "Monat",
       y = "Anteil der Neu-Entstehungen",
       fill = "Formatkategorie",
       title = "Die häufigste Formatkategorien nach Theaterform") +
  theme_bw() +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  facet_wrap(~ theaterform) +
  scale_x_discrete(limits = c("Mär", "Apr", "Mai", "Jun", "Jul", "Aug")) +
  scale_fill_manual(values = c("künstlerisches Kurzvideo" = "forestgreen",
                               "Liederabend"= "plum3", 
                               "Parcours" = "mediumorchid1", 
                               "Vorstellung" = "darkorchid4",
                               "Soziale Projekte und gesellschaftspolitisches Engagement" = "mediumblue")) +
  guides(fill=guide_legend(nrow=3, byrow=TRUE))
p3z.1
