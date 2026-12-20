#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#Kopraesenzdaten
kopraesentheaterde <- theater2 %>%
  select(theaterform, month, physische_koprasenz_ja_nein_sonderfall) %>%
  mutate(theaterform = factor(theaterform, 
                              levels = c("Staatstheater", 
                                         "Landestheater", 
                                         "Stadttheater",
                                         "Keine Angabe")),
         physische_koprasenz_ja_nein_sonderfall = factor(physische_koprasenz_ja_nein_sonderfall, 
                                                         levels = c("ja",
                                                                    "nein", 
                                                                    "Sonderfall", 
                                                                    "Keine Angabe"))) %>%
  group_by(physische_koprasenz_ja_nein_sonderfall, month, theaterform) %>%
  summarise(count = n(),
         anteil = count / nrow(duplicatedde) * 100) %>%
  filter(theaterform != "Keine Angabe",
         physische_koprasenz_ja_nein_sonderfall != "Keine Angabe",
         month >= as.Date("2020-03-01")) %>%
  unique()

#grafik
p6.p <- ggplot(kopraesentheaterde, aes(month, anteil, 
                                       fill = physische_koprasenz_ja_nein_sonderfall)) +
  geom_bar(position = "fill", stat = "identity") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y", 
               limits = c(as.Date("2020-02-01"), 
                          as.Date("2022-08-15"))) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Kopräsenz",
       title = "Die Verteilung der physischen Kopräsenz nach Theaterform") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("ja" = "gold3",
                               "nein" = "darkgoldenrod4",
                               "Sonderfall" = "khaki2",
                               "Keine Angabe" = "snow4"),
                    breaks = c("ja", "nein", "Sonderfall")) +
  facet_wrap(~ theaterform, nrow = 3)
p6.p