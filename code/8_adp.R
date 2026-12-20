#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#DE
#partizipative daten
partde <- theater1 %>%
  filter(partizipativ_interaktiv_rezeptiv %in% c("partizipativ", 
                                                 "interaktiv/partizipativ")) %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "partizipativ",
         anteil = count/ nrow(theater1)*100)

#analoge daten
analogde <- theater1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "analog",
         anteil = count/ nrow(theater1)*100)

#digitale daten
digitalde <- theater1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "digital",
         anteil = count/ nrow(theater1)*100)

#datenkombinierung
adpde <- rbind(partde, analogde, digitalde) %>%
  mutate(art = factor(art, levels = c("analog",
                                      "digital", 
                                      "partizipativ")),
         country = "Deutschland") %>%
  filter(month >= as.Date("2020-03-01"))

#UK
#partizipative daten
partuk <- theateruk1 %>%
  filter(partizipativ_interaktiv_rezeptiv %in% c("partizipativ", 
                                                 "interaktiv/partizipativ")) %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "partizipativ",
         anteil = count/ nrow(theateruk1)*100)

#analoge daten
analoguk <- theateruk1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "analog",
         anteil = count/ nrow(theateruk1)*100)

#digitale daten
digitaluk <- theateruk1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "digital",
         anteil = count/ nrow(theateruk1)*100)

#datenkombinierung
adpuk <- rbind(partuk, analoguk, digitaluk) %>%
  mutate(art = factor(art, levels = c("partizipativ", "analog", "digital")),
         country = "England")
#CH
#partizipative daten
partch <- theaterch1 %>%
  filter(partizipativ_interaktiv_rezeptiv %in% c("partizipativ",
                                                 "interaktiv/partizipativ")) %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "partizipativ",
         anteil = count/ nrow(theaterch1)*100)

#analoge daten
analogch <- theaterch1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "analog",
         anteil = count/ nrow(theaterch1)*100)

#digitale daten
digitalch <- theaterch1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  group_by(month) %>%
  summarise(count = n()) %>%
  mutate(art = "digital",
         anteil = count/ nrow(theaterch1)*100)

#datenkombinierung
adpch <- rbind(partch, analogch, digitalch) %>%
  mutate(art = factor(art, levels = c("partizipativ", 
                                      "analog", 
                                      "digital")),
         country = "Schweiz")

#daten aus 3 Staaten kombinieren
adp.full <- rbind(adpde, adpuk, adpch) %>%
  mutate(country = factor(country, levels = c("Deutschland",
                                              "England", 
                                              "Schweiz")),
         art = factor(art, levels = c("partizipativ",
                                      "analog", 
                                      "digital")))

#grafik
#de
p7.de <- ggplot(adpde, aes(month, anteil, group = art, fill = art)) +
  geom_bar(position = "fill", stat = "identity") +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Art",
       title = "Zusammenhang zwischen analogen/digitalen und partizipativen Formaten") +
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
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y",
               limits = c(as.Date("2020-02-7"),
                          as.Date("2022-09-01"))) +
  facet_wrap(~ country) +
  scale_fill_manual(values = c("partizipativ" = "peru",
                               "analog" = "deeppink",
                               "digital" = "lightpink3",
                               "Keine Angabe" = "snow4"),
                    breaks = c("partizipativ", "analog", "digital"))
p7.de

#vergleich
p7.full <- ggplot(adp.full, aes(month, anteil,
                                group = art,
                                fill = art)) +
  geom_bar(position = "fill", stat = "identity") +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       fill = "Art",
       title = "Zusammenhang zwischen analogen/digitalen und partizipativen Formaten") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  scale_y_continuous(labels = percent_format()) +
  facet_wrap(~ country, nrow = 3, scales = "free_y") +
  scale_fill_manual(values = c("partizipativ" = "peru",
                                "analog" = "deeppink",
                                "digital" = "lightpink3",
                                "Keine Angabe" = "snow4"))
p7.full

#zusatzgrafik-------------------------------------------------------------------
p7.de1 <- ggplot(adpde, aes(month, anteil, group = art, color = art)) +
  geom_line(size = 2) +
  geom_point(size = 5) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       color = "Art",
       title = "Zusammenhang zwischen analogen/digitalen und partizipativen Formaten") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-7"), as.Date("2022-09-01"))) +
  facet_wrap(~ country) +
  scale_color_manual(values = c("partizipativ" = "peru",
                                "analog" = "deeppink",
                                "digital" = "lightpink3",
                                "Keine Angabe" = "snow4"),
                     breaks = c("partizipativ", "analog", "digital"))
p7.de1

p7.full1 <- ggplot(adp.full, aes(month, anteil, group = art, color = art)) +
  geom_line(size = 2) +
  geom_point(size = 5) +
  theme_bw() + 
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       color = "Art",
       title = "Zusammenhang zwischen analogen/digitalen und partizipativen Formaten") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  facet_wrap(~ country, nrow = 3, scales = "free_y") +
  scale_color_manual(values = c("partizipativ" = "peru",
                                "analog" = "deeppink",
                                "digital" = "lightpink3",
                                "Keine Angabe" = "snow4"),
                     breaks = c("partizipativ", "analog", "digital"))
p7.full1
