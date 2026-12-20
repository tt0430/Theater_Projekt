#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#Anmeldung daten
anmeldungde <- theater1 %>%
  select(mit_ohne_anmeldung, month, entstehungsspielzeit) %>%
  mutate(mit_ohne_anmeldung = trimws(mit_ohne_anmeldung),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA),
                                       keine.angabe,
                                       entstehungsspielzeit),
         mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung %in% c("?", " ", "–", NA), 
                                     keine.angabe,
                                     mit_ohne_anmeldung))

anmeldungde1 <- anmeldungde %>% 
  filter(mit_ohne_anmeldung == "mit/ohne Anmeldung")
anmeldungde <- anmeldungde %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung", 
                                     "mit Anmeldung", 
                                     mit_ohne_anmeldung))
anmeldungde1 <- anmeldungde1 %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung",
                                     "ohne Anmeldung",
                                     mit_ohne_anmeldung))
anmeldungde.full <- rbind(anmeldungde, anmeldungde1)
anmeldungde.full$mit_ohne_anmeldung <- factor(anmeldungde.full$mit_ohne_anmeldung, 
                                              levels = c("mit Anmeldung",
                                                         "ohne Anmeldung",
                                                         keine.angabe))
anmeldungde.full <- anmeldungde.full %>%
  group_by(mit_ohne_anmeldung, month) %>%
  summarise(Anteil = n()) %>%
  mutate(anteil = (Anteil / nrow(theater1)) * 100,
         country = "Deutschland")

anmeldunggb <- theateruk1 %>%
  select(mit_ohne_anmeldung, month, entstehungsspielzeit) %>%
  mutate(mit_ohne_anmeldung = trimws(mit_ohne_anmeldung),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA),
                                       keine.angabe, 
                                       entstehungsspielzeit),
         mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung %in% c("?", " ", "–", NA), 
                                     keine.angabe, 
                                     mit_ohne_anmeldung))

anmeldunggb1 <- anmeldunggb %>% 
  filter(mit_ohne_anmeldung == "mit/ohne Anmeldung")
anmeldunggb <- anmeldunggb %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung", 
                                     "mit Anmeldung", 
                                     mit_ohne_anmeldung))
anmeldunggb1 <- anmeldunggb1 %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung", 
                                     "ohne Anmeldung", 
                                     mit_ohne_anmeldung))
anmeldunggb.full <- rbind(anmeldunggb, anmeldunggb1)
anmeldunggb.full$mit_ohne_anmeldung <- factor(anmeldunggb.full$mit_ohne_anmeldung, 
                                              levels = c("mit Anmeldung", 
                                                         "ohne Anmeldung",
                                                         keine.angabe))
anmeldunggb.full <- anmeldunggb.full %>%
  group_by(mit_ohne_anmeldung, month) %>%
  summarise(Anteil = n()) %>%
  mutate(anteil = (Anteil / nrow(theateruk1)) * 100,
         country = "England")

anmeldungch <- theaterch1 %>%
  select(mit_ohne_anmeldung, month, entstehungsspielzeit) %>%
  mutate(mit_ohne_anmeldung = trimws(mit_ohne_anmeldung),
         entstehungsspielzeit = ifelse(entstehungsspielzeit %in% c("?", " ", "–", NA),
                                       keine.angabe,
                                       entstehungsspielzeit),
         mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung %in% c("?", " ", "–", NA), 
                                     keine.angabe, 
                                     mit_ohne_anmeldung))

anmeldungch1 <- anmeldungch %>% 
  filter(mit_ohne_anmeldung == "mit/ohne Anmeldung")
anmeldungch <- anmeldungch %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung",
                                     "mit Anmeldung",
                                     mit_ohne_anmeldung))
anmeldungch1 <- anmeldungch1 %>%
  mutate(mit_ohne_anmeldung = ifelse(mit_ohne_anmeldung == "mit/ohne Anmeldung",
                                     "ohne Anmeldung",
                                     mit_ohne_anmeldung))
anmeldungch.full <- rbind(anmeldungch, anmeldungch1)
anmeldungch.full$mit_ohne_anmeldung <- factor(anmeldungch.full$mit_ohne_anmeldung, 
                                              levels = c("mit Anmeldung", 
                                                         "ohne Anmeldung", 
                                                         keine.angabe))
anmeldungch.full <- anmeldungch.full %>%
  group_by(mit_ohne_anmeldung, month) %>%
  summarise(Anteil = n()) %>%
  mutate(anteil = (Anteil / nrow(theaterch1)) * 100,
         country = "Schweiz")

#datenkombinierung
anmeldung.full <- rbind(anmeldungch.full, anmeldunggb.full, anmeldungde.full)
anmeldung.full$country <- factor(anmeldung.full$country,
                                 levels = c("Deutschland", "England", "Schweiz"))

#grafiken
#deutsche grafik
anmeldung.for.powerpoint <- anmeldungde.full %>%
  filter(month >= as.Date("2020-03-01"))
p4p <- ggplot(anmeldung.for.powerpoint, aes(month, 
                                            anteil,
                                            fill = mit_ohne_anmeldung)) +
  geom_bar(position = "fill", stat = "identity") +
  labs(fill = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y", 
               limits = c(as.Date("2020-02-01"), 
                          as.Date("2022-09-01"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_fill_manual(values = c("deepskyblue", "#3A48CE", "snow4")) +
  scale_y_continuous(labels = percent_format()) +
  facet_wrap(~ country)
p4p

#vergleich
anmeldung.full.p <- rbind(anmeldungch.full, anmeldunggb.full, anmeldung.for.powerpoint)
anmeldung.full.p$country <- factor(anmeldung.full.p$country,
                                   levels = c("Deutschland",
                                              "England", 
                                              "Schweiz"))
anmeldung.full.ohnekeineangabe.p <- anmeldung.full.p %>%
  filter(mit_ohne_anmeldung != keine.angabe)

p4.ver.p <- ggplot(anmeldung.full.p, aes(month, 
                                         anteil, 
                                         fill = mit_ohne_anmeldung)) +
  geom_bar(position = "fill", stat = "identity") +
  labs(fill = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren im Vergleich") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y", 
               limits = c(as.Date("2020-03-01"),
                          as.Date("2023-08-01"))) +
  theme_bw() +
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
  scale_fill_manual(values = c("deepskyblue", "#3A48CE", "snow4")) +
  facet_wrap(~ country, nrow = 3)
p4.ver.p

#zusatzgrafik
pz4 <- ggplot(anmeldungde.full, aes(month, anteil, 
                                    fill = mit_ohne_anmeldung)) +
  geom_bar(position = "fill", stat = "identity") +
  labs(fill = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren") +
  scale_x_date(date_breaks = "3 months", 
               date_labels = "%b %y") +
  theme_bw() +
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
  scale_fill_manual(values = c("#1B96FF", "#3A48CE", "snow4")) +
  facet_wrap(~ country)
pz4

pz4.ver <- ggplot(anmeldung.full, aes(month, anteil, 
                                      fill = mit_ohne_anmeldung)) +
  geom_bar(position = "fill", stat = "identity") +
  labs(fill = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  theme_bw() +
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
  scale_fill_manual(values = c("#1B96FF", "#3A48CE", "snow4")) +
  facet_wrap(~ country, nrow = 3)
pz4.ver

pz41 <- ggplot(anmeldung.for.powerpoint, aes(month, anteil, color = mit_ohne_anmeldung)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  labs(color = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x), limits = c(0, 15)) +
  scale_color_manual(values = c("deepskyblue", "#3A48CE", "snow4")) +
  facet_wrap(~ country)
pz41

p4.ver1 <- ggplot(anmeldung.full.p, aes(month, anteil, color = mit_ohne_anmeldung)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  labs(color = "Anmeldung",
       x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Die Entwicklung von Zugangsbarrieren im Vergleich") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x), limits = c(0, 15)) +
  scale_color_manual(values = c("deepskyblue", "#3A48CE", "snow4")) +
  facet_wrap(~ country, nrow = 3)
p4.ver1
