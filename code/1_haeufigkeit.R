#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#formatkategorie in DE
formatkategorien <- theater1 %>%
  select(formatkategorie)

formatkategorienuk <- theateruk1 %>%
  select(formatkategorie)

formatkategoriench <- theaterch1 %>%
  select(formatkategorie)

#Gruppierung nach Ueberformatkategorie
u1 <- c("Live Cam Performance", 
        "Social Media Theater", 
        "VR", 
        "Telefonformat",
        "Podcast / Hörfunk",
        "Hörbuch / Hörspiel", 
        "Playlist", 
        "Einblicke in den Theaterbetrieb",
        "Spiel- und Animationsfilm / Serie",
        "künstlerisches Kurzvideo")
u2 <- c("Open Stage", 
        "Spielangebote und Anleitungen",
        "Workshops/Kurse", 
        "Soziale Projekte und gesellschaftspolitisches Engagement")
u3 <- c("produktionsbezogene Gesprächsformate", 
        "themenbezogene Gesprächsformate", 
        "Thementag")
u4 <- c("Konzert", 
        "Lesung",
        "Liederabend", 
        "Parcours", 
        "Fest", 
        "Führung", 
        "Vorstellung", 
        "Ausstellung / Installation")
u5 <- c("Medizinisches Angebot")
ueberkategorie.dfde <- formatkategorien %>%
  mutate(ueberkategorie = ifelse(formatkategorie %in% u1, "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2, "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3, "Diskursformate",
                                               ifelse(formatkategorie %in% u4, "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5, "Medizinisches", formatkategorie))))))

ueberkategorie.dfuk <- formatkategorienuk %>%
  mutate(ueberkategorie = ifelse(formatkategorie %in% u1, "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2, "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3, "Diskursformate",
                                               ifelse(formatkategorie %in% u4, "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5, "Medizinisches", formatkategorie))))))

ueberkategorie.dfch <- formatkategoriench %>%
  mutate(ueberkategorie = ifelse(formatkategorie %in% u1, "Audiovisuelle und Digitalformate",
                                 ifelse(formatkategorie %in% u2, "Partizipative Formate",
                                        ifelse(formatkategorie %in% u3, "Diskursformate",
                                               ifelse(formatkategorie %in% u4, "Vorstellungsähnliche Formate", 
                                                      ifelse(formatkategorie %in% u5, "Medizinisches", formatkategorie))))))

ueberkategoriede.df.plot<- ueberkategorie.dfde %>%
  group_by(ueberkategorie) %>%
  summarise(Anzahl = n()) %>%
  mutate(Anteil = (Anzahl / nrow(ueberkategorie.dfde)) * 100)

ueberkategorieuk.df.plot<- ueberkategorie.dfuk %>%
  group_by(ueberkategorie) %>%
  summarise(Anzahl = n()) %>%
  mutate(Anteil = (Anzahl / nrow(ueberkategorie.dfuk)) * 100)

ueberkategoriech.df.plot<- ueberkategorie.dfch %>%
  group_by(ueberkategorie) %>%
  summarise(Anzahl = n()) %>%
  mutate(Anteil = (Anzahl / nrow(ueberkategorie.dfuk)) * 100)

ueberkategoriede.df.plot["country"] <- "Deutschland"
ueberkategorieuk.df.plot["country"] <- "England"
ueberkategoriech.df.plot["country"] <- "Schweiz"

ueberkategorie.full <- rbind(ueberkategoriech.df.plot, 
                             ueberkategoriede.df.plot, 
                             ueberkategorieuk.df.plot)
ueberkategorie.full <- ueberkategorie.full %>%
  mutate(country = factor(country, 
                          levels = c("Deutschland", "England", "Schweiz"))) %>%
  mutate(ueberkategorie = factor(ueberkategorie, levels = c(keine.angabe,
                                                            "Kernprogramm",
                                                            "Medizinisches",
                                                            "Diskursformate",
                                                            "Partizipative Formate",
                                                            "Audiovisuelle und Digitalformate", 
                                                            "Vorstellungsähnliche Formate")))

de.df <- ueberkategorie.full %>%
  filter(country == "Deutschland") %>%
  mutate(ueberkategorie = factor(ueberkategorie, levels = c(keine.angabe,
                                                            "Kernprogramm",
                                                            "Medizinisches",
                                                            "Diskursformate",
                                                            "Partizipative Formate",
                                                            "Audiovisuelle und Digitalformate", 
                                                            "Vorstellungsähnliche Formate")))
de.df.ohne.keineangabe <- de.df %>%
  filter(ueberkategorie != keine.angabe)

#grafik ohne "keine Angabe"
p1 <- ggplot(de.df.ohne.keineangabe, aes(x = reorder(ueberkategorie, -Anteil), y = Anteil, fill = ueberkategorie))+
  geom_bar(stat = "identity") +
  labs(x = "Überkategorie",
       y = "Anteil an Aufführungen",
       fill = "Überkategorie",
       title = "Anteil der häufigsten Formatkategorien in Deutschland") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  guides(fill = guide_legend(reverse = TRUE)) +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country)
p1

ueberkategorie.ohnekeineangabe <- ueberkategorie.full %>%
  filter(ueberkategorie != keine.angabe)

#vergleichgrafik
p1.1 <- ggplot(ueberkategorie.ohnekeineangabe, aes(x = reorder(ueberkategorie, -Anteil), y = Anteil, fill = ueberkategorie)) +
  geom_bar(stat = "identity") +
  labs(x = "Überkategorie",
       y = "Anteil an Aufführungen",
       fill = "Überkategorie",
       title = "Anteil der häufigsten Formatkategorien im Vergleich") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  guides(fill = guide_legend(reverse = TRUE)) +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country)
p1.1

#zusaetzliche Grafiken----------------------------------------------------------
#mit Keine Angabe
pz1 <- ggplot(de.df, aes(x = reorder(ueberkategorie, -Anteil), y = Anteil, fill = ueberkategorie))+
  geom_bar(stat = "identity") +
  labs(x = "Überkategorie",
       y = "Anteil an Aufführungen",
       fill = "Überkategorie",
       title = "Anteil der häufigsten Formatkategorien in Deutschland") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  guides(fill = guide_legend(reverse = TRUE)) +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country)
pz1

pz1.1 <- ggplot(ueberkategorie.full, aes(x = reorder(ueberkategorie, -Anteil), y = Anteil, fill = ueberkategorie)) +
  geom_bar(stat = "identity") +
  labs(x = "Überkategorie",
       y = "Anteil an Aufführungen",
       fill = "Überkategorie",
       title = "Anteil der häufigsten Formatkategorien im Vergleich") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  guides(fill = guide_legend(reverse = TRUE)) +
  scale_fill_manual(values = c("Kernprogramm" = "aquamarine3", 
                               "Keine Angabe" = "snow4",
                               "Medizinisches" = "#BC8F8F", 
                               "Diskursformate" = "darkorange2", 
                               "Partizipative Formate" = "mediumblue", 
                               "Audiovisuelle und Digitalformate" = "forestgreen", 
                               "Vorstellungsähnliche Formate" = "darkorchid4")) +
  facet_wrap(~ country)
pz1.1

vor.kat <- ueberkategorie.dfde %>%
  filter(ueberkategorie == "Vorstellungsähnliche Formate") %>%
  group_by(formatkategorie) %>%
  summarise(Anzahl = n())
vor.kat <- vor.kat %>%
  mutate(Anteil = (Anzahl / nrow(vor.kat)))
p1.a <- ggplot(vor.kat, aes(x = reorder(formatkategorie, -Anteil), y = Anteil, fill = reorder(str_wrap(formatkategorie,40), Anteil))) +
  geom_bar(stat = "identity") +
  labs(title = "Anteil aller Vorstellungsähnlichen Formaten",
       x = "Formatkategorie",
       y = "Anteil an Aufführungen",
       fill = "Formatkategorie") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  guides(fill = guide_legend(reverse = TRUE)) +
  geom_text(aes(label = paste0(round(Anzahl, 2))),
            position = position_stack(vjust = 0.5),
            size = 15) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  scale_fill_manual(values = colorRampPalette(c("#DECEF5", "darkorchid4"))(nrow(unique(vor.kat))))
p1.a

aud.kat <- ueberkategorie.dfde %>%
  filter(ueberkategorie == "Audiovisuelle und Digitalformate") %>%
  group_by(formatkategorie) %>%
  summarise(Anzahl = n())
aud.kat <- aud.kat %>%
  mutate(Anteil = (Anzahl / nrow(aud.kat)))
p1.b <- ggplot(aud.kat, aes(x = reorder(formatkategorie, -Anteil), y = Anteil, fill = reorder(str_wrap(formatkategorie,40), Anteil))) +
  geom_bar(stat = "identity") +
  labs(title = "Anteil aller Audiovisuellen und Digitalformaten",
       x = "Formatkategorie",
       y = "Anteil an Aufführungen",
       fill = "Formatkategorie") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  guides(fill = guide_legend(reverse = TRUE, nrow = 3)) +
  geom_text(aes(label = paste0(round(Anzahl, 2))),
            position = position_stack(vjust = 0.5),
            size = 15) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  scale_fill_manual(values = colorRampPalette(c("#9AF0CB", "forestgreen"))(nrow(unique(aud.kat))))
p1.b

part.kat <- ueberkategorie.dfde %>%
  filter(ueberkategorie == "Partizipative Formate") %>%
  group_by(formatkategorie) %>%
  summarise(Anzahl = n())
part.kat <- part.kat %>%
  mutate(Anteil = (Anzahl / nrow(part.kat)))
legend_label <- levels(factor(part.kat$formatkategorie))
legend_label_wrapped <- str_wrap(legend_label, width = 10)
p1.c <- ggplot(part.kat, aes(x = reorder(formatkategorie, -Anteil), y = Anteil, fill = reorder(str_wrap(formatkategorie,40), Anteil))) +
  geom_bar(stat = "identity") +
  labs(title = "Anteil aller Partizipativen Formaten",
       x = "Formatkategorie",
       y = "Anteil an Aufführungen",
       fill = "Formatkategorie") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  guides(fill = guide_legend(reverse = TRUE)) +
  geom_text(aes(label = paste0(round(Anzahl, 2))),
            position = position_stack(vjust = 0.5),
            size = 15) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  scale_fill_manual(values = colorRampPalette(c("#A8D0D7", "mediumblue"))(nrow(unique(part.kat))))
p1.c

dis.kat <- ueberkategorie.dfde %>%
  filter(ueberkategorie == "Diskursformate") %>%
  group_by(formatkategorie) %>%
  summarise(Anzahl = n())
dis.kat <- dis.kat %>%
  mutate(Anteil = (Anzahl / nrow(dis.kat)))
p1.d <- ggplot(dis.kat, aes(x = reorder(formatkategorie, -Anteil), y = Anteil, fill = reorder(str_wrap(formatkategorie,40), Anteil))) +
  geom_bar(stat = "identity") +
  labs(title = "Anteil aller Diskusformaten",
       x = "Formatkategorie",
       y = "Anteil an Aufführungen",
       fill = "Formatkategorie") +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  guides(fill = guide_legend(reverse = TRUE)) +
  geom_text(aes(label = paste0(round(Anzahl, 2))),
            position = position_stack(vjust = 0.5),
            size = 15) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  scale_fill_manual(values = colorRampPalette(c("#FFEFC6", "darkorange2"))(nrow(unique(dis.kat))))
p1.d

med.kat <- ueberkategorie.dfde %>%
  filter(ueberkategorie == "Medizinisches") %>%
  group_by(formatkategorie) %>%
  summarise(Anzahl = n())
med.kat <- med.kat %>%
  mutate(Anteil = (Anzahl / nrow(med.kat) * 10))
p1.e <- ggplot(med.kat, aes(x = reorder(formatkategorie, -Anteil), y = Anteil, fill = reorder(str_wrap(formatkategorie,40), Anteil))) +
  geom_bar(stat = "identity") +
  labs(title = "Anteil aller Medizinisches",
       x = "Formatkategorie",
       y = "Anteil an Aufführungen",
       fill = "Formatkategorie") +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  guides(fill = guide_legend(reverse = TRUE)) +
  geom_text(aes(label = paste0(round(Anzahl, 2))),
            position = position_stack(vjust = 0.5),
            size = 15) +
  scale_fill_manual(values = colorRampPalette(c("#BC8F8F"))(nrow(unique(med.kat))))
p1.e
