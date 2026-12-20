#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")
#before covid time
entstehung.vor.corona <- theater2 %>%
  filter(month < as.Date("2020-03-01"))
#after covid time
entstehung.nach.corona <- theater2 %>%
  filter(month >= as.Date("2020-03-01")) %>%
  mutate(entstehungsspielzeit = ifelse(entstehungsmonat == "2020-09-01", "2020/21", entstehungsspielzeit))
#all neu-entstehung
neu.entstehung <- anti_join(entstehung.nach.corona, entstehung.vor.corona, by = c("formatkategorie"))
neu.ent.theater <- neu.entstehung %>%
  group_by(formatkategorie, month, theaterform, entstehungsspielzeit, bundesland) %>%
  mutate(theaterform = ifelse(theaterform %in% c("?", " ", "–", NA), keine.angabe, theaterform))
date1 <- as.Date(neu.ent.theater$month, format = "%Y-%m-%d")
month1 <- format(date1, "%b")
neu.ent.theater["month"] <- month1
neu.ent.theater.df <- neu.ent.theater %>%
  group_by(month, entstehungsspielzeit) %>%
  summarise(anzahl = n())

#GB
neuentstehunggb <- theateruk1 %>%
  group_by(month, entstehungsspielzeit) %>%
  summarise(anzahl = n()) %>%
  arrange(desc(anzahl))
dateuk <- as.Date(neuentstehunggb$month, format = "%Y-%m-%d")
monthuk <- format(dateuk, "%b")
neuentstehunggb["month"] <- monthuk

#CH
neuentstehungch <- theaterch1 %>%
  group_by(month, entstehungsspielzeit) %>%
  summarise(anzahl = n()) %>%
  arrange(desc(anzahl))
datech <- as.Date(neuentstehungch$month, format = "%Y-%m-%d")
monthch <- format(datech, "%b")
neuentstehungch["month"] <- monthch

#country Spalte adden
neu.ent.theater.df["country"] <- "Deutschland"
neuentstehunggb["country"] <- "England"
neuentstehungch["country"] <- "Schweiz"

#anteil der formatkategorien berechnen
neuentstehunggb <- neuentstehunggb %>%
  group_by(entstehungsspielzeit, month) %>%
  mutate(anteil = anzahl/nrow(theateruk1) *100)

neuentstehungch <- neuentstehungch %>%
  group_by(entstehungsspielzeit, month) %>%
  mutate(anteil = anzahl/nrow(theaterch1) *100)

neu.ent.theater.df <- neu.ent.theater.df %>%
  group_by(entstehungsspielzeit, month) %>%
  mutate(anteil = anzahl/nrow(theater1) *100)

neuentstehung.full <- rbind(neu.ent.theater.df, neuentstehunggb, neuentstehungch)
neuentstehung.full$country <- factor(neuentstehung.full$country, levels = c("Deutschland", "England", "Schweiz"))

# Creating a data frame with Bundesland and Abkurzung
bundeslaender <- data.frame(
  bundesland = c("Baden-Württemberg", "Bayern", "Berlin", "Brandenburg", "Bremen",
                 "Hamburg", "Hessen", "Mecklenburg-Vorpommern", "Niedersachsen",
                 "Nordrhein-Westfalen", "Rheinland-Pfalz", "Saarland", "Sachsen",
                 "Sachsen-Anhalt", "Schleswig-Holstein", "Thüringen"),
  abkurzung = c("BW", "BY", "BE", "BB", "HB", "HH", "HE", "MV", "NI", "NW", "RP", "SL", "SN", "ST", "SH", "TH")
)
neu.ent.theater <- left_join(neu.ent.theater, bundeslaender, by = "bundesland")

#grafik DE
neuentstehungde <- neuentstehung.full %>%
  filter(country == "Deutschland")
p2.1 <- ggplot(neuentstehungde, aes(month, anteil, color = entstehungsspielzeit, group = entstehungsspielzeit)) +
  geom_line(size = 2) +
  geom_point(size = 5) +
  theme_bw() +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  labs(x = "Monat",
       y = "Anteil an Aufführungen",
       color = "Entstehungsspielzeit",
       title = "Die Häufigkeit der Neu-Entstehungen nach Monat in Deutschland") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_x_discrete(limits = c("Sep", "Okt", "Nov", "Dez", "Jan", "Feb", "Mär", "Apr", "Mai", "Jun", "Jul", "Aug")) +
  scale_color_manual(values = c("2019/20" = "#1f78b4",
                                "2020/21" = "darkgoldenrod2",
                                "2021/22" = "#e31a1c",
                                "2022/23" = "mediumorchid4")) +
  facet_wrap(~ country)
p2.1

#spezifizierung
#april 2019/20
spitze1920 <- neu.ent.theater %>%
  filter(entstehungsspielzeit == "2019/20") %>%
  filter(month == "Apr") %>%
  group_by(abkurzung, theaterform) %>%
  summarise(anzahl = n())

spitze1920.full <- left_join(bundeslaender, spitze1920, by = "abkurzung") %>%
  mutate(theaterform = factor(theaterform, levels = c("Staatstheater", "Landestheater", "Stadttheater", keine.angabe)))

spitze1920.full.ohneangabe <- spitze1920.full %>%
  filter(theaterform != keine.angabe)

p2.1920 <- ggplot(spitze1920.full.ohneangabe, aes(abkurzung, anzahl, fill = theaterform)) +
  geom_col() +
  labs(x = "Bundesland",
       y = "Anzahl an Aufführungen",
       fill = "Theaterform",
       title = "Die Verteilung der häufigsten Formatkategorien im April 2019/20") +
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
  ylim(0,20) +
  scale_fill_manual(values = c("Landestheater" = "salmon3",
                               "Staatstheater" = "yellow3",
                               "Stadttheater" = "orange",
                               "Keine Angabe" = "mistyrose4"))
p2.1920

#mai 2020/21
spitze2021 <- neu.ent.theater %>%
  filter(entstehungsspielzeit == "2020/21") %>%
  filter(month == "Mai") %>%
  group_by(abkurzung, theaterform) %>%
  summarise(anzahl = n())

spitze2021.full <- left_join(bundeslaender, spitze2021, by = "abkurzung") %>%
  mutate(theaterform = factor(theaterform, levels = c("Staatstheater", "Landestheater", "Stadttheater"))) %>%
  mutate(is.na(anzahl), 0, anzahl)

p2.2021 <- ggplot(spitze2021.full, aes(abkurzung, anzahl, fill = theaterform)) +
  geom_col() +
  labs(x = "Bundesland",
       y = "Anzahl an Aufführungen",
       fill = "Theaterform",
       title = "Die Verteilung der häufigsten Formatkategorien im Mai 2020/21") +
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
  ylim(0,20) +
  scale_fill_manual(values = c("Landestheater" = "salmon3",
                               "Staatstheater" = "yellow3",
                               "Stadttheater" = "orange",
                               "Keine Angabe" = "mistyrose4"))
p2.2021

#september 2021/22
spitze2122 <- neu.ent.theater %>%
  filter(entstehungsspielzeit == "2021/22") %>%
  filter(month == "Sep") %>%
  group_by(abkurzung, theaterform) %>%
  summarise(anzahl = n())

spitze2122.full <- left_join(bundeslaender, spitze2122, by = "abkurzung") %>%
  mutate(theaterform = factor(theaterform, levels = c("Staatstheater", "Landestheater", "Stadttheater"))) %>%
  mutate(is.na(anzahl), 0, anzahl)

p2.2122 <- ggplot(spitze2122.full, aes(abkurzung, anzahl, fill = theaterform)) +
  geom_col() +
  labs(x = "Bundesland",
       y = "Anzahl an Aufführungen",
       fill = "Theaterform",
       title = "Die Verteilung der häufigsten Formatkategorien im September 2021/22") +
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
  ylim(0,20) +
  scale_fill_manual(values = c("Landestheater" = "salmon3",
                               "Staatstheater" = "yellow3",
                               "Stadttheater" = "orange",
                               "Keine Angabe" = "snow4"))
p2.2122

#vergleichen
p.2.1.relativ <- ggplot(neuentstehung.full, aes(month, anteil, color = entstehungsspielzeit, group = entstehungsspielzeit)) +
  geom_line(size = 2) +
  geom_point(size = 5) +
  theme_bw() +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  labs(x = "Monat",
       y = "Anteil an Aufführungen",
       color = "Entstehungsspielzeit",
       title = "Die Häufigkeit der Neu-Entstehungen nach Monat im Vergleich") +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        legend.text = element_text(size = 22),
        legend.title = element_text(size = 24, face = "bold"),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24),
        legend.position = 'bottom') +
  scale_x_discrete(limits = c("Sep", "Okt", "Nov", "Dez", "Jan", "Feb", "Mär", "Apr", "Mai", "Jun", "Jul", "Aug")) +
  scale_color_manual(values = c("2019/20" = "#1f78b4",
                                "2020/21" = "darkgoldenrod2",
                                "2021/22" = "#e31a1c",
                                "2022/23" = "wheat4")) +
  facet_wrap(~ country, nrow = 3)
p.2.1.relativ

#zusatzgrafik-------------------------------------------------------------------
pz2.1920 <- ggplot(spitze1920.full, aes(abkurzung, anzahl, fill = theaterform)) +
  geom_col() +
  labs(x = "Bundesland",
       y = "Anzahl an Aufführungen",
       fill = "Theaterform",
       title = "Die Verteilung der häufigsten Formatkategorien im April 2019/20") +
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
  ylim(0,20) +
  scale_fill_manual(values = c("Landestheater" = "salmon3",
                               "Staatstheater" = "yellow3",
                               "Stadttheater" = "orange",
                               "Keine Angabe" = "mistyrose4"))
pz2.1920
