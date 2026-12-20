#zu deutscher zeit wechseln
Sys.setlocale("LC_ALL", "de_DE.UTF-8")

#insgesamt anzahl aller vorstellungen je monat
sum.de <- theater1 %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
colnames(sum.de)[2] <- "total"

sum.uk <- theateruk1 %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
colnames(sum.uk)[2] <- "total"

sum.ch <- theaterch1 %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
colnames(sum.ch)[2] <- "total"

#häufigste merkmalskonstellation - daten----
#DE
digital.de <- theater1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
digital.de <- full_join(digital.de, sum.de, join_by(month == month))
digital.de <- transform(digital.de, "digital_Anteil" = count/ total *100)
colnames(digital.de)[2] <- "digital_Anzahl"
digital.de <- digital.de[, -3]

kostenlos.de <- theater1 %>%
  filter(kostenpflichtig_kostenlos == "kostenlos") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenlos.de <- full_join(kostenlos.de, sum.de, join_by(month == month))
kostenlos.de <- transform(kostenlos.de, "kostenlos_Anteil" = count/ total *100)
colnames(kostenlos.de)[2] <- "kostenlos_Anzahl"
kostenlos.de <- kostenlos.de[, -3]

ohne.anmeldung.de <-  theater1 %>%
  filter(mit_ohne_anmeldung == "ohne Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ohne.anmeldung.de <- full_join(ohne.anmeldung.de, sum.de, join_by(month == month))
ohne.anmeldung.de <- transform(ohne.anmeldung.de, "ohne Anmeldung_Anteil" = count/ total *100)
colnames(ohne.anmeldung.de)[2] <- "ohne Anmeldung_Anzahl"
colnames(ohne.anmeldung.de)[4] <- "ohne Anmeldung_Anteil"
ohne.anmeldung.de <- ohne.anmeldung.de[, -3]

ausserhalb.de <- theater1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "außerhalb") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ausserhalb.de <- full_join(ausserhalb.de, sum.de, join_by(month == month))
ausserhalb.de <- transform(ausserhalb.de, "Veranstaltungsort außerhalb_Anteil" = count/ total *100)
colnames(ausserhalb.de)[2] <- "Veranstaltungsort außerhalb_Anzahl"
colnames(ausserhalb.de)[4] <- "Veranstaltungsort außerhalb_Anteil"
ausserhalb.de <- ausserhalb.de[, -3]

keine.kopraesenz.de <- theater1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "nein") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
keine.kopraesenz.de <- full_join(keine.kopraesenz.de, sum.de, join_by(month == month))
keine.kopraesenz.de <- transform(keine.kopraesenz.de, "keine physische Kopräsenz_Anteil" = count/ total *100)
colnames(keine.kopraesenz.de)[4] <- "keine physische Kopräsenz_Anteil"
colnames(keine.kopraesenz.de)[2] <- "keine physische Kopräsenz_Anzahl"
keine.kopraesenz.de <- keine.kopraesenz.de[, -3]

#zusammenfügen aller merkmale
variablen1 <- full_join(digital.de, kostenlos.de, join_by(month == month)) %>%
  full_join(ohne.anmeldung.de, join_by(month == month)) %>%
  full_join(ausserhalb.de, join_by(month == month)) %>%
  full_join(keine.kopraesenz.de, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "Deutschland")

#durchschnittlicher verlauf
mean_anteil <- variablen1 %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil)) 

mean_anzahl <- variablen1 %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen1 <- merge(variablen1, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)
variablen1 <- merge(variablen1, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)

#UK
digital.uk <- theateruk1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
digital.uk <- full_join(digital.uk, sum.uk, join_by(month == month))
digital.uk <- transform(digital.uk, "digital_Anteil" = count/ total *100)
colnames(digital.uk)[2] <- "digital_Anzahl"
digital.uk <- digital.uk[, -3]

kostenlos.uk <- theateruk1 %>%
  filter(kostenpflichtig_kostenlos == "kostenlos") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenlos.uk <- full_join(kostenlos.uk, sum.uk, join_by(month == month))
kostenlos.uk <- transform(kostenlos.uk, "kostenlos_Anteil" = count/ total *100)
colnames(kostenlos.uk)[2] <- "kostenlos_Anzahl"
kostenlos.uk <- kostenlos.uk[, -3]

ohne.anmeldung.uk <-  theateruk1 %>%
  filter(mit_ohne_anmeldung == "ohne Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ohne.anmeldung.uk <- full_join(ohne.anmeldung.uk, sum.uk, join_by(month == month))
ohne.anmeldung.uk <- transform(ohne.anmeldung.uk, "ohne Anmeldung_Anteil" = count/ total *100)
colnames(ohne.anmeldung.uk)[2] <- "ohne Anmeldung_Anzahl"
colnames(ohne.anmeldung.uk)[4] <- "ohne Anmeldung_Anteil"
ohne.anmeldung.uk <- ohne.anmeldung.uk[, -3]

ausserhalb.uk <- theateruk1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "außerhalb") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ausserhalb.uk <- full_join(ausserhalb.uk, sum.uk, join_by(month == month))
ausserhalb.uk <- transform(ausserhalb.uk, "Veranstaltungsort außerhalb_Anteil" = count/ total *100)
colnames(ausserhalb.uk)[2] <- "Veranstaltungsort außerhalb_Anzahl"
colnames(ausserhalb.uk)[4] <- "Veranstaltungsort außerhalb_Anteil"
ausserhalb.uk <- ausserhalb.uk[, -3]

keine.kopraesenz.uk <- theateruk1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "nein") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
keine.kopraesenz.uk <- full_join(keine.kopraesenz.uk, sum.uk, join_by(month == month))
keine.kopraesenz.uk <- transform(keine.kopraesenz.uk, "keine physische Kopräsenz_Anteil" = count/ total *100)
colnames(keine.kopraesenz.uk)[4] <- "keine physische Kopräsenz_Anteil"
colnames(keine.kopraesenz.uk)[2] <- "keine physische Kopräsenz_Anzahl"
keine.kopraesenz.uk <- keine.kopraesenz.uk[, -3]

#zusammenfügen aller merkmale
variablen1.UK <- full_join(digital.uk, kostenlos.uk, join_by(month == month)) %>%
  full_join(ohne.anmeldung.uk, join_by(month == month)) %>%
  full_join(ausserhalb.uk, join_by(month == month)) %>%
  full_join(keine.kopraesenz.uk, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "England")

#durchschnittlicher verlauf
mean_anteil <- variablen1.UK %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil))

mean_anzahl <- variablen1.UK %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen1.UK <- merge(variablen1.UK, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)
variablen1.UK <- merge(variablen1.UK, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)

#CH
digital.ch <- theaterch1 %>%
  filter(analog_digital_hybrid == "digital") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
digital.ch <- full_join(digital.ch, sum.ch, join_by(month == month))
digital.ch <- transform(digital.ch, "digital_Anteil" = count/ total *100)
colnames(digital.ch)[2] <- "digital_Anzahl"
digital.ch <- digital.ch[, -3]

kostenlos.ch <- theaterch1 %>%
  filter(kostenpflichtig_kostenlos == "kostenlos") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenlos.ch <- full_join(kostenlos.ch, sum.ch, join_by(month == month))
kostenlos.ch <- transform(kostenlos.ch, "kostenlos_Anteil" = count/ total *100)
colnames(kostenlos.ch)[2] <- "kostenlos_Anzahl"
kostenlos.ch <- kostenlos.ch[, -3]

ohne.anmeldung.ch <-  theaterch1 %>%
  filter(mit_ohne_anmeldung == "ohne Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ohne.anmeldung.ch <- full_join(ohne.anmeldung.ch, sum.ch, join_by(month == month))
ohne.anmeldung.ch <- transform(ohne.anmeldung.ch, "ohne Anmeldung_Anteil" = count/ total *100)
colnames(ohne.anmeldung.ch)[2] <- "ohne Anmeldung_Anzahl"
colnames(ohne.anmeldung.ch)[4] <- "ohne Anmeldung_Anteil"
ohne.anmeldung.ch <- ohne.anmeldung.ch[, -3]

ausserhalb.ch <- theaterch1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "außerhalb") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
ausserhalb.ch <- full_join(ausserhalb.ch, sum.ch, join_by(month == month))
ausserhalb.ch <- transform(ausserhalb.ch, "Veranstaltungsort außerhalb_Anteil" = count/ total *100)
colnames(ausserhalb.ch)[2] <- "Veranstaltungsort außerhalb_Anzahl"
colnames(ausserhalb.ch)[4] <- "Veranstaltungsort außerhalb_Anteil"
ausserhalb.ch <- ausserhalb.ch[, -3]

keine.kopraesenz.ch <- theaterch1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "nein") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
keine.kopraesenz.ch <- full_join(keine.kopraesenz.ch, sum.ch, join_by(month == month))
keine.kopraesenz.ch <- transform(keine.kopraesenz.ch, "keine physische Kopräsenz_Anteil" = count/ total *100)
colnames(keine.kopraesenz.ch)[4] <- "keine physische Kopräsenz_Anteil"
colnames(keine.kopraesenz.ch)[2] <- "keine physische Kopräsenz_Anzahl"
keine.kopraesenz.ch <- keine.kopraesenz.ch[, -3]

#zusammenfügen aller merkmale
variablen1.CH <- full_join(digital.ch, kostenlos.ch, join_by(month == month)) %>%
  full_join(ohne.anmeldung.ch, join_by(month == month)) %>%
  full_join(ausserhalb.ch, join_by(month == month)) %>%
  full_join(keine.kopraesenz.ch, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "Schweiz")

#durchschnittlicher verlauf
mean_anteil <- variablen1.CH %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil))

mean_anzahl <- variablen1.CH %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen1.CH <- merge(variablen1.CH, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)
variablen1.CH <- merge(variablen1.CH, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)

#zweit-häufigste merkmalskombination - daten----
#DE
analog.de <- theater1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
analog.de <- full_join(analog.de, sum.de, join_by(month == month))
analog.de <- transform(analog.de, "analog_Anteil" = count/ total *100) %>%
  na.omit()
colnames(analog.de)[2] <- "analog_Anzahl"
analog.de <- analog.de[, -3]

kostenpflichtig.de <- theater1 %>%
  filter(kostenpflichtig_kostenlos == "kostenpflichtig") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenpflichtig.de <- full_join(kostenpflichtig.de, sum.de, join_by(month == month))
kostenpflichtig.de <- transform(kostenpflichtig.de, "kostenpflichtig_Anteil" = count/ total *100) %>%
  na.omit()
colnames(kostenpflichtig.de)[2] <- "kostenpflichtig_Anzahl"
kostenpflichtig.de <- kostenpflichtig.de[, -3]

mit.anmeldung.de <- theater1 %>%
  filter(mit_ohne_anmeldung == "mit Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
mit.anmeldung.de <- full_join(mit.anmeldung.de, sum.de, join_by(month == month))
mit.anmeldung.de <- transform(mit.anmeldung.de, "mit Anmeldung_Anteil" = count/ total *100) %>%
  na.omit()
colnames(mit.anmeldung.de)[2] <- "mit Anmeldung_Anzahl"
colnames(mit.anmeldung.de)[4] <- "mit Anmeldung_Anteil"
mit.anmeldung.de <- mit.anmeldung.de[, -3]

im.theater.de <- theater1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "im Theater") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
im.theater.de <- full_join(im.theater.de, sum.de, join_by(month == month))
im.theater.de <- transform(im.theater.de, "Veranstaltungsort im Theater_Anteil" = count/ total *100) %>%
  na.omit()
colnames(im.theater.de)[2] <- "Veranstaltungsort im Theater_Anzahl"
colnames(im.theater.de)[4] <- "Veranstaltungsort im Theater_Anteil"
im.theater.de <- im.theater.de[, -3]

koprasenz.de <- theater1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "ja") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
koprasenz.de <- full_join(koprasenz.de, sum.de, join_by(month == month)) 
koprasenz.de <- transform(koprasenz.de, "physische Kopräsenz_Anteil" = count/ total *100) %>%
  na.omit()
colnames(koprasenz.de)[2] <- "physische Kopräsenz_Anzahl"
colnames(koprasenz.de)[4] <- "physische Kopräsenz_Anteil"
koprasenz.de <- koprasenz.de[, -3]

#zusammenfügen aller merkmale
variablen2 <- full_join(analog.de, kostenpflichtig.de, join_by(month == month)) %>%
  full_join(mit.anmeldung.de, join_by(month == month)) %>%
  full_join(im.theater.de, join_by(month == month)) %>%
  full_join(koprasenz.de, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "Deutschland")

#durchschnittlicher verlauf
mean_anteil <- variablen2 %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil))

mean_anzahl <- variablen2 %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen2 <- merge(variablen2, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)
variablen2 <- merge(variablen2, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)

#UK
analog.uk <- theateruk1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
analog.uk <- full_join(analog.uk, sum.uk, join_by(month == month))
analog.uk <- transform(analog.uk, "analog_Anteil" = count/ total *100) %>%
  na.omit()
colnames(analog.uk)[2] <- "analog_Anzahl"
analog.uk <- analog.uk[, -3]

kostenpflichtig.uk <- theateruk1 %>%
  filter(kostenpflichtig_kostenlos == "kostenpflichtig") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenpflichtig.uk <- full_join(kostenpflichtig.uk, sum.uk, join_by(month == month))
kostenpflichtig.uk <- transform(kostenpflichtig.uk, "kostenpflichtig_Anteil" = count/ total *100) %>%
  na.omit()
colnames(kostenpflichtig.uk)[2] <- "kostenpflichtig_Anzahl"
kostenpflichtig.uk <- kostenpflichtig.uk[, -3]

mit.anmeldung.uk <- theateruk1 %>%
  filter(mit_ohne_anmeldung == "mit Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
mit.anmeldung.uk <- full_join(mit.anmeldung.uk, sum.uk, join_by(month == month))
mit.anmeldung.uk <- transform(mit.anmeldung.uk, "mit Anmeldung_Anteil" = count/ total *100) %>%
  na.omit()
colnames(mit.anmeldung.uk)[2] <- "mit Anmeldung_Anzahl"
colnames(mit.anmeldung.uk)[4] <- "mit Anmeldung_Anteil"
mit.anmeldung.uk <- mit.anmeldung.uk[, -3]

im.theater.uk <- theateruk1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "im Theater") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
im.theater.uk <- full_join(im.theater.uk, sum.uk, join_by(month == month))
im.theater.uk <- transform(im.theater.uk, "Veranstaltungsort im Theater_Anteil" = count/ total *100) %>%
  na.omit()
colnames(im.theater.uk)[2] <- "Veranstaltungsort im Theater_Anzahl"
colnames(im.theater.uk)[4] <- "Veranstaltungsort im Theater_Anteil"
im.theater.uk <- im.theater.uk[, -3]

koprasenz.uk <- theateruk1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "ja") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
koprasenz.uk <- full_join(koprasenz.uk, sum.uk, join_by(month == month)) 
koprasenz.uk <- transform(koprasenz.uk, "physische Kopräsenz_Anteil" = count/ total *100) %>%
  na.omit()
colnames(koprasenz.uk)[2] <- "physische Kopräsenz_Anzahl"
colnames(koprasenz.uk)[4] <- "physische Kopräsenz_Anteil"
koprasenz.uk <- koprasenz.uk[, -3]

#zusammenfügen aller merkmale
variablen2.UK <- full_join(analog.uk, kostenpflichtig.uk, join_by(month == month)) %>%
  full_join(mit.anmeldung.uk, join_by(month == month)) %>%
  full_join(im.theater.uk, join_by(month == month)) %>%
  full_join(koprasenz.uk, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "England")

#durchschnittlicher verlauf
mean_anteil <- variablen2.UK %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil))

mean_anzahl <- variablen2.UK %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen2.UK <- merge(variablen2.UK, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)
variablen2.UK <- merge(variablen2.UK, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)

#CH
analog.ch <- theaterch1 %>%
  filter(analog_digital_hybrid == "analog") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
analog.ch <- full_join(analog.ch, sum.ch, join_by(month == month))
analog.ch <- transform(analog.ch, "analog_Anteil" = count/ total *100) %>%
  na.omit()
colnames(analog.ch)[2] <- "analog_Anzahl"
analog.ch <- analog.ch[, -3]

kostenpflichtig.ch <- theaterch1 %>%
  filter(kostenpflichtig_kostenlos == "kostenpflichtig") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
kostenpflichtig.ch <- full_join(kostenpflichtig.ch, sum.ch, join_by(month == month))
kostenpflichtig.ch <- transform(kostenpflichtig.ch, "kostenpflichtig_Anteil" = count/ total *100) %>%
  na.omit()
colnames(kostenpflichtig.ch)[2] <- "kostenpflichtig_Anzahl"
kostenpflichtig.ch <- kostenpflichtig.ch[, -3]

mit.anmeldung.ch <- theaterch1 %>%
  filter(mit_ohne_anmeldung == "mit Anmeldung") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
mit.anmeldung.ch <- full_join(mit.anmeldung.ch, sum.ch, join_by(month == month))
mit.anmeldung.ch <- transform(mit.anmeldung.ch, "mit Anmeldung_Anteil" = count/ total *100) %>%
  na.omit()
colnames(mit.anmeldung.ch)[2] <- "mit Anmeldung_Anzahl"
colnames(mit.anmeldung.ch)[4] <- "mit Anmeldung_Anteil"
mit.anmeldung.ch <- mit.anmeldung.ch[, -3]

im.theater.ch <- theaterch1 %>%
  filter(veranstaltungsort_im_theater_ausserhalb == "im Theater") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
im.theater.ch <- full_join(im.theater.ch, sum.ch, join_by(month == month))
im.theater.ch <- transform(im.theater.ch, "Veranstaltungsort im Theater_Anteil" = count/ total *100) %>%
  na.omit()
colnames(im.theater.ch)[2] <- "Veranstaltungsort im Theater_Anzahl"
colnames(im.theater.ch)[4] <- "Veranstaltungsort im Theater_Anteil"
im.theater.ch <- im.theater.ch[, -3]

koprasenz.ch <- theaterch1 %>%
  filter(physische_koprasenz_ja_nein_sonderfall == "ja") %>%
  select(month) %>%
  group_by(month) %>%
  summarise(count = n())
koprasenz.ch <- full_join(koprasenz.ch, sum.ch, join_by(month == month)) 
koprasenz.ch <- transform(koprasenz.ch, "physische Kopräsenz_Anteil" = count/ total *100) %>%
  na.omit()
colnames(koprasenz.ch)[2] <- "physische Kopräsenz_Anzahl"
colnames(koprasenz.ch)[4] <- "physische Kopräsenz_Anteil"
koprasenz.ch <- koprasenz.ch[, -3]

#zusammenfügen aller merkmale
variablen2.CH <- full_join(analog.ch, kostenpflichtig.ch, join_by(month == month)) %>%
  full_join(mit.anmeldung.ch, join_by(month == month)) %>%
  full_join(im.theater.ch, join_by(month == month)) %>%
  full_join(koprasenz.ch, join_by(month == month)) %>%
  pivot_longer(-month,
               names_to = c("Variablen", ".value"), names_sep = "_") %>%
  mutate(country = "Schweiz")

#durchschnittlicher verlauf
mean_anteil <- variablen2.CH %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anteil = mean(Anteil))

mean_anzahl <- variablen2.CH %>%
  group_by(month) %>%
  na.omit() %>%
  summarise(mean_anzahl = mean(Anzahl))

#durchschnitt zu daten hinzufügen
variablen2.CH <- merge(variablen2.CH, mean_anteil, by = "month", all.x = TRUE, all.y = TRUE)
variablen2.CH <- merge(variablen2.CH, mean_anzahl, by = "month", all.x = TRUE, all.y = TRUE)

#plot der häufigsten merkmalskombination - anzahl----
#DE
p1.1.1 <- ggplot(variablen1, aes( x = as.Date(month))) +
  geom_line(aes(y = Anzahl, group = Variablen), color = "#999999", linewidth = 1) +
  geom_line(aes(y = mean_anzahl), color = "#C20A00", linewidth = 2) +
  geom_point(aes(y = mean_anzahl), color = "#C20A00", size = 5) +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank()) +
  labs(x = "Zeit",
       y =  "Anzahl an Aufführungen",
       title = "Häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  facet_wrap(~country, nrow = 1)
p1.1.1

#ländervergleich
variablen1.full <- rbind(variablen1, variablen1.UK, variablen1.CH)
variablen1.full$country <- factor(variablen1.full$country, levels = c("Deutschland", "England", "Schweiz"))

p1.1.2 <- ggplot(variablen1.full, aes(x = as.Date(month))) +
  geom_line(aes(y = Anzahl, group = Variablen), color = "#999999",linewidth = 1) +
  geom_line(aes(y = mean_anzahl), color = "#C20A00", linewidth = 2) +
  geom_point(aes(y = mean_anzahl), color = "#C20A00", size = 5) +
  labs(x = "Zeit",
       y =  "Anzahl an Aufführungen",
       title = "Häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  facet_wrap(~country, nrow = 3)

p1.1.2

#plot der häufigsten merkmalskombination - anteil----
#DE
p1.2.1 <- ggplot(variablen1, aes( x = as.Date(month))) +
  geom_line(aes(y = Anteil, group = Variablen), color = "#999999", linewidth = 1) +
  geom_line(aes(y = mean_anteil), color = "#C20A00", linewidth = 2) +
  geom_point(aes(y = mean_anteil), color = "#C20A00", size = 5) +
  theme(axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank()) +
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  facet_wrap(~country, nrow = 1)
p1.2.1

#ländervergleich
variablen1.full <- rbind(variablen1, variablen1.UK, variablen1.CH)
variablen1.full$country <- factor(variablen1.full$country, levels = c("Deutschland", "England", "Schweiz"))

p1.2.2 <- ggplot(variablen1.full, aes(x = as.Date(month))) +
  geom_line(aes(y = Anteil, group = Variablen), color = "#999999",linewidth = 1) +
  geom_line(aes(y = mean_anteil), color = "#C20A00", linewidth = 2) +
  geom_point(aes(y = mean_anteil), color = "#C20A00", size = 5) +
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  facet_wrap(~country, nrow = 3)

p1.2.2

#plot der zweit-häufigsten merkmalskombination - anzahl----
#DE
p2.1.1 <- ggplot(variablen2, aes(x = as.Date(month)), fill = Variablen) +
  geom_line(aes(y = Anzahl, group = Variablen)) +
  geom_line(aes(y = Anzahl, group = Variablen), color = "#999999",linewidth = 1) +
  geom_line(aes(y = mean_anzahl), color = "#19B3A8", linewidth = 2) +
  geom_point(aes(y = mean_anzahl), color = "#19B3A8", size = 5) +
  labs(x = "Zeit",
       y =  "Anzahl an Aufführungen",
       title = "Zweit-häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  facet_wrap(~country, nrow = 1)

p2.1.1

#ländervergleich
variablen2.full <- rbind(variablen2, variablen2.UK, variablen2.CH)
variablen2.full$country <- factor(variablen2.full$country, levels = c("Deutschland", "England", "Schweiz"))

p2.1.2 <- ggplot(variablen2.full, aes(x = as.Date(month))) +
  geom_line(aes(y = Anzahl, group = Variablen), color = "#999999",linewidth = 1) +
  geom_line(aes(y = mean_anzahl), color = "#19B3A8", linewidth = 2) +
  geom_point(aes(y = mean_anzahl), color = "#19B3A8", size = 5) +
  labs(x = "Zeit",
       y =  "Anzahl an Aufführungen",
       title = "Zweit-häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),         
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  facet_wrap(~country, nrow = 3)

p2.1.2

#plot der zweit-häufigsten merkmalskombination - anteil----
#DE
p2.2.1 <- ggplot(variablen2, aes(x = as.Date(month)), fill = Variablen) +
  geom_line(aes(y = Anteil, group = Variablen)) +
  geom_line(aes(y = Anteil, group = Variablen), color = "#999999", linewidth = 1) +
  geom_line(aes(y = mean_anteil), color = "#19B3A8", linewidth = 2) +
  geom_point(aes(y = mean_anteil), color = "#19B3A8", size = 5) +
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Zweit-häufigste Merkmalskombination") +
scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),         
        strip.text = element_text(size = 26),         
        plot.title = element_text(size = 28, face = "bold"),         
        axis.title.x = element_text(size = 24),         
        axis.title.y = element_text(size = 24)) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  facet_wrap(~country, nrow = 1)

p2.2.1

#ländervergleich
variablen2.full <- rbind(variablen2, variablen2.UK, variablen2.CH)
variablen2.full$country <- factor(variablen2.full$country, levels = c("Deutschland", "England", "Schweiz"))

p2.2.2 <- ggplot(variablen2.full, aes(x = as.Date(month))) +
  geom_line(aes(y = Anteil, group = Variablen), color = "#999999", linewidth = 1) +
  geom_line(aes(y = mean_anteil), color = "#19B3A8", linewidth = 2) +
  geom_point(aes(y = mean_anteil), color = "#19B3A8", size = 5) +
  labs(x = "Zeit",
       y = "Anteil an Aufführungen",
       title = "Zweit-häufigste Merkmalskombination") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y", limits = c(as.Date("2020-02-01"), as.Date("2022-08-15"))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 20),
        axis.text.y = element_text(size = 20),
        strip.text = element_text(size = 26),
        plot.title = element_text(size = 28, face = "bold"),
        axis.title.x = element_text(size = 24),
        axis.title.y = element_text(size = 24)) +
  scale_y_continuous(labels = function(x) sprintf("%d%%", x)) +
  facet_wrap(~country, nrow = 3)

p2.2.2
