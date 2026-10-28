# OLA 1 - Dataanalyse
# Gruppe 9: Hedie, Jonathan
#
# Navigation i RStudio: hver overskrift, der slutter med ----, bliver
# en sektion. Åbn oversigten med knappen "Outline" øverst til højre i
# scriptet (eller Ctrl+Shift+O) og klik direkte på fx "Opgave 2.3".


# Opsætning 

## Pakker ----
# Pakker samles i toppen, så scriptet kan køres fra en ren session.
library(ggplot2)
library(tidyr)

## Fast startværdi ----
# Simulationerne i opgave 3 giver de samme tal, hver gang scriptet køres.
set.seed(123)

## Indlæsning ----
# Vi indlæser alt som character, så R ikke selv gætter datatyperne.
# Punktummet i fx "41.595" er en dansk tusindtalsseparator, og R ville
# ellers læse det som et decimaltegn.
# Kun filnavnet bruges, så alle i gruppen kan køre scriptet, når
# csv-filen ligger i samme mappe som scriptet.
boligsiden_raw <- read.csv("boligsiden.csv", colClasses = "character")

# Vi arbejder på en kopi og beholder en urørt original.
boligsiden <- boligsiden_raw

## Fælles udseende for alle plots ----
# Samme tema i alle figurer. Kilden står altid nederst til venstre
# under figuren, så det er tydeligt, hvor data kommer fra.
tema_faelles <- theme_minimal(base_size = 12) +
  theme(legend.position       = "none",
        plot.title            = element_text(face = "bold"),
        plot.subtitle         = element_text(colour = "grey40"),
        plot.caption          = element_text(hjust = 0, colour = "grey40"),
        plot.caption.position = "plot",
        panel.grid.minor      = element_blank())

## Hjælpefunktion: tekst til tal ----
# Fjerner " kr." og tusindtalspunktummer og laver tekst om til tal.
# fixed = TRUE: ellers betyder "." ethvert tegn, og hele teksten slettes.
til_tal <- function(x) {
  x <- gsub(" kr.", "", x, fixed = TRUE)
  x <- gsub(".", "", x, fixed = TRUE)
  as.numeric(x)
}


# Opgave 1.1 - Find data 

## 1.1a Find de to huse ----
subset(boligsiden, postnr == "8230" & vejnr == "106")   # Tousvej 106, Åbyhøj
subset(boligsiden, postnr == "7100" & vejnr == "20")    # Egevej 20, Vejle

## 1.1b Passer pris og kvmpris sammen? ----
# pris / kvmpris giver det areal, kvadratmeterprisen er beregnet ud fra.
tjek <- data.frame(
  adresse = c("Tousvej 106 (csv)", "Tousvej 106 (Boligsiden)",
              "Egevej 20 (csv)",   "Egevej 20 (Boligsiden)"),
  pris    = c(til_tal(boligsiden_raw$pris[71]),   5998000,
              til_tal(boligsiden_raw$pris[2202]), 4795000),
  kvmpris = c(til_tal(boligsiden_raw$kvmpris[71]),   41595,
              til_tal(boligsiden_raw$kvmpris[2202]), 24922)
)
tjek$implicit_areal <- round(tjek$pris / tjek$kvmpris, 1)
tjek
# Hvis arealet for csv-rækken er langt fra Boligsidens, passer pris og
# kvmpris ikke sammen. Forskellen kan skyldes en fejl i dataindsamlingen,
# for ved en prisændring ville kvmpris også have ændret sig.
# Uden prishistorik og scrapingtidspunkt kan årsagen dog ikke fastslås
# med sikkerhed.


# Opgave 1.2 - Vælg 

subset(boligsiden, opført == "2023" & vejnr == "6"   & postnr == "8370")
subset(boligsiden, opført == "1985" & vejnr == "156" & postnr == "5220")


# Opgave 1.3 - Beskriv variabler 

## 1.3a Antal NA pr. variabel ----
colSums(is.na(boligsiden))

## 1.3b Mangler adressen i de samme rækker? ----
mangler_adresse <- is.na(boligsiden$vej) & is.na(boligsiden$vejnr) &
  is.na(boligsiden$postnr) & is.na(boligsiden$by)
sum(mangler_adresse)

# Hvor stor en del af datasættet ville forsvinde, hvis de blev fjernet?
round(mean(mangler_adresse) * 100, 1)   # procent af alle rækker

## 1.3c Helt tomme rækker ----
# ncol() i stedet for 12, så koden virker, selvom kolonnerne ændrer sig.
sum(rowSums(is.na(boligsiden)) == ncol(boligsiden))

## 1.3d Er adressen en unik nøgle? ----
# Samme adresse er ikke automatisk en dublet - to lejligheder kan
# ligge på samme adresse (1. th. og 1. tv.).
sum(duplicated(boligsiden[, c("vej","vejnr","postnr")]) & !is.na(boligsiden$vej))

## 1.3e Ser boligerne uden adresse anderledes ud? ----
# Et første tjek - ikke nok til at konkludere, at de kan fjernes uden bias.
summary(as.numeric(boligsiden$størrelse)[mangler_adresse])
summary(as.numeric(boligsiden$størrelse)[!mangler_adresse])

# Samme sammenligning for pris og kvmpris (median). Er boligerne uden
# adresse dyrere eller billigere end resten?
median(til_tal(boligsiden_raw$pris)[mangler_adresse],    na.rm = TRUE)
median(til_tal(boligsiden_raw$pris)[!mangler_adresse],   na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[mangler_adresse],  na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[!mangler_adresse], na.rm = TRUE)

## 1.3f Hvad betyder NA i liggetid? ----
# NA kan fx betyde en bolig, der lige er sat til salg (0 dage).
table(boligsiden$liggetid, useNA = "ifany")


# Opgave 2.1 - Beskrivende statistik 

## 2.1a Før rensning ----
summary(boligsiden)   # alt er tekst

## 2.1b Rensning ----
# Vi renser altid ud fra boligsiden_raw, så det kan gentages sikkert.
boligsiden$pris      <- til_tal(boligsiden_raw$pris)
boligsiden$kvmpris   <- til_tal(boligsiden_raw$kvmpris)
boligsiden$mdudg     <- til_tal(boligsiden_raw$mdudg)
boligsiden$grund     <- til_tal(boligsiden_raw$grund)
boligsiden$størrelse <- as.numeric(boligsiden_raw$størrelse)
boligsiden$værelser  <- as.numeric(boligsiden_raw$værelser)
boligsiden$opført    <- as.numeric(boligsiden_raw$opført)

# postnr er en kategori, ikke en talværdi. Vi bruger den ikke i
# regressionerne, fordi nogle postnumre kun har få observationer.
boligsiden$postnr    <- as.factor(boligsiden_raw$postnr)

## 2.1c Ny variabel: alder ----
# Boligens alder er lettere at fortolke end byggeåret.
# Vi antager, at data er hentet i 2026.
boligsiden$alder <- 2026 - boligsiden$opført

## 2.1d Efter rensning ----
summary(boligsiden)

## 2.1e Kontrol: kom der nye NA? ----
# Hvis konverteringen fejlede, ville der komme NYE NA-værdier.
numeriske <- c("pris", "kvmpris", "mdudg", "grund",
               "størrelse", "værelser", "opført")

na_kontrol <- data.frame(
  variabel = numeriske,
  na_foer  = colSums(is.na(boligsiden_raw[, numeriske])),
  na_efter = colSums(is.na(boligsiden[, numeriske]))
)
na_kontrol$nye_na <- na_kontrol$na_efter - na_kontrol$na_foer
na_kontrol        # nye_na skal være 0 for alle

## 2.1f Median, gennemsnit og standardafvigelse ----
# Gennemsnit = hvor ligger data?
# Standardafvigelse = hvor meget spreder data sig omkring gennemsnittet?
vars <- c("pris", "kvmpris", "størrelse")

beskrivende <- data.frame(
  variabel = vars,
  median   = sapply(vars, function(v) median(boligsiden[[v]], na.rm = TRUE)),
  middel   = sapply(vars, function(v) mean(boligsiden[[v]],   na.rm = TRUE)),
  std_afv  = sapply(vars, function(v) sd(boligsiden[[v]],     na.rm = TRUE))
)
beskrivende[, 2:4] <- round(beskrivende[, 2:4])
beskrivende

## 2.1g Outliers ----
# En outlier er ikke automatisk en fejl - den skal undersøges først.
boligsiden[which.min(boligsiden$opført), ]      # opført = 1200
boligsiden[which.min(boligsiden$størrelse), ]   # størrelse = 10 m2
boligsiden[which.max(boligsiden$pris), ]        # pris = 51 mio. kr.

# Hvor mange meget dyre boliger trækker gennemsnittet op?
sum(boligsiden$pris > 20000000, na.rm = TRUE)

## 2.1h Hvordan er kvmpris beregnet? ----
# Hvis kvmpris = pris / størrelse, er de to matematisk afhængige.
# Vi sammenligner vores egen beregning med kolonnen kvmpris.
egen_kvmpris <- boligsiden$pris / boligsiden$størrelse
summary(egen_kvmpris - boligsiden$kvmpris)   # 0 = præcis samme beregning
mean(abs(egen_kvmpris - boligsiden$kvmpris) < 100, na.rm = TRUE)  # andel der passer
# Hvis andelen er langt under 1, er kvmpris ikke bare pris delt med
# størrelse. Sandsynligvis bruger Boligsiden det vægtede areal
# (fx Væbnerhatten 156: 2.495.000 / 24.533 = 101,7 m2 = vægtet areal).


# Opgave 2.2 - Korrelation

## 2.2a Korrelation mellem størrelse og pris ----
# use = "complete.obs": kun rækker, hvor begge variable har værdier.
cor(boligsiden$størrelse, boligsiden$pris, use = "complete.obs")

## 2.2b Punktplot ----
ggplot(boligsiden, aes(x = størrelse, y = pris / 1000000)) +
  # na.rm = TRUE: de 5 boliger uden størrelse/pris udelades uden advarsel.
  geom_point(alpha = 0.3, colour = "#12263F", na.rm = TRUE) +
  labs(x = "Boligareal (m2)",
       y = "Pris (mio. kr.)",
       title    = "Størrelse og pris for boliger til salg",
       subtitle = "Svag positiv sammenhæng (r = 0,29)",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles


# Opgave 2.3 - Simple regressioner 

## 2.3a De fem modeller ----
# y = kvmpris i alle modeller. Kun x-variablen skifter.
# Model 4 bruger alder i stedet for byggeår: samme R2, lettere fortolkning.
model1 <- lm(kvmpris ~ størrelse, data = boligsiden)
model2 <- lm(kvmpris ~ grund,     data = boligsiden)
model3 <- lm(kvmpris ~ værelser,  data = boligsiden)
model4 <- lm(kvmpris ~ alder,     data = boligsiden)
model5 <- lm(kvmpris ~ mdudg,     data = boligsiden)

## 2.3b Fuldt output for hver model ----
summary(model1)
summary(model2)
summary(model3)
summary(model4)
summary(model5)

## 2.3c Samlet oversigt i én tabel ----
modeller <- list(størrelse = model1, grund = model2, værelser = model3,
                 alder = model4, mdudg = model5)

oversigt <- data.frame(
  x_variabel = names(modeller),
  estimate   = sapply(modeller, function(m) coef(m)[2]),
  p_vaerdi   = sapply(modeller, function(m) summary(m)$coefficients[2, 4]),
  r2         = sapply(modeller, function(m) summary(m)$r.squared),
  n          = sapply(modeller, nobs)     # antal observationer
)
oversigt$estimate <- round(oversigt$estimate, 3)
oversigt$r2       <- round(oversigt$r2, 4)
# Meget små p-værdier vises som "< 2e-16" i stedet for 0.
oversigt$p_vaerdi <- format.pval(oversigt$p_vaerdi, digits = 3)
rownames(oversigt) <- NULL   # fjerner dobbelte rækkenavne som "mdudg.mdudg"
oversigt
# Alle fem er signifikante, men kun mdudg forklarer meget af variationen.
# I et stort datasæt bliver selv små sammenhænge signifikante.

## 2.3d Korrelationsmatrix ----
cor(boligsiden[, c("kvmpris","størrelse","grund","værelser","alder","mdudg")],
    use = "complete.obs")

## 2.3e Model 6: ligger boligen i en storby? ----
# Feedbacken foreslog at gruppere postnumre geografisk i stedet for at
# bruge postnr direkte. Vi laver en simpel version: postnumrene i de fire
# største byer (København, Aarhus, Odense, Aalborg) mod resten af landet.
# Inddelingen er grov - fx tæller 2xxx-forstæder med som København.
pn <- as.numeric(as.character(boligsiden$postnr))

er_storby <- (pn >= 1000 & pn <= 2999) |   # København og omegn
             (pn >= 8000 & pn <= 8270) |   # Aarhus
             (pn >= 5000 & pn <= 5270) |   # Odense
             (pn >= 9000 & pn <= 9220)     # Aalborg

# NA bevares for de 173 boliger uden adresse.
boligsiden$storby <- factor(ifelse(er_storby, "storby", "resten"),
                            levels = c("resten", "storby"))

table(boligsiden$storby, useNA = "ifany")

# Median kvmpris i de to grupper
tapply(boligsiden$kvmpris, boligsiden$storby, median, na.rm = TRUE)

# x er her en kategori (0/1). Estimate er derfor forskellen i
# gennemsnitlig kvmpris mellem storby og resten af landet.
model6 <- lm(kvmpris ~ storby, data = boligsiden)
summary(model6)
nobs(model6)   # færre end 2547, fordi boliger uden postnr udelades

# Boksplot af kvmpris i de to grupper.
# Medianen skrives over hver boks, så tallet kan aflæses direkte.
medianer <- data.frame(
  storby = factor(c("resten", "storby"), levels = c("resten", "storby")),
  median = as.numeric(tapply(boligsiden$kvmpris, boligsiden$storby,
                             median, na.rm = TRUE))
)
medianer$etiket <- paste0("Median: ",
                          format(round(medianer$median),
                                 big.mark = ".", decimal.mark = ","),
                          " kr.")

ggplot(subset(boligsiden, !is.na(storby)),
       aes(x = storby, y = kvmpris / 1000, fill = storby)) +
  geom_boxplot(na.rm = TRUE, outlier.alpha = 0.4) +
  geom_label(data = medianer,
             aes(x = storby, y = median / 1000, label = etiket),
             fill = "white", vjust = -0.6, size = 3.5, fontface = "bold") +
  # Lysere blå, så medianlinjen kan ses i boksen
  scale_fill_manual(values = c("resten" = "#7A93B3", "storby" = "#C9963F")) +
  scale_x_discrete(labels = c("resten" = "Resten af landet",
                              "storby" = "De fire største byer")) +
  labs(x = NULL,
       y = "Kvadratmeterpris (1.000 kr.)",
       title    = "Kvadratmeterpris i storby og resten af landet",
       subtitle = "Medianen er ca. tre gange højere i de fire største byer",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

## 2.3f Supplerende analyse: multipel regression (model 7) ----
# De simple modeller ser kun på én x-variabel ad gangen. Her undersøger vi,
# om sammenhængen med storby består, når vi samtidig tager højde for
# boligens størrelse, grund, antal værelser og alder.
# mdudg er udeladt, fordi den sandsynligvis selv afhænger af boligens værdi.
model7 <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
             data = boligsiden)
summary(model7)
nobs(model7)    # samme 2.376 boliger som model 6


# Opgave 2.4 - Korrelation og regression 

# I simpel lineær regression er R2 lig korrelationen i anden.
r_mdudg <- cor(boligsiden$mdudg, boligsiden$kvmpris, use = "complete.obs")

r_mdudg                      # korrelationen
r_mdudg^2                    # korrelationen i anden
summary(model5)$r.squared    # modellens R2 - samme tal


# Opgave 3.1 - Funktion til terninger 

die <- 1:6

## 3.1a Funktionen ----
# n er en parameter, så funktionen kan genbruges med et andet antal kast.
# replace = TRUE: hvert kast er uafhængigt - man kan slå en femmer igen.
roll_dice <- function(n) {
  sample(die, size = n, replace = TRUE)
}

## 3.1b 25.000 kast ----
dice <- roll_dice(25000)

## 3.1c Antal og andel af femmere ----
# dice == 5 giver TRUE/FALSE. TRUE = 1 og FALSE = 0,
# så gennemsnittet er direkte andelen af femmere.
Antal_5ere      <- sum(dice == 5)
sandsynlighed_5 <- mean(dice == 5)

Antal_5ere
sandsynlighed_5
1/6                          # teoretisk sandsynlighed


# Opgave 3.2 - Plot I 

## 3.2a Funktion: 6 terninger ----
tern6 <- function() {
  dice6 <- sample(die, size = 6, replace = TRUE)
  sum(dice6)
}

## 3.2b Hjælpefunktion: fordeling i procent ----
# Tæl hver sum, divider med det samlede antal kast, gang med 100.
# Bruges i både 3.2 og 3.3.
lav_fordeling <- function(resultater) {
  f <- as.data.frame(table(resultater))
  names(f)  <- c("sum", "antal")
  f$sum     <- as.numeric(as.character(f$sum))
  f$procent <- f$antal / sum(f$antal) * 100
  f
}

## 3.2c Hjælpefunktion: plot ----
# Y-aksen i procent med samme skala (0-11 %) i begge plots, så de kan
# sammenlignes trods forskelligt antal kast. Summen 21 markeres, og
# dens procent skrives oven på søjlen (dansk format, fx "9,3 %").
plot_fordeling <- function(f, titel, undertitel) {
  soejle21 <- f[f$sum == 21, ]
  soejle21$etiket <- paste0(format(round(soejle21$procent, 1),
                                   decimal.mark = ","), " %")

  ggplot(f, aes(x = sum, y = procent, fill = sum == 21)) +
    geom_col() +
    geom_text(data = soejle21, aes(label = etiket),
              vjust = -0.5, fontface = "bold", colour = "#C9963F") +
    scale_fill_manual(values = c("FALSE" = "#12263F", "TRUE" = "#C9963F")) +
    scale_x_continuous(breaks = seq(6, 36, 3)) +
    coord_cartesian(ylim = c(0, 11)) +
    labs(x = "Sum af 6 terninger",
         y = "Andel af kast (%)",
         title    = titel,
         subtitle = undertitel,
         caption  = "Kilde: egen simulation i R") +
    tema_faelles
}

## 3.2d 10.000 kast ----
resultater   <- replicate(10000, tern6())
fordeling10k <- lav_fordeling(resultater)

plot_fordeling(fordeling10k,
               "10.000 kast med 6 terninger",
               "Den forventede sum er 21 (markeret)")


# Opgave 3.3 - Plot II

## 3.3a 1.000.000 kast ----
resultater2 <- replicate(1000000, tern6())
fordeling1m <- lav_fordeling(resultater2)

plot_fordeling(fordeling1m,
               "1.000.000 kast med 6 terninger",
               "Flere kast reducerer den tilfældige variation")

## 3.3b Gennemsnit vs. sandsynlighed ----
# Den forventede sum er 21 (6 x 3,5), men sandsynligheden for
# præcis 21 er kun ca. 9 %. Det er to forskellige spørgsmål.
mean(resultater2)            # gennemsnit - tæt på 21
mean(resultater2 == 21)      # andel med præcis 21


# Opgave 3.4 - Lav dine egne data 

# Opgaven angiver netop tallene 1, 2, 3, 5, 6 - fire indgår ikke.
tal <- c(1, 2, 3, 5, 6)

# sample() UDEN size blander bare rækkefølgen.
tilfaeldig <- sample(tal)

# cbind() sætter to lige lange kolonner sammen til en matrix.
matrix_data <- cbind(2:6, tilfaeldig)
matrix_data


# Opgave 4.1 - Månedlige observationer 

## 4.1a Kolonnerne ----
# each = 9: hvert bogstav ni gange (AAAAAAAAA BBBBBBBBB ...).
# times = 4: hele talrækken fire gange (1-9, 1-9, ...).
Klasse <- rep(c("A","B","C","D"), each = 9)
Uge    <- rep(seq(1, 9), times = 4)

Score <- c(22,23,24,24,22,25,20,21,25,
           26,27,28,25,26,27,26,25,28,
           20,21,18,19,21,20,21,17,16,
           30,32,31,29,32,28,30,31,32)

## 4.1b Saml til dataframe ----
data <- data.frame(Klasse, Uge, Score)

dim(data)        # 36 rækker, 3 kolonner
head(data, 20)


# Opgave 4.2 - Kvartalsvise observationer 

## 4.2a Tom dataframe ----
# rbind() skal have noget at tilføje rækker til.
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

## 4.2b Loopet ----
# Loopet kører ALLE 36 rækker, men i %% 3 == 0 er kun sand hver
# tredje gang. Derfor får vi 12 rækker ud.
# (Tilføj print(i) i loopet for selv at se, at det kører 36 gange.)
for (i in 1:nrow(data)) {
  if (i %% 3 == 0) {
    ny_raekke <- data.frame(
      Klasse = data$Klasse[i],
      Uge    = data$Uge[i],
      # Gennemsnit for uge 1-3, 4-6 og 7-9 - ikke et rullende gennemsnit.
      Score  = mean(data$Score[(i-2):i])
    )
    data2 <- rbind(data2, ny_raekke)
  }
}

## 4.2c Resultat ----
data2
dim(data2)       # 12 rækker: fire klasser gange tre perioder


# Opgave 4.3 - Pivot
# pivot_wider gør klasserne til hver sin kolonne - fra langt til bredt
# format. Resultatet får kolonnerne Uge, A, B, C, D.
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3
