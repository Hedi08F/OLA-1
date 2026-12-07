# OLA 1 - Dataanalyse

# Navigation i RStudio: hver overskrift, der slutter med ----, bliver
# en sektion. Åbn oversigten med knappen "Outline" øverst til højre i
# scriptet (eller Ctrl+Shift+O) og klik direkte på fx "Opgave 2.3".


# Opsætning ----

## Pakker ----
# Pakker samles i toppen, så scriptet kan køres fra en ren session.
library(ggplot2)
library(tidyr)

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


# Opgave 1 - Data Science Modellen ----

## 1.1 - Find data ----
### 1.1a Find de to huse ----

hus1 <- subset(boligsiden_raw,
               vej == "tousvej" &
                 vejnr == "106" &
                 postnr == "8230")

hus2 <- subset(boligsiden_raw,
               vej == "egevej" &
                 vejnr == "20" &
                 postnr == "7100")

hus1
hus2

### 1.1b Passer pris og kvmpris sammen? ----
# Beregner det implicitte areal ud fra pris og kvmpris.

tjek <- data.frame(
  adresse = c("Tousvej 106 (csv)",
              "Tousvej 106 (Boligsiden-billede)",
              "Egevej 20 (csv)",
              "Egevej 20 (Boligsiden-billede)"),

  pris = c(til_tal(hus1$pris), 5998000,
           til_tal(hus2$pris), 4795000),

  kvmpris = c(til_tal(hus1$kvmpris), 41595,
              til_tal(hus2$kvmpris), 24922)
)

tjek$implicit_areal <- round(tjek$pris / tjek$kvmpris, 1)

tjek

## 1.2 - Vælg boliger ----

subset(boligsiden_raw,
       vej == "faurskovvej" &
         vejnr == "6" &
         postnr == "8370")

subset(boligsiden_raw,
       vej == "vaebnerhatten" &
         vejnr == "156" &
         postnr == "5220")


## 1.3 - Beskriv variabler ----

### 1.3a Antal NA pr. variabel ----
colSums(is.na(boligsiden_raw))

### 1.3b Mangler adressen i de samme rækker? ----
mangler_adresse <- is.na(boligsiden_raw$vej) & is.na(boligsiden_raw$vejnr) &
  is.na(boligsiden_raw$postnr) & is.na(boligsiden_raw$by)
sum(mangler_adresse)

# Hvor stor en del af datasættet ville forsvinde, hvis de blev fjernet?
round(mean(mangler_adresse) * 100, 1)   # procent af alle rækker

### 1.3c Helt tomme rækker ----
# ncol() i stedet for 12, så koden virker, selvom kolonnerne ændrer sig.
sum(rowSums(is.na(boligsiden_raw)) == ncol(boligsiden_raw))

### 1.3d Er adressen en unik nøgle? ----
# Samme adresse er ikke automatisk en dublet - to lejligheder kan
# ligge på samme adresse (1. th. og 1. tv.).
sum(duplicated(boligsiden_raw[, c("vej","vejnr","postnr")]) & !is.na(boligsiden_raw$vej))

### 1.3e Ser boligerne uden adresse anderledes ud? ----
# Et første tjek - ikke nok til at konkludere, at de kan fjernes uden bias.
summary(as.numeric(boligsiden_raw$størrelse)[mangler_adresse])
summary(as.numeric(boligsiden_raw$størrelse)[!mangler_adresse])

# Samme sammenligning for pris og kvmpris (median). Er boligerne uden
# adresse dyrere eller billigere end resten?
median(til_tal(boligsiden_raw$pris)[mangler_adresse],    na.rm = TRUE)
median(til_tal(boligsiden_raw$pris)[!mangler_adresse],   na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[mangler_adresse],  na.rm = TRUE)
median(til_tal(boligsiden_raw$kvmpris)[!mangler_adresse], na.rm = TRUE)

### 1.3f Hvad betyder NA i liggetid? ----
# NA kan muligvis betyde 0 dages liggetid.
table(boligsiden_raw$liggetid, useNA = "ifany")


## 1.4 - Research goal ----
# Besvares i rapporten.


# Opgave 2 - Korrelation og simpel lineær regression ----

## 2.1 - Beskrivende statistik ----

### 2.1a Før rensning ----
summary(boligsiden_raw)   # alt er tekst

### 2.1b Rensning ----
# Vi renser altid ud fra boligsiden_raw, så det kan gentages sikkert.
boligsiden <- boligsiden_raw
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

### 2.1c Ny variabel: alder ----
# Boligens alder er lettere at fortolke end byggeåret.
# Dataår: 2026 (projektets data).
boligsiden$alder <- 2026 - boligsiden$opført

### 2.1d Efter rensning ----
summary(boligsiden)

### 2.1e Kontrol: kom der nye NA? ----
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

### 2.1f Median, gennemsnit og standardafvigelse ----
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

### 2.1g Outliers ----
# En outlier er ikke automatisk en fejl - den skal undersøges først.
boligsiden[which.min(boligsiden$opført), ]      # opført = 1200
boligsiden[which.min(boligsiden$størrelse), ]   # størrelse = 10 m2
boligsiden[which.max(boligsiden$pris), ]        # pris = 51 mio. kr.

# Hvor mange meget dyre boliger trækker gennemsnittet op?
sum(boligsiden$pris > 20000000, na.rm = TRUE)

### 2.1h Hvordan er kvmpris beregnet? ----
# Hvis kvmpris = pris / størrelse, er de to matematisk afhængige.
# Vi sammenligner vores egen beregning med kolonnen kvmpris.
egen_kvmpris <- boligsiden$pris / boligsiden$størrelse
summary(egen_kvmpris - boligsiden$kvmpris)   # 0 = præcis samme beregning
mean(abs(egen_kvmpris - boligsiden$kvmpris) < 100, na.rm = TRUE)  # andel der passer
# Andelen viser, hvor ofte forskellen er under 100 kr. pr. m2.
# En mulig forklaring på afvigelser er brug af vægtet areal.
# Det præcise beregningsgrundlag skal verificeres hos datakilden.


## 2.2 - Korrelation ----
### 2.2a Korrelation mellem størrelse og pris ----
# use = "complete.obs": kun rækker, hvor begge variable har værdier.
cor(boligsiden$størrelse, boligsiden$pris, use = "complete.obs")

### 2.2b Punktplot ----
ggplot(boligsiden, aes(x = størrelse, y = pris / 1000000)) +
  # na.rm = TRUE: de 5 boliger uden størrelse/pris udelades uden advarsel.
  geom_point(alpha = 0.3, colour = "#12263F", na.rm = TRUE) +
  labs(x = "Boligareal (m2)",
       y = "Pris (mio. kr.)",
       title    = "Størrelse og pris for boliger til salg",
       subtitle = "Svag positiv sammenhæng (r = 0,29)",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles


## 2.3 - Simple regressioner ----
### 2.3a De fem modeller ----
# y = kvmpris i alle modeller. Kun x-variablen skifter.
# Model 4 bruger alder i stedet for byggeår: samme R2, lettere fortolkning.
model1 <- lm(kvmpris ~ størrelse, data = boligsiden)
model2 <- lm(kvmpris ~ grund,     data = boligsiden)
model3 <- lm(kvmpris ~ værelser,  data = boligsiden)
model4 <- lm(kvmpris ~ alder,     data = boligsiden)
model5 <- lm(kvmpris ~ mdudg,     data = boligsiden)

### 2.3b Fuldt output for hver model ----
summary(model1)
summary(model2)
summary(model3)
summary(model4)
summary(model5)

### 2.3c Samlet oversigt i én tabel ----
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

### 2.3d Korrelationsmatrix ----
cor(boligsiden[, c("kvmpris","størrelse","grund","værelser","alder","mdudg")],
    use = "complete.obs")

### 2.3e Model 6: ligger boligen i en storby? ----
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
                              "storby" = "Valgte storbyområder")) +
  labs(x = NULL,
       y = "Kvadratmeterpris (1.000 kr.)",
       title    = "Kvadratmeterpris i storby og resten af landet",
       subtitle = "Medianen er ca. tre gange højere i de valgte storbyområder",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

### 2.3f Supplerende analyse: multipel regression (model 7) ----
# De simple modeller ser kun på én x-variabel ad gangen. Her undersøger vi,
# om sammenhængen med storby består, når vi samtidig tager højde for
# boligens størrelse, grund, antal værelser og alder.
# mdudg er udeladt, fordi den sandsynligvis selv afhænger af boligens værdi.
model7 <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
             data = boligsiden)
summary(model7)
nobs(model7)    # samme 2.376 boliger som model 6


## 2.4 - Korrelation og regression ----
# I simpel lineær regression med intercept er R2 lig korrelationen i anden.
r_mdudg <- cor(boligsiden$mdudg, boligsiden$kvmpris, use = "complete.obs")

r_mdudg                      # korrelationen
r_mdudg^2                    # korrelationen i anden
summary(model5)$r.squared    # modellens R2 - samme tal


# Opgave 3 findes i OLA1_Terninger.R.

# Opgave 4 - Dataframes ----

## 4.1 - Månedlige observationer ----

### 4.1a Kolonnerne ----
# each = 9: hvert bogstav ni gange (AAAAAAAAA BBBBBBBBB ...).
# times = 4: hele talrækken fire gange (1-9, 1-9, ...).
Klasse <- rep(c("A","B","C","D"), each = 9)
Uge    <- rep(seq(1, 9), times = 4)

Score <- c(22,23,24,24,22,25,20,21,25,
           26,27,28,25,26,27,26,25,28,
           20,21,18,19,21,20,21,17,16,
           30,32,31,29,32,28,30,31,32)

### 4.1b Saml til dataframe ----
data <- data.frame(Klasse, Uge, Score)

dim(data)        # 36 rækker, 3 kolonner
head(data, 20)


## 4.2 - Kvartalsvise observationer ----
### 4.2a Tom dataframe ----
# rbind() skal have noget at tilføje rækker til.
data2 <- data.frame(
  Klasse = character(),
  Uge    = numeric(),
  Score  = numeric()
)

### 4.2b Loopet ----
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

### 4.2c Resultat ----
data2
dim(data2)       # 12 rækker: fire klasser gange tre perioder


## 4.3 - Pivot ----
# pivot_wider gør klasserne til hver sin kolonne - fra langt til bredt
# format. Resultatet får kolonnerne Uge, A, B, C, D.
data3 <- pivot_wider(data2,
                     names_from  = Klasse,
                     values_from = Score)
data3


# Ekstra kontrol: ugyldige postnumre ----
# Tre boliger har postnr 0 eller 1, mens kolonnen by indeholder tal,
# der ligner postnumre. Værdierne ser ud til at stå i den forkerte kolonne.
pn <- as.numeric(as.character(boligsiden$postnr))
boligsiden[which(pn < 1000), c("vej", "vejnr", "postnr", "by")]

# Afhænger resultatet af de tre boliger? Vi kører model 6 og 7 uden dem.
# behold = alle rækker undtagen dem med postnr under 1000.
# Det er kun en kontrol af postnr 0 og 1, ikke af alle postnumre.
behold <- is.na(pn) | pn >= 1000

model6_kontrol <- lm(kvmpris ~ storby, data = boligsiden[behold, ])
model7_kontrol <- lm(kvmpris ~ storby + størrelse + grund + værelser + alder,
                     data = boligsiden[behold, ])

coef(model6_kontrol)["storbystorby"]   # ca. 25.202 mod 25.207 i model 6
coef(model7_kontrol)["storbystorby"]   # ca. 24.889 mod 24.895 i model 7
nobs(model6_kontrol)                   # 2.373 mod 2.376

### Figur til opgave 1.3: boliger med og uden adresse ----
# Medianen = den midterste bolig, når boligerne sorteres.
# Vi sammenligner størrelse, pris og kvmpris i de to grupper.
gruppe <- ifelse(mangler_adresse, "Uden adresse", "Med adresse")

adr_medianer <- data.frame(
  gruppe  = rep(c("Med adresse", "Uden adresse"), times = 3),
  maal    = rep(c("Størrelse (m²)", "Pris (mio. kr.)", "Kvmpris (1.000 kr.)"),
                each = 2),
  median  = c(
    tapply(as.numeric(boligsiden_raw$størrelse), gruppe, median, na.rm = TRUE),
    tapply(til_tal(boligsiden_raw$pris), gruppe, median, na.rm = TRUE) / 1000000,
    tapply(til_tal(boligsiden_raw$kvmpris), gruppe, median, na.rm = TRUE) / 1000
  )
)
# Størrelse vises uden decimal, pris og kvmpris med én decimal
adr_medianer$etiket <- ifelse(adr_medianer$maal == "Størrelse (m²)",
                              round(adr_medianer$median),
                              trimws(format(round(adr_medianer$median, 1),
                                     decimal.mark = ",")))
# Panelerne vises i samme rækkefølge som i teksten
adr_medianer$maal <- factor(adr_medianer$maal,
                            levels = c("Størrelse (m²)", "Pris (mio. kr.)",
                                       "Kvmpris (1.000 kr.)"))

ggplot(adr_medianer, aes(x = gruppe, y = median, fill = gruppe)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = etiket),
            vjust = -0.4, size = 3.8, fontface = "bold") +
  facet_wrap(~ maal, scales = "free_y") +
  scale_fill_manual(values = c("Med adresse" = "#7A93B3",
                               "Uden adresse" = "#C9963F")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Median",
       title    = "Boliger uden adresse er næsten lige så store, men dyrere",
       subtitle = "Medianen er den midterste bolig, når boligerne sorteres efter størrelse eller pris",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles +
  theme(legend.position = "none")
