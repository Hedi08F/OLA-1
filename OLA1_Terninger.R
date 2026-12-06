# OLA 1 - Opgave 3: Tilfældigheder og terninger
# Selvstændigt script, der ikke kræver boligdata.

# Opsætning ----

## Pakker ----
library(ggplot2)

## Fast startværdi ----
# Simulationerne i opgave 3 giver de samme tal, hver gang scriptet køres.
set.seed(123)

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

# Opgave 3 - Tilfældigheder og terninger ----

## 3.1 - Funktion til terninger ----

### 3.1a Funktionen ----
# n er en parameter, så funktionen kan genbruges med et andet antal kast.
# replace = TRUE: hvert kast er uafhængigt - man kan slå en femmer igen.
roll_dice <- function(n) {
  sample(1:6, size = n, replace = TRUE)
}

### 3.1b 25.000 kast ----
dice <- roll_dice(25000)

### 3.1c Antal og andel af femmere ----
# dice == 5 giver TRUE/FALSE. TRUE = 1 og FALSE = 0,
# så gennemsnittet er direkte andelen af femmere.
Antal_5ere      <- sum(dice == 5)
sandsynlighed_5 <- mean(dice == 5)

Antal_5ere
sandsynlighed_5
1/6                          # teoretisk sandsynlighed


## 3.2 - Plot I ----
### 3.2a Funktion: 6 terninger ----
tern6 <- function() {
  dice6 <- sample(1:6, size = 6, replace = TRUE)
  sum(dice6)
}

### 3.2b Hjælpefunktion: fordeling i procent ----
# Tæl hver sum, divider med det samlede antal kast, gang med 100.
# Bruges i både 3.2 og 3.3.
lav_fordeling <- function(resultater) {
  f <- as.data.frame(table(resultater))
  names(f)  <- c("sum", "antal")
  f$sum     <- as.numeric(as.character(f$sum))
  f$procent <- f$antal / sum(f$antal) * 100
  f
}

### 3.2c Hjælpefunktion: plot ----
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

### 3.2d 10.000 kast ----
resultater   <- replicate(10000, tern6())
fordeling10k <- lav_fordeling(resultater)

plot_fordeling(fordeling10k,
               "10.000 kast med 6 terninger",
               "Den forventede sum er 21 (markeret)")


## 3.3 - Plot II ----
### 3.3a 1.000.000 kast ----
resultater2 <- replicate(1000000, tern6())
fordeling1m <- lav_fordeling(resultater2)

plot_fordeling(fordeling1m,
               "1.000.000 kast med 6 terninger",
               "Fordelingen bliver mere stabil med flere simulationer")

### 3.3b Gennemsnit vs. sandsynlighed ----
# Den forventede sum er 21 (6 x 3,5), men sandsynligheden for
# præcis 21 er kun ca. 9 %. Det er to forskellige spørgsmål.
mean(resultater2)            # gennemsnit - tæt på 21
mean(resultater2 == 21)      # andel med præcis 21


## 3.4 - Lav dine egne data ----
# Opgaven angiver netop tallene 1, 2, 3, 5, 6 - fire indgår ikke.
tal <- c(1, 2, 3, 5, 6)

# sample() UDEN size blander bare rækkefølgen.
tilfaeldig <- sample(tal)

# cbind() sætter to lige lange kolonner sammen til en matrix.
matrix_data <- cbind(2:6, tilfaeldig)
matrix_data
