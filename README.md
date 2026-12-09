# OLA 1 – Dataanalyse

Kode og data til OLA 1. Rapporten afleveres som PDF.

## Filer

| Fil | Indhold |
|---|---|
| `boligsiden.csv` | De udleverede boligdata (2.552 rækker, 12 variable) |
| `OLA1_Hedi.R` | Opgave 1, 2 og 4: indlæsning, kontrol og rensning af data, beskrivende statistik, korrelation, regression (model 1–7) og dataframes |
| `OLA1_Figurer.R` | Figur 2 og 3 i rapporten (boliger med og uden adresse samt prisfordelingen). Kører først `OLA1_Hedi.R` |
| `OLA1_Terninger.R` | Opgave 3: simulation af terningekast |

## Sådan køres koden

1. Læg alle filer i samme mappe, og sæt den som working directory i RStudio.
2. Installer pakkerne, hvis de mangler:

```r
install.packages(c("ggplot2", "tidyr"))
```

3. Kør `OLA1_Hedi.R` fra start til slut. Kør derefter `OLA1_Figurer.R`, som gemmer de to figurer som PNG-filer i mappen.
4. `OLA1_Terninger.R` kan køres for sig selv.

Data indlæses med `colClasses = "character"`, så R ikke selv gætter datatyperne. Rensningen til tal sker derefter i koden.
