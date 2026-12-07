# OLA 1 - Figurer til rapporten
# Dette script laver de to figurer, der er tilføjet i rapporten:
#   Figur 3 (opgave 1.3) og Figur 6 (opgave 2.1).
# Det henter data og rensning fra OLA1_Hedi.R, så koden ikke gentages.
# Begge filer skal ligge i samme mappe som boligsiden.csv.

source("OLA1_Hedi.R", encoding = "UTF-8")

## Figur 3 (opgave 1.3): boliger med og uden adresse ----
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

fig_adresse <- ggplot(adr_medianer, aes(x = gruppe, y = median, fill = gruppe)) +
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

fig_adresse
ggsave("Figur_1_3_adresse.png", fig_adresse, width = 8, height = 4.5, dpi = 200)

## Figur 6 (opgave 2.1): fordelingen af priser ----
# Histogram: hvor mange boliger ligger i hvert prisinterval (0,5 mio. kr.)?
# De to lodrette linjer viser median og gennemsnit.
pris_median <- median(boligsiden$pris, na.rm = TRUE) / 1000000
pris_gns    <- mean(boligsiden$pris,   na.rm = TRUE) / 1000000

# Andel af boligerne, der koster under 5 mio. kr.
mean(boligsiden$pris < 5000000, na.rm = TRUE)   # ca. 0,84

fig_priser <- ggplot(subset(boligsiden, !is.na(pris)), aes(x = pris / 1000000)) +
  geom_histogram(binwidth = 0.5, boundary = 0,
                 fill = "#7A93B3", colour = "white") +
  geom_vline(xintercept = pris_median, colour = "#C9963F", linewidth = 1) +
  geom_vline(xintercept = pris_gns, colour = "grey20",
             linewidth = 1, linetype = "dashed") +
  # Forklaringer i det tomme område til højre, så de ikke dækker søjlerne
  annotate("text", x = 12, y = 360, hjust = 0, colour = "#C9963F",
           fontface = "bold", size = 3.8,
           label = paste0("Median (hel linje): ",
                          format(round(pris_median, 1), decimal.mark = ","),
                          " mio. kr.")) +
  annotate("text", x = 12, y = 320, hjust = 0, colour = "grey20",
           fontface = "bold", size = 3.8,
           label = paste0("Gennemsnit (stiplet linje): ",
                          format(round(pris_gns, 1), decimal.mark = ","),
                          " mio. kr.")) +
  annotate("text", x = 35, y = 60, colour = "grey40", size = 3.5,
           label = paste0(sum(boligsiden$pris > 20000000, na.rm = TRUE),
                          " boliger koster over 20 mio. kr.")) +
  labs(x = "Udbudspris (mio. kr.)", y = "Antal boliger",
       title    = "Få meget dyre boliger trækker gennemsnittet op over medianen",
       subtitle = "De fleste boliger koster under 5 mio. kr., men enkelte koster op til 51 mio. kr.",
       caption  = "Kilde: boligsiden.dk (scrapede data)") +
  tema_faelles

fig_priser
ggsave("Figur_2_1_priser.png", fig_priser, width = 8, height = 4.5, dpi = 200)
