# ==============================================================================
# 1. DATEN LADEN UND OPTIONAL ZUSATZDATEIEN VERBINDEN
# ==============================================================================
# Im Fenster zuerst 'Laengsschnittdaten' auswählen[cite: 1, 2, 3]
daten <- read.csv(file.choose(), stringsAsFactors = FALSE)

# Optional: Wenn du die '#' Zeichen entfernst, kannst du nacheinander
# 'Zusatzdaten' und 'Codebuch' laden und mit 'teilnehmerkennung' verbinden[cite: 1, 2]:
# zusatz   <- read.csv(file.choose(), stringsAsFactors = FALSE)
# codebuch <- read.csv(file.choose(), stringsAsFactors = FALSE)
# if (exists("zusatz") && "teilnehmerkennung" %in% names(zusatz)) {
#   schluessel <- intersect(c("teilnehmerkennung", "messzeitpunkt", "besuchsnummer"),
#                           intersect(names(daten), names(zusatz)))
#   daten <- merge(daten, zusatz, by = schluessel, all.x = TRUE)
# }

# ==============================================================================
# 2. KATEGORIALE UND NUMERISCHE VARIABLEN FESTLEGEN
# ==============================================================================
kategoriale_variablen <- c("teilnehmerkennung", "messzeitpunkt", "besuchsnummer",
                           "ernaehrungsgruppe", "geschlecht_code", "raucherstatus_code",
                           "alkoholkonsum_code", "koerperliche_aktivitaet_code",
                           "hoehn_yahr_stadium")

for (spalte in intersect(kategoriale_variablen, names(daten))) {
  daten[[spalte]] <- as.factor(daten[[spalte]])
}

for (num_spalte in intersect(c("alter_jahre", "krankheitsdauer_jahre", "koerpermasseindex_bmi"), names(daten))) {
  daten[[num_spalte]] <- as.numeric(daten[[num_spalte]])
}

# Verteilung der Gruppen und Messzeitpunkte prüfen[cite: 4]
cat("\n--- Verteilung Ernährungsgruppe ---\n")
print(table(daten$ernaehrungsgruppe, useNA = "ifany"))

cat("\n--- Verteilung Messzeitpunkt ---\n")
print(table(daten$messzeitpunkt, useNA = "ifany"))

cat("\n--- Kreuztabelle: Ernährungsgruppe x Messzeitpunkt ---\n")
print(table(daten$ernaehrungsgruppe, daten$messzeitpunkt, useNA = "ifany"))

# Basiswerte (z. B. Alter und Krankheitsdauer) zur Ausgangsuntersuchung
if ("messzeitpunkt" %in% names(daten) && "Ausgangsuntersuchung_1" %in% levels(daten$messzeitpunkt)) {
  basis <- subset(daten, messzeitpunkt == "Ausgangsuntersuchung_1")
  if ("alter_jahre" %in% names(basis)) {
    cat("\n--- Alter (Jahre) nach Ernährungsgruppe ---\n")
    print(aggregate(alter_jahre ~ ernaehrungsgruppe, data = basis,
                    FUN = function(x) c(n = sum(!is.na(x)),
                                        mw = round(mean(x, na.rm = TRUE), 2),
                                        sd = round(sd(x, na.rm = TRUE), 2))))
  }
  if ("krankheitsdauer_jahre" %in% names(basis)) {
    cat("\n--- Krankheitsdauer (Jahre) nach Ernährungsgruppe ---\n")
    print(aggregate(krankheitsdauer_jahre ~ ernaehrungsgruppe, data = basis,
                    FUN = function(x) c(n = sum(!is.na(x)),
                                        mw = round(mean(x, na.rm = TRUE), 2),
                                        sd = round(sd(x, na.rm = TRUE), 2))))
  }
}

# ==============================================================================
# 3. ZIELVARIABLE WÄHLEN UND ANALYSEDATENSATZ VORBEREITEN
# ==============================================================================
# Du kannst hier eine andere numerische Spalte einsetzen, z. B.:
# "koerpermasseindex_bmi", "gewicht_kg", "pdq39_rohsumme", "mds_updrs_teil_3"
ziel_spalte <- "mds_updrs_teil_3"

if (!ziel_spalte %in% names(daten)) {
  stop(paste("Spalte nicht gefunden:", ziel_spalte))
}

auswahl <- unique(c("teilnehmerkennung", "ernaehrungsgruppe", "messzeitpunkt",
                    "alter_jahre", "geschlecht_code", "krankheitsdauer_jahre",
                    ziel_spalte))
auswahl <- intersect(auswahl, names(daten))

df_analyse <- na.omit(daten[, auswahl])
df_analyse$ernaehrungsgruppe <- droplevels(df_analyse$ernaehrungsgruppe)
df_analyse$messzeitpunkt <- droplevels(df_analyse$messzeitpunkt)
df_analyse$teilnehmerkennung <- droplevels(df_analyse$teilnehmerkennung)
names(df_analyse)[names(df_analyse) == ziel_spalte] <- "y"

# ==============================================================================
# 4. DESKRIPTIVE TABELLE (Mittelwert und Standardabweichung)
# ==============================================================================
cat("\n--- Mittelwert (mw) und Standardabweichung (sd) nach Gruppe und Zeitpunkt ---\n")
tabelle_mw <- aggregate(y ~ ernaehrungsgruppe + messzeitpunkt, data = df_analyse,
                        FUN = function(x) c(n = length(x),
                                            mw = round(mean(x), 2),
                                            sd = round(sd(x), 2)))
print(tabelle_mw)

# ==============================================================================
# 5. ANOVA-MODELLE (Gruppe x Zeitpunkt, Messwiederholung, Kovariaten)
# ==============================================================================
# A) Zweifaktorielle ANOVA: Ernährungsgruppe x Messzeitpunkt
cat("\n--- A) Zweifaktorielle ANOVA ---\n")
modell_2way <- aov(y ~ ernaehrungsgruppe * messzeitpunkt, data = df_analyse)
print(summary(modell_2way))

# B) ANOVA mit Messwiederholung (Längsschnittstruktur pro Person)
cat("\n--- B) ANOVA mit Messwiederholung ---\n")
modell_rm <- aov(y ~ ernaehrungsgruppe * messzeitpunkt + Error(teilnehmerkennung / messzeitpunkt),
                 data = df_analyse)
print(summary(modell_rm))

# C) Modell mit wichtigen Kontrollvariablen (Alter, Geschlecht, Krankheitsdauer)
kovariaten <- intersect(c("alter_jahre", "geschlecht_code", "krankheitsdauer_jahre"), names(df_analyse))
if (length(kovariaten) > 0) {
  formel_text <- paste("y ~", paste(kovariaten, collapse = " + "),
                       "+ ernaehrungsgruppe * messzeitpunkt")
  cat("\n--- C) Modell mit Kovariaten:", formel_text, "---\n")
  modell_kov <- aov(as.formula(formel_text), data = df_analyse)
  print(summary(modell_kov))
}

# ==============================================================================
# 6. POST-HOC-TEST UND VORAUSSETZUNGSPRÜFUNG
# ==============================================================================
cat("\n--- Post-Hoc (Tukey HSD für Messzeitpunkte) ---\n")
print(TukeyHSD(modell_2way, "messzeitpunkt"))

cat("\n--- Normalverteilung der Residuen (Shapiro-Wilk-Test) ---\n")
residuen <- residuals(modell_2way)
if (length(residuen) > 5000) residuen <- sample(residuen, 5000)
print(shapiro.test(residuen))

cat("\n--- Varianzhomogenität (Bartlett-Test) ---\n")
print(bartlett.test(y ~ interaction(ernaehrungsgruppe, messzeitpunkt), data = df_analyse))

# ==============================================================================
# 7. GRAFIKEN FÜR DEN BERICHT
# ==============================================================================
par(mfrow = c(2, 2))
plot(modell_2way)
par(mfrow = c(1, 1))

interaction.plot(x.factor = df_analyse$messzeitpunkt,
                 trace.factor = df_analyse$ernaehrungsgruppe,
                 response = df_analyse$y,
                 fun = mean,
                 type = "b",
                 pch = c(16, 17),
                 col = c("steelblue", "darkorange"),
                 xlab = "Messzeitpunkt",
                 ylab = paste("Mittelwert:", ziel_spalte),
                 trace.label = "Ernährungsgruppe",
                 las = 2)
library(ggplot2)

# 1. Welch ANOVA testini çalıştır
welch_res <- oneway.test(y ~ ernaehrungsgruppe, data = df_analyse, var.equal = FALSE)
p_txt <- paste0("Welch ANOVA: F = ", round(welch_res$statistic, 2),
                ", p = ", format.pval(welch_res$p.value, digits = 3, eps = 0.001))

# 2. Boxplot + Ortalama ve %95 Güven Aralığı grafiği
ggplot(df_analyse, aes(x = ernaehrungsgruppe, y = y, fill = ernaehrungsgruppe)) +
  geom_boxplot(width = 0.45, alpha = 0.35, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.4, size = 1.8) +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar",
               width = 0.15, linewidth = 0.9, color = "black") +
  stat_summary(fun = mean, geom = "point",
               size = 3.2, shape = 23, fill = "white", color = "black") +
  labs(
    title = paste("Gruplara Göre", ziel_spalte, "Dağılımı"),
    subtitle = p_txt,
    x = "Ernährungsgruppe",
    y = ziel_spalte
  ) +
  theme_minimal() +
  theme(legend.position = "none")