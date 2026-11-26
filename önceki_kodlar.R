theme(
  strip.text = element_text(face = "bold", size = 10),
  plot.title = element_text(face = "bold", size = 12),
  legend.position = "bottom"
)
write.csv(cleveland, "cleveland_veri.csv", row.names = FALSE)
import matplotlib.pyplot as plt
library(ggplot2)
# Veri setini ve aralıkları tanımlama
ages <- c(
  63, 67, 67, 37, 41, 56, 62, 57, 63, 53, 57, 56, 56, 44, 52, 57, 48, 54, 48, 49,
  64, 58, 58, 58, 60, 50, 58, 66, 43, 40, 69, 60, 64, 59, 44, 42, 43, 57, 55, 61,
  65, 40, 71, 59, 61, 58, 51, 50, 65, 53, 41, 65, 44, 44, 60, 54, 61, 41, 54, 51,
  51, 46, 58, 54, 54, 60, 60, 54, 59, 46, 65, 67, 62, 65, 44, 65, 60, 51, 48, 58,
  45, 53, 39, 68, 52, 44, 47, 53, 53, 51, 66, 62, 62, 44, 63, 52, 59, 60, 52, 48,
  45, 34, 57, 71, 49, 54, 59, 57, 61, 39, 61, 56, 52, 43, 62, 41, 58, 35, 63, 65,
  48, 51, 55, 65, 45, 56, 54, 43, 62, 41, 58, 35, 63, 65, 48, 51, 58, 64, 58, 47,
  57, 41, 45, 60, 52, 42, 67, 55, 64, 70, 51, 58, 60, 68, 46, 77, 54, 58, 48, 57,
  52, 54
)
bins <- seq(30, 80, by = 10)
df <- data.frame(ages = ages)
# 1. Histogram
ggplot(df, aes(x = ages)) +
  geom_histogram(breaks = bins, fill = "skyblue", color = "black", closed = "left") +
  labs(title = "Altersverteilung (Histogramm)", x = "Alter", y = "Häufigkeit") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())
# 2. Balkendiagramm (Çubuk Grafiği)
# Yaşları gruplara ayırma
df$age_group <- cut(df$ages, breaks = bins, right = FALSE,
                    labels = c('30-39', '40-49', '50-59', '60-69', '70-79'))
ggplot(df, aes(x = age_group)) +
  geom_bar(fill = "coral", color = "black", width = 0.6) +
  labs(title = "Altersgruppen (Balkendiagramm)", x = "Altersgruppen", y = "Häufigkeit") +
  theme_minimal()
# 1. Yaş verilerini tanımlama
ages <- c(
  63, 67, 67, 37, 41, 56, 62, 57, 63, 53, 57, 56, 56, 44, 52, 57, 48, 54, 48, 49,
  64, 58, 58, 58, 60, 50, 58, 66, 43, 40, 69, 60, 64, 59, 44, 42, 43, 57, 55, 61,
  65, 40, 71, 59, 61, 58, 51, 50, 65, 53, 41, 65, 44, 44, 60, 54, 61, 41, 54, 51,
  51, 46, 58, 54, 54, 60, 60, 54, 59, 46, 65, 67, 62, 65, 44, 65, 60, 51, 48, 58,
  45, 53, 39, 68, 52, 44, 47, 53, 53, 51, 66, 62, 62, 44, 63, 52, 59, 60, 52, 48,
  45, 34, 57, 71, 49, 54, 59, 57, 61, 39, 61, 56, 52, 43, 62, 41, 58, 35, 63, 65,
  48, 51, 55, 65, 45, 56, 54, 43, 62, 41, 58, 35, 63, 65, 48, 51, 58, 64, 58, 47,
  57, 41, 45, 60, 52, 42, 67, 55, 64, 70, 51, 58, 60, 68, 46, 77, 54, 58, 48, 57,
  52, 54
)
# 2. Aralıklar (Bins) ve Etiketlerin Tanımlanması
bins <- seq(30, 80, by = 10)
labels <- c('30-39', '40-49', '50-59', '60-69', '70-79')
# 3. Verileri aralıklara bölme
age_groups <- cut(ages, breaks = bins, right = FALSE, labels = labels)
# 4. Mutlak Sıklık (Absolute Häufigkeit)
abs_freq <- table(age_groups)
# 5. Göreceli Sıklık (Relative Häufigkeit - Oran ve Yüzde)
rel_freq <- prop.table(abs_freq)
rel_freq_percent <- rel_freq * 100
# 6. Tabloyu Oluşturma
frequency_table <- data.frame(
  `Altersgruppe` = names(abs_freq),
  `Absolute_Haeufigkeit` = as.vector(abs_freq),
  `Relative_Haeufigkeit` = round(as.vector(rel_freq), 4),
  `Prozent (%)` = paste0(round(as.vector(rel_freq_percent), 2), "%")
)
# Toplam satırını ekleme
total_row <- data.frame(
  `Altersgruppe` = "Gesamt",
  `Absolute_Haeufigkeit` = sum(abs_freq),
  `Relative_Haeufigkeit` = sum(rel_freq),
  `Prozent (%)` = "100%"
)
frequency_table <- rbind(frequency_table, total_row)
# Tabloyu konsola yazdırma
print(frequency_table)
# 1. Daten definieren
ages <- c(
  63, 67, 67, 37, 41, 56, 62, 57, 63, 53, 57, 56, 56, 44, 52, 57, 48, 54, 48, 49,
  64, 58, 58, 58, 60, 50, 58, 66, 43, 40, 69, 60, 64, 59, 44, 42, 43, 57, 55, 61,
  65, 40, 71, 59, 61, 58, 51, 50, 65, 53, 41, 65, 44, 44, 60, 54, 61, 41, 54, 51,
  51, 46, 58, 54, 54, 60, 60, 54, 59, 46, 65, 67, 62, 65, 44, 65, 60, 51, 48, 58,
  45, 53, 39, 68, 52, 44, 47, 53, 53, 51, 66, 62, 62, 44, 63, 52, 59, 60, 52, 48,
  45, 34, 57, 71, 49, 54, 59, 57, 61, 39, 61, 56, 52, 43, 62, 41, 58, 35, 63, 65,
  48, 51, 55, 65, 45, 56, 54, 43, 62, 41, 58, 35, 63, 65, 48, 51, 58, 64, 58, 47,
  57, 41, 45, 60, 52, 42, 67, 55, 64, 70, 51, 58, 60, 68, 46, 77, 54, 58, 48, 57,
  52, 54
)
# 2. Intervalle (Klassen) und Beschriftungen
bins <- seq(30, 80, by = 10)
labels <- c('30-39', '40-49', '50-59', '60-69', '70-79')
# 3. Daten in Gruppen einteilen
age_groups <- cut(ages, breaks = bins, right = FALSE, labels = labels)
# 4. Absolute Häufigkeit berechnen
abs_haeufigkeit <- table(age_groups)
# 5. Relative und Prozentuale Häufigkeit berechnen
rel_haeufigkeit <- prop.table(abs_haeufigkeit)
prozent_haeufigkeit <- rel_haeufigkeit * 100
# 6. Häufigkeitstabelle erstellen
haeufigkeitstabelle <- data.frame(
  `Altersgruppe` = names(abs_haeufigkeit),
  `Absolute_Haeufigkeit` = as.vector(abs_haeufigkeit),
  `Relative_Haeufigkeit` = round(as.vector(rel_haeufigkeit), 4),
  `Prozentual (%)` = paste0(round(as.vector(prozent_haeufigkeit), 2), " %")
)
# Summenzeile hinzufügen
gesamt_zeile <- data.frame(
  `Altersgruppe` = "Gesamt",
  `Absolute_Haeufigkeit` = sum(abs_haeufigkeit),
  `Relative_Haeufigkeit` = sum(rel_haeufigkeit),
  `Prozentual (%)` = "100 %"
)
haeufigkeitstabelle <- rbind(haeufigkeitstabelle, gesamt_zeile)
# Ergebnis anzeigen
print(haeufigkeitstabelle)
library(ggplot2)
# 1. Daten definieren
ages <- c(
  63, 67, 67, 37, 41, 56, 62, 57, 63, 53, 57, 56, 56, 44, 52, 57, 48, 54, 48, 49,
  64, 58, 58, 58, 60, 50, 58, 66, 43, 40, 69, 60, 64, 59, 44, 42, 43, 57, 55, 61,
  65, 40, 71, 59, 61, 58, 51, 50, 65, 53, 41, 65, 44, 44, 60, 54, 61, 41, 54, 51,
  51, 46, 58, 54, 54, 60, 60, 54, 59, 46, 65, 67, 62, 65, 44, 65, 60, 51, 48, 58,
  45, 53, 39, 68, 52, 44, 47, 53, 53, 51, 66, 62, 62, 44, 63, 52, 59, 60, 52, 48,
  45, 34, 57, 71, 49, 54, 59, 57, 61, 39, 61, 56, 52, 43, 62, 41, 58, 35, 63, 65,
  48, 51, 55, 65, 45, 56, 54, 43, 62, 41, 58, 35, 63, 65, 48, 51, 58, 64, 58, 47,
  57, 41, 45, 60, 52, 42, 67, 55, 64, 70, 51, 58, 60, 68, 46, 77, 54, 58, 48, 57,
  52, 54
)
# 2. Klassen und Gruppen erstellen
bins <- seq(30, 80, by = 10)
labels <- c('30-39', '40-49', '50-59', '60-69', '70-79')
df <- data.frame(Altersgruppe = cut(ages, breaks = bins, right = FALSE, labels = labels))
# 3. Balkendiagramm erstellen
ggplot(df, aes(x = Altersgruppe)) +
  geom_bar(fill = "coral", color = "black", width = 0.6) +
  labs(
    title = "Altersgruppen (Balkendiagramm)",
    x = "Altersgruppen",
    y = "Absolute Häufigkeit"
  ) +
  theme_minimal()
library(ggplot2)
# 1. Veriyi hazırlama ve Almanca etiketleme
cleveland$Altersgruppe <- cut(
  cleveland$age,
  breaks = seq(30, 80, by = 10),
  right = FALSE,
  labels = c('30-39', '40-49', '50-59', '60-69', '70-79')
)
cleveland$Geschlecht <- factor(
  cleveland$sex,
  levels = c(0, 1),
  labels = c("Weiblich", "Männlich")
)
# 2. Yan yana çubuk grafiği (Grouped Bar Chart)
ggplot(cleveland, aes(x = Altersgruppe, fill = Geschlecht)) +
  geom_bar(position = "dodge", color = "black", width = 0.7) +
  scale_fill_manual(values = c("Weiblich" = "#E69F00", "Männlich" = "#56B4E9")) +
  labs(
    title = "Anzahl der Personen nach Altersgruppe und Geschlecht",
    x = "Altersgruppen",
    y = "Anzahl Personen",
    fill = "Geschlecht"
  ) +
  theme_minimal()
library(ggplot2)
library(patchwork)
library(ggplot2)
# 1. Veri Hazırlığı ve Almanca Etiketler
cleveland$Geschlecht <- factor(cleveland$sex, levels = c(0, 1), labels = c("Weiblich", "Männlich"))
cleveland$Altersgruppe <- cut(cleveland$age, breaks = seq(30, 80, by = 10), right = FALSE,
                              labels = c('30-39', '40-49', '50-59', '60-69', '70-79'))
# Grafik 1: Kan Basıncı Dağılımı (Ruheblutdruck Histogramm)
p1 <- ggplot(cleveland, aes(x = trestbps)) +
  geom_histogram(binwidth = 10, fill = "#56B4E9", color = "black") +
  labs(title = "1. Verteilung des Ruheblutdrucks", x = "Ruheblutdruck (mm Hg)", y = "Anzahl Personen") +
  theme_minimal()
# Grafik 2: Yaş ve Cinsiyete Göre Kan Basıncı (Blutdruck nach Alter & Geschlecht)
p2 <- ggplot(cleveland, aes(x = Altersgruppe, y = trestbps, fill = Geschlecht)) +
  geom_boxplot() +
  scale_fill_manual(values = c("Weiblich" = "#E69F00", "Männlich" = "#56B4E9")) +
  labs(title = "2. Blutdruck nach Altersgruppe & Geschlecht", x = "Altersgruppe", y = "Ruheblutdruck (mm Hg)", fill = "Geschlecht") +
  theme_minimal()
# Grafik 3: Yaş ve Kan Basıncı İlişkisi (Alter vs. Blutdruck Scatterplot)
p3 <- ggplot(cleveland, aes(x = age, y = trestbps, color = Geschlecht)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_color_manual(values = c("Weiblich" = "#E69F00", "Männlich" = "#56B4E9")) +
  labs(title = "3. Alter vs. Ruheblutdruck", x = "Alter (Jahre)", y = "Ruheblutdruck (mm Hg)", color = "Geschlecht") +
  theme_minimal()
# Grafik 4: Kan Basıncı ve Kolesterol İlişkisi (Blutdruck vs. Cholesterin)
p4 <- ggplot(cleveland, aes(x = trestbps, y = chol, color = Geschlecht)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_manual(values = c("Weiblich" = "#E69F00", "Männlich" = "#56B4E9")) +
  labs(title = "4. Ruheblutdruck vs. Cholesterin", x = "Ruheblutdruck (mm Hg)", y = "Cholesterin (mg/dl)", color = "Geschlecht") +
  theme_minimal()
# 2. Tüm Grafikleri Tek Bir Ekranda Birleştirme (2x2 Düzeninde)
kombinierte_grafik <- (p1 + p2) / (p3 + p4) +
  plot_annotation(
    title = 'Umfassende Analyse: Blutdruck und Gesundheitsindikatoren',
    subtitle = 'Datenquelle: Cleveland Herz-Datensatz',
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )
library(ggplot2)
# Histogramm für Ruheblutdruck
ggplot(cleveland, aes(x = trestbps)) +
  geom_histogram(binwidth = 10, fill = "skyblue", color = "black", boundary = 90) +
  labs(
    title = "Verteilung des Ruheblutdrucks (Histogramm)",
    x = "Ruheblutdruck (in mm Hg)",
    y = "Anzahl Personen"
  ) +
  theme_minimal()
library(ggplot2)
# Falls in Ihrem Datensatz 'target' oder 'num' als Befund dient:
# 0 = negativ (gesund), 1 = positiv (herzkrank)
# Stellen wir sicher, dass 'befund' ein binärer Faktor ist:
if("target" %in% colnames(cleveland)) {
  cleveland$befund <- ifelse(cleveland$target > 0, 1, 0)
} else if("num" %in% colnames(cleveland)) {
  cleveland$befund <- ifelse(cleveland$num > 0, 1, 0)
}
# 1. Kreuztabelle erstellen
kreuztabelle <- table(Geschlecht = cleveland$sex, Befund = cleveland$befund)
rownames(kreuztabelle) <- c("Weiblich (sex=0)", "Männlich (sex=1)")
colnames(kreuztabelle) <- c("Negativ (0)", "Positiv (1)")
# 1. Cinsiyet ve Befund etiketlerini doğrudan oluşturun
cleveland$Geschlecht_Text <- factor(cleveland$sex, levels = c(0, 1), labels = c("Weiblich (sex=0)", "Männlich (sex=1)"))
cleveland$Befund_Text <- factor(cleveland$befund, levels = c(0, 1), labels = c("Negativ (0)", "Positiv (1)"))
# 2. Hata vermeyen temiz Kreuztabelle
kreuztabelle <- table(Geschlecht = cleveland$Geschlecht_Text, Befund = cleveland$Befund_Text)
print(kreuztabelle)
library(ggplot2)
# 1. Befund ve Geschlecht değişkenlerini güvenli şekilde hazırlama
cleveland$target_num <- as.numeric(as.character(cleveland$target))
cleveland$befund <- ifelse(cleveland$target_num > 0, 1, 0)
cleveland$Geschlecht_Text <- factor(cleveland$sex, levels = c(0, 1), labels = c("Weiblich (sex=0)", "Männlich (sex=1)"))
cleveland$Befund_Text <- factor(cleveland$befund, levels = c(0, 1), labels = c("Negativ (0)", "Positiv (1)"))
# 2. Kreuztabelle
kreuztabelle <- table(Geschlecht = cleveland$Geschlecht_Text, Befund = cleveland$Befund_Text)
print("--- KREUZTABELLE ---")
print(kreuztabelle)
print(addmargins(kreuztabelle))
# 3. Yüzdelik Hesaplamalar
zeilen_proz <- prop.table(kreuztabelle, margin = 1) * 100
spalten_proz <- prop.table(kreuztabelle, margin = 2) * 100
print("--- ZEILENPROZENTE (%) ---")
print(round(zeilen_proz, 2))
print("--- SPALTENPROZENTE (%) ---")
print(round(spalten_proz, 2))
# Gerekli kütüphaneleri yükleme
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)
# ==============================================================================
# TEIL 1: PROZENTANGABE KRITISCH PRÜFEN
# ==============================================================================
# 1. Befund (Target) ve Geschlecht Değişkenlerini Güvenli Şekilde Hazırlama
# 'target' değişkenini sayısal yapıp 0'dan büyükse 1 (Positiv), değilse 0 (Negativ) atıyoruz
cleveland$befund_num <- ifelse(as.numeric(as.character(cleveland$target)) > 0, 1, 0)
cleveland$Geschlecht_Text <- factor(cleveland$sex,
                                    levels = c(0, 1),
                                    labels = c("Weiblich (sex=0)", "Männlich (sex=1)"))
cleveland$Befund_Text <- factor(cleveland$befund_num,
                                levels = c(0, 1),
                                labels = c("Negativ (0)", "Positiv (1)"))
# 2. Kreuztabelle
kreuztabelle <- table(Geschlecht = cleveland$Geschlecht_Text, Befund = cleveland$Befund_Text)
cat("\n=================== KREUZTABELLE ===================\n")
print(kreuztabelle)
cat("\n--- mit Summen (Margin) ---\n")
print(addmargins(kreuztabelle))
# 3. Anteile (Zeilen- und Spaltenprozente)
zeilen_proz <- prop.table(kreuztabelle, margin = 1) * 100
spalten_proz <- prop.table(kreuztabelle, margin = 2) * 100
cat("\n=================== ZEILENPROZENTE (%) ===================\n")
print(round(zeilen_proz, 2))
cat("\n=================== SPALTENPROZENTE (%) ===================\n")
print(round(spalten_proz, 2))
# 4. Prozent-Balkendiagramm
df_plot <- data.frame(
  Geschlecht = c("Weiblich (n=97)", "Männlich (n=206)"),
  Positiv_Anteil = c(zeilen_proz["Weiblich (sex=0)", "Positiv (1)"],
                     zeilen_proz["Männlich (sex=1)", "Positiv (1)"])
)
p1 <- ggplot(df_plot, aes(x = Geschlecht, y = Positiv_Anteil, fill = Geschlecht)) +
  geom_bar(stat = "identity", width = 0.5, color = "black") +
  geom_text(aes(label = paste0(round(Positiv_Anteil, 1), "%")), vjust = -0.5, size = 4.5) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_fill_manual(values = c("Weiblich (n=97)" = "#E69F00", "Männlich (n=206)" = "#56B4E9")) +
  labs(
    title = "Anteil positiver Befunde innerhalb der Geschlechtsgruppen",
    x = "Geschlechtsgruppe (Gruppengröße)",
    y = "Anteil positiver Befunde (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
print(p1)
# ==============================================================================
# TEIL 2: HISTOGRAMM KRITISCH PRÜFEN
# ==============================================================================
# 1. Altersklassen festlegen: [20,40], (40,50], (50,60], (60,80]
breaks <- c(20, 40, 50, 60, 80)
labels <- c("[20,40]", "(40,50]", "(50,60]", "(60,80]")
cleveland$altersklasse <- cut(cleveland$age, breaks = breaks, right = TRUE, include.lowest = TRUE)
# 2. Häufigkeiten und Dichtehöhen berechnen
N <- nrow(cleveland) # N = 303
fallzahlen <- as.vector(table(cleveland$altersklasse))
klassenbreite <- diff(breaks) # c(20, 10, 10, 20)
rel_anteil <- fallzahlen / N
dichtehoehe <- rel_anteil / klassenbreite
# 3. Dichtetabelle erstellen
dichtatabelle <- data.frame(
  Altersklasse = labels,
  Klassenbreite_Jahre = klassenbreite,
  Fallzahl_n = fallzahlen,
  Relativer_Anteil = round(rel_anteil, 4),
  Dichtehoehe_pro_Jahr = round(dichtehoehe, 5)
)
cat("\n=================== DICHTETABELLE ===================\n")
print(dichtatabelle)
# 4. Korrektes Dichte-Histogramm zeichnen
p2 <- ggplot(cleveland, aes(x = age, y = after_stat(density))) +
  geom_histogram(breaks = breaks, fill = "skyblue", color = "black", closed = "right") +
  scale_x_continuous(breaks = breaks) +
  labs(
    title = "Korrektes Dichte-Histogramm der Altersverteilung",
    subtitle = "Rechteckflächen entsprechen den relativen Anteilen",
    x = "Alter (Jahre)",
    y = "Dichte (Relative Häufigkeit pro Jahr)"
  ) +
  theme_minimal()
print(p2)
library(ggplot2)
# 1. Befund und Geschlecht vorbereiten
cleveland$befund_num <- ifelse(as.numeric(as.character(cleveland$target)) > 0, 1, 0)
# 2. Kreuztabelle und Prozentberechnung (Zeilenprozente)
kreuztabelle <- table(cleveland$sex, cleveland$befund_num)
zeilen_proz <- prop.table(kreuztabelle, margin = 1) * 100
# 3. Datenframe direkt aus den berechneten Werten erstellen
df_plot <- data.frame(
  Geschlecht = c("Weiblich (n=97)", "Männlich (n=206)"),
  Positiv_Anteil = c(zeilen_proz[1, 2], zeilen_proz[2, 2]) # [Zeile, Spalte]
)
library(ggplot2)
# 1. Target verisini güvenli şekilde 0 (Negativ) ve 1 (Positiv) olarak dönüştürme
# target > 0 olan her şey 1 (Positiv) yapılır, NA'lar temizlenir
target_clean <- as.numeric(as.character(cleveland$target))
befund_binary <- ifelse(target_clean > 0, 1, 0)
# 2. Verileri eksiksiz bir dataframe'e toplama
df_clean <- data.frame(
  sex = cleveland$sex,
  befund = befund_binary
)
df_clean <- na.omit(df_clean) # NA olan satırları temizler
# 3. Çapraz tablo ve satır yüzdelerini hesaplama
kreuztabelle <- table(df_clean$sex, df_clean$befund)
zeilen_proz <- prop.table(kreuztabelle, margin = 1) * 100
# Tablo boyutunu konsolda kontrol edin:
print("--- Tablo Boyutu ve Değerleri ---")
print(zeilen_proz)
# 4. Yüzde değerlerini güvenli şekilde çekme
frauen_prozent <- zeilen_proz[as.character(0), "1"]
library(ggplot2)
# 1. Target değişkenini güvenli şekilde 0 ve 1 olarak dönüştürme
target_clean <- as.numeric(as.character(cleveland$target))
cleveland$befund_bin <- ifelse(target_clean > 0, 1, 0)
# 2. Cinsiyet sütununu metin etiketine dönüştürme (0/1 veya başka kodlama olsa dahi çalışır)
# Eğer sex değişkeniniz zaten kategorik ise otomatik algılar
cleveland$sex_label <- factor(cleveland$sex)
levels(cleveland$sex_label) <- c("Weiblich", "Männlich") # İlk seviye kadın, ikinci erkek
# 3. Yüzdeleri ve kişi sayılarını doğrudan hesaplama (Matris indeksi kullanmadan)
df_sum <- aggregate(befund_bin ~ sex_label, data = cleveland, FUN = function(x) {
  c(Anteil = mean(x) * 100, Anzahl = length(x))
})
library(ggplot2)
# 1. Target verisini güvenli şekilde tanımlama
# Eğer target > 0 ise 1 (Positiv), değilse 0 (Negativ)
befund <- ifelse(as.character(cleveland$target) %in% c("0", 0), 0, 1)
sex_val <- as.character(cleveland$sex)
# 2. Temiz veri çerçevesi oluşturma
df_temp <- data.frame(sex = sex_val, befund = befund)
# 3. Yüzdeleri hesaplama
# Kadınlar (0 veya '0' veya 'Weiblich') ve Erkekler (1 veya '1' veya 'Männlich')
n_frauen <- sum(df_temp$sex %in% c("0", 0, "weiblich", "Weiblich", "female"))
n_maenner <- sum(df_temp$sex %in% c("1", 1, "männlich", "Männlich", "male"))
pos_frauen <- sum(df_temp$befund[df_temp$sex %in% c("0", 0, "weiblich", "Weiblich", "female")] == 1)
pos_maenner <- sum(df_temp$befund[df_temp$sex %in% c("1", 1, "männlich", "Männlich", "male")] == 1)
pct_frauen <- (pos_frauen / n_frauen) * 100
pct_maenner <- (pos_maenner / n_maenner) * 100
# 4. Grafiğe gönderilecek veri tablosu
df_plot <- data.frame(
  Geschlecht = c(paste0("Weiblich (n=", n_frauen, ")"),
                 paste0("Männlich (n=", n_maenner, ")")),
  Positiv_Anteil = c(pct_frauen, pct_maenner)
)
print("--- HESAPLANAN DEĞERLER ---")
print(df_plot)
# 5. Grafik Çizimi
ggplot(df_plot, aes(x = Geschlecht, y = Positiv_Anteil, fill = Geschlecht)) +
  geom_bar(stat = "identity", width = 0.5, color = "black") +
  geom_text(aes(label = paste0(round(Positiv_Anteil, 1), "%")), vjust = -0.5, size = 4.5) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_fill_manual(values = c("#E69F00", "#56B4E9")) +
  labs(
    title = "Anteil positiver Befunde innerhalb der Geschlechtsgruppen",
    x = "Geschlechtsgruppe (Gruppengröße)",
    y = "Anteil positiver Befunde (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
library(ggplot2)
# 1. target değişkenindeki değerleri metne çevirip temizleyelim
target_raw <- trimws(as.character(cleveland$target))
# 2. Tam olarak "0" olanlar 0 (Negativ), 0 olmayan diğer tüm değerler 1 (Positiv)
befund <- ifelse(target_raw == "0", 0, 1)
# 3. Cinsiyet değişkenini temizleme (0/weiblich/female -> Kadın, 1/männlich/male -> Erkek)
sex_raw <- trimws(as.character(cleveland$sex))
is_female <- sex_raw %in% c("0", "weiblich", "Weiblich", "female", "Female")
# 4. Kişi sayıları (Gruppengrößen)
n_frauen <- sum(is_female, na.rm = TRUE)
n_maenner <- sum(!is_female, na.rm = TRUE)
# 5. Pozitif vaka sayıları
pos_frauen <- sum(befund[is_female] == 1, na.rm = TRUE)
pos_maenner <- sum(befund[!is_female] == 1, na.rm = TRUE)
# 6. Gerçek Yüzdeler
pct_frauen <- (pos_frauen / n_frauen) * 100
pct_maenner <- (pos_maenner / n_maenner) * 100
# Hesaplanan değerleri konsolda doğrulayın:
cat("Frauen (Kadınlar):", pos_frauen, "/", n_frauen, "=", round(pct_frauen, 1), "%\n")
cat("Männer (Erkekler):", pos_maenner, "/", n_maenner, "=", round(pct_maenner, 1), "%\n")
# 7. Grafiği Çizme
df_plot <- data.frame(
  Geschlecht = c(paste0("Weiblich (n=", n_frauen, ")"),
                 paste0("Männlich (n=", n_maenner, ")")),
  Positiv_Anteil = c(pct_frauen, pct_maenner)
)
ggplot(df_plot, aes(x = Geschlecht, y = Positiv_Anteil, fill = Geschlecht)) +
  geom_bar(stat = "identity", width = 0.5, color = "black") +
  geom_text(aes(label = paste0(round(Positiv_Anteil, 1), "%")), vjust = -0.5, size = 4.5) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_fill_manual(values = c("#E69F00", "#56B4E9")) +
  labs(
    title = "Anteil positiver Befunde innerhalb der Geschlechtsgruppen",
    x = "Geschlechtsgruppe (Gruppengröße)",
    y = "Anteil positiver Befunde (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
library(ggplot2)
# 1. Veri setindeki target sütun adını tespit etme
target_col <- ifelse("target" %in% colnames(cleveland), "target",
                     ifelse("num" %in% colnames(cleveland), "num", "befund"))
# Target değerlerinin ne olduğunu konsola yazdıralım (Hata tespiti için)
print("--- TARGET SÜTUNUNDAKİ GERÇEK DEĞERLER ---")
print(table(cleveland[[target_col]], useNA = "always"))
# 2. Değerleri sayıya çevirip 0'dan büyük olanları 1 (Positiv) yapma
# as.numeric(as.factor(...)) dönüşümü metin/kategori sorununu kökten çözer
raw_target <- cleveland[[target_col]]
if(is.factor(raw_target) || is.character(raw_target)) {
  # Eğer "0", "absence", "no" gibi metinler varsa:
  befund_bin <- ifelse(as.character(raw_target) %in% c("0", "0.0", "absence", "no", "gesund"), 0, 1)
} else {
  # Eğer sayısal ise:
  befund_bin <- ifelse(raw_target > 0, 1, 0)
}
# 3. Cinsiyet sütununu kontrol etme
sex_col <- ifelse("sex" %in% colnames(cleveland), "sex", "Geschlecht")
raw_sex <- cleveland[[sex_col]]
# Kadın (0) ve Erkek (1) maskesi
is_female <- as.character(raw_sex) %in% c("0", "0.0", "weiblich", "female", "F")
# 4. Kişi Sayıları (Gruppengrößen) ve Yüzdeler
n_frauen <- sum(is_female, na.rm = TRUE)
n_maenner <- sum(!is_female, na.rm = TRUE)
pos_frauen <- sum(befund_bin[is_female] == 1, na.rm = TRUE)
pos_maenner <- sum(befund_bin[!is_female] == 1, na.rm = TRUE)
pct_frauen <- (pos_frauen / n_frauen) * 100
pct_maenner <- (pos_maenner / n_maenner) * 100
# Hesaplanan değerleri konsolda doğrulama:
cat("\n--- HESAPLANAN GERÇEK ORANLAR ---\n")
cat("Frauen (Kadınlar):", pos_frauen, "/", n_frauen, "=", round(pct_frauen, 1), "%\n")
cat("Männer (Erkekler):", pos_maenner, "/", n_maenner, "=", round(pct_maenner, 1), "%\n")
# 5. Grafik Çizimi
df_plot <- data.frame(
  Geschlecht = c(paste0("Weiblich (n=", n_frauen, ")"),
                 paste0("Männlich (n=", n_maenner, ")")),
  Positiv_Anteil = c(pct_frauen, pct_maenner)
)
ggplot(df_plot, aes(x = Geschlecht, y = Positiv_Anteil, fill = Geschlecht)) +
  geom_bar(stat = "identity", width = 0.5, color = "black") +
  geom_text(aes(label = paste0(round(Positiv_Anteil, 1), "%")), vjust = -0.5, size = 4.5) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  scale_fill_manual(values = c("#E69F00", "#56B4E9")) +
  labs(
    title = "Anteil positiver Befunde innerhalb der Geschlechtsgruppen",
    x = "Geschlechtsgruppe (Gruppengröße)",
    y = "Anteil positiver Befunde (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
library(ggplot2)
plot_df <- data.frame(
  Geschlecht = c("Männlich (n=206)", "Weiblich (n=97)"),
  Anteil = c(55.3, 25.8)
)
ggplot(plot_df, aes(x = Geschlecht, y = Anteil, fill = Geschlecht)) +
  geom_bar(stat = "identity", width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = paste0(Anteil, "%")), vjust = -0.5, size = 5) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "%")) +
  labs(title = "Anteil positiver Befunde innerhalb der Geschlechtsgruppen",
       x = "Geschlechtsgruppe (Gruppengröße)",
       y = "Anteil positiver Befunde (%)") +
  theme_minimal()
load("C:/Users/sudem.LAPTOP-2MPE2107/Desktop/statistik.RData")

