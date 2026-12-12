# İngilizce format
Sys.setlocale("LC_TIME", "C")

# 1. Veriyi Oku ve Eksik Gözlemleri Temizle
df <- read.csv("data/processed/oecd_diploma_neet_panel.csv", stringsAsFactors = FALSE)
df_temiz <- subset(df, !is.na(neet_orani) & !is.na(uni_okullasma))

# 2. İKİ YÖNLÜ SABİT ETKİLİ PANEL REGRESYON (Ülke ve Yıl Sabit Etkili)
# Soru: Bir ülke kendi içinde üniversite okullaşma oranını 1 puan artırdığında NEET oranı kaç puan değişiyor?
twfe_model <- lm(neet_orani ~ uni_okullasma + factor(ulke_kodu) + factor(yil), data = df_temiz)
print("--- İKİ YÖNLÜ SABİT ETKİLİ PANEL REGRESYON SONUCU (uni_okullasma katsayısı) ---")
print(summary(twfe_model)$coefficients["uni_okullasma", ])

# 3. SÜREKLİ MÜDAHALE FARKLARIN FARKI (Continuous Treatment DiD: 2012-2016 vs 2018-2023)
# 2012-2016 arası üniversite okullaşması en hızlı patlayan ülkeler ("Diploma Enflasyonu Grubu") vs diğerleri
ozet_2012 <- aggregate(uni_okullasma ~ ulke_kodu, data = subset(df_temiz, yil %in% 2012:2014), FUN = mean)
ozet_2021 <- aggregate(uni_okullasma ~ ulke_kodu, data = subset(df_temiz, yil %in% 2020:2022), FUN = mean)
degisim <- merge(ozet_2012, ozet_2021, by = "ulke_kodu", suffixes = c("_erken", "_gec"))
degisim$uni_artisi <- degisim$uni_okullasma_gec - degisim$uni_okullasma_erken

# Medyanın üzerinde üniversiteleşme sıçraması yaşayan ülkeler = Yüksek Doz (1), Diğerleri = Düşük Doz (0)
esik <- median(degisim$uni_artisi, na.rm = TRUE)
degisim$yuksek_enflasyon_grubu <- ifelse(degisim$uni_artisi > esik, 1, 0)

df_did <- merge(df_temiz, degisim[, c("ulke_kodu", "yuksek_enflasyon_grubu", "uni_artisi")], by = "ulke_kodu")
df_did$sonrasi <- ifelse(df_did$yil >= 2018, 1, 0)
df_did$did_terimi <- df_did$yuksek_enflasyon_grubu * df_did$sonrasi

did_model <- lm(neet_orani ~ did_terimi + factor(ulke_kodu) + factor(yil), data = df_did)
print("--- DİPLOMA ENFLASYONU DiD SONUCU (Yüksek Üniversiteleşme Artışı vs. Düşük) ---")
print(summary(did_model)$coefficients["did_terimi", ])

# 4. GRAFİK 1: ÜLKE BAZLI DEĞİŞİM SAÇILIM GRAFİĞİ (2012 vs 2022: Üniversiteleşme Artışı vs NEET Değişimi)
neet_2012 <- aggregate(neet_orani ~ ulke_kodu, data = subset(df_temiz, yil %in% 2012:2014), FUN = mean)
neet_2021 <- aggregate(neet_orani ~ ulke_kodu, data = subset(df_temiz, yil %in% 2020:2022), FUN = mean)
neet_deg <- merge(neet_2012, neet_2021, by = "ulke_kodu", suffixes = c("_erken", "_gec"))
neet_deg$neet_degisimi <- neet_deg$neet_orani_gec - neet_deg$neet_orani_erken

uzun_donem <- merge(degisim, neet_deg, by = "ulke_kodu")

png("visuals/01_diploma_inflation_scatter.png", width = 1350, height = 800, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.8, 5.5, 2.5), family = "sans")

plot(uzun_donem$uni_artisi, uzun_donem$neet_degisimi, type = "n",
     xlim = c(min(uzun_donem$uni_artisi) - 5, max(uzun_donem$uni_artisi) + 8),
     ylim = c(min(uzun_donem$neet_degisimi) - 2, max(uzun_donem$neet_degisimi) + 3),
     axes = FALSE, xlab = "", ylab = "")

abline(h = seq(-12, 6, by = 2), col = "#E6DFD9", lwd = 1)
abline(v = seq(-10, 60, by = 10), col = "#E6DFD9", lwd = 1)
abline(h = 0, col = "#333333", lty = 2, lwd = 1.2)
abline(v = 0, col = "#333333", lty = 2, lwd = 1.2)

# Regresyon eğilim çizgisi
abline(lm(neet_degisimi ~ uni_artisi, data = uzun_donem), col = "#D33F49", lwd = 2.5, lty = 1)

# Noktalar ve ülke kodları (Türkiye'yi özel vurgula)
renkler <- ifelse(uzun_donem$ulke_kodu == "TUR", "#D33F49", "#264653")
boyut <- ifelse(uzun_donem$ulke_kodu == "TUR", 1.6, 1.1)
points(uzun_donem$uni_artisi, uzun_donem$neet_degisimi, pch = 19, col = renkler, cex = boyut)
text(uzun_donem$uni_artisi, uzun_donem$neet_degisimi, labels = uzun_donem$ulke_kodu, pos = 3, cex = 0.8, col = renkler, font = ifelse(uzun_donem$ulke_kodu == "TUR", 2, 1))

axis(1, col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Change in Tertiary Enrollment Rate (Percentage Points, ~2013 to ~2021)", side = 1, line = 2.8, col = "#333333", cex = 0.95)
mtext("Change in Youth NEET Rate (Percentage Points)", side = 2, line = 3.2, col = "#333333", cex = 0.95)

mtext("Does Rapid University Expansion Reduce Youth Inactivity? Evidence Across OECD", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Long-run shift in gross tertiary enrollment vs. youth NEET rates (Turkiye highlighted in red)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: World Bank / UNESCO / ILOSTAT (2010–2023) | Red line shows OLS cross-country slope.", side = 1, line = 4.0, adj = 0, cex = 0.78, col = "#666666")
dev.off()

# 5. GRAFİK 2: YÜKSEK ÜNİVERSİTELEŞME ARTIŞI GRUBU VS DÜŞÜK GRUP ZAMAN SERİSİ (DiD)
grup_ort <- aggregate(neet_orani ~ yil + yuksek_enflasyon_grubu, data = df_did, FUN = mean)
yuksek <- subset(grup_ort, yuksek_enflasyon_grubu == 1)
dusuk <- subset(grup_ort, yuksek_enflasyon_grubu == 0)

png("visuals/02_diploma_did_trends.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

plot(yuksek$yil, yuksek$neet_orani, type = "n", ylim = c(8, 18), xlim = c(2010, 2023.3), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(8, 18, by = 2), col = "#E6DFD9", lwd = 1)
rect(2017.5, 8, 2023.3, 18, col = rgb(0.85, 0.2, 0.2, 0.05), border = NA)

lines(dusuk$yil, dusuk$neet_orani, col = "#4A6FE3", lwd = 2.8, lty = 2)
points(dusuk$yil, dusuk$neet_orani, col = "#4A6FE3", pch = 17, cex = 0.9)

lines(yuksek$yil, yuksek$neet_orani, col = "#D33F49", lwd = 3.5, lty = 1)
points(yuksek$yil, yuksek$neet_orani, col = "#D33F49", pch = 16, cex = 0.95)

axis(1, at = 2010:2023, col = "#8C827A", col.axis = "#333333", cex.axis = 0.9)
axis(2, at = seq(8, 18, by = 2), las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Average Youth NEET Rate (%)", side = 2, line = 3, col = "#333333", cex = 0.95)

abline(v = 2017.5, col = "#B22222", lty = 3, lwd = 2)
text(2017.7, 17, labels = "Post-Expansion Period\n(2018–2023)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

mtext("Youth NEET Trajectories: Rapid University-Expansion Countries vs. Peers", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.22, col = "#1A1A1A")
mtext("Comparing countries above vs. below median tertiary enrollment growth (2010–2023)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: World Bank / ILOSTAT & UNESCO panel data | Two-Way Fixed Effects DiD specification.", side = 1, line = 3.6, adj = 0, cex = 0.78, col = "#666666")

legend("bottomleft", legend = c("Rapid Tertiary Expansion Group (High Dose)", "Moderate Tertiary Expansion Group (Low Dose)"),
       col = c("#D33F49", "#4A6FE3"), lty = c(1, 2), lwd = c(3.5, 2.8), pch = c(16, 17), bty = "n", cex = 0.92)
dev.off()

# 6. GRAFİK 3: SON DÖNEM KARŞILAŞTIRMASI (2022 - Üniversite Okullaşma vs Genç NEET Sıralaması)
son_yil <- subset(df_temiz, yil == 2022)
son_yil <- son_yil[order(son_yil$neet_orani), ]

png("visuals/03_oecd_neet_ranking_2022.png", width = 1350, height = 850, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 8.5, 5.5, 2.5), family = "sans")

bar_renk <- ifelse(son_yil$ulke_kodu == "TUR", "#D33F49", ifelse(son_yil$uni_okullasma > 90, "#E07A5F", "#4A6FE3"))
bp <- barplot(son_yil$neet_orani, names.arg = son_yil$ulke_adi, horiz = TRUE, las = 1,
              col = bar_renk, border = NA, xlim = c(0, 28), axes = FALSE, cex.names = 0.82)

abline(v = seq(0, 25, by = 5), col = "#E6DFD9", lwd = 1)
axis(1, at = seq(0, 25, by = 5), col = "#8C827A", cex.axis = 0.9)
mtext("Youth NEET Rate in 2022 (% of 15–24 Population)", side = 1, line = 2.8, col = "#333333", cex = 0.95)
text(son_yil$neet_orani + 0.4, bp, labels = paste0(round(son_yil$neet_orani, 1), "% (Uni: ", round(son_yil$uni_okullasma, 0), "%)"), adj = 0, cex = 0.72, col = "#333333")

mtext("High University Enrollment Does Not Guarantee Low Youth Inactivity", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.25, col = "#1A1A1A")
mtext("2022 Youth NEET rates across OECD & European economies (with gross tertiary enrollment in parentheses)", side = 3, line = 2.1, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: World Bank / ILOSTAT & UNESCO (2022) | Red: Turkiye | Coral: Countries with >90% tertiary enrollment.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

print("4. Proje analiz ve 3 editoryel grafik basariyla olusturuldu!")
 