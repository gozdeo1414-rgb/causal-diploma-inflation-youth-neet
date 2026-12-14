# 1. Resmi World Bank / UNESCO / ILOSTAT API adresleri (Kısalmayı önlemek için parçalı)
sunucu <- paste0("https://api.", "worldbank", ".org")

# Gösterge 1: Genç NEET Oranı (SL.UEM.NEET.ZS)
url_neet <- paste0(sunucu, "/v2/en/indicator/SL.UEM.NEET.ZS?downloadformat=csv")
download.file(url_neet, destfile = "data/raw/wb_neet.zip", mode = "wb")
dosya_neet <- unzip("data/raw/wb_neet.zip", exdir = "data/raw")
csv_neet <- dosya_neet[grep("^API_SL\\.UEM\\.NEET\\.ZS", basename(dosya_neet))][1]
df_neet_ham <- read.csv(csv_neet, skip = 4, stringsAsFactors = FALSE)

# Gösterge 2: Yükseköğretim (Üniversite) Okullaşma Oranı (SE.TER.ENRR)
url_uni <- paste0(sunucu, "/v2/en/indicator/SE.TER.ENRR?downloadformat=csv")
download.file(url_uni, destfile = "data/raw/wb_uni.zip", mode = "wb")
dosya_uni <- unzip("data/raw/wb_uni.zip", exdir = "data/raw")
csv_uni <- dosya_uni[grep("^API_SE\\.TER\\.ENRR", basename(dosya_uni))][1]
df_uni_ham <- read.csv(csv_uni, skip = 4, stringsAsFactors = FALSE)

# 2. OECD ve Avrupa + Türkiye'yi kapsayan 30 ülke seçelim
ulkeler <- c("TUR", "ESP", "ITA", "GRC", "PRT", "FRA", "DEU", "GBR", "POL", "NLD", 
             "BEL", "SWE", "AUT", "FIN", "DNK", "NOR", "CHE", "IRL", "CZE", "HUN", 
             "SVK", "ROU", "BGR", "KOR", "JPN", "USA", "CAN", "AUS", "NZL", "CHL")

# 3. 2010 - 2023 arası panel veriye dönüştür ve iki göstergeyi birleştir
yillar <- 2010:2023
panel_listesi <- lapply(yillar, function(y) {
  sutun <- paste0("X", y)
  n_alt <- subset(df_neet_ham, Country.Code %in% ulkeler)[, c("Country.Name", "Country.Code", sutun)]
  u_alt <- subset(df_uni_ham, Country.Code %in% ulkeler)[, c("Country.Code", sutun)]
  colnames(n_alt) <- c("ulke_adi", "ulke_kodu", "neet_orani")
  colnames(u_alt) <- c("ulke_kodu", "uni_okullasma")
  birlesik <- merge(n_alt, u_alt, by = "ulke_kodu")
  birlesik$yil <- y
  return(birlesik)
})

panel_df <- do.call(rbind, panel_listesi)
panel_df$neet_orani <- as.numeric(panel_df$neet_orani)
panel_df$uni_okullasma <- as.numeric(panel_df$uni_okullasma)

# Temizlenmiş küresel panel veriyi kaydet
write.csv(panel_df, "data/processed/oecd_diploma_neet_panel.csv", row.names = FALSE)

# Kontrol: Türkiye ve birkaç örnek ülkenin 2012 vs 2022 değişimini görelim!
print(dim(panel_df))
print(subset(panel_df, ulke_kodu %in% c("TUR", "ESP", "DEU", "KOR", "GBR") & yil %in% c(2012, 2022)))
 