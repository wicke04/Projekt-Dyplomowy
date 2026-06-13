library(readxl)
library(dplyr)
library(corrplot)
library(psych)
library(ggplot2)
library(gridExtra)
library(stats)
library(factoextra)
library(cluster)
library(openxlsx)
library(sf)

dane <- read_xlsx("dane/dane.xlsx", sheet = 1)
nazwa <- dane$wojewodztwo
dane <- dane %>% dplyr::select(2:16) %>% as.data.frame()
rownames(dane) <- nazwa
zmienne <- colnames(dane)

statystyki_opisowe <- describe(dane)
statystyki_opisowe <- statystyki_opisowe %>% dplyr::select(-vars, -n, -trimmed, -mad, -range, -se)
colnames(statystyki_opisowe) = c("średnia", "odch. stand.", "mediana", "min", "max", "wsp. skośności", "kurtoza")
write.xlsx(statystyki_opisowe, file = "statystyki_opisowe.xlsx")

g1 <- ggplot(dane, aes(x = "", y = x1)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x1") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g2 <- ggplot(dane, aes(x = "", y = x2)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x2") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g3 <- ggplot(dane, aes(x = "", y = x3)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x3") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g4 <- ggplot(dane, aes(x = "", y = x4)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x4") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g5 <- ggplot(dane, aes(x = "", y = x5)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x5") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g6 <- ggplot(dane, aes(x = "", y = x6)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x6") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g7 <- ggplot(dane, aes(x = "", y = x7)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x7") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g8 <- ggplot(dane, aes(x = "", y = x8)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x8") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g9 <- ggplot(dane, aes(x = "", y = x9)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x9") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g10 <- ggplot(dane, aes(x = "", y = x10)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x10") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g11 <- ggplot(dane, aes(x = "", y = x11)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x11") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g12 <- ggplot(dane, aes(x = "", y = x12)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x12") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g13 <- ggplot(dane, aes(x = "", y = x13)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x13") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g14 <- ggplot(dane, aes(x = "", y = x14)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x14") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
g15 <- ggplot(dane, aes(x = "", y = x15)) +
  geom_violin(fill = "azure3", alpha = 0.5) + 
  geom_boxplot(width = 0.1, fill = "azure4", outlier.colour = "black") + 
  labs(y = "", x = "", title = "x15") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

p <- arrangeGrob(
  g1,g2,g3,g4,g5,
  g6,g7,g8,g9,g10,
  g11,g12,g13,g14,g15,
  nrow = 5, ncol = 3
)
ggsave("wykresy.png", plot = p, width = 12, height = 20, dpi = 300)



macierz_korelacji <- cor(dane, method = "pearson")
macierz_korelacji <- round(macierz_korelacji, 2)
macierz_korelacji[lower.tri(macierz_korelacji, diag = TRUE)] <- NA
macierz_korelacji <- abs(macierz_korelacji)
col <- colorRampPalette(c("#2166AC", "#F7F7F7", "#B2182B"))(200)
pdf("korelacja.pdf", width = 10, height = 8)


dane2 <- dane %>% dplyr::select(-2, -3, -8, -10, -13, -15)

zmiennosci <- data.frame("x" = statystyki_opisowe$średnia, "s" = statystyki_opisowe$`odch. stand.`)
rownames(zmiennosci) <- colnames(dane2)
zmiennosci <- zmiennosci %>% mutate("V" = abs(s/x * 100))
zm <- zmiennosci %>% dplyr::select("V")
write.xlsx(zm, file = "zmiennosci.xlsx")


dane$x1 <- -1 * dane$x1
dane$x3 <- -1 * dane$x3
dane$x10 <- -1 * dane$x10
dane$x14 <- -1 * dane$x14
dane$x15 <- -1 * dane$x15
dane3 <- dane %>% dplyr::select(-1, -2, -4, -7, -10, -13)

#(-1, -2, -3, -4, -7, -8, -10, -13, -15)
#(-1, -2, -4, -7, -10, -13)

dane_standaryzowane <- as.data.frame(sapply(dane3, scale))
rownames(dane_standaryzowane) = nazwa
standaryzowane_sumy <- 1/9 * rowSums(dane_standaryzowane)
standaryzowane_sumy = (standaryzowane_sumy - min(standaryzowane_sumy)) / (max(standaryzowane_sumy) - min(standaryzowane_sumy))
wynik_porzadkowanie <- data.frame(standaryzowane_sumy)

dane_rang <- as.data.frame(sapply(dane3, rank))
rownames(dane_rang) = nazwa
suma_rang = 1/9 * rowSums(dane_rang)
suma_rang = (suma_rang - min(suma_rang)) / (max(suma_rang) - min(suma_rang))
wynik_porzadkowanie <- wynik_porzadkowanie %>% mutate(suma_rang)

cols <- c("x3", "x5", "x6", "x8", "x9", "x11", "x12", "x14", "x15")
dane_hellwig <- dane_standaryzowane
wzorzec_hellwig <- sapply(dane_hellwig, max)
d <- apply(dane_hellwig, 1, function(row) {sqrt(sum((row-wzorzec_hellwig)^2))})
d0 = mean(d) + 2*sd(d)
hellwig = 1 - (d/d0)
hellwig = (hellwig - min(hellwig)) / (max(hellwig) - min(hellwig))
wynik_porzadkowanie <- wynik_porzadkowanie %>% mutate(hellwig)

dane_topsis <- as.data.frame(dane3)
rownames(dane_topsis) = nazwa
dane_topsis <- lapply(dane_topsis, function(x) x / sqrt(sum(x^2)))
wzorzec <- sapply(dane_topsis, max)
antywzorzec <- sapply(dane_topsis, min)
dane_topsis <- as.data.frame(dane_topsis)
d_plus <- apply(dane_topsis, 1, function(row) {sqrt(sum((row - wzorzec)^2))})
d_minus <- apply(dane_topsis, 1, function(row) {sqrt(sum((row - antywzorzec)^2))})
topsis = d_minus/(d_minus + d_plus)
topsis = (topsis - min(topsis)) / (max(topsis) - min(topsis))
wynik_porzadkowanie <- wynik_porzadkowanie %>% mutate(topsis)

colnames(wynik_porzadkowanie) = c("MSS", "MSR", "Hellwig", "TOPSIS")
wynik_porzadkowanie <- wynik_porzadkowanie %>% mutate("Srednia" = rowMeans(wynik_porzadkowanie)) %>% arrange(Srednia)
write.xlsx(wynik_porzadkowanie, file = "wynik_porzadkowanie.xlsx", rowNames = TRUE)

p <- fviz_nbclust(dane3, pam, method = "silhouette")
ggsave("fviz_nbclust.png", plot = p)
analiza_skupien <- data.frame(nazwa, "kmedoid" = pam(dane3, 3)$clustering)
rownames(analiza_skupien) = nazwa

pam_model <- pam(dane3, 3)
grupy <- data.frame(
  wojewodztwo = tolower(rownames(dane3)),
  grupa = pam_model$clustering
)
woj <- st_read("wojewodztwa.geojson", quiet = TRUE)
mapa <- woj %>%
  left_join(grupy, by = c("nazwa" = "wojewodztwo"))
ggplot(mapa) +
  geom_sf(aes(fill = factor(grupa)), color = "white", linewidth = 0.3) +
  scale_fill_manual(
    values = c(
      "1" = "#E41A1C",
      "2" = "#377EB8",
      "3" = "#4DAF4A"
    ),
    name = "Klasa k-medoids"
  ) +
  theme_void()

fviz_cluster(pam(dane3, 2), data = dane3,
             palette = c("#E41A1C", "#377EB8", "#4DAF4A", "yellow", "orange", "pink"),
             ellipse.type = "convex",   # obrys klastra
             repel = TRUE,
             ggtheme = theme_minimal(),
             main = "Klastry k-medoidów (PAM)")

sciezka_geojson <- "wojewodztwa.geojson"
rownames_dane3 <- rownames(dane3)

palette_2  <- c("#E41A1C", "#377EB8")
palette_3  <- c("#E41A1C", "#377EB8", "#4DAF4A")
palette_4  <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3")
palette_5  <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")
palette_6  <- c("#E41A1C", "#377EB8", "#FFFF33", "#984EA3", "#4DAF4A", "#FF7F00")

list_of_palettes <- list()
list_of_palettes[[2]] <- palette_2
list_of_palettes[[3]] <- palette_3
list_of_palettes[[4]] <- palette_4
list_of_palettes[[5]] <- palette_5
list_of_palettes[[6]] <- palette_6

k_values <- c(2, 3, 4, 5, 6)

for (k in k_values) {
  
  pam_model <- pam(dane3, k)
  
  grupy <- data.frame(
    wojewodztwo = tolower(rownames_dane3),
    grupa = pam_model$clustering
  )
  
  woj <- st_read(sciezka_geojson, quiet = TRUE)
  
  mapa <- woj %>%
    left_join(grupy, by = c("nazwa" = "wojewodztwo"))
  
  n_na <- sum(is.na(mapa$grupa))
  
  pal <- list_of_palettes[[k]]
  
  p_mapa <- ggplot(mapa) +
    geom_sf(aes(fill = factor(grupa)), color = "white", linewidth = 0.3) +
    scale_fill_manual(
      values = pal,
      name = "Klasa k-medoids",
      breaks = as.character(1:k),
      labels = as.character(1:k)
    ) +
    theme_void() +
    theme(
      legend.position = "right",
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.title = element_text(size = 11),
      legend.text = element_text(size = 10)
    )
  
  p_cluster <- fviz_cluster(
    pam_model,
    data = dane3,
    palette = pal,
    ellipse.type = "convex",
    repel = TRUE,
    ggtheme = theme_minimal(),
  ) +
    labs(
    ) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.title = element_text(size = 11),
      legend.text = element_text(size = 10)
    )
  
  nazwa_pliku_mapa <- paste0("mapa_kmedoids_k", k, ".png")
  ggsave(
    nazwa_pliku_mapa,
    plot = p_mapa,
    width = 10,
    height = 8,
    units = "in",
    dpi = 300
  )
  
  nazwa_pliku_cluster <- paste0("klastry_kmedoids_k", k, ".png")
  ggsave(
    nazwa_pliku_cluster,
    plot = p_cluster,
    width = 9,
    height = 7,
    units = "in",
    dpi = 300
  )
}
