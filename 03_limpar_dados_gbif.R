# Limpar dados do GBIF
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(readr)
library(dplyr)
library(CoordinateCleaner)
library(leaflet)

# Carregar dados baixados do gbif
gbif_occs <- read_csv("./data/02_gbif_occs.csv")

# Número total de registros (linhas na tabela) antes da limpeza
n_occs1 <- nrow(gbif_occs)
n_occs1

# Número de registros sem coordenadas
nrow(gbif_occs[is.na(gbif_occs$decimalLatitude) & is.na(gbif_occs$decimalLongitude), ])

# Remover registros sem coordenadas (NA)
n_occs2 <- gbif_occs %>% 
  filter(!is.na(decimalLatitude)|!is.na(decimalLongitude)) %>% 
  nrow()
n_occs2

# Visualizar pontos em um mapa simples - antes da limpeza
# (AVISO: se o número de registros for muito alto, o programa pode travar)
leaflet(data = gbif_occs) %>% 
  addTiles() %>%
  addCircleMarkers(
    lng = ~decimalLongitude,
    lat = ~decimalLatitude,
    radius = 5,
    color = "black",
    stroke = FALSE,
    fillOpacity = 0.5
  )

# Limpeza básica dos registros com coordenadas
# (remove linhas com problemas de acordo com os testes especificados abaixo)
gbif_occs_clean <- clean_coordinates(gbif_occs,
                                     species = "scientificName", # coluna com nomes de espécies
                                     lon = "decimalLongitude", # coluna com longitudes
                                     lat = "decimalLatitude", # coluna com latitudas
                                     tests = c(
                                       "zeros", # lat/lon com valor zero
                                       "equal", # lat/lon iguais
                                       "centroids", # centroides de países
                                       "gbif", # localização da sede do GBIF
                                       "institutions", # localização de instituições de pesquisa e museus
                                       "duplicates" # lat/lon/species com valores duplicados (mesmo registro)
                                     ),
                                     value = "clean") # tipo de dado de saída - ver detalhes em help(clean_coordinates)

# Número de registros após limpeza
n_occs3 <- nrow(gbif_occs_clean)
n_occs3

# Ajustar registros à escala temporal das variáveis do WorldClim (1970-2000)
gbif_occs_final <- gbif_occs_clean %>%
  filter(between(year, 1970, 2000))

# Número de registros final
n_occs4 <- nrow(gbif_occs_final)
n_occs4

# Números de registros antes/depois da limpeza
df <- data.frame(type = c("original", 
                          "com coordenadas", 
                          "após limpeza",
                          "ajuste WordClim"), 
                 n_occs = c(n_occs1, n_occs2, n_occs3, n_occs4))

barplot(height=df$n_occs, 
        names=df$type, 
        ylab="número total de registros",
        ylim=c(0,(max(df$n_occs)+0.1*max(df$n_occs))))

# Visualizar pontos em um mapa simples - após a limpeza
# (AVISO: se o número de registros for muito alto, o programa pode travar)
leaflet(data = gbif_occs_final) %>% 
  addTiles() %>%
  addCircleMarkers(
    lng = ~decimalLongitude,
    lat = ~decimalLatitude,
    radius = 5,
    color = "black",
    stroke = FALSE,
    fillOpacity = 0.5
  )

# Salvar arquivo final com dados limpos
if (!dir.exists("./data/mod")) {
  dir.create("./data/mod")
}

write.csv(gbif_occs_final, file = "./data/mod/03_gbif_cleaned.csv")
