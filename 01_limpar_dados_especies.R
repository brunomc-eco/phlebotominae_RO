# Explorar dados de espécies e limpar coordenadas
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(CoordinateCleaner)
library(leaflet)
library(dplyr)
library(stringr)

# Carregar planilha de dados de flebotomineos
occs <- read.csv("./data/Phlebotominae_RO_davisi.csv", sep=";")

# Ver nomes de colunas (variáveis) e primeiros valores
glimpse(occs)

# Quais espécies estão disponíveis nesta tabela?
unique(occs$scientificName)

# Remover espaços digitados depois/antes dos nomes de espécies
occs <- occs %>% 
  mutate(scientificName = str_trim(scientificName))

# Número total de registros (linhas na tabela) antes da limpeza
n_occs1 <- nrow(occs)
n_occs1

# Número de registros sem coordenadas
nrow(occs[is.na(occs$decimalLatitude) & is.na(occs$decimalLongitude), ])

# Remover registros sem coordenadas (NA)
n_occs2 <- occs %>% 
  filter(!is.na(decimalLatitude)|!is.na(decimalLongitude)) %>% 
  nrow()
n_occs2

# Visualizar pontos em um mapa simples - antes da limpeza
# (AVISO: se o número de registros for muito alto, o programa pode travar)
leaflet(data = occs) %>% 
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
occs_clean <- clean_coordinates(occs,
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
n_occs3 <- nrow(occs_clean)
n_occs3

# Números de registros antes/depois da limpeza
df <- data.frame(type = c("original", 
                          "com coordenadas", 
                          "após limpeza"), 
                 n_occs = c(n_occs1, n_occs2, n_occs3))

barplot(height=df$n_occs, 
        names=df$type, 
        ylab="número total de registros",
        ylim=c(0,(max(df$n_occs)+0.1*max(df$n_occs))))


# Visualizar pontos em um mapa simples - após limpeza
# (AVISO: se o número de registros for muito alto, o programa pode travar)
leaflet(data = occs_clean) %>% 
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

write.csv(occs_clean, file = "./data/mod/01_species_cleaned.csv")
