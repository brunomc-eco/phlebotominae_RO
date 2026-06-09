# Pré-processamento de dados para modelagem de nicho ecologico
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(raster)
library(dismo)
library(readr)
library(dplyr)

# MNE1 (distribuição completa da espécie) ---------------------------------

# Carregar dados das espécies para MNE1
spdata1 <- read_csv("./data/mod/03_gbif_cleaned.csv")

# Definir extensão da área para rodar o MNE1
lon_min = min(spdata1$decimalLongitude) - 1
lon_max = max(spdata1$decimalLongitude) + 1
lat_min = min(spdata1$decimalLatitude) - 1
lat_max = max(spdata1$decimalLatitude) + 1
mne1_ext <- extent(lon_min, lon_max, lat_min, lat_max)

# Definir local e nomes dos arquivos das variaveis para MNE1
wc_files <- c(
  "./data/var/wc2.1_10m_bio_1.tif",
  "./data/var/wc2.1_10m_bio_4.tif",
  "./data/var/wc2.1_10m_bio_12.tif",
  "./data/var/wc2.1_10m_bio_15.tif"
  )

# Carregar variaveis para MNE1
wc <- stack(wc_files)
wc

# Cortar e padronizar resolução das variáveis do MNE1
mne1_vars <- crop(wc, mne1_ext)

# Verificar se as variáveis parecem ok
plot(mne1_vars)

# Salvar variáveis padronizadas para MNE1
if (!dir.exists("./data/var/mod")) {
  dir.create("./data/var/mod")
}
writeRaster(mne1_vars, "./data/var/mod/04_mne1_vars.grd", format = "raster", overwrite=TRUE)

# Dividir dados em treino (70%) e teste (30%)
set.seed(123)

# Criar ID para os dados de entrada
spdata1 <- spdata1 %>%
  mutate(id = 1:nrow(spdata1))

# Amostrar aleatoriamente pontos para treino (70%)
train_df1 <- spdata1 %>%
  slice_sample(prop = 0.7)

# Selecionar os pontos restantes para teste (30%)
test_df1 <- spdata1 %>%
  anti_join(train_df1, by = "id")

# Manter somente lon/lat para modelos
train_pres1 <- train_df1 %>% 
  mutate(lon = decimalLongitude,
         lat = decimalLatitude) %>% 
  select(lon, lat) %>%
  as.data.frame()

test_pres1 <- test_df1 %>% 
  mutate(lon = decimalLongitude,
         lat = decimalLatitude) %>% 
  select(lon, lat) %>% 
  as.data.frame()

# Amostrar pontos de background
nbg = 1000 # número de pontos
bg_points1 <- randomPoints(mne1_vars, nbg, 
                          p = data.frame(spdata1[ , c("decimalLongitude", "decimalLatitude")]),
                          excludep = TRUE) %>% 
  as.data.frame()

# Verificar se pontos parecem ok
plot(mne1_vars[[1]], main = "MNE1 - pontos")
points(spdata1$decimalLongitude, 
       spdata1$decimalLatitude,
       pch = 20, cex = 1, col = "black") # presenças em preto
points(bg_points1[ ,1], 
       bg_points1[ ,2],
       pch = 20, cex = 1, col = "red") # background em vermelho

# Salvar arquivos padronizados
if (!dir.exists("./data/mod")) {
  dir.create("./data/mod")
}
write_csv(train_pres1, "./data/mod/04_train_pres1.csv")
write_csv(test_pres1, "./data/mod/04_test_pres1.csv")
write_csv(bg_points1, "./data/mod/04_bg_points1.csv")


# MNE2 (menor extensão) ---------------------------------------------------

# Carregar dados das espécies para MNE2
spdata2 <- read_csv("./data/mod/01_species_cleaned.csv")

# Definir extensão da área para rodar o MNE2
lon_min = min(spdata2$decimalLongitude) - 0.5
lon_max = max(spdata2$decimalLongitude) + 0.5
lat_min = min(spdata2$decimalLatitude) - 0.5
lat_max = max(spdata2$decimalLatitude) + 0.5
mne2_ext <- extent(lon_min, lon_max, lat_min, lat_max)

# Definir local e nomes dos arquivos das variaveis para MNE2
amb_files <- c(
  "./data/var/altitude_br.asc",
  "./data/var/declividade_br.asc",
  "./data/var/exposicao_br.asc",
  "./data/var/sa2001tree_br.asc"
)

# Carregar variaveis para MNE2
amb <- stack(amb_files)
amb

# Cortar e padronizar resolução das variáveis do MNE2
mne2_vars <- crop(amb, mne2_ext)

# Verificar se as variáveis parecem ok
plot(mne2_vars)

# Salvar variáveis padronizadas para MNE2
writeRaster(mne2_vars, "./data/var/mod/04_mne2_vars.grd", format = "raster", overwrite=TRUE)


# Dividir dados em treino (70%) e teste (30%)

# Criar ID para os dados de entrada
spdata2 <- spdata2 %>%
  mutate(id = 1:nrow(spdata2))

# Amostrar aleatoriamente pontos para treino (70%)
train_df2 <- spdata2 %>%
  slice_sample(prop = 0.7)

# Selecionar os pontos restantes para teste (30%)
test_df2 <- spdata2 %>%
  anti_join(train_df2, by = "id")

# Manter somente lon/lat para modelos
train_pres2 <- train_df2 %>% 
  mutate(lon = decimalLongitude,
         lat = decimalLatitude) %>% 
  select(lon, lat) %>%
  as.data.frame()

test_pres2 <- test_df2 %>% 
  mutate(lon = decimalLongitude,
         lat = decimalLatitude) %>% 
  select(lon, lat) %>% 
  as.data.frame()

# Amostrar pontos de background
nbg = 1000 # número de pontos
bg_points2 <- randomPoints(mne2_vars, nbg, 
                           p = data.frame(spdata2[ , c("decimalLongitude", "decimalLatitude")]),
                           excludep = TRUE) %>% 
  as.data.frame()

# Verificar se pontos parecem ok
plot(mne2_vars[[1]], main = "MNE2 - pontos")
points(spdata2$decimalLongitude, 
       spdata2$decimalLatitude,
       pch = 20, cex = 1, col = "black") # presenças em preto
points(bg_points2[ ,1], 
       bg_points2[ ,2],
       pch = 20, cex = 1, col = "red") # background em vermelho

# Salvar arquivos padronizados
write_csv(train_pres2, "./data/mod/04_train_pres2.csv")
write_csv(test_pres2, "./data/mod/04_test_pres2.csv")
write_csv(bg_points2, "./data/mod/04_bg_points2.csv")

