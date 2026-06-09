# Baixar dados do GBIF
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(rgbif)
library(readr)
library(dplyr)

# Carregar dados originais limpos
occs_clean <- read_csv("./data/mod/01_species_cleaned.csv")

# Verificar nomes das espécies na base de dados
spnames <- unique(occs_clean$scientificName)

# Inserir aqui suas credenciais do GBIF (registrar em https://www.gbif.org/)
user <- "XXXXX"
pwd <- "XXXXX"
email <- "XXXXX"

# Encontrar os códigos do GBIF para os nomes das espécies
gbif_taxon_keys <- 
  name_backbone_checklist(spnames)  %>% # buscar códigos no GBIF
  filter(!matchType == "NONE") %>% # manter apenas códigos associados corretamente
  pull(usageKey) # extrair códigos (taxonkeys)

# Baixar registros do GBIF
gbif_download <- occ_download(
  pred_default(), # filtros padrão do GBIF
  pred_in("taxonKey", gbif_taxon_keys),
  format = "SIMPLE_CSV",
  user=user,pwd=pwd,email=email
)
# Acompanhar status do download (pode levar um tempo)
occ_download_wait(gbif_download)

# Carregar dados baixados
gbif_occs <- gbif_download %>%
  occ_download_get(path = "./data") %>%
  occ_download_import(path = "./data")

# Salvar dados originais do gbif
write_csv(gbif_occs, file = "./data/02_gbif_occs.csv")
