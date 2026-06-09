# Rodar MNE2 - menor extensão, maior resolução
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(raster)
library(dismo)
library(readr)
library(dplyr)

# Carregar dados de entrada para MNE2
train_pres2 <- read.csv("./data/mod/04_train_pres2.csv")
test_pres2 <- read.csv("./data/mod/04_test_pres2.csv")
bg_points2 <- read.csv("./data/mod/04_bg_points2.csv")

mne2_vars <- stack("./data/var/mod/04_mne2_vars.grd")
mne1_out <- raster("./output/05_mne1_output.grd")

# Ajustar resolução da saída do MNE1
mne1_var <- resample(mne1_out, mne2_vars, 
                     method = "bilinear")
# Renomear camada
names(mne1_var) <- "clim_suit"

# Adicionar saída do MNE1 às variáveis do MNE2
mne2_vars <- stack(mne2_vars, mne1_var)

# Verificar se variáveis parecem ok
plot(mne2_vars)

# IMPORTANTE! Caso haja variáveis categóricas, incluir seus nomes aqui
#cat_vars <- c("mapbiomas1", "mapbiomas2")
cat_vars = NULL

# Rodar e avaliar modelos -------------------------------------------------

# número de réplicas para rodar em modo bootstrap
n_rep <- 100

mx_results <- tibble(
  model_name = character(),
  model_run = character(),
  n_train_presences = integer(),
  n_test_presences = integer(),
  n_background = integer(),
  AUC = double(),
  cor = double(),
  spec_sens_thres = double()
)

pb <- txtProgressBar(min = 0, max = n_rep, style = 3)
for(i in 1:n_rep){
  
  mod_id <- paste0("MNE2_", i)
  
  # amostrar/bootstrap pontos de treino
  boot_indices <- sample(1:nrow(train_pres2), replace = TRUE)
  boot_df <- train_pres2[boot_indices, ]
  
  # rodar modelo
  mx <- maxent(x = mne2_vars,
               factors = cat_vars,
               p = boot_df,
               a = bg_points2)
  
  # avaliar modelo
  evmx <- evaluate(p = test_pres2,
                   a = bg_points2,
                   model = mx, 
                   x = mne2_vars)
  
  # guardar resultados
  mx_results <- mx_results %>% 
    add_row(
      model_name = mod_id,
      model_run = as.character(Sys.time()),
      n_train_presences = nrow(boot_df),
      n_test_presences = length(evmx@presence),
      n_background = nrow(bg_points2),
      AUC = evmx@auc,
      cor = evmx@cor,
      spec_sens_thres = threshold(evmx, "spec_sens")  
    )
  
  # salvar modelo temporariamente
  if (!dir.exists("./output/temp")) {
    dir.create("./output/temp")
  }
  saveRDS(mx, file = paste0("./output/temp/", mod_id, ".rds"))
  
  setTxtProgressBar(pb, i)
  
}


# Ver e salvar tabela com resultados das réplicas
View(mx_results)
write_csv(mx_results, "./output/06_mne2_results.csv")

# selecionar réplica com maior AUC
best_mod_name <- mx_results %>% 
  arrange(desc(AUC)) %>% 
  slice_head(n = 1) %>% 
  pull(model_name)

# Carregar melhor modelo
best_mod <- readRDS(paste0("./output/temp/", best_mod_name, ".rds"))

# Verificar contribuição das variáveis
plot(best_mod)

# Verificar curvas de resposta das variáveis
response(best_mod)

# Plotar curva ROC
evmx <- evaluate(p = test_pres2,
                 a = bg_points2,
                 model = best_mod, 
                 x = mne2_vars)
plot(evmx, "ROC")

# Projetar no espaço geográfico
out_mx <- predict(mne2_vars, best_mod, progress='text')

# Aplicar ponto de corte (binarizar saída do modelo)
out_mx_bin <- out_mx > threshold(evmx, "spec_sens")

# Ver mapas finais
plot(out_mx, main = "MNE2 - maxent - contínuo")
points(train_pres2$lon, 
       train_pres2$lat,
       pch = 20, cex = 1, col = "black") # pontos usados no treino

plot(out_mx_bin, main = "MNE2 - maxent - binário")
points(train_pres2$lon, 
       train_pres2$lat,
       pch = 20, cex = 1, col = "black") # pontos usados no treino

# Salvar arquivos de saída do MNE2
writeRaster(out_mx, "./output/06_mne2_output.grd", format = "raster", overwrite=TRUE)
writeRaster(out_mx_bin, "./output/06_mne2_output_bin.grd", format = "raster", overwrite=TRUE)

# Excluir arquivos temporários
unlink("./output/temp/", recursive = TRUE)

