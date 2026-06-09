# Rodar MNE1 - maior extensão, menor resolução
# Bruno Carvalho & Michelli Silva
# 09 Jun 2026

# Carregar pacotes
library(raster)
library(dismo)
library(readr)
library(dplyr)

# Carregar dados de entrada para MNE1
train_pres1 <- read.csv("./data/mod/04_train_pres1.csv")
test_pres1 <- read.csv("./data/mod/04_test_pres1.csv")
bg_points1 <- read.csv("./data/mod/04_bg_points1.csv")

mne1_vars <- stack("./data/var/mod/04_mne1_vars.grd")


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
  
  mod_id <- paste0("MNE1_", i)
  
  # amostrar/bootstrap pontos de treino
  boot_indices <- sample(1:nrow(train_pres1), replace = TRUE)
  boot_df <- train_pres1[boot_indices, ]
  
  # rodar modelo
  mx <- maxent(x = mne1_vars,
               p = boot_df,
               a = bg_points1)
  
  # avaliar modelo
  evmx <- evaluate(p = test_pres1,
                   a = bg_points1,
                   model = mx, 
                   x = mne1_vars)
  
  # guardar resultados
  mx_results <- mx_results %>% 
    add_row(
      model_name = mod_id,
      model_run = as.character(Sys.time()),
      n_train_presences = nrow(boot_df),
      n_test_presences = length(evmx@presence),
      n_background = nrow(bg_points1),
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
write_csv(mx_results, "./output/05_mne1_results.csv")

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
evmx <- evaluate(p = test_pres1,
                 a = bg_points1,
                 model = best_mod, 
                 x = mne1_vars)
plot(evmx, "ROC")

# Projetar no espaço geográfico
out_mx <- predict(mne1_vars, best_mod, progress='text')

# Ver mapas finais
plot(out_mx, main = "MNE1 - maxent")
points(train_pres1$lon, 
       train_pres1$lat,
       pch = 20, cex = 1, col = "black") # pontos usados no treino

# Salvar arquivo de saída do MNE1
writeRaster(out_mx, "./output/05_mne1_output.grd", format = "raster", overwrite=TRUE)

# Excluir arquivos temporários
unlink("./output/temp/", recursive = TRUE)
