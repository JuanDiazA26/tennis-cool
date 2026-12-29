# =============================================================
# 04_clustering.R
# Entrada : data/processed/partidos.rds 
# Salida  : data/processed/perfiles.rds 
#           data/processed/centros.rds 
# =============================================================

library(tidyverse)
library(cluster)

set.seed(2026)

partidos <- read_rds("data/processed/partidos.rds")

# -------------------------------------------------------------
# 1. PARÁMETROS
# -------------------------------------------------------------
ANIO_DESDE   <- 2021 
MIN_PARTIDOS <- 60  
TOP_N        <- 30   
K            <- 4     

PESO_VICTORIAS <- 1

# -------------------------------------------------------------
# 2. DE PARTIDOS A "UNA FILA POR JUGADOR Y PARTIDO"
# -------------------------------------------------------------
stats <- c("ace", "df", "svpt", "1stIn", "1stWon", "2ndWon",
           "SvGms", "bpSaved", "bpFaced")

base <- partidos |>
  filter(year >= ANIO_DESDE, !is.na(w_svpt), !is.na(l_svpt),
         w_svpt > 0, l_svpt > 0)

lado_ganador <- base |>
  transmute(match_id, surface_es,
            player_id = winner_id, player_name = winner_name,
            victoria = 1,
            across(all_of(paste0("w_", stats)), .names = "{str_remove(.col, '^w_')}"),
            across(all_of(paste0("l_", stats)), .names = "rival_{str_remove(.col, '^l_')}"))

lado_perdedor <- base |>
  transmute(match_id, surface_es,
            player_id = loser_id, player_name = loser_name,
            victoria = 0,
            across(all_of(paste0("l_", stats)), .names = "{str_remove(.col, '^l_')}"),
            across(all_of(paste0("w_", stats)), .names = "rival_{str_remove(.col, '^w_')}"))

por_partido <- bind_rows(lado_ganador, lado_perdedor)

# -------------------------------------------------------------
# 3. ESTADÍSTICAS AGREGADAS POR JUGADOR
# -------------------------------------------------------------
jugadores <- por_partido |>
  group_by(player_id, player_name) |>
  summarise(
    partidos     = n(),
    pct_victorias = mean(victoria),
    across(c(all_of(stats), starts_with("rival_")), ~ sum(., na.rm = TRUE)),
    .groups = "drop"
  ) |>
  filter(partidos >= MIN_PARTIDOS) |>
  slice_max(pct_victorias, n = TOP_N, with_ties = FALSE) |>
  mutate(
    pct_aces        = ace / svpt,
    pct_dobles      = df / svpt,
    pct_1er_dentro  = `1stIn` / svpt,
    pct_1er_ganado  = `1stWon` / `1stIn`,
    pct_2o_ganado   = `2ndWon` / (svpt - `1stIn`),
    pct_bp_salvados = bpSaved / bpFaced,
    pct_resto_ganado = 1 - (rival_1stWon + rival_2ndWon) / rival_svpt,
    pct_bp_convertidos = (rival_bpFaced - rival_bpSaved) / rival_bpFaced
  ) |>
  select(player_id, player_name, partidos, pct_victorias, starts_with("pct_"))

cat("Top", nrow(jugadores), "jugadores (mín.", MIN_PARTIDOS, "partidos desde", ANIO_DESDE, ")\n")
print(jugadores |> select(player_name, partidos, pct_victorias), n = Inf)

# -------------------------------------------------------------
# 4. PREPARACIÓN: ESCALADO
# -------------------------------------------------------------
vars_cluster <- c("pct_victorias",
                  "pct_aces", "pct_dobles", "pct_1er_dentro", "pct_1er_ganado",
                  "pct_2o_ganado", "pct_bp_salvados",
                  "pct_resto_ganado", "pct_bp_convertidos")

X <- jugadores |>
  select(all_of(vars_cluster)) |>
  scale()

X[, "pct_victorias"] <- X[, "pct_victorias"] * PESO_VICTORIAS

# -------------------------------------------------------------
# 5. ¿CUÁNTOS PERFILES? MÉTODO DEL CODO + SILUETA
# -------------------------------------------------------------
eleccion_k <- map_dfr(2:6, function(k) { 
  km  <- kmeans(X, centers = k, nstart = 25)
  sil <- silhouette(km$cluster, dist(X))
  tibble(k = k,
         var_intra = km$tot.withinss,
         silueta   = mean(sil[, "sil_width"]))
})
print(eleccion_k)

grafico_codo <- ggplot(eleccion_k, aes(k, var_intra)) +
  geom_line() + geom_point(size = 2) +
  labs(title = "Método del codo", x = "Número de perfiles (k)",
       y = "Variabilidad dentro de los grupos") +
  theme_minimal()
print(grafico_codo)

# -------------------------------------------------------------
# 6. K-MEANS FINAL
# -------------------------------------------------------------
km <- kmeans(X, centers = K, nstart = 25)
jugadores$cluster <- km$cluster

# -------------------------------------------------------------
# 7. DAR NOMBRE A LOS PERFILES
# -------------------------------------------------------------
centros_z <- as_tibble(km$centers) |>
  mutate(cluster = row_number(),
         indice_nivel = pct_victorias / PESO_VICTORIAS,   # deshacemos el peso
         indice_saque = (pct_aces + pct_1er_ganado + pct_2o_ganado + pct_bp_salvados) / 4,
         indice_resto = (pct_resto_ganado + pct_bp_convertidos) / 2)

umbral <- 0.2

centros_z <- centros_z |>
  mutate(perfil = case_when(
    indice_saque >  umbral & indice_resto >  umbral ~ "Completo",
    indice_saque >  umbral & indice_resto <= umbral ~ "Gran sacador",
    indice_saque <= umbral & indice_resto >  umbral ~ "Restador / defensivo",
    indice_saque < -umbral & indice_resto < -umbral ~ "Competidor / mental", 
    TRUE                                            ~ "Equilibrado"
  )) |>
  group_by(perfil) |>
  mutate(perfil = if (n() > 1) paste(perfil, row_number()) else perfil) |>
  ungroup()

print(centros_z |> select(cluster, perfil, indice_nivel, indice_saque, indice_resto,
                          all_of(vars_cluster)), width = Inf)

jugadores <- jugadores |>
  left_join(centros_z |> select(cluster, perfil, indice_nivel, indice_saque, indice_resto),
            by = "cluster")

# -------------------------------------------------------------
# 8. COORDENADAS 2D PARA EL GRÁFICO (PCA)
# -------------------------------------------------------------
pca <- prcomp(X)
jugadores <- jugadores |>
  mutate(pc1 = pca$x[, 1], pc2 = pca$x[, 2])

cat("Varianza explicada por PC1 + PC2:",
    round(sum(summary(pca)$importance[2, 1:2]) * 100, 1), "%\n")
print(round(pca$rotation[, 1:2], 2)) 

Xdf <- as_tibble(X)
jugadores <- jugadores |>
  mutate(
    ind_nivel_jugador = as.numeric(scale(pct_victorias)),
    ind_saque_jugador = (Xdf$pct_aces + Xdf$pct_1er_ganado +
                           Xdf$pct_2o_ganado + Xdf$pct_bp_salvados) / 4,
    ind_resto_jugador = (Xdf$pct_resto_ganado + Xdf$pct_bp_convertidos) / 2
  )

# -------------------------------------------------------------
# 9. RESUMEN DE CADA PERFIL
# -------------------------------------------------------------
centros <- jugadores |>
  group_by(cluster, perfil) |>
  summarise(jugadores = n(),
            jugadores_lista = paste(player_name[order(-pct_victorias)],
                                    collapse = ", "),
            min_victorias = min(pct_victorias),
            max_victorias = max(pct_victorias),
            across(all_of(vars_cluster), mean),
            .groups = "drop")

print(centros, width = Inf)

# -------------------------------------------------------------
# 10. GUARDADO
# -------------------------------------------------------------
write_rds(jugadores,  "data/processed/perfiles.rds")
write_rds(centros,    "data/processed/centros.rds")
write_rds(eleccion_k, "data/processed/eleccion_k.rds")

jugadores <- readr::read_rds("data/processed/perfiles.rds")
View(jugadores)

centros <- readr::read_rds("data/processed/centros.rds")
View(centros)

eleccion_k <- readr::read_rds("data/processed/eleccion_k.rds")
View(eleccion_k)