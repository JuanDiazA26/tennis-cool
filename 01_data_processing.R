# =============================================================
# 01_carga_limpieza.R
# Entrada : data/raw/atp_matches_2017.csv ... atp_matches_2026.csv
# Salida  : data/processed/partidos.rds
# =============================================================

library(tidyverse)
library(lubridate)

# -------------------------------------------------------------
# 1. CARGA
# -------------------------------------------------------------
archivos <- list.files("data/raw",
                       pattern = "^atp_matches_20[0-9]{2}\\.csv$",
                       full.names = TRUE)

print(archivos)

partidos_raw <- archivos |>
  map_dfr(read_csv,
          col_types = cols(.default = col_character()),
          show_col_types = FALSE) |>
  type_convert(guess_integer = TRUE)

cat("Partidos cargados:", nrow(partidos_raw), "\n")

# -------------------------------------------------------------
# 2. EXPLORACIÓN INICIAL
# -------------------------------------------------------------
glimpse(partidos_raw)

partidos_raw |> count(tourney_level) 
partidos_raw |> count(surface) 
partidos_raw |> count(round)

partidos_raw |>
  summarise(across(c(winner_rank, loser_rank, winner_age, winner_ht,
                     w_ace, w_svpt, w_1stIn, minutes),
                   ~ round(mean(is.na(.)) * 100, 1)))

# -------------------------------------------------------------
# 3. LIMPIEZA
# -------------------------------------------------------------
orden_rondas <- c("R128", "R64", "R32", "R16", "RR",
                  "QF", "SF", "BR", "F")

partidos <- partidos_raw |>
  mutate(tourney_date = ymd(tourney_date),
         year = year(tourney_date)) |>
  
  filter(tourney_level != "D",
         surface %in% c("Hard", "Clay", "Grass")) |>
  
  filter(!is.na(score),
         !str_detect(score, regex("RET|W/O|DEF|ABD|unfinished",
                                  ignore_case = TRUE))) |>
  
  mutate(match_id = paste(tourney_id, match_num, sep = "_")) |>
  distinct(match_id, .keep_all = TRUE) |>
  
  mutate(round = factor(round, levels = orden_rondas)) |>
  arrange(tourney_date, tourney_id, round, match_num) |>
  
  mutate(
    surface_es = recode(surface, Hard = "Dura",
                        Clay = "Tierra", Grass = "Hierba"),
    nivel = recode(tourney_level,
                   G = "Grand Slam", M = "Masters 1000",
                   A = "ATP 250/500", F = "ATP Finals",
                   O = "Juegos Olímpicos", .default = "Otros")
  ) |>
  
  select(match_id, year, tourney_date, tourney_id, tourney_name,
         surface, surface_es, tourney_level, nivel, round, best_of,
         winner_id, winner_name, winner_hand, winner_ht, winner_age,
         winner_rank, winner_rank_points,
         loser_id, loser_name, loser_hand, loser_ht, loser_age,
         loser_rank, loser_rank_points,
         score, minutes,
         starts_with("w_"), starts_with("l_"))

cat("Partidos tras limpieza:", nrow(partidos), "\n")

# -------------------------------------------------------------
# 4. COMPROBACIONES FINALES
# -------------------------------------------------------------
partidos |> count(year)          
partidos |> count(surface_es)
partidos |> count(is.na(round)) 

partidos |>
  filter(!is.na(winner_rank), !is.na(loser_rank)) |>
  summarise(pct_gana_favorito = mean(winner_rank < loser_rank) * 100)

# -------------------------------------------------------------
# 5. GUARDADO
# -------------------------------------------------------------
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
write_rds(partidos, "data/processed/partidos.rds")

partidos_ori <- readr::read_rds("data/processed/partidos.rds")
View(partidos_ori)