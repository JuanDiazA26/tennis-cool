# =============================================================
# 02_elo.R
# Entrada : data/processed/partidos.rds
# Salida  : data/processed/partidos_elo.rds
#           data/processed/elo_historial.rds
# =============================================================

library(tidyverse)

partidos <- read_rds("data/processed/partidos.rds")

# -------------------------------------------------------------
# 1. PARÁMETROS DEL ELO
# -------------------------------------------------------------
ELO_INICIAL <- 1500

k_factor <- function(n_partidos) {
  250 / (n_partidos + 5)^0.4
}

prob_esperada <- function(elo_a, elo_b) {
  1 / (1 + 10^((elo_b - elo_a) / 400))
}

# -------------------------------------------------------------
# 2. "MEMORIA" DE LOS JUGADORES
# -------------------------------------------------------------
elo_gen   <- new.env()  
elo_sup   <- new.env()  
n_gen     <- new.env() 
n_sup     <- new.env() 

leer <- function(env, clave, defecto) get0(clave, envir = env, ifnotfound = defecto)

# -------------------------------------------------------------
# 3. RECORRIDO CRONOLÓGICO
# -------------------------------------------------------------
n <- nrow(partidos)

w_elo <- l_elo <- w_elo_sup <- l_elo_sup <- numeric(n)
w_n   <- l_n   <- w_n_sup   <- l_n_sup   <- integer(n)
w_elo_post <- l_elo_post <- w_elo_sup_post <- l_elo_sup_post <- numeric(n)

for (i in seq_len(n)) {
  
  w  <- as.character(partidos$winner_id[i])
  l  <- as.character(partidos$loser_id[i])
  ws <- paste(w, partidos$surface[i], sep = "_")
  ls <- paste(l, partidos$surface[i], sep = "_")
  
  ew  <- leer(elo_gen, w,  ELO_INICIAL); el  <- leer(elo_gen, l,  ELO_INICIAL)
  ews <- leer(elo_sup, ws, ELO_INICIAL); els <- leer(elo_sup, ls, ELO_INICIAL)
  nw  <- leer(n_gen, w,  0L);            nl  <- leer(n_gen, l,  0L)
  nws <- leer(n_sup, ws, 0L);            nls <- leer(n_sup, ls, 0L)
  
  w_elo[i] <- ew;      l_elo[i] <- el
  w_elo_sup[i] <- ews; l_elo_sup[i] <- els
  w_n[i] <- nw;        l_n[i] <- nl
  w_n_sup[i] <- nws;   l_n_sup[i] <- nls
  
  p_w <- prob_esperada(ew, el)     
  ew_new <- ew + k_factor(nw) * (1 - p_w) 
  el_new <- el - k_factor(nl) * (1 - p_w)
  
  p_ws <- prob_esperada(ews, els)
  ews_new <- ews + k_factor(nws) * (1 - p_ws)
  els_new <- els - k_factor(nls) * (1 - p_ws)
  
  assign(w,  ew_new,  envir = elo_gen); assign(l,  el_new,  envir = elo_gen)
  assign(ws, ews_new, envir = elo_sup); assign(ls, els_new, envir = elo_sup)
  assign(w,  nw + 1L,  envir = n_gen);  assign(l,  nl + 1L,  envir = n_gen)
  assign(ws, nws + 1L, envir = n_sup);  assign(ls, nls + 1L, envir = n_sup)
  
  w_elo_post[i] <- ew_new;      l_elo_post[i] <- el_new
  w_elo_sup_post[i] <- ews_new; l_elo_sup_post[i] <- els_new
}

# -------------------------------------------------------------
# 4. TABLA DE PARTIDOS CON ELO PREVIO
# -------------------------------------------------------------
partidos_elo <- partidos |>
  mutate(
    winner_elo = w_elo,          loser_elo = l_elo,
    winner_elo_sup = w_elo_sup,  loser_elo_sup = l_elo_sup,
    winner_n = w_n,              loser_n = l_n,
    winner_n_sup = w_n_sup,      loser_n_sup = l_n_sup,
    winner_elo_mix = (winner_elo + winner_elo_sup) / 2,
    loser_elo_mix  = (loser_elo  + loser_elo_sup)  / 2,
    prob_elo     = prob_esperada(winner_elo, loser_elo),
    prob_elo_sup = prob_esperada(winner_elo_sup, loser_elo_sup),
    prob_elo_mix = prob_esperada(winner_elo_mix, loser_elo_mix)
  )

# -------------------------------------------------------------
# 5. EVALUACIÓN RÁPIDA (sin el año de calentamiento 2017)
# -------------------------------------------------------------
evaluacion <- partidos_elo |>
  filter(year >= 2018) |>
  summarise(
    partidos           = n(),
    acierto_ranking    = mean(winner_rank < loser_rank, na.rm = TRUE),
    acierto_elo        = mean(prob_elo > 0.5),
    acierto_elo_sup    = mean(prob_elo_sup > 0.5),
    acierto_elo_mix    = mean(prob_elo_mix > 0.5),
    brier_elo_mix      = mean((1 - prob_elo_mix)^2)  # cuanto más bajo, mejor
  )
print(evaluacion)

partidos_elo |>
  filter(year >= 2018) |>
  group_by(surface_es) |>
  summarise(partidos = n(), acierto_elo_mix = mean(prob_elo_mix > 0.5)) |>
  print()

# -------------------------------------------------------------
# 6. HISTORIAL EN FORMATO LARGO
# -------------------------------------------------------------
historial_w <- partidos_elo |>
  transmute(match_id, tourney_date, year, tourney_name, surface_es, nivel, round,
            player_id = winner_id, player_name = winner_name,
            rival_name = loser_name, resultado = "Victoria",
            elo = w_elo_post, elo_sup = w_elo_sup_post)

historial_l <- partidos_elo |>
  transmute(match_id, tourney_date, year, tourney_name, surface_es, nivel, round,
            player_id = loser_id, player_name = loser_name,
            rival_name = winner_name, resultado = "Derrota",
            elo = l_elo_post, elo_sup = l_elo_sup_post)

elo_historial <- bind_rows(historial_w, historial_l) |>
  arrange(player_id, tourney_date, round)

# -------------------------------------------------------------
# 7. COMPROBACIÓN: TOP 10 POR ELO ACTUAL
# -------------------------------------------------------------
elo_historial |>
  group_by(player_id, player_name) |>
  filter(n() >= 30) |>
  slice_tail(n = 1) |>
  ungroup() |>
  arrange(desc(elo)) |>
  select(player_name, ultima_fecha = tourney_date, elo) |>
  head(10) |>
  print()

# -------------------------------------------------------------
# 8. GUARDADO
# -------------------------------------------------------------
write_rds(partidos_elo,  "data/processed/partidos_elo.rds")
write_rds(elo_historial, "data/processed/elo_historial.rds")

elo <- readr::read_rds("data/processed/elo_historial.rds")
View(elo)

partidos <- readr::read_rds("data/processed/partidos_elo.rds")
View(partidos)