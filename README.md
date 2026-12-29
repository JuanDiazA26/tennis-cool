# 🎾 Predicción de partidos ATP y perfiles de juego

Proyecto de analítica e inteligencia artificial aplicadas al tenis. A partir de los partidos del circuito ATP entre 2017 y 2026, el proyecto responde a dos preguntas:

1. **¿Se puede predecir quién ganará un partido?** → ranking Elo + modelo predictivo.
2. **¿Cómo juegan los mejores jugadores del mundo?** → clustering de estilos de juego.

Los datos se procesan en **R** y los resultados se visualizan en **Tableau**, con tres dashboards interactivos.

---

## Resultados principales

| Indicador | Valor |
|---|---|
| Partidos analizados (2017-2026) | 25976 |
| Acierto del modelo en partidos de test (2024-2025) | **65,4 %** sobre 5.281 partidos |
| Perfiles de juego identificados en el top 30 | 4 |

El modelo, además de acertar, está **bien calibrado**: cuando asigna a un favorito una probabilidad de entre el 80 % y el 90 %, ese favorito gana el 84,9 % de las veces.

| Confianza del modelo | Partidos | Acierto real |
|---|---|---|
| 50-60 % | 1.855 | 53,2 % |
| 60-70 % | 1.583 | 63,7 % |
| 70-80 % | 1.102 | 73,4 % |
| 80-90 % | 544 | 84,9 % |
| 90-100 % | 197 | 94,4 % |

---

## Flujo del proyecto

```
                         ┌──► 02 Elo ──► 03 Modelo predictivo ──┐
CSV ATP ──► 01 Limpieza ─┤                                      ├──► 05 Exportación ──► Tableau
                         └──► 04 Clustering ────────────────────┘
```

Cada script lee el resultado del anterior y guarda el suyo en `data/processed/`. Tras la limpieza, el proceso se divide en dos ramas independientes:

- **Rama predictiva:** Elo y modelo predictivo.
- **Rama descriptiva:** clustering de perfiles de juego.

---

## Estructura del repositorio

```
tenis-cool/
├── R/
│   ├── 01_carga_limpieza.R     # Carga, limpieza y orden cronológico
│   ├── 02_elo.R                # Elo general y por superficie
│   ├── 03_modelo.R             # Regresión logística y random forest
│   ├── 04_clustering.R         # k-means sobre el top 30
│   └── 05_export_tableau.R     # CSV finales para Tableau
├── data/
│   ├── raw/                    # CSV originales (no incluidos, ver «Datos»)
│   ├── processed/              # Resultados intermedios (.rds)
│   └── tableau/                # CSV que se conectan en Tableau
├── tableau/
│   └── dashboard.twb          # Libro de Tableau empaquetado
├── docs/
│   └── presentacion_proyecto_tenis.pptx
└── README.md
```

---

## Datos

Los datos proceden de la base de datos de tenis de **Jeff Sackmann** (`tennis_atp`), distribuida con licencia [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). El repositorio original ya no está disponible públicamente en GitHub. Se puede obtener una copia en [Hugging Face: Aneeshers/tennis-sackmann-archive](https://huggingface.co/datasets/Aneeshers/tennis-sackmann-archive), en la carpeta `atp/`.

Para reproducir el proyecto, descarga `atp_matches_2017.csv` … `atp_matches_2026.csv` y guárdalos en `data/raw/`.

Cada fila es un partido, con:
- ganador y perdedor (identificador, nombre, edad, altura, mano, ranking),
- torneo, fecha, superficie, ronda y formato (3 o 5 sets),
- estadísticas de saque de ambos jugadores: aces, dobles faltas, primeros saques, puntos ganados con 1.º y 2.º saque y break points.

---

## Cómo ejecutarlo

### Requisitos

- R ≥ 4.1 y RStudio (recomendado)
- Paquetes de R:

```r
install.packages(c("tidyverse", "lubridate", "ranger", "pROC"))
```

- Tableau Desktop o Tableau Public para abrir los dashboards

### Pasos

1. Clona el repositorio y abre la carpeta como **RStudio Project**, para que las rutas relativas funcionen.
2. Descarga los CSV en `data/raw/` (ver [Datos](#datos)).
3. Ejecuta los scripts **en orden**:

```r
source("R/01_carga_limpieza.R")
source("R/02_elo.R")
source("R/03_modelo.R")
source("R/04_clustering.R")
source("R/05_export_tableau.R")
```

4. Abre `tableau/dashboard.twbx`. Si cambias algo en R, en Tableau basta con **Datos → Actualizar**.

Los CSV de `data/tableau/` usan formato europeo (separador `;` y decimales con `,`) para que Tableau en español los lea correctamente.

---

## Metodología

### 1. Limpieza (`01_carga_limpieza.R`)
- Se unen las diez temporadas en una sola tabla.
- Se eliminan la Copa Davis, la superficie Carpet y los partidos con retirada, walkover o descalificación.
- Los partidos se ordenan por **fecha, torneo y ronda**, un orden imprescindible para el Elo.

### 2. Ranking Elo (`02_elo.R`)
Todos los jugadores empiezan con 1.500 puntos. Antes de cada partido se calcula la probabilidad esperada:

```
P(A gana) = 1 / (1 + 10^((Elo_B − Elo_A) / 400))
```

Tras el partido, el ganador suma `K × (1 − P)` puntos y el perdedor los pierde. Se usa un **K dinámico**, `K = 250 / (n + 5)^0.4` (la versión de FiveThirtyEight para tenis), con el que los jugadores con pocos partidos se ajustan más rápido.

- Se calcula un Elo **general** y otro **por superficie**, y un Elo **combinado** (la media de los dos).
- Se guarda siempre el Elo **previo** a cada partido, para que el modelo nunca use información del futuro.
- 2017 se usa como año de calentamiento.

### 3. Modelo predictivo (`03_modelo.R`)
- Para cada partido se sortea al azar quién es el jugador 1 y quién el jugador 2. Así se evita que el modelo aprenda de cómo están colocadas las columnas ganador/perdedor.
- **Variables** (diferencias entre los dos jugadores): Elo combinado, Elo en la superficie, ranking (en logaritmo), edad, altura y experiencia. La superficie y el formato a 5 sets entran como interacción con el Elo.
- **Modelos:** regresión logística (modelo final) y random forest (`ranger`).
- **División temporal:** entrenamiento con 2018-2023, test con 2024-2025 y prueba "en vivo" con 2026.
- **Métricas:** accuracy, AUC, Brier score, log loss y calibración por tramos.

### 4. Clustering de perfiles (`04_clustering.R`)
- Se seleccionan los **30 jugadores con mayor % de victorias** desde 2021, con un mínimo de 60 partidos.
- Se usan **9 variables**: % de victorias, % de aces, % de dobles faltas, % de 1.er saque dentro, % de puntos ganados con 1.º y 2.º saque, % de break points salvados, % de puntos ganados al resto y % de break points convertidos.
- Las variables se escalan y se aplica **k-means**. El número de perfiles se elige con el método del codo y la silueta.
- Para cada jugador se calculan índices de **saque**, **resto** y **nivel**, relativos a la media del top 30.

### 5. Exportación (`05_export_tableau.R`)
Genera 10 CSV para Tableau, entre ellos un **simulador cara a cara** precalculado: la probabilidad de victoria para cada pareja del top 50 por Elo, en las tres superficies y a 3 y 5 sets.

---

## Dashboards

| Dashboard | Contenido |
|---|---|
| **1 · Elo** | *Carrera por el número 1*: bump chart con la posición de cada jugador según su Elo medio por temporada |
| **2 · Modelo** | Acierto real frente a acierto esperado según la confianza del modelo, y un **simulador** de duelos por superficie |
| **3 · Perfiles** | Mapa de estilos del top 30 (saque frente a resto) y "huella" de cada perfil |

---

## Limitaciones y posibles mejoras

- El modelo no tiene en cuenta lesiones, cansancio, el historial de enfrentamientos directos ni el estado de forma reciente más allá del Elo.
- La temporada 2026 está incompleta.
- El simulador usa el Elo **actual** de cada jugador y solo incluye el top 50.
- Posibles mejoras: añadir el historial de enfrentamientos directos, la carga de partidos de las semanas previas y los datos del circuito WTA.

---

## Herramientas

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Tableau](https://img.shields.io/badge/Tableau-E97627?logo=tableau&logoColor=white)

`tidyverse` · `lubridate` · `ranger` · `pROC` · `cluster`

---

## Licencia

- **Código:** [elige una licencia, por ejemplo MIT].
- **Datos:** © Jeff Sackmann / Tennis Abstract, [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). Uso no comercial con atribución.
