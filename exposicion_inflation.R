
library(fpp3)
library(readxl)
library(here)
library(tidyverse)

here::i_am("exposicion_inflation.R")

# Carpeta donde se exportan las tablas y figuras para armar el Beamer (.txt)
dir.create(here("resultados"), showWarnings = FALSE)

# 1. PREPARACIÓN DE DATOS
##########################################################

dt <- read_xlsx(
  here("Data", "inflacin.xlsx"),
  skip = 1
)
dt2 <- dt[, 1:4]

names(dt2) <- c(
  "fecha", "mensual", "anual", "acumulada"
)

base <- dt2 |>
  mutate(Date = yearmonth(fecha)) |>
  select(Date, mensual, anual, acumulada) |>
  arrange(Date) |>
  as_tsibble(index = Date)

# Inspección de la estructura temporal
base
interval(base)       # debe ser 1M
count_gaps(base)     # debe ser 0 filas: no hay meses faltantes
range(base$Date)     # periodo cubierto
nrow(base)           # número de observaciones
sum(is.na(base$mensual))

# 2. VISUALIZACIÓN: CARACTERÍSTICAS DE LA SERIE
##########################################################

# Serie de tiempo
p_serie <- base |>
  autoplot(mensual) +
  labs(
    title = "Inflación mensual en Ecuador",
    subtitle = "Febrero 2006 - agosto 2026",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()
p_serie

# Estacionalidad anual: una línea por año
p_estacionalidad <- base |>
  gg_season(mensual, period = "year") +
  labs(
    title = "Estacionalidad anual de la inflación mensual",
    subtitle = "Cada línea representa un año",
    x = "Mes",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()
p_estacionalidad

# Subseries por mes: evolución de cada mes a lo largo de los años
p_subseries <- base |>
  gg_subseries(mensual) +
  labs(
    title = "Subseries mensuales de la inflación",
    subtitle = "Comportamiento de cada mes a lo largo de los años",
    x = "Año",
    y = "Variación mensual (%)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 7))
p_subseries

# Autocorrelación y autocorrelación parcial
p_acf <- base |>
  ACF(mensual, lag_max = 36) |>
  autoplot() +
  labs(
    title = "ACF de la inflación mensual",
    x = "Rezago",
    y = "Autocorrelación"
  ) +
  theme_minimal()
p_acf

p_pacf <- base |>
  PACF(mensual, lag_max = 36) |>
  autoplot() +
  labs(
    title = "PACF de la inflación mensual",
    x = "Rezago",
    y = "Autocorrelación parcial"
  ) +
  theme_minimal()
p_pacf

# Descomposición aditiva: apropiada porque la serie tiene valores negativos
p_descomposicion <- base |>
  model(
    classical_decomposition(mensual, type = "additive")
  ) |>
  components() |>
  autoplot() +
  labs(
    title = "Descomposición aditiva de la inflación mensual"
  ) +
  theme_minimal()
p_descomposicion

# 3. AJUSTE CON TRAIN / TEST
##########################################################

train_test <- function(data, p_train = 0.80) {
  n <- nrow(data)
  n_train <- floor(p_train * n)
  list(
    train = data |> slice_head(n = n_train),
    test  = data |> slice_tail(n = n - n_train)
  )
}

particiones <- train_test(base, p_train = 0.80)
train <- particiones$train
test  <- particiones$test

cat("Entrenamiento:", as.character(min(train$Date)), "a",
    as.character(max(train$Date)), "- n =", nrow(train), "\n")
cat("Prueba:", as.character(min(test$Date)), "a",
    as.character(max(test$Date)), "- n =", nrow(test), "\n")

# Gráfico de la división
p_train_test <- train |>
  autoplot(mensual) +
  geom_line(
    data = test |> as_tibble(),
    aes(x = Date, y = mensual),
    colour = "#E67E22",
    linewidth = 0.8
  ) +
  geom_vline(
    xintercept = min(test$Date),
    linetype = "dashed",
    colour = "gray40"
  ) +
  labs(
    title = "División entrenamiento / prueba",
    subtitle = "Azul: entrenamiento | Naranja: prueba",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()
p_train_test

# 4. MODELOS CANDIDATOS
##########################################################

modelos <- train |>
  model(
    media          = MEAN(mensual),
    naive          = NAIVE(mensual),
    snaive         = SNAIVE(mensual ~ lag(12)),
    deriva         = RW(mensual ~ drift()),
    tslm_tend      = TSLM(mensual ~ trend()),
    tslm_est       = TSLM(mensual ~ season()),
    tslm_tend_est  = TSLM(mensual ~ trend() + season())
  )

modelos

# Pronósticos sobre el periodo de prueba
pronosticos <- modelos |>
  forecast(h = nrow(test))

# Gráfico A: Modelos de referencia (4) vs. datos reales
p_comp_bench <- pronosticos |>
  filter(.model %in% c("media", "naive", "snaive", "deriva")) |>
  mutate(
    .model = factor(
      .model,
      levels = c("media", "naive", "snaive", "deriva"),
      labels = c("Media", "Naïve", "Naïve estacional", "Deriva")
    )
  ) |>
  autoplot(train, level = NULL) +
  autolayer(test, mensual, colour = "black") +
  labs(
    title = "Pronósticos de referencia vs. inflación real",
    subtitle = "Negro: datos observados | Colores: pronóstico puntual",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  guides(colour = guide_legend(title = "Predicción")) +
  theme_minimal()

p_comp_bench

# Gráfico B: Modelos TSLM (3) vs. datos reales
p_comp_tslm <- pronosticos |>
  filter(.model %in% c("tslm_tend", "tslm_est", "tslm_tend_est")) |>
  mutate(
    .model = factor(
      .model,
      levels = c("tslm_tend", "tslm_est", "tslm_tend_est"),
      labels = c("TSLM (Tendencia)", "TSLM (Estacionalidad)", "TSLM (Tend. + Est.)")
    )
  ) |>
  autoplot(train, level = NULL) +
  autolayer(test, mensual, colour = "black") +
  labs(
    title = "Pronósticos TSLM vs. inflación real",
    subtitle = "Evaluación por componentes deterministas",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  guides(colour = guide_legend(title = "Predicción")) +
  theme_minimal()

p_comp_tslm

# Evaluación en test
acc <- pronosticos |>
  accuracy(data = base) |>
  select(.model, RMSE, MAE, MASE, ACF1) |>
  arrange(RMSE)

acc

# Los tres mejores por RMSE
top3 <- acc |>
  slice_head(n = 3) |>
  pull(.model)

top3

# 5. EVALUACIÓN DE RESIDUOS
##########################################################

# Residuos de los tres mejores modelos
residuos_top3 <- modelos |>
  select(all_of(top3)) |>
  augment()

# Gráficos de residuos: serie de residuos, ACF e histograma
for (m in top3) {
  p_res <- modelos |>
    select(all_of(m)) |>
    gg_tsresiduals() +
    labs(title = paste("Residuos del modelo", m))
  
  print(p_res)
  ggsave(
    here("resultados", paste0("residuos_", m, ".png")),
    plot = p_res, width = 9, height = 7, dpi = 300
  )
}

# Prueba de Ljung-Box: p > 0.05 sugiere que no queda autocorrelación.

ljung_top3 <- residuos_top3 |>
  features(.innov, ljung_box, lag = 24) |>
  arrange(lb_pvalue)

ljung_top3

# Resumen numérico de los residuos
residuos_top3 |>
  group_by(.model) |>
  summarise(
    media_residuo = mean(.innov, na.rm = TRUE),
    sd_residuo    = sd(.innov, na.rm = TRUE),
    .groups = "drop"
  )

# 6. PRONÓSTICO FINAL
##########################################################
# Se elige el mejor modelo según RMSE y se reajusta con toda la serie.
# Si el mejor modelo no supera la prueba de Ljung-Box, se puede elegir el
# siguiente de top3.

mejor <- top3[1]

modelos_full <- base |>
  model(
    media          = MEAN(mensual),
    naive          = NAIVE(mensual),
    snaive         = SNAIVE(mensual ~ lag(12)),
    deriva         = RW(mensual ~ drift()),
    tslm_tend      = TSLM(mensual ~ trend()),
    tslm_est       = TSLM(mensual ~ season()),
    tslm_tend_est  = TSLM(mensual ~ trend() + season())
  )

forecast_final <- modelos_full |>
  select(all_of(mejor)) |>
  forecast(h = 12)

# Gráfico del pronóstico
p_pronostico <- forecast_final |>
  autoplot(base) +
  labs(
    title = paste("Pronóstico de la inflación mensual -", mejor),
    subtitle = "Horizonte: 12 meses",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()
p_pronostico

# Tabla del pronóstico con intervalo del 95%
forecast_final |>
  hilo(level = 95) |>
  unpack_hilo("95%") |>
  as_tibble() |>
  select(Date, .mean, `95%_lower`, `95%_upper`) |>
  print(n = 12)

# 7. EXPORTAR TABLAS Y FIGURAS 
##########################################################

write_csv(acc, here("resultados", "accuracy_test.csv"))
write_csv(ljung_top3, here("resultados", "ljung_box.csv"))
try(write_csv(glance(modelos), here("resultados", "glance_modelos.csv")))

write_csv(
  forecast_final |>
    hilo(level = 95) |>
    unpack_hilo("95%") |>
    as_tibble() |>
    select(Date, .mean, `95%_lower`, `95%_upper`),
  here("resultados", "pronostico_12m.csv")
)

write_csv(
  residuos_top3 |>
    as_tibble() |>
    group_by(.model) |>
    summarise(
      media = mean(.innov, na.rm = TRUE),
      sd = sd(.innov, na.rm = TRUE),
      .groups = "drop"
    ),
  here("resultados", "resumen_residuos.csv")
)

ggsave(here("resultados", "01_serie.png"), p_serie,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "02_estacionalidad.png"), p_estacionalidad,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "03_subseries.png"), p_subseries,
       width = 9, height = 5, dpi = 300)
ggsave(here("resultados", "04_acf.png"), p_acf,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "05_pacf.png"), p_pacf,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "06_descomposicion.png"), p_descomposicion,
       width = 9, height = 6, dpi = 300)
ggsave(here("resultados", "07_train_test.png"), p_train_test,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "08_pronostico.png"), p_pronostico,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "09_comparacion_tslm.png"), p_comp_tslm,
       width = 9, height = 4.5, dpi = 300)
ggsave(here("resultados", "10_comparacion_benchmarks.png"), p_comp_bench,
       width = 9, height = 4.5, dpi = 300)

cat("\nTablas y figuras exportadas en la carpeta resultados/\n")

# 8. GUARDAR RESULTADOS 
##########################################################

saveRDS(
  list(
    base = base,
    train = train,
    test = test,
    modelos = modelos,
    pronosticos = pronosticos,
    acc = acc,
    top3 = top3,
    residuos_top3 = residuos_top3,
    ljung_top3 = ljung_top3,
    mejor = mejor,
    forecast_final = forecast_final
  ),
  here("exposicion_resultados.rds")
)

cat("\nResultados guardados en exposicion_resultados.rds\n")
cat("Mejor modelo:", mejor, "\n")
