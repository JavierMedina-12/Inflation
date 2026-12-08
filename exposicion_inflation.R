# ============================================================================
# EXPOSICIÓN: ANÁLISIS Y PRONÓSTICO DE LA INFLACIÓN MENSUAL EN ECUADOR
# Serie mensual: febrero 2006 - agosto 2026
# Librería principal: fpp3
# ============================================================================
install.packages("fpp3")
install.packages("tidyverse")
library(fpp3)
library(readxl)
library(here)
library(tidyverse)

here::i_am("exposicion_inflation.R")

# ============================================================================
# 1. PREPARACIÓN DE DATOS
# ============================================================================

# Base cruda del Banco Central del Ecuador.
# La primera fila del Excel es un encabezado, por eso se usa skip = 1.
dt <- read_xlsx(
  here("Data", "inflacin.xlsx"),
  skip = 1
)

# Nos quedamos con las cuatro columnas de interés
dt2 <- dt[, 1:4]

names(dt2) <- c(
  "fecha", "mensual", "anual", "acumulada"
)

# Convertimos la fecha a yearmonth y creamos el tsibble mensual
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

# Periodo: febrero 2006 - agosto 2026, 247 observaciones mensuales.
# Se trabaja con la serie mensual porque es la frecuencia original de la
# variable y permite estudiar estacionalidad anual (m = 12).

# ============================================================================
# 2. VISUALIZACIÓN: CARACTERÍSTICAS DE LA SERIE
# ============================================================================

# Serie de tiempo
base |>
  autoplot(mensual) +
  labs(
    title = "Inflación mensual en Ecuador",
    subtitle = "Febrero 2006 - agosto 2026",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()

# Estacionalidad anual: una línea por año
base |>
  gg_season(mensual, period = "year") +
  labs(
    title = "Estacionalidad anual de la inflación mensual",
    subtitle = "Cada línea representa un año",
    x = "Mes",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()

# Subseries por mes: evolución de cada mes a lo largo de los años
base |>
  gg_subseries(mensual) +
  labs(
    title = "Subseries mensuales de la inflación",
    subtitle = "Comportamiento de cada mes a lo largo de los años",
    x = "Año",
    y = "Variación mensual (%)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 7))

# Autocorrelación y autocorrelación parcial
base |>
  ACF(mensual, lag_max = 36) |>
  autoplot() +
  labs(
    title = "ACF de la inflación mensual",
    x = "Rezago",
    y = "Autocorrelación"
  ) +
  theme_minimal()

base |>
  PACF(mensual, lag_max = 36) |>
  autoplot() +
  labs(
    title = "PACF de la inflación mensual",
    x = "Rezago",
    y = "Autocorrelación parcial"
  ) +
  theme_minimal()

# Descomposición aditiva: apropiada porque la serie tiene valores negativos
base |>
  model(
    classical_decomposition(mensual, type = "additive")
  ) |>
  components() |>
  autoplot() +
  labs(
    title = "Descomposición aditiva de la inflación mensual"
  ) +
  theme_minimal()

# ============================================================================
# 3. AJUSTE CON TRAIN / TEST
# ============================================================================

# División cronológica: 80% entrenamiento y 20% prueba.
# No se seleccionan observaciones al azar porque se rompería la estructura
# temporal de la serie.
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
train |>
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

# ============================================================================
# 4. MODELOS CANDIDATOS
# ============================================================================
# Se incluyen modelos simples de referencia, modelos de tendencia/estacionalidad
# y modelos dinámicos. No se usa Box-Cox porque la serie contiene valores
# negativos (deflación).

modelos <- train |>
  model(
    media          = MEAN(mensual),
    naive          = NAIVE(mensual),
    snaive         = SNAIVE(mensual ~ lag(12)),
    deriva         = RW(mensual ~ drift()),
    tslm_tend      = TSLM(mensual ~ trend()),
    tslm_est       = TSLM(mensual ~ season()),
    tslm_tend_est  = TSLM(mensual ~ trend() + season()),
    tslm_fourier   = TSLM(mensual ~ trend() + fourier(K = 2)),
    ets_ana        = ETS(mensual ~ error("A") + trend("N") + season("A")),
    ets_aaa        = ETS(mensual ~ error("A") + trend("A") + season("A")),
    arima          = ARIMA(mensual)
  )

modelos

# Pronósticos sobre el periodo de prueba
pronosticos <- modelos |>
  forecast(h = nrow(test))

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

# ============================================================================
# 5. EVALUACIÓN DE RESIDUOS
# ============================================================================

# Residuos de los tres mejores modelos
residuos_top3 <- modelos |>
  select(all_of(top3)) |>
  augment()

# Gráficos de residuos: serie de residuos, ACF e histograma
for (m in top3) {
  print(
    modelos |>
      select(all_of(m)) |>
      gg_tsresiduals() +
      labs(title = paste("Residuos del modelo", m))
  )
}

# Prueba de Ljung-Box: p > 0.05 sugiere que no queda autocorrelación.
# .model es una clave del tsibble aumentado, así que features() ya calcula
# una fila por modelo. ljung_box() devuelve lb_stat y lb_pvalue.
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

# ============================================================================
# 6. PRONÓSTICO FINAL
# ============================================================================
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
    tslm_tend_est  = TSLM(mensual ~ trend() + season()),
    tslm_fourier   = TSLM(mensual ~ trend() + fourier(K = 2)),
    ets_ana        = ETS(mensual ~ error("A") + trend("N") + season("A")),
    ets_aaa        = ETS(mensual ~ error("A") + trend("A") + season("A")),
    arima          = ARIMA(mensual)
  )

forecast_final <- modelos_full |>
  select(all_of(mejor)) |>
  forecast(h = 12)

# Gráfico del pronóstico
forecast_final |>
  autoplot(base) +
  labs(
    title = paste("Pronóstico de la inflación mensual -", mejor),
    subtitle = "Horizonte: 12 meses",
    x = "Fecha",
    y = "Variación mensual (%)"
  ) +
  theme_minimal()

# Tabla del pronóstico con intervalo del 95%
forecast_final |>
  hilo(level = 95) |>
  unpack_hilo("95%") |>
  as_tibble() |>
  select(Date, .mean, `95%_lower`, `95%_upper`) |>
  print(n = 12)

# ============================================================================
# 7. GUARDAR RESULTADOS PARA LA PRESENTACIÓN BEAMER
# ============================================================================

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
