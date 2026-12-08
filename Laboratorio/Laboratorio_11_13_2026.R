library(fpp3)
library(glue)
PBS
encontrar<-function(data,serie){
  data|>filter(serie)
}

tourism_features <- tourism |>
  features(Trips, feature_set(pkgs = "feasts"))
tourism_features

tourism_features |>
  select_at(vars(contains("season"), Purpose)) |>
  mutate(
    seasonal_peak_year = seasonal_peak_year +
      4 * (seasonal_peak_year == 0),
    seasonal_trough_year = seasonal_trough_year +
      4 * (seasonal_trough_year == 0),
    seasonal_peak_year = glue("Q{seasonal_peak_year}"),
    seasonal_trough_year = glue("Q{seasonal_trough_year}"),
  ) |>
  GGally::ggpairs(
    mapping = aes(colour = Purpose),
    lower = list(combo = function(data, mapping, ...) {
      GGally::ggally_facethist(data, mapping, ...) +
        scale_y_continuous(breaks = c(0, 10))
    })
  ) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5))

tours_pair<-tourism|>features(Trips,feat_stl)|>
  filter(Purpose=="Holiday")|>
  select_at(vars(contains("season")))|>
  mutate(
    seasonal_peak_year = seasonal_peak_year +
      4 * (seasonal_peak_year == 0),
    seasonal_trough_year = seasonal_trough_year +
      4 * (seasonal_trough_year == 0),
    seasonal_peak_year = glue("Q{seasonal_peak_year}"),
    seasonal_trough_year = glue("Q{seasonal_trough_year}"),
  ) |>GGally::ggpairs()

gdppc <- global_economy |>
  mutate(GDP_per_capita = GDP / Population)

gdppc |>
  filter(Country == "Sweden") |>
  autoplot(GDP_per_capita) +
  labs(x = "Año", y = "$US", title = "PIB per cápita de Suecia")

TSLM(GDP_per_capita ~ trend())

fit <- gdppc |>
  model(trend_model = TSLM(GDP_per_capita ~ trend()))

fit

fit |> forecast(h = "3 years")

fit |>
  forecast(h = "3 years") |>
  filter(Country == "Sweden") |>
  autoplot(gdppc) +
  labs(x = "Año", y = "$US", title = "PIB per cápita de Suecia") +
  guides(fill_ramp = guide_legend(title = "Nivel"))

bricks <- aus_production |>
  filter_index("1970 Q1" ~ "2004 Q4") |>
  select(Bricks)

bricks |> model(MEAN(Bricks))-> fit_mean

fit_mean|>forecast(h=5)|>autoplot(bricks)

bricks|>model(TSLM(Bricks~ trend()))->fit_trend
fit_trend|>forecast(h=10)|>autoplot(bricks)

bricks|>model(MEAN(Bricks))|>forecast(h=3)|>autoplot(bricks)

bricks |> model(naive=NAIVE(Bricks),media=MEAN(Bricks),tendencia=TSLM(Bricks~ trend()))|>
  forecast(h=15)|>autoplot(bricks,level=NULL)

bricks |> model(SNAIVE(Bricks ~ lag("10 year")))|>forecast(h="60 months")|>autoplot(bricks)

bricks |> model(dericada=RW(Bricks ~ drift()),naive=NAIVE(Bricks))|>
  forecast(h="10 years")|>autoplot(bricks,level=NULL)

# Re-index based on trading days
google_stock <- gafa_stock |>
  filter(Symbol == "GOOG", year(Date) >= 2015) |>
  mutate(day = row_number()) |>
  update_tsibble(index = day, regular = TRUE)
# Filter the year of interest
google_2015 <- google_stock |> filter(year(Date) == 2015)
# Fit the models
google_fit <- google_2015 |>
  model(
    Media = MEAN(Close),
    `Naïve` = NAIVE(Close),
    Deriva = NAIVE(Close ~ drift())
  )
# Produce forecasts for the trading days in January 2016
google_jan_2016 <- google_stock |>
  filter(yearmonth(Date) == yearmonth("2016 Jan"))
google_fc <- google_fit |>
  forecast(new_data = google_jan_2016)
# Plot the forecasts
google_fc |>
  autoplot(google_2015) +
  autolayer(google_jan_2016, Close, colour = "black") +
  labs(
    x = "Día de negociación",
    y = "$US",
    title = "Precios de cierre diarios de las acciones de Google",
    subtitle = "(ene 2015 - ene 2016)"
  ) +
  guides(colour = guide_legend(title = "Predicción"))

