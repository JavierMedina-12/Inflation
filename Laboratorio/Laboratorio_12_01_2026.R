library(fpp3)
# Re-index based on trading days
google_stock <- gafa_stock |>
  filter(Symbol == "GOOG", year(Date) >= 2015) |>
  mutate(day = row_number()) |>
  update_tsibble(index = day, regular = TRUE)
# Filter the year of interest
google_2015 <- google_stock |> filter(year(Date) == 2015)

autoplot(google_2015, Close) +
  labs(
    x = "Día de negociación",
    y = "$US",
    title = "Precios de cierre diarios de las acciones de Google en 2015"
  )

aug <- google_2015 |>
  model(NAIVE(Close)) |>
  augment()
autoplot(aug, .innov) +
  labs(
    x = "Día de negociación",
    y = "$US",
    title = "Residuos del método ingenuo"
  )

aug |>
  ggplot(aes(x = .innov)) +
  geom_histogram() +
  labs(x = "Residuos", title = "Histograma de los residuos")
aug |>
  ACF(.innov) |>
  autoplot() +
  labs(x = "retardo", y = "ACF", title = "Residuos del método ingenuo")

google_2015 |>
  model(NAIVE(Close)) |>
  gg_tsresiduals() +
  labs(x = "Día de negociación", y = "Residuos de innovación")

aug |> features(.innov, box_pierce, lag = 10)
aug |> features(.innov, ljung_box, lag = 10)

fit <- google_2015 |> model(RW(Close ~ drift()))
tidy(fit)
augment(fit) |> features(.innov, ljung_box, lag = 10)

PBS |>
  filter(ATC2 == "A10") |>
  select(Month, Concession, Type, Cost) |>
  summarise(TotalC = sum(Cost)) |>
  mutate(Cost = TotalC / 1e6) -> a10
autoplot(a10)

a10g<-a10|>model(NAIVE(Cost))|> augment()
autoplot(a10g, .innov)
a10|>model(NAIVE(Cost))|>gg_tsresiduals()


#Box-cox
lambda<- a10|>features(Cost, features = guerrero) |>pull(lambda_guerrero)
a10_t<-a10|>mutate(transformada=box_cox(Cost,lambda))

mod_a10g<-a10_t|>model(NAIVE(transformada))|>augment()

autoplot(mod_a10g,.innov)
a10_t|>model(NAIVE(transformada))|>gg_tsresiduals()

a10_t|>model(SNAIVE(transformada ~ lag("1 year") ))|>gg_tsresiduals()               

mods_a10g<-a10_t|>model(SNAIVE(transformada ~ lag("1 year") ))|>augment()
mods_a10g|>features(.innov,box_pierce,lag=13)

a10_t|>model(TSLM(transformada~trend()+season()))|>gg_tsresiduals()
season_trams<-a10_t|>model(TSLM(transformada~trend()+season()))|>augment()
season_trams|>features(.innov,box_pierce,lag=1)
