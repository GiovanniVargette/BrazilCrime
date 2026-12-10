serie_exemplo <- function(n = 48) {
  set.seed(1)
  data.frame(
    uf = "XX", municipio = "TESTE", evento = "Homicídio doloso",
    data = seq.Date(as.Date("2020-01-01"), by = "month", length.out = n),
    total_vitima = 100 + round(10 * sin(seq_len(n) / 2) + rnorm(n))
  )
}

prever <- function(...) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressMessages(br_crime_predict(...))
}

test_that("forecast starts in the period after the last observation", {
  dados <- serie_exemplo()
  res <- prever(dados, ts_col = "total_vitima", h = 6)

  previsto <- res$data[!is.na(res$data$forecast), ]
  expect_equal(nrow(previsto), 6)
  expect_equal(min(previsto$date), as.Date("2024-01-01"))
  expect_equal(max(previsto$date), as.Date("2024-06-01"))
  expect_equal(anyDuplicated(res$data$date), 0)
})

test_that("yearly series are forecast in yearly steps", {
  dados <- data.frame(
    uf = "XX", municipio = "TESTE", evento = "Homicídio doloso",
    data = seq.Date(as.Date("2005-01-01"), by = "year", length.out = 20),
    total_vitima = 100 + (1:20) * 3 + c(1, -2, 0, 2)
  )
  res <- prever(dados, ts_col = "total_vitima", freq = "yearly", h = 3)

  previsto <- res$data[!is.na(res$data$forecast), ]
  expect_equal(previsto$date, as.Date(c("2025-01-01", "2026-01-01", "2027-01-01")))
})

test_that("input that is not a single regular series is rejected", {
  dados <- serie_exemplo()

  duas_ufs <- dados
  duas_ufs$uf[1:10] <- "YY"
  expect_error(prever(duas_ufs, ts_col = "total_vitima"), "unica serie")

  repetida <- rbind(dados, dados[5, ])
  expect_error(prever(repetida, ts_col = "total_vitima"), "mais de uma linha")

  com_buraco <- dados[-10, ]
  expect_error(prever(com_buraco, ts_col = "total_vitima"), "faltando")

  expect_error(prever(dados, ts_col = "nao_existe"), "ts_col")
})

test_that("rows out of order are sorted before modelling", {
  dados <- serie_exemplo()
  a <- prever(dados, ts_col = "total_vitima", h = 3)
  b <- prever(dados[sample(nrow(dados)), ], ts_col = "total_vitima", h = 3)
  expect_equal(a$data, b$data)
})
