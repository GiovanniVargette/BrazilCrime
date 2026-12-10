library(testthat)
library(BrazilCrime)

test_that("get_sinesp_vde_data returns a data frame", {
  result <- get_sinesp_vde_data()
  expect_s3_class(result, "data.frame")
  print('Test data type')
})

test_that("get_sinesp_vde_data filters correctly by state", {
  result <- get_sinesp_vde_data(state = "SP")
  unique_states <- unique(result$uf)
  expect_true(all(unique_states == "SP"))
  print('Test state argument')
})

test_that("get_sinesp_vde_data filters correctly by city", {
  result <- get_sinesp_vde_data(state = "SP", city = "São Paulo")
  unique_cities <- tolower(unique(result$municipio))
  expect_true(all(unique_cities == "são paulo"))
  print('Test city argument')
})

test_that("get_sinesp_vde_data stops if city is selected without state", {
  expect_error(get_sinesp_vde_data(city = "São Paulo"), "To select a city, it is necessary to select a state first.")
  print('Test city and state arguments')
  })

test_that("get_sinesp_vde_data filters correctly by category", {
  result <- get_sinesp_vde_data(category = "vitimas")
  unique_categories <- unique(result$categoria)
  expect_true(all(unique_categories == "vitimas"))
  print('Test category argument')
})

test_that("get_sinesp_vde_data filters correctly by typology", {
  result <- get_sinesp_vde_data(category = "vitimas", typology = "Estupro")
  unique_typologies <- unique(result$evento)
  expect_true(all(unique_typologies == "Estupro"))
  print('Test typology argument')
})

test_that("get_sinesp_vde_data summarizes correctly by year", {
  mensal <- get_sinesp_vde_data(state = "AC", typology = "Homicídio doloso",
                                year = 2019:2020)
  anual <- get_sinesp_vde_data(state = "AC", typology = "Homicídio doloso",
                               year = 2019:2020, granularity = "year")

  expect_false("mes" %in% colnames(anual))
  expect_false("data" %in% colnames(anual))
  expect_true(all(c("ano", "n_meses") %in% colnames(anual)))
  expect_lt(nrow(anual), nrow(mensal))
  expect_true(all(anual$n_meses == 12))

  # uma linha por combinação de dimensões e ano
  chave <- setdiff(names(anual), c("feminino", "masculino", "nao_informado",
                                   "total", "total_peso", "total_vitima",
                                   "n_meses"))
  expect_equal(anyDuplicated(anual[chave]), 0)

  # a soma anual é igual à soma dos meses
  expect_equal(sum(anual$total_vitima, na.rm = TRUE),
               sum(mensal$total_vitima, na.rm = TRUE))
  # colunas sem contagem para o indicador continuam NA, não viram zero
  expect_true(all(is.na(anual$total_peso)))
})

test_that("get_sinesp_vde_data rejects an unknown granularity", {
  expect_error(get_sinesp_vde_data(state = "AC", granularity = "day"))
})
