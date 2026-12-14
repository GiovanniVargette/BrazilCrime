skip_sem_base()

mvi <- function(...) suppressMessages(get_sinesp_vde_mvi(...))

test_that("MVI adds up the five components of the state police", {
  m <- mvi(state = "SP", year = 2023)
  expect_equal(m$indicador, "MVI")
  comp <- c("homicidio_doloso", "feminicidio", "latrocinio",
            "lesao_corporal_seguida_de_morte", "morte_intervencao_agente")
  expect_equal(m$valor, sum(m[comp]))

  d <- suppressMessages(get_sinesp_vde_data(
    state = "SP", year = 2023, granularity = "year",
    typology = "Morte por intervenção de Agente do Estado"
  ))
  expect_equal(m$morte_intervencao_agente,
               sum(d$valor[d$abrangencia == "Estadual"]))
})

test_that("state totals include victims of unknown municipality", {
  d <- suppressMessages(get_sinesp_vde_data(
    state = "BA", year = 2022, granularity = "year",
    typology = "Homicídio doloso"
  ))
  m <- mvi(state = "BA", year = 2022)
  expect_equal(m$homicidio_doloso, sum(d$valor[d$abrangencia == "Estadual"]))
})

test_that("municipal level gives CVLI without deaths by state agents", {
  m <- mvi(state = "PE", city = "Recife", year = 2023)
  expect_equal(m$indicador, "CVLI")
  expect_false("morte_intervencao_agente" %in% names(m))
  expect_equal(m$cod_ibge, 2611606)
})

test_that("months with a missing component have no total", {
  m <- mvi(state = "MT", year = 2016:2019)
  expect_true(all(is.na(m$valor[m$ano <= 2018])))
  expect_equal(m$n_meses[m$ano <= 2018], c(0L, 0L, 0L))
  expect_equal(m$n_meses[m$ano == 2019], 12L)
})

test_that("monthly totals add up to the yearly total", {
  ano <- mvi(state = "AC", year = 2022)
  mes <- mvi(state = "AC", year = 2022, granularity = "month")
  expect_equal(nrow(mes), 12)
  expect_equal(sum(mes$valor), ano$valor)
  expect_equal(mes$feminino + mes$masculino <= mes$valor, rep(TRUE, 12))
})

test_that("rates use the population of the state or municipality", {
  m <- mvi(state = "AC", year = 2022, pop_source = "datasus")
  pop <- suppressMessages(sinesp_vde_pop())
  esperado <- pop$populacao[pop$fonte == "datasus" & pop$nivel == "uf" &
                              pop$uf == "AC" & pop$ano == 2022]
  expect_equal(m$taxa_100mil, m$valor / esperado * 1e5)
  expect_false(is.na(m$taxa_feminina_100mil))
})
