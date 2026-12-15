consulta <- function(...) suppressMessages(get_sinesp_vde_data(...))
homicidio <- "Homicídio doloso"

test_that("the sample has the population of Acre", {
  pop <- sinesp_vde_pop("amostra")
  expect_setequal(unique(pop$fonte), c("datasus", "ibge"))
  expect_equal(unique(pop$uf), "AC")
  df <- consulta(state = "AC", typology = homicidio, year = 2022,
                 granularity = "year", pop_source = "datasus",
                 data_version = "amostra")
  esperado <- pop$populacao[pop$fonte == "datasus" & pop$cod_ibge %in% 1200401 &
                              pop$ano == 2022]
  expect_equal(unique(df$populacao[df$cod_ibge %in% 1200401]), esperado)
})

# Os demais testes usam a base completa
skip_sem_base()

test_that("population table covers every municipality of the database", {
  pop <- suppressMessages(sinesp_vde_pop())
  expect_setequal(unique(pop$fonte), c("datasus", "ibge"))
  expect_equal(anyDuplicated(pop[c("fonte", "nivel", "uf", "cod_ibge", "ano")]), 0)
  expect_equal(length(unique(pop$uf)), 27)
  expect_true(all(pop$populacao > 0))
  base <- base_completa()
  expect_length(setdiff(na.omit(base$cod_ibge), pop$cod_ibge), 0)
  expect_setequal(sinesp_vde_info()$populacao$fonte, c("datasus", "ibge"))
})

test_that("no rates unless pop_source is given", {
  df <- consulta(state = "PE", typology = homicidio, year = 2022)
  expect_false(any(c("populacao", "pop_ano", "taxa_100mil") %in% names(df)))
  expect_error(get_sinesp_vde_data(state = "PE", pop_source = "censo"))
})

test_that("municipal rows use the population of the municipality", {
  df <- consulta(state = "PE", city = 2611606, typology = homicidio,
                 year = 2022, granularity = "year", pop_source = "ibge")
  pop <- suppressMessages(sinesp_vde_pop())
  esperado <- pop$populacao[pop$fonte == "ibge" & pop$cod_ibge %in% 2611606 &
                              pop$ano == 2022]
  expect_true(all(df$populacao == esperado))
  expect_equal(df$taxa_100mil, df$valor / esperado * 1e5)
  expect_equal(attr(df, "pop_fonte"), "ibge")
})

test_that("state rows and federal police rows use the state population", {
  df <- consulta(state = "SP", typology = "Roubo de veículo", year = 2020,
                 granularity = "year", pop_source = "datasus")
  pop <- suppressMessages(sinesp_vde_pop())
  esperado <- pop$populacao[pop$fonte == "datasus" & pop$nivel == "uf" &
                              pop$uf == "SP" & pop$ano == 2020]
  expect_true(all(df$populacao == esperado))
})

test_that("rows of unknown municipality have no population", {
  df <- consulta(state = "BA", typology = homicidio, year = 2021,
                 granularity = "year", pop_source = "datasus")
  sem <- df$nivel_territorial == "municipio nao informado"
  skip_if_not(any(sem))
  expect_true(all(is.na(df$populacao[sem])))
  expect_false(anyNA(df$populacao[!sem]))
})

test_that("years without population use the latest earlier year", {
  expect_message(
    df <- get_sinesp_vde_data(state = "AC", typology = homicidio, year = 2023,
                              granularity = "year", pop_source = "ibge"),
    "2023.*latest earlier year"
  )
  expect_true(all(df$pop_ano[!is.na(df$pop_ano)] == 2022))

  df <- consulta(state = "AC", typology = homicidio, year = 2023,
                 granularity = "year", pop_source = "datasus")
  expect_true(all(df$pop_ano[!is.na(df$pop_ano)] == 2023))
})

test_that("monthly rows use the population of the year", {
  expect_message(
    df <- get_sinesp_vde_data(state = "AC", city = "Rio Branco",
                              typology = homicidio, year = 2019,
                              pop_source = "datasus"),
    "not annualized"
  )
  expect_equal(length(unique(df$populacao)), 1)
})

test_that("rates by sex use the population by sex of DataSUS", {
  df <- consulta(state = "PE", city = 2611606, typology = "Feminicídio",
                 year = 2022, granularity = "year", pop_source = "datasus")
  pop <- suppressMessages(sinesp_vde_pop())
  mulheres <- pop$populacao_feminina[pop$fonte == "datasus" &
                                       pop$cod_ibge %in% 2611606 &
                                       pop$ano == 2022]
  expect_true(all(df$populacao_feminina == mulheres))
  expect_equal(df$taxa_feminina_100mil, df$feminino / mulheres * 1e5)

  expect_message(
    df <- get_sinesp_vde_data(state = "PE", city = 2611606,
                              typology = "Feminicídio", year = 2022,
                              granularity = "year", pop_source = "ibge"),
    "no population by sex"
  )
  expect_true(all(is.na(df$taxa_feminina_100mil)))
})
