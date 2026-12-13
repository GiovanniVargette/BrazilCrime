skip_sem_base()

consulta <- function(...) suppressMessages(get_sinesp_vde_data(...))

test_that("notes refer to existing states and indicators", {
  notas <- BrazilCrime::sinesp_vde_notas
  expect_true(all(notas$evento %in% BrazilCrime::sinesp_vde_dicionario$evento))
  expect_s3_class(notas$inicio, "Date")
  expect_equal(anyDuplicated(notas), 0)
})

test_that("periods reported as unavailable are flagged", {
  expect_message(
    df <- get_sinesp_vde_data(state = "MT", typology = "Feminic\u00eddio", year = 2016),
    "unavailable.*MT Feminic"
  )
  expect_equal(attr(df, "notas")$tipo, "indisponivel")
})

test_that("notes outside the requested years or state are not shown", {
  expect_null(attr(
    consulta(state = "MT", typology = "Feminic\u00eddio", year = 2022), "notas"
  ))
  expect_null(attr(
    consulta(state = "SP", typology = "Feminic\u00eddio"), "notas"
  ))
})

test_that("notes without dates apply to every year, also by year", {
  df <- consulta(state = "RJ", typology = "Roubo de carga", year = 2023,
                 granularity = "year")
  expect_true("data de contagem" %in% attr(df, "notas")$tipo)
})

test_that("zeros in periods reported as unavailable are NA", {
  mt <- function(ano) {
    consulta(state = "MT", typology = "Feminic\u00eddio", year = ano)$valor
  }
  expect_true(all(is.na(mt(2016))))
  expect_false(anyNA(mt(2022)))

  # contagens maiores que zero s\u00e3o mantidas
  to <- consulta(state = "TO", typology = "Estupro de vulner\u00e1vel", year = 2019)
  expect_gt(sum(to$valor, na.rm = TRUE), 0)
})
