skip_sem_base()

consulta <- function(...) suppressMessages(get_sinesp_vde_data(...))

test_that("names are matched ignoring case and accents", {
  a <- consulta(state = "sp", city = "sao paulo",
                typology = "homicidio doloso", year = 2021)
  b <- consulta(state = "SP", city = "SÃO PAULO",
                typology = "Homicídio doloso", year = 2021)
  expect_gt(nrow(a), 0)
  expect_equal(a, b, ignore_attr = TRUE)

  expect_gt(nrow(consulta(state = "AC", category = "VITIMAS", year = 2021)), 0)
})

test_that("unknown values are errors instead of empty results", {
  expect_error(consulta(state = "XX"), "Unknown value in `state`")
  expect_error(consulta(typology = "Homicidio dolozo"),
               "Did you mean: Homicídio doloso")
  expect_error(consulta(category = "crimes"), "Unknown value in `category`")
  expect_error(consulta(state = "SP", city = "Springfield"),
               "Unknown value in `city`")
  expect_error(consulta(city = 9999999), "Unknown IBGE municipality code")
  expect_error(consulta(year = 1999), "`year` must be")
})

test_that("a city must exist in the selected state", {
  expect_error(consulta(state = "RJ", city = "Campinas"), "Unknown value in `city`")
})

test_that("year aceita anos escritos como texto", {
  expect_equal(
    suppressMessages(get_sinesp_vde_data(state = "AC", year = "2021")),
    suppressMessages(get_sinesp_vde_data(state = "AC", year = 2021))
  )
  expect_error(suppressMessages(get_sinesp_vde_data(year = "abc")), "`year` must be")
})
