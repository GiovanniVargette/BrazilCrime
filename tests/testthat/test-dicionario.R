skip_sem_base()

dic <- BrazilCrime::sinesp_vde_dicionario

consulta <- function(...) suppressMessages(get_sinesp_vde_data(...))

test_that("`valor` holds the count that applies to each indicator", {
  df <- consulta(state = "SP", year = 2023)

  vit <- df[df$evento == "Homicídio doloso", ]
  expect_equal(vit$valor, as.numeric(vit$total_vitima))
  expect_true(all(vit$unidade == "vítimas"))

  oc <- df[df$evento == "Roubo de veículo", ]
  expect_equal(oc$valor, as.numeric(oc$total))
  expect_true(all(oc$unidade == "ocorrências"))

  kg <- df[df$evento == "Apreensão de Maconha", ]
  expect_equal(kg$valor, kg$total_peso)
  expect_true(all(kg$unidade == "kg"))
})

test_that("`valor` is summed in yearly data", {
  mensal <- consulta(state = "RJ", typology = "Roubo de carga", year = 2022)
  anual <- consulta(state = "RJ", typology = "Roubo de carga", year = 2022,
                    granularity = "year")
  expect_equal(sum(anual$valor, na.rm = TRUE), sum(mensal$valor, na.rm = TRUE))
})

test_that("`nivel_territorial` identifies state totals", {
  df <- consulta(state = "MG", year = 2023)

  so_uf <- dic$evento[dic$nivel_territorial == "uf"]
  expect_true(all(df$nivel_territorial[df$evento %in% so_uf] == "uf"))
  expect_true(all(is.na(df$cod_ibge[df$nivel_territorial == "uf"])))

  municipal <- df[df$nivel_territorial == "municipio", ]
  expect_false(anyNA(municipal$cod_ibge))
  expect_true(all(municipal$evento %in% dic$evento[dic$nivel_territorial == "municipio"]))

  expect_setequal(unique(df$nivel_territorial),
                  c("uf", "municipio", "municipio nao informado"))
})

test_that("`city` accepts IBGE codes", {
  por_nome <- consulta(state = "SP", city = "SÃO PAULO", year = 2022)
  por_codigo <- consulta(city = 3550308, year = 2022)
  expect_equal(por_codigo, por_nome, ignore_attr = TRUE)
  expect_true(all(por_codigo$cod_ibge == 3550308))
})

test_that("asking a city for a state-level indicator warns", {
  expect_warning(
    df <- consulta(state = "SP", city = "SÃO PAULO", typology = "Roubo de veículo"),
    "only available as state totals"
  )
  expect_equal(nrow(df), 0)

  expect_no_warning(
    consulta(state = "SP", city = "SÃO PAULO", typology = "Homicídio doloso")
  )
})
