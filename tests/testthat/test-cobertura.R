skip_sem_base()

test_that("sinesp_vde_info describes the copy of the database", {
  info <- sinesp_vde_info()
  expect_s3_class(info$extraido_em, "Date")
  expect_s3_class(info$periodo_fim, "Date")
  expect_equal(info$periodo_inicio, as.Date("2015-01-01"))
  base <- base_completa()
  expect_equal(info$linhas, nrow(base))
  expect_true(all(nchar(info$arquivos$sha256) == 64))
  expect_match(info$versao, "^dados-")
  ultimo <- max(base$ano * 100L + base$mes)
  expect_equal(format(info$periodo_fim, "%Y%m"), as.character(ultimo))
})

test_that("the query message states extraction date and coverage", {
  expect_message(
    get_sinesp_vde_data(state = "AC", year = 2020),
    "extracted on .* covering 2015-01 to"
  )
})

test_that("series that do not cover the requested period are flagged", {
  # A série de homicídio doloso do ES começa depois de janeiro de 2015
  cob <- sinesp_vde_info()$cobertura
  es <- cob[cob$uf == "ES" & cob$evento == "Homicídio doloso" &
              cob$abrangencia == "Estadual", ]
  expect_gt(es$primeiro_mes, as.Date("2015-01-01"))

  expect_message(
    df <- get_sinesp_vde_data(state = "ES", typology = "Homicídio doloso",
                              year = 2015),
    "do not cover the whole period"
  )
  expect_equal(attr(df, "cobertura")$uf, "ES")

  completo <- suppressMessages(
    get_sinesp_vde_data(state = "SP", typology = "Homicídio doloso", year = 2020)
  )
  expect_null(attr(completo, "cobertura"))
})

test_that("coverage table has one row per state, indicator and scope", {
  cob <- sinesp_vde_info()$cobertura
  expect_equal(anyDuplicated(cob[c("uf", "evento", "abrangencia")]), 0)
  expect_equal(length(unique(cob$uf)), 27)
  expect_true(all(cob$meses_com_dado + cob$meses_sem_dado > 0))
})
