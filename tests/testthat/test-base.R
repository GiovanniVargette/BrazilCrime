# Testes da cópia da base embutida no pacote (objeto interno sinesp_vde_data).

base <- BrazilCrime:::sinesp_vde_data
dic <- BrazilCrime::sinesp_vde_dicionario

test_that("count columns are numeric and month is an integer", {
  contagens <- c("feminino", "masculino", "nao_informado",
                 "total", "total_peso", "total_vitima")
  expect_true(all(vapply(base[contagens], is.numeric, logical(1))))
  expect_type(base$mes, "integer")
  expect_true(all(base$mes %in% 1:12))
})

test_that("every indicator of the base is in the dictionary", {
  expect_setequal(unique(base$evento), dic$evento)
  expect_false(anyNA(dic$categoria))

  todos <- suppressMessages(get_sinesp_vde_data(year = 2024))
  expect_false(anyNA(todos$categoria))
})

test_that("previously uncategorised indicators can be filtered by category", {
  vitimas <- suppressMessages(get_sinesp_vde_data(state = "AC", category = "vitimas"))
  expect_true(all(c("Estupro de vulnerável", "Tentativa de feminicídio",
                    "Mortes no trânsito") %in% vitimas$evento))
})

test_that("breakdown columns are filled for the indicators that have them", {
  expect_gt(sum(!is.na(base$agente)), 0)
  expect_gt(sum(!is.na(base$faixa_etaria)), 0)
  expect_gt(sum(!is.na(base$arma)), 0)
  expect_false(anyNA(base$abrangencia))
})

test_that("there is one row per place, month, indicator and breakdown", {
  chave <- c("uf", "municipio", "ano", "mes", "evento", "abrangencia",
             "agente", "arma", "faixa_etaria")
  amostra <- base[base$uf %in% c("DF", "PR", "AC"), chave]
  expect_equal(anyDuplicated(amostra), 0)
})

test_that("every municipality has an IBGE code", {
  sem_codigo <- unique(base$municipio[is.na(base$cod_ibge)])
  expect_equal(sem_codigo, "NÃO INFORMADO")
  expect_true(all(nchar(na.omit(unique(base$cod_ibge))) == 7))
  # código de São Paulo
  expect_equal(unique(base$cod_ibge[base$uf == "SP" & base$municipio == "SÃO PAULO"]),
               3550308L)
})
