# Download, cache e versões da base, com uma release de teste local
# (não precisam de internet).

com_release <- function(codigo) {
  pasta <- tempfile("releases")
  cache <- tempfile("cache")
  antigo <- options(BrazilCrime.data_url = paste0("file://", pasta),
                    BrazilCrime.cache_dir = cache)
  on.exit({
    options(antigo)
    rm(list = ls(BrazilCrime:::.sessao), envir = BrazilCrime:::.sessao)
  })
  rm(list = ls(BrazilCrime:::.sessao), envir = BrazilCrime:::.sessao)
  codigo(pasta, cache)
}

test_that("the latest version is downloaded and reused from the cache", {
  com_release(function(pasta, cache) {
    criar_release(pasta, "dados-2026-01-10")
    expect_message(
      df <- get_sinesp_vde_data(year = 2015, data_version = "latest"),
      "version \"dados-2026-01-10\""
    )
    expect_true(all(df$uf == "AC"))
    expect_true(all(df$ano == 2015))
    # só o ano pedido foi baixado
    expect_true(file.exists(file.path(cache, "dados-2026-01-10",
                                      "sinesp_vde_2015.parquet")))
    expect_false(file.exists(file.path(cache, "dados-2026-01-10",
                                       "sinesp_vde_2016.parquet")))
    expect_equal(sinesp_vde_cache()$versao, "dados-2026-01-10")
  })
})

test_that("a specific version can be requested", {
  com_release(function(pasta, cache) {
    criar_release(pasta, "dados-2026-01-10")
    criar_release(pasta, "dados-2026-02-10")
    expect_equal(sinesp_vde_info()$versao, "dados-2026-02-10")
    expect_equal(sinesp_vde_info("dados-2026-01-10")$versao, "dados-2026-01-10")
    expect_message(expect_null(sinesp_vde_info("dados-2020-01-01")),
                   "not found")
    expect_error(sinesp_vde_info("2026"), "data_version")
  })
})

test_that("without internet the most recent cached version is used", {
  com_release(function(pasta, cache) {
    criar_release(pasta, "dados-2026-01-10")
    suppressMessages(get_sinesp_vde_data(year = 2015))
    rm(list = ls(BrazilCrime:::.sessao), envir = BrazilCrime:::.sessao)
    unlink(pasta, recursive = TRUE)
    expect_message(
      df <- get_sinesp_vde_data(year = 2015),
      "using dados-2026-01-10, already downloaded"
    )
    expect_gt(nrow(df), 0)
  })
})

test_that("without internet and cache the functions return NULL", {
  com_release(function(pasta, cache) {
    expect_message(expect_null(get_sinesp_vde_data()), "Could not download")
    expect_message(expect_null(get_sinesp_vde_mvi()), "Could not download")
    expect_message(expect_null(sinesp_vde_info()), "Could not download")
  })
})

test_that("corrupted downloads are rejected", {
  com_release(function(pasta, cache) {
    destino <- criar_release(pasta, "dados-2026-01-10")
    writeLines("x", file.path(destino, "sinesp_vde_2016.parquet"))
    expect_message(expect_null(get_sinesp_vde_data(year = 2016)),
                   "data of 2016")
    expect_false(file.exists(file.path(cache, "dados-2026-01-10",
                                       "sinesp_vde_2016.parquet")))
  })
})

test_that("only the three most recent versions are kept", {
  com_release(function(pasta, cache) {
    for (v in sprintf("dados-2026-0%d-10", 1:4)) {
      criar_release(pasta, v)
      rm(list = ls(BrazilCrime:::.sessao), envir = BrazilCrime:::.sessao)
      suppressMessages(get_sinesp_vde_data(year = 2015))
    }
    expect_equal(sinesp_vde_cache()$versao,
                 sprintf("dados-2026-0%d-10", 4:2))
    expect_message(sinesp_vde_cache(clear = TRUE), "3 version")
    expect_equal(nrow(sinesp_vde_cache()), 0)
  })
})

test_that("metadata survive the round trip through JSON", {
  meta <- BrazilCrime:::sinesp_vde_amostra$meta
  arquivo <- tempfile(fileext = ".json")
  BrazilCrime:::gravar_meta_json(meta, arquivo)
  expect_equal(BrazilCrime:::ler_meta_json(arquivo), meta)
  # uma versão com um ano só continua com `anos` como vetor
  meta$anos <- 2015L
  meta$populacao <- meta$populacao[1, ]
  BrazilCrime:::gravar_meta_json(meta, arquivo)
  expect_equal(BrazilCrime:::ler_meta_json(arquivo), meta)
})

test_that("cached versions in the old format (.rds) are deleted", {
  com_release(function(pasta, cache) {
    criar_release(pasta, "dados-2026-01-10")
    antiga <- file.path(cache, "dados-2025-12-10")
    dir.create(antiga, recursive = TRUE)
    writeLines("x", file.path(antiga, "manifesto.csv"))
    suppressMessages(get_sinesp_vde_data(year = 2015))
    expect_false(dir.exists(antiga))
  })
})

test_that("the sample works offline", {
  ac <- suppressMessages(get_sinesp_vde_data(state = "AC", year = 2022,
                                             data_version = "amostra"))
  expect_true(all(ac$uf == "AC"))
  expect_error(
    suppressMessages(get_sinesp_vde_data(state = "SP", data_version = "amostra")),
    "Unknown value in `state`"
  )
  expect_equal(sinesp_vde_info("amostra")$versao, "amostra")
})

test_that("each version has its own population table", {
  com_release(function(pasta, cache) {
    pop <- BrazilCrime:::sinesp_vde_amostra$pop
    revisada <- pop
    revisada$populacao <- revisada$populacao * 2L
    criar_release(pasta, "dados-2020-01-01", pop = pop)
    criar_release(pasta, "dados-2020-02-01", pop = revisada)
    populacao <- function(versao) {
      suppressMessages(get_sinesp_vde_data(
        state = "AC", typology = "Homic\u00eddio doloso", year = 2015,
        granularity = "year", pop_source = "datasus", data_version = versao
      ))$populacao
    }
    expect_equal(populacao("dados-2020-02-01"), populacao("dados-2020-01-01") * 2L)
    expect_equal(nrow(sinesp_vde_pop("dados-2020-01-01")), nrow(pop))
    expect_equal(sinesp_vde_pop("dados-2020-02-01")$populacao, revisada$populacao)
  })
})
