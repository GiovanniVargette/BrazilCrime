# Grava os arquivos da release de dados e a amostra que acompanha o pacote.
#
# Define publicar_dados(), usada por base_sinesp_vde.R. A base completa não vai
# para o pacote: fica em releases do GitHub, uma por extração, com a etiqueta
# "dados-AAAA-MM-DD". Cada release tem:
#   - sinesp_vde_<ano>.rds ... linhas de um ano
#   - sinesp_vde_meta.rds .... sinesp_vde_info(): data da extração, período,
#                              planilhas de origem, cobertura, dicionário, notas
#                              e anos de população
#   - sinesp_vde_pop.rds ..... população por município e UF (sinesp_vde_pop())
#   - manifesto.csv .......... arquivos, linhas, tamanho e md5 de cada um, e a
#                              assinatura das planilhas de origem e da população
# O manifesto também é enviado à release fixa "dados", que aponta para a versão
# mais recente (o pacote lê dela quando data_version = "latest").
#
# Para a biblioteca Python (brazilcrime), que não lê .rds com rapidez, cada
# release traz também os mesmos dados em formatos abertos (gravar_parquet()):
#   - sinesp_vde_<ano>.parquet ... linhas de um ano
#   - sinesp_vde_pop.parquet ..... população
#   - sinesp_vde_meta.json ....... metadados (tabelas em colunas, datas ISO)
#   - manifesto_parquet.csv ...... manifesto desses arquivos, no mesmo formato
# O manifesto é separado para não mudar o que as versões do pacote R já
# publicadas leem de manifesto.csv.
#
# Os arquivos ficam em data-raw/release/<etiqueta>/ (ignorado pelo git), e a
# etiqueta nova é escrita em data-raw/release/NOVA para o workflow do GitHub
# Actions publicar.
#
# A amostra (Acre, todos os anos, com a população do Acre) vai para
# R/sysdata.rda, com cópias internas do dicionário e das notas, e permite usar o pacote sem internet com
# data_version = "amostra".

publicar_dados <- function(base, meta, dicionario, notas, pop, assinatura,
                           destino = "data-raw/release",
                           uf_amostra = "AC") {
  versao <- paste0("dados-", format(meta$extraido_em, "%Y-%m-%d"))
  pasta <- file.path(destino, versao)
  unlink(pasta, recursive = TRUE)
  dir.create(pasta, recursive = TRUE)

  anos <- sort(unique(base$ano))
  meta$versao <- versao
  meta$anos <- anos
  meta$dicionario <- dicionario
  meta$notas <- notas

  arquivos <- character(0)
  linhas <- integer(0)
  for (a in anos) {
    arquivo <- sprintf("sinesp_vde_%d.rds", a)
    parte <- base[base$ano == a, , drop = FALSE]
    rownames(parte) <- NULL
    saveRDS(parte, file.path(pasta, arquivo), compress = "xz", version = 3)
    arquivos <- c(arquivos, arquivo)
    linhas <- c(linhas, nrow(parte))
  }
  saveRDS(meta, file.path(pasta, "sinesp_vde_meta.rds"), compress = "xz",
          version = 3)
  saveRDS(pop, file.path(pasta, "sinesp_vde_pop.rds"), compress = "xz",
          version = 3)

  caminhos <- file.path(pasta, c(arquivos, "sinesp_vde_meta.rds",
                                 "sinesp_vde_pop.rds"))
  manifesto <- data.frame(
    versao = versao,
    arquivo = basename(caminhos),
    ano = c(anos, NA, NA),
    linhas = c(linhas, NA, nrow(pop)),
    bytes = file.size(caminhos),
    md5 = unname(tools::md5sum(caminhos)),
    assinatura = assinatura
  )
  utils::write.csv(manifesto, file.path(pasta, "manifesto.csv"),
                   row.names = FALSE)
  writeLines(c(
    paste0("Base do Sinesp VDE extraída em ", format(meta$extraido_em), ","),
    paste0("cobrindo ", format(meta$periodo_inicio, "%Y-%m"), " a ",
           format(meta$periodo_fim, "%Y-%m"), "."),
    "",
    "Use no R com:",
    "",
    paste0("    get_sinesp_vde_data(data_version = \"", versao, "\")"),
    "",
    "e no Python com:",
    "",
    paste0("    brazilcrime.get_sinesp_vde_data(data_version=\"", versao, "\")")
  ), file.path(pasta, "NOTAS.md"))
  gravar_parquet(pasta)
  writeLines(versao, file.path(destino, "NOVA"))

  # Amostra embutida no pacote
  amostra <- base[base$uf == uf_amostra, , drop = FALSE]
  rownames(amostra) <- NULL
  meta_amostra <- meta
  meta_amostra$versao <- "amostra"
  meta_amostra$cobertura <- meta$cobertura[meta$cobertura$uf == uf_amostra, ]
  meta_amostra$linhas <- nrow(amostra)
  pop_amostra <- pop[pop$uf == uf_amostra, , drop = FALSE]
  sinesp_vde_amostra <- list(data = amostra, meta = meta_amostra,
                             pop = pop_amostra)
  sinesp_vde_dicionario <- dicionario
  sinesp_vde_notas <- notas
  save(sinesp_vde_amostra, sinesp_vde_dicionario, sinesp_vde_notas,
       file = "R/sysdata.rda", compress = "xz", version = 3)
  save(sinesp_vde_dicionario, file = "data/sinesp_vde_dicionario.rda",
       compress = "xz", version = 3)
  save(sinesp_vde_notas, file = "data/sinesp_vde_notas.rda",
       compress = "xz", version = 3)

  message("Release ", versao, " gravada em ", pasta, " (",
          round(sum(manifesto$bytes) / 2^20, 1), " MB).")
  invisible(versao)
}

# Grava, ao lado dos .rds de uma release, as cópias em Parquet e JSON lidas pela
# biblioteca Python, e o manifesto delas. Lê só os arquivos da pasta, então
# também serve para acrescentar esses arquivos a uma release já publicada:
#   gh release download dados-AAAA-MM-DD -D pasta
#   gravar_parquet("pasta")
#   gh release upload dados-AAAA-MM-DD pasta/*.parquet pasta/*.json \
#     pasta/manifesto_parquet.csv
gravar_parquet <- function(pasta) {
  # Um grupo de linhas por arquivo: com o padrão do nanoparquet (grupos
  # menores), cada ano ocupa 2,5 MB em vez de 0,3 MB.
  opcoes <- nanoparquet::parquet_options(num_rows_per_row_group = 1e7,
                                         compression_level = 19)
  manifesto <- utils::read.csv(file.path(pasta, "manifesto.csv"),
                               stringsAsFactors = FALSE)
  anuais <- manifesto[!is.na(manifesto$ano), , drop = FALSE]
  arquivos <- character(0)
  for (i in seq_len(nrow(anuais))) {
    parte <- as.data.frame(readRDS(file.path(pasta, anuais$arquivo[i])))
    arquivo <- sub("\\.rds$", ".parquet", anuais$arquivo[i])
    nanoparquet::write_parquet(parte, file.path(pasta, arquivo),
                               compression = "zstd", options = opcoes)
    arquivos <- c(arquivos, arquivo)
  }
  pop <- as.data.frame(readRDS(file.path(pasta, "sinesp_vde_pop.rds")))
  nanoparquet::write_parquet(pop, file.path(pasta, "sinesp_vde_pop.parquet"),
                             compression = "zstd", options = opcoes)
  meta <- readRDS(file.path(pasta, "sinesp_vde_meta.rds"))
  meta[] <- lapply(meta, function(x) {
    if (is.data.frame(x)) as.data.frame(x) else x
  })
  json <- jsonlite::toJSON(meta, dataframe = "columns", Date = "ISO8601",
                           na = "null", null = "null", digits = NA,
                           auto_unbox = TRUE, pretty = TRUE)
  # `anos` é sempre uma lista, mesmo com um ano só
  meta_json <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  meta_json$anos <- as.list(meta$anos)
  writeLines(jsonlite::toJSON(meta_json, auto_unbox = TRUE, null = "null",
                              digits = NA, pretty = TRUE),
             file.path(pasta, "sinesp_vde_meta.json"), useBytes = TRUE)

  caminhos <- file.path(pasta, c(arquivos, "sinesp_vde_pop.parquet",
                                 "sinesp_vde_meta.json"))
  manifesto_parquet <- data.frame(
    versao = manifesto$versao[1],
    arquivo = basename(caminhos),
    ano = c(anuais$ano, NA, NA),
    linhas = c(anuais$linhas, nrow(pop), NA),
    bytes = file.size(caminhos),
    md5 = unname(tools::md5sum(caminhos)),
    assinatura = manifesto$assinatura[1]
  )
  utils::write.csv(manifesto_parquet, file.path(pasta, "manifesto_parquet.csv"),
                   row.names = FALSE)
  invisible(manifesto_parquet)
}
