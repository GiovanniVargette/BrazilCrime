# Grava os arquivos da release de dados e a amostra que acompanha o pacote.
#
# Define publicar_dados(), usada por base_sinesp_vde.R. A base completa não vai
# para o pacote: fica em releases do GitHub, uma por extração, com a etiqueta
# "dados-AAAA-MM-DD". Cada release tem os arquivos lidos pelo pacote R e pela
# biblioteca Python brazilcrime:
#   - sinesp_vde_<ano>.parquet ... linhas de um ano
#   - sinesp_vde_meta.json ....... sinesp_vde_info(): data da extração, período,
#                                  planilhas de origem, cobertura, dicionário,
#                                  notas e anos de população
#   - sinesp_vde_pop.parquet ..... população por município e UF (sinesp_vde_pop())
#   - manifesto_parquet.csv ...... arquivos, linhas, tamanho e md5 de cada um, e
#                                  a assinatura das planilhas de origem e da
#                                  população
# O manifesto também é enviado à release fixa "dados", que aponta para a versão
# mais recente (lida quando data_version = "latest").
#
# Os arquivos ficam em data-raw/release/<etiqueta>/ (ignorado pelo git), e a
# etiqueta nova é escrita em data-raw/release/NOVA para o workflow do GitHub
# Actions publicar.
#
# A amostra (Acre, todos os anos, com a população do Acre) vai para
# R/sysdata.rda, com cópias internas do dicionário e das notas, e permite usar o pacote sem internet com
# data_version = "amostra".

# gravar_meta_json(), a mesma função que o pacote usa nos testes
source("R/dados.R", encoding = "UTF-8", local = TRUE)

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

  # Um grupo de linhas por arquivo: com o padrão do nanoparquet (grupos
  # menores), cada ano ocupa 2,5 MB em vez de 0,3 MB.
  opcoes <- nanoparquet::parquet_options(num_rows_per_row_group = 1e7,
                                         compression_level = 19)
  gravar <- function(x, arquivo) {
    nanoparquet::write_parquet(as.data.frame(x), file.path(pasta, arquivo),
                               compression = "zstd", options = opcoes)
  }

  arquivos <- character(0)
  linhas <- integer(0)
  for (a in anos) {
    arquivo <- sprintf("sinesp_vde_%d.parquet", a)
    parte <- base[base$ano == a, , drop = FALSE]
    gravar(parte, arquivo)
    arquivos <- c(arquivos, arquivo)
    linhas <- c(linhas, nrow(parte))
  }
  gravar(pop, "sinesp_vde_pop.parquet")
  gravar_meta_json(meta, file.path(pasta, "sinesp_vde_meta.json"))

  caminhos <- file.path(pasta, c(arquivos, "sinesp_vde_pop.parquet",
                                 "sinesp_vde_meta.json"))
  manifesto <- data.frame(
    versao = versao,
    arquivo = basename(caminhos),
    ano = c(anos, NA, NA),
    linhas = c(linhas, nrow(pop), NA),
    bytes = file.size(caminhos),
    md5 = unname(tools::md5sum(caminhos)),
    assinatura = assinatura
  )
  utils::write.csv(manifesto, file.path(pasta, "manifesto_parquet.csv"),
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
