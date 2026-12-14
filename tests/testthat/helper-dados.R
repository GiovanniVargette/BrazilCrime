# Os testes baixam a base para uma pasta temporária, e não para o cache do
# usuário. Para testar com uma cópia local da release, defina
# BRAZILCRIME_DADOS_URL (por exemplo, file:///caminho/para/o/espelho).
options(BrazilCrime.cache_dir = file.path(tempdir(), "brazilcrime-cache"))

# Pula os testes que precisam da base completa quando ela não está disponível
# (no CRAN, sem internet ou antes da primeira release de dados).
skip_sem_base <- function() {
  if (!nzchar(Sys.getenv("BRAZILCRIME_DADOS_URL"))) testthat::skip_on_cran()
  if (is.null(suppressMessages(sinesp_vde_info()))) {
    testthat::skip("SINESP VDE database release not available")
  }
}

# Base completa da versão mais recente
base_completa <- function() {
  v <- BrazilCrime:::resolver_versao("latest")
  BrazilCrime:::ler_anos(v, v$anos)
}

# Cria uma release de teste em `pasta` a partir da amostra do pacote
criar_release <- function(pasta, versao, anos = 2015:2016,
                          pop = BrazilCrime:::sinesp_vde_amostra$pop) {
  amostra <- BrazilCrime:::sinesp_vde_amostra
  destino <- file.path(pasta, "download", versao)
  dir.create(destino, recursive = TRUE)
  arquivos <- character(0)
  for (a in anos) {
    arquivo <- sprintf("sinesp_vde_%d.rds", a)
    saveRDS(amostra$data[amostra$data$ano == a, ], file.path(destino, arquivo))
    arquivos <- c(arquivos, arquivo)
  }
  meta <- amostra$meta
  meta$versao <- versao
  meta$anos <- anos
  saveRDS(meta, file.path(destino, "sinesp_vde_meta.rds"))
  saveRDS(pop, file.path(destino, "sinesp_vde_pop.rds"))
  caminhos <- file.path(destino, c(arquivos, "sinesp_vde_meta.rds",
                                   "sinesp_vde_pop.rds"))
  manifesto <- data.frame(versao = versao, arquivo = basename(caminhos),
                          ano = c(anos, NA, NA), md5 = unname(tools::md5sum(caminhos)))
  utils::write.csv(manifesto, file.path(destino, "manifesto.csv"),
                   row.names = FALSE)
  dir.create(file.path(pasta, "download", "dados"), showWarnings = FALSE)
  file.copy(file.path(destino, "manifesto.csv"),
            file.path(pasta, "download", "dados", "manifesto.csv"),
            overwrite = TRUE)
  invisible(destino)
}
