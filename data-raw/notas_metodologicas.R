# Grava no pacote a tabela de notas metodológicas dos gestores estaduais.
#
# Uso (a partir da raiz do pacote):
#   Rscript data-raw/notas_metodologicas.R
#
# A tabela data-raw/notas_metodologicas.csv é mantida à mão, a partir da página
# do Ministério. Início ou fim em branco: a nota vale desde o começo ou até o
# fim da série. base_sinesp_vde.R também executa este script.

local({
  notas <- read.csv("data-raw/notas_metodologicas.csv", fileEncoding = "UTF-8",
                    colClasses = "character", na.strings = "")
  data_mes <- function(x) {
    as.Date(ifelse(is.na(x), NA, paste0(x, "-01")))
  }
  notas$inicio <- data_mes(notas$inicio)
  notas$fim <- data_mes(notas$fim)

  dados <- new.env()
  load("R/sysdata.rda", envir = dados)
  stopifnot(
    !anyNA(notas[c("uf", "evento", "tipo", "nota")]),
    all(notas$uf %in% dados$sinesp_vde_data$uf),
    all(notas$evento %in% dados$sinesp_vde_dicionario$evento),
    all(is.na(notas$inicio) | is.na(notas$fim) | notas$inicio <= notas$fim)
  )

  sinesp_vde_notas <- notas
  dados$sinesp_vde_notas <- notas
  save(list = ls(dados), envir = dados, file = "R/sysdata.rda",
       compress = "xz", version = 2)
  save(sinesp_vde_notas, file = "data/sinesp_vde_notas.rda",
       compress = "xz", version = 2)
})
