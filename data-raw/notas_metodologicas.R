# Notas metodológicas dos gestores estaduais.
#
# Define ler_notas() e aplicar_notas(), usadas por base_sinesp_vde.R. Depois de
# editar data-raw/notas_metodologicas.csv, rode de novo a atualização da base
# com as planilhas já baixadas:
#   BRAZILCRIME_USAR_CACHE=1 BRAZILCRIME_FORCAR=1 Rscript data-raw/base_sinesp_vde.R
#
# A tabela é mantida à mão, a partir da página do Ministério. Início ou fim em
# branco: a nota vale desde o começo ou até o fim da série.

ler_notas <- function(base, dicionario) {
  notas <- read.csv("data-raw/notas_metodologicas.csv", encoding = "UTF-8",
                    colClasses = "character", na.strings = "")
  data_mes <- function(x) {
    as.Date(ifelse(is.na(x), NA, paste0(x, "-01")))
  }
  notas$inicio <- data_mes(notas$inicio)
  notas$fim <- data_mes(notas$fim)
  stopifnot(
    !anyNA(notas[c("uf", "evento", "tipo", "nota")]),
    all(notas$uf %in% base$uf),
    all(notas$evento %in% dicionario$evento),
    all(is.na(notas$inicio) | is.na(notas$fim) | notas$inicio <= notas$fim)
  )
  notas
}

# Troca por NA os zeros dos períodos que os estados declaram indisponíveis e
# recalcula a cobertura das séries afetadas. Devolve list(base, cobertura).
aplicar_notas <- function(base, cobertura, notas) {
  # A fonte grava zero onde o estado declara não ter o dado. Só a linha com
  # todas as contagens nulas vira NA: contagens maiores que zero são mantidas.
  # As notas são estaduais e não valem para as polícias federais.
  contagens <- c("feminino", "masculino", "nao_informado", "total",
                 "total_peso", "total_vitima")
  mes <- as.Date(sprintf("%d-%02d-01", base$ano, base$mes))
  zerada <- rowSums(base[contagens] != 0, na.rm = TRUE) == 0 &
    rowSums(!is.na(base[contagens])) > 0
  trocar <- rep(FALSE, nrow(base))
  for (i in which(notas$tipo == "indisponivel")) {
    n <- notas[i, ]
    trocar <- trocar | (
      zerada & base$uf == n$uf & base$evento == n$evento &
        base$abrangencia == "Estadual" &
        (is.na(n$inicio) | mes >= n$inicio) & (is.na(n$fim) | mes <= n$fim)
    )
  }
  for (coluna in contagens) base[[coluna]][trocar] <- NA
  message(sum(trocar), " linhas com zero em período indisponível viraram NA.")

  # A cobertura das séries afetadas muda junto
  afetadas <- unique(base[trocar, c("uf", "evento", "abrangencia")])
  for (i in seq_len(nrow(afetadas))) {
    a <- afetadas[i, ]
    linhas <- base$uf == a$uf & base$evento == a$evento &
      base$abrangencia == a$abrangencia
    com_dado <- rowSums(!is.na(base[linhas, contagens])) > 0
    meses <- unique(mes[linhas])
    meses_com <- sort(unique(mes[linhas][com_dado]))
    j <- cobertura$uf == a$uf & cobertura$evento == a$evento &
      cobertura$abrangencia == a$abrangencia
    cobertura$primeiro_mes[j] <- if (length(meses_com)) min(meses_com) else as.Date(NA)
    cobertura$ultimo_mes[j] <- if (length(meses_com)) max(meses_com) else as.Date(NA)
    cobertura$meses_com_dado[j] <- length(meses_com)
    cobertura$meses_sem_dado[j] <- length(meses) - length(meses_com)
  }
  list(base = base, cobertura = cobertura)
}
