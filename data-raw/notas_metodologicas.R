# Grava no pacote a tabela de notas metodológicas dos gestores estaduais e troca
# por NA os zeros dos períodos que os estados declaram indisponíveis.
#
# Uso (a partir da raiz do pacote):
#   Rscript data-raw/notas_metodologicas.R
#
# A tabela data-raw/notas_metodologicas.csv é mantida à mão, a partir da página
# do Ministério. Início ou fim em branco: a nota vale desde o começo ou até o
# fim da série. base_sinesp_vde.R também executa este script.

local({
  notas <- read.csv("data-raw/notas_metodologicas.csv", encoding = "UTF-8",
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

  # ---- Zeros de períodos indisponíveis --------------------------------------
  # A fonte grava zero onde o estado declara não ter o dado. Só a linha com
  # todas as contagens nulas vira NA: contagens maiores que zero são mantidas.
  # As notas são estaduais e não valem para as polícias federais.
  base <- dados$sinesp_vde_data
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
  dados$sinesp_vde_data <- base
  message(sum(trocar), " linhas com zero em período indisponível viraram NA.")

  # A cobertura das séries afetadas muda junto
  afetadas <- unique(base[trocar, c("uf", "evento", "abrangencia")])
  cob <- dados$sinesp_vde_cobertura
  for (i in seq_len(nrow(afetadas))) {
    a <- afetadas[i, ]
    linhas <- base$uf == a$uf & base$evento == a$evento &
      base$abrangencia == a$abrangencia
    com_dado <- rowSums(!is.na(base[linhas, contagens])) > 0
    meses <- unique(mes[linhas])
    meses_com <- sort(unique(mes[linhas][com_dado]))
    j <- cob$uf == a$uf & cob$evento == a$evento &
      cob$abrangencia == a$abrangencia
    cob$primeiro_mes[j] <- if (length(meses_com)) min(meses_com) else as.Date(NA)
    cob$ultimo_mes[j] <- if (length(meses_com)) max(meses_com) else as.Date(NA)
    cob$meses_com_dado[j] <- length(meses_com)
    cob$meses_sem_dado[j] <- length(meses) - length(meses_com)
  }
  dados$sinesp_vde_cobertura <- cob
  sinesp_vde_cobertura <- cob
  save(sinesp_vde_cobertura, file = "data/sinesp_vde_cobertura.rda",
       compress = "xz", version = 3)

  sinesp_vde_notas <- notas
  dados$sinesp_vde_notas <- notas
  save(list = ls(dados), envir = dados, file = "R/sysdata.rda",
       compress = "xz", version = 3)
  save(sinesp_vde_notas, file = "data/sinesp_vde_notas.rda",
       compress = "xz", version = 3)
})
