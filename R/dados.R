# Acesso à base completa, publicada em releases do GitHub.
#
# Cada extração da fonte é uma release com a etiqueta "dados-AAAA-MM-DD", com
# um arquivo Parquet por ano (sinesp_vde_<ano>.parquet), a tabela de população
# (sinesp_vde_pop.parquet), os metadados em JSON (sinesp_vde_meta.json) e um
# manifesto com o md5 de cada arquivo (manifesto_parquet.csv). Os mesmos
# arquivos são lidos pela biblioteca Python brazilcrime. A release fixa "dados"
# guarda o manifesto da versão mais recente. Os arquivos baixados ficam no
# cache do usuário (tools::R_user_dir()), uma pasta por versão; só as versões
# mais recentes são mantidas.
#
# As primeiras releases traziam arquivos .rds e o manifesto.csv, lidos pelas
# versões de desenvolvimento anteriores. A release "dados-2026-12-10" é a
# última com eles, e o manifesto.csv da release fixa "dados" continua
# apontando para ela.

repo_dados <- "GiovanniVargette/BrazilCrime"
versoes_no_cache <- 3
manifesto_dados <- "manifesto_parquet.csv"

# Estado da sessão: manifesto da versão mais recente e arquivos já lidos
.sessao <- new.env(parent = emptyenv())

data_url <- function() {
  url <- getOption("BrazilCrime.data_url", Sys.getenv("BRAZILCRIME_DADOS_URL"))
  if (!nzchar(url)) url <- paste0("https://github.com/", repo_dados, "/releases")
  sub("/+$", "", url)
}

cache_dir <- function() {
  getOption("BrazilCrime.cache_dir", tools::R_user_dir("BrazilCrime", "cache"))
}

# Baixa `url` em `destino`. Devolve TRUE ou FALSE, sem erro nem aviso.
baixar <- function(url, destino) {
  antigo <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(antigo))
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    utils::download.file(url, tmp, mode = "wb", quiet = TRUE) == 0,
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!ok || !file.exists(tmp) || file.size(tmp) == 0) return(FALSE)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  file.copy(tmp, destino, overwrite = TRUE)
}

ler_manifesto <- function(arquivo) {
  m <- tryCatch(utils::read.csv(arquivo, stringsAsFactors = FALSE),
                error = function(e) NULL, warning = function(w) NULL)
  if (is.null(m) || !all(c("versao", "arquivo", "md5") %in% names(m))) {
    return(NULL)
  }
  m
}

versoes_em_cache <- function() {
  pastas <- list.dirs(cache_dir(), full.names = FALSE, recursive = FALSE)
  pastas <- pastas[grepl("^dados-", pastas)]
  pastas <- pastas[file.exists(file.path(cache_dir(), pastas, manifesto_dados))]
  sort(pastas, decreasing = TRUE)
}

# Apaga as versões mais antigas do cache, mantendo `versoes_no_cache`, e as
# pastas de versões no formato antigo (.rds), sem o manifesto atual.
limpar_versoes_antigas <- function(manter) {
  versoes <- versoes_em_cache()
  antigas <- setdiff(versoes[-seq_len(min(length(versoes), versoes_no_cache))],
                     manter)
  pastas <- list.dirs(cache_dir(), full.names = FALSE, recursive = FALSE)
  formato_antigo <- setdiff(pastas[grepl("^dados-", pastas)],
                            c(versoes, manter))
  unlink(file.path(cache_dir(), c(antigas, formato_antigo)), recursive = TRUE)
}

aviso_sem_dados <- function(detalhe) {
  message(
    "Could not download the SINESP VDE database (", detalhe, "). ",
    "Check your internet connection and try again, or use ",
    "data_version = \"amostra\" for the sample bundled with the package (Acre)."
  )
  NULL
}

# Resolve a versão pedida: "amostra", "latest" ou uma etiqueta "dados-...".
# Devolve list(versao, manifesto, anos) ou NULL, com mensagem, se não houver
# como obter o manifesto.
resolver_versao <- function(data_version) {
  if (!is.character(data_version) || length(data_version) != 1 ||
      is.na(data_version)) {
    stop("`data_version` must be \"latest\", \"amostra\" or a version such as ",
         "\"dados-2026-12-10\".", call. = FALSE)
  }
  if (data_version == "amostra") {
    return(list(versao = "amostra",
                anos = sort(unique(sinesp_vde_amostra$data$ano))))
  }

  if (data_version == "latest") {
    if (!is.null(.sessao$latest)) return(.sessao$latest)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp))
    m <- if (baixar(paste0(data_url(), "/download/dados/", manifesto_dados), tmp)) {
      ler_manifesto(tmp)
    }
    if (is.null(m)) {
      # Sem internet: usa a versão mais recente já baixada
      em_cache <- versoes_em_cache()
      if (length(em_cache) == 0) {
        return(aviso_sem_dados("the list of versions is not available"))
      }
      message("Could not check for a newer version of the database; using ",
              em_cache[1], ", already downloaded.")
      data_version <- em_cache[1]
    } else {
      pasta <- file.path(cache_dir(), m$versao[1])
      dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
      file.copy(tmp, file.path(pasta, manifesto_dados), overwrite = TRUE)
      limpar_versoes_antigas(manter = m$versao[1])
      data_version <- m$versao[1]
    }
    v <- resolver_versao(data_version)
    .sessao$latest <- v
    return(v)
  }

  if (!grepl("^dados-\\d{4}-\\d{2}-\\d{2}$", data_version)) {
    stop("`data_version` must be \"latest\", \"amostra\" or a version such as ",
         "\"dados-2026-12-10\".", call. = FALSE)
  }
  local <- file.path(cache_dir(), data_version, manifesto_dados)
  if (!file.exists(local)) {
    url <- paste0(data_url(), "/download/", data_version, "/", manifesto_dados)
    if (!baixar(url, local)) {
      return(aviso_sem_dados(paste0("version ", data_version,
                                    " not found or no internet connection")))
    }
  }
  m <- ler_manifesto(local)
  if (is.null(m)) {
    unlink(local)
    return(aviso_sem_dados(paste0("invalid list of files for ", data_version)))
  }
  list(versao = data_version, manifesto = m,
       anos = sort(stats::na.omit(m$ano)))
}

# Caminho local de um arquivo da versão, baixando-o se preciso. NULL se falhar.
arquivo_da_versao <- function(v, arquivo) {
  local <- file.path(cache_dir(), v$versao, arquivo)
  md5 <- v$manifesto$md5[v$manifesto$arquivo == arquivo]
  if (length(md5) != 1) return(NULL)
  if (file.exists(local) && unname(tools::md5sum(local)) == md5) return(local)
  url <- paste0(data_url(), "/download/", v$versao, "/", arquivo)
  if (!baixar(url, local)) return(NULL)
  if (unname(tools::md5sum(local)) != md5) {
    unlink(local)
    return(NULL)
  }
  local
}

# Lê um arquivo da versão (Parquet ou JSON) e guarda na sessão
ler_arquivo <- function(v, arquivo, ler) {
  chave <- paste(v$versao, arquivo)
  if (!is.null(.sessao[[chave]])) return(.sessao[[chave]])
  local <- arquivo_da_versao(v, arquivo)
  if (is.null(local)) return(NULL)
  x <- ler(local)
  .sessao[[chave]] <- x
  x
}

ler_parquet <- function(arquivo) {
  dplyr::as_tibble(nanoparquet::read_parquet(arquivo))
}

# Metadados em JSON: valores simples, datas em ISO 8601 e tabelas gravadas
# coluna a coluna. Também lidos pela biblioteca Python.
colunas_de_data <- list(cobertura = c("primeiro_mes", "ultimo_mes"),
                        notas = c("inicio", "fim"))

gravar_meta_json <- function(meta, arquivo) {
  meta[] <- lapply(names(meta), function(n) {
    x <- meta[[n]]
    if (is.data.frame(x)) return(as.list(as.data.frame(x)))
    if (n != "anos" && length(x) == 1) return(jsonlite::unbox(x))
    x
  })
  json <- jsonlite::toJSON(meta, Date = "ISO8601", na = "null", null = "null",
                           digits = NA, pretty = TRUE)
  writeLines(enc2utf8(json), arquivo, useBytes = TRUE)
}

ler_meta_json <- function(arquivo) {
  meta <- jsonlite::fromJSON(arquivo, simplifyVector = TRUE,
                             simplifyDataFrame = FALSE)
  for (n in c("extraido_em", "periodo_inicio", "periodo_fim")) {
    if (!is.null(meta[[n]])) meta[[n]] <- as.Date(meta[[n]])
  }
  for (n in names(meta)) {
    if (!is.list(meta[[n]])) next
    colunas <- lapply(meta[[n]], function(x) {
      if (is.list(x)) unlist(lapply(x, function(y) if (is.null(y)) NA else y)) else x
    })
    tabela <- as.data.frame(colunas, stringsAsFactors = FALSE,
                            check.names = FALSE)
    for (col in colunas_de_data[[n]]) {
      tabela[[col]] <- as.Date(tabela[[col]])
    }
    meta[[n]] <- tabela
  }
  meta
}

# Metadados da versão (sinesp_vde_info()). NULL, com mensagem, se falhar.
ler_meta <- function(v) {
  if (v$versao == "amostra") return(sinesp_vde_amostra$meta)
  meta <- ler_arquivo(v, "sinesp_vde_meta.json", ler_meta_json)
  if (is.null(meta)) return(aviso_sem_dados(paste("metadata of", v$versao)))
  meta
}

# Tabela de população da versão. NULL, com mensagem, se falhar.
ler_pop <- function(v) {
  if (v$versao == "amostra") return(sinesp_vde_amostra$pop)
  pop <- ler_arquivo(v, "sinesp_vde_pop.parquet", ler_parquet)
  if (is.null(pop)) return(aviso_sem_dados(paste("population of", v$versao)))
  pop
}

# Linhas dos anos pedidos. NULL, com mensagem, se algum arquivo falhar.
#
# `filtro`, se dado, é aplicado a cada ano logo depois da leitura, para que só
# as linhas pedidas fiquem na memória: a base inteira tem 9 milhões de linhas,
# cerca de 1 GB no R. Pelo mesmo motivo, os anos não ficam guardados na sessão
# (ler um arquivo anual do cache em disco leva menos de um segundo).
ler_anos <- function(v, anos, filtro = NULL) {
  if (v$versao == "amostra") {
    d <- sinesp_vde_amostra$data
    d <- d[d$ano %in% anos, , drop = FALSE]
    return(if (is.null(filtro)) d else filtro(d))
  }
  partes <- vector("list", length(anos))
  for (i in seq_along(anos)) {
    local <- arquivo_da_versao(v, sprintf("sinesp_vde_%d.parquet", anos[i]))
    if (is.null(local)) {
      return(aviso_sem_dados(paste0("data of ", anos[i], ", ", v$versao)))
    }
    parte <- ler_parquet(local)
    if (!is.null(filtro)) parte <- filtro(parte)
    partes[[i]] <- parte
  }
  dplyr::bind_rows(partes)
}

#' Local copies of the SINESP VDE database
#'
#' [get_sinesp_vde_data()] downloads the database the first time it is used
#' and keeps it in a cache folder of the user (see [tools::R_user_dir()]), one
#' folder per version. Only the three most recent versions are kept. This
#' function lists the versions in the cache or deletes them.
#'
#' The cache folder can be changed with
#' `options(BrazilCrime.cache_dir = "...")`.
#'
#' @param clear If `TRUE`, deletes all downloaded versions.
#'
#' @return A data frame with the versions in the cache, their size in MB and
#'   their folder (invisibly, after deleting, when `clear = TRUE`).
#' @examples
#' sinesp_vde_cache()
#' @export
sinesp_vde_cache <- function(clear = FALSE) {
  versoes <- versoes_em_cache()
  tamanho <- vapply(versoes, function(x) {
    arquivos <- list.files(file.path(cache_dir(), x), full.names = TRUE)
    sum(file.size(arquivos)) / 2^20
  }, numeric(1))
  out <- data.frame(versao = versoes, mb = round(unname(tamanho), 1),
                    pasta = file.path(cache_dir(), versoes))
  if (isTRUE(clear)) {
    unlink(out$pasta, recursive = TRUE)
    rm(list = ls(.sessao), envir = .sessao)
    message(nrow(out), " version(s) deleted from ", cache_dir(), ".")
    return(invisible(out))
  }
  out
}
