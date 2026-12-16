# Atualização da base do Sinesp VDE, publicada como release de dados.
#
# Uso (a partir da raiz do pacote):
#   Rscript data-raw/base_sinesp_vde.R
#
# O script baixa as planilhas anuais do Ministério da Justiça, valida o
# conteúdo, acrescenta o código IBGE dos municípios, troca por NA os zeros dos
# períodos indisponíveis (data-raw/notas_metodologicas.R), monta a tabela de
# população (data-raw/populacao.R) e, se as planilhas ou a população mudaram
# desde a última release, grava (data-raw/publicar_dados.R):
#   - data-raw/release/<etiqueta>/ .. arquivos da release de dados
#   - R/sysdata.rda ................. amostra do Acre e cópias internas do
#                                     dicionário e das notas
#   - data/sinesp_vde_dicionario.rda  dicionário de indicadores
#   - data/sinesp_vde_notas.rda ..... notas metodológicas das UFs
#   - data-raw/log_extracao.csv ..... histórico das extrações
# O workflow .github/workflows/atualizar-dados.yaml roda este script todo mês
# e publica a release. A amostra e o dicionário só mudam no pacote quando os
# arquivos gravados aqui são commitados.
#
# Variáveis de ambiente:
#   BRAZILCRIME_USAR_CACHE=1 .. reaproveita as planilhas já baixadas
#   BRAZILCRIME_FORCAR=1 ...... grava mesmo sem mudança nas planilhas
#   BRAZILCRIME_DADOS_URL ..... endereço das releases (padrão: GitHub)
#
# Arquivos de apoio mantidos à mão em data-raw/:
#   - dicionario_indicadores.csv .... classificação de cada evento
#   - notas_metodologicas.csv ....... notas dos gestores estaduais
#   - correcoes_municipios.csv ...... grafias da fonte que diferem do IBGE
#   - municipios_ibge.csv ........... lista do IBGE (atualize com
#                                     atualizar_municipios_ibge())

library(dplyr)
library(readxl)

options(timeout = 600)

url_base <- paste0(
  "https://www.gov.br/mj/pt-br/assuntos/sua-seguranca/seguranca-publica/",
  "estatistica/download/dnsp-base-de-dados/"
)
url_pagina <- paste0(
  "https://www.gov.br/mj/pt-br/assuntos/sua-seguranca/seguranca-publica/",
  "estatistica/dados-nacionais-1/base-de-dados-e-notas-metodologicas-dos-",
  "gestores-estaduais-sinesp-vde-2022-e-2023"
)
dir_bruto <- "data-raw/raw-sinesp-vde-data"

colunas_texto <- c("uf", "municipio", "evento", "agente", "arma",
                   "faixa_etaria", "abrangencia")
colunas_contagem <- c("feminino", "masculino", "nao_informado",
                      "total", "total_peso", "total_vitima")
colunas_fonte <- c(colunas_texto, "data_referencia", colunas_contagem)
dimensoes <- c("uf", "municipio", "ano", "mes", "evento", "abrangencia",
               "agente", "arma", "faixa_etaria")

# ---- Download -------------------------------------------------------------

url_ano <- function(ano) {
  paste0(url_base, "bancovde-", ano, ".xlsx/@@download/file")
}

# Um .xlsx é um zip: se a lista de arquivos não abre, o download veio truncado.
arquivo_integro <- function(caminho) {
  file.exists(caminho) &&
    !inherits(try(utils::unzip(caminho, list = TRUE), silent = TRUE), "try-error")
}

baixar_ano <- function(ano, tentativas = 3, usar_cache = FALSE) {
  destino <- file.path(dir_bruto, paste0("bancovde-", ano, ".xlsx"))
  dir.create(dir_bruto, recursive = TRUE, showWarnings = FALSE)
  if (usar_cache && arquivo_integro(destino)) return(destino)

  for (i in seq_len(tentativas)) {
    message("Baixando ", ano, " (tentativa ", i, ")")
    ok <- tryCatch(
      utils::download.file(url_ano(ano), destino, mode = "wb", quiet = TRUE) == 0,
      error = function(e) FALSE
    )
    if (ok && arquivo_integro(destino)) return(destino)
    Sys.sleep(5)
  }
  stop("Não foi possível baixar um arquivo íntegro para o ano ", ano)
}

# ---- Leitura e validação --------------------------------------------------

ler_ano <- function(caminho, ano) {
  cabecalho <- names(read_excel(caminho, n_max = 0))
  faltando <- setdiff(colunas_fonte, cabecalho)
  extras <- setdiff(cabecalho, colunas_fonte)
  if (length(faltando) > 0 || length(extras) > 0) {
    stop("Planilha de ", ano, " com colunas inesperadas. Faltando: ",
         toString(faltando), ". Novas: ", toString(extras))
  }

  # Tipos fixos: sem isso o readxl adivinha o tipo por arquivo e as colunas
  # de contagem viram texto ao empilhar os anos.
  tipos <- ifelse(cabecalho %in% colunas_texto, "text",
                  ifelse(cabecalho == "data_referencia", "date", "numeric"))
  df <- read_excel(caminho, col_types = tipos)

  anos_no_arquivo <- unique(as.integer(format(df$data_referencia, "%Y")))
  if (!identical(anos_no_arquivo, as.integer(ano))) {
    stop("Planilha de ", ano, " contém datas de outros anos: ",
         toString(anos_no_arquivo))
  }

  df |>
    mutate(
      ano = as.integer(format(data_referencia, "%Y")),
      mes = as.integer(format(data_referencia, "%m"))
    ) |>
    select(-data_referencia)
}

validar_eventos <- function(df, dicionario) {
  sem_dicionario <- setdiff(unique(df$evento), dicionario$evento)
  if (length(sem_dicionario) > 0) {
    stop("Eventos da fonte ausentes de data-raw/dicionario_indicadores.csv: ",
         toString(sem_dicionario),
         ". Classifique-os antes de atualizar a base.")
  }

  # O dicionário é mantido à mão: confere com o que a base mostra.
  observado <- df |>
    group_by(evento) |>
    summarise(
      coluna_obs = c("total_vitima", "total", "total_peso")[which.max(c(
        sum(!is.na(total_vitima)), sum(!is.na(total)), sum(!is.na(total_peso))
      ))],
      nivel_obs = if (any(municipio != "NÃO INFORMADO")) "municipio" else "uf",
      .groups = "drop"
    ) |>
    left_join(dicionario, by = "evento")

  divergente <- observado |>
    filter(coluna_obs != coluna_contagem | nivel_obs != nivel_territorial)
  if (nrow(divergente) > 0) {
    stop("Dicionário diverge da base para: ", toString(divergente$evento))
  }
  invisible(TRUE)
}

# ---- Código IBGE ----------------------------------------------------------

normalizar_nome <- function(x) {
  x <- toupper(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))
  x <- gsub("[^A-Z ]", " ", x)
  gsub("\\s+", " ", trimws(x))
}

atualizar_municipios_ibge <- function() {
  api <- jsonlite::fromJSON(
    "https://servicodados.ibge.gov.br/api/v1/localidades/municipios?view=nivelado"
  )
  ibge <- data.frame(uf = api[["UF-sigla"]], cod_ibge = api[["municipio-id"]],
                     nome = api[["municipio-nome"]])
  ibge <- ibge[order(ibge$cod_ibge), ]
  write.csv(ibge, "data-raw/municipios_ibge.csv", row.names = FALSE,
            fileEncoding = "UTF-8")
}

adicionar_cod_ibge <- function(df) {
  ibge <- read.csv("data-raw/municipios_ibge.csv", fileEncoding = "UTF-8") |>
    transmute(uf, chave = normalizar_nome(nome), cod_ibge)
  correcoes <- read.csv("data-raw/correcoes_municipios.csv",
                        fileEncoding = "UTF-8") |>
    select(uf, municipio, cod_corrigido = cod_ibge)

  nomes <- df |>
    distinct(uf, municipio) |>
    mutate(chave = normalizar_nome(municipio)) |>
    left_join(ibge, by = c("uf", "chave")) |>
    left_join(correcoes, by = c("uf", "municipio")) |>
    mutate(cod_ibge = coalesce(cod_corrigido, cod_ibge)) |>
    select(uf, municipio, cod_ibge)

  sem_codigo <- nomes |> filter(is.na(cod_ibge), municipio != "NÃO INFORMADO")
  if (nrow(sem_codigo) > 0) {
    stop("Municípios sem código IBGE (inclua em correcoes_municipios.csv): ",
         toString(paste(sem_codigo$uf, sem_codigo$municipio)))
  }
  if (anyDuplicated(na.omit(nomes$cod_ibge)) > 0) {
    stop("Dois nomes da fonte apontam para o mesmo código IBGE.")
  }

  left_join(df, nomes, by = c("uf", "municipio"))
}

# ---- Linhas repetidas -----------------------------------------------------

# A fonte traz mais de uma linha para algumas combinações de local, mês,
# indicador e desagregação: no DF, por exemplo, são várias linhas mensais para
# Brasília. São somadas para dar o total do local.
somar_ou_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

somar_linhas_repetidas <- function(df) {
  repetidas <- df |>
    group_by(across(all_of(dimensoes))) |>
    filter(n() > 1) |>
    ungroup()

  # cod_ibge acompanha uf + municipio; entra no grupo só para ser preservado
  somadas <- repetidas |>
    group_by(across(all_of(c(dimensoes, "cod_ibge")))) |>
    summarise(across(all_of(colunas_contagem), somar_ou_na),
              linhas_somadas = n(), .groups = "drop")

  unicas <- df |>
    anti_join(somadas, by = dimensoes) |>
    mutate(linhas_somadas = 1L)

  bind_rows(unicas, somadas)
}

# ---- Cobertura ------------------------------------------------------------

calcular_cobertura <- function(df, dicionario) {
  df |>
    left_join(select(dicionario, evento, coluna_contagem), by = "evento") |>
    mutate(
      valor = case_when(
        coluna_contagem == "total_vitima" ~ total_vitima,
        coluna_contagem == "total_peso" ~ total_peso,
        TRUE ~ total
      ),
      periodo = ano * 100L + mes
    ) |>
    group_by(uf, evento, abrangencia, periodo) |>
    summarise(com_dado = any(!is.na(valor)),
              somadas = sum(linhas_somadas > 1), .groups = "drop_last") |>
    summarise(
      primeiro_mes = if (any(com_dado)) min(periodo[com_dado]) else NA_integer_,
      ultimo_mes = if (any(com_dado)) max(periodo[com_dado]) else NA_integer_,
      meses_com_dado = sum(com_dado),
      meses_sem_dado = sum(!com_dado),
      meses_com_linhas_somadas = sum(somadas > 0),
      .groups = "drop"
    ) |>
    mutate(across(c(primeiro_mes, ultimo_mes), \(p) {
      as.Date(ifelse(is.na(p), NA, sprintf("%d-%02d-01", p %/% 100L, p %% 100L)))
    })) |>
    as.data.frame()
}

# ---- Execução -------------------------------------------------------------

usar_cache <- identical(Sys.getenv("BRAZILCRIME_USAR_CACHE"), "1")
anos <- 2015:as.integer(format(Sys.Date(), "%Y"))

dicionario <- read.csv("data-raw/dicionario_indicadores.csv",
                       fileEncoding = "UTF-8", na.strings = NULL)
stopifnot(!anyDuplicated(dicionario$evento), !anyNA(dicionario$categoria))

arquivos <- vapply(anos, baixar_ano, character(1), usar_cache = usar_cache)
lista <- Map(ler_ano, arquivos, anos)
bruto <- bind_rows(lista)

validar_eventos(bruto, dicionario)
stopifnot(!anyNA(bruto[c("uf", "municipio", "evento", "abrangencia")]),
          all(vapply(bruto[colunas_contagem], is.numeric, logical(1))))

base <- bruto |>
  adicionar_cod_ibge() |>
  somar_linhas_repetidas()
linhas_fonte <- nrow(bruto)
linhas_por_ano <- unname(vapply(lista, nrow, integer(1)))
# A base tem 9 milhões de linhas, e o GitHub Actions tem 16 GB de memória:
# cópias que não serão mais usadas são apagadas logo.
rm(lista, bruto)
invisible(gc())

sinesp_vde_cobertura <- calcular_cobertura(base, dicionario)

inteiras <- c("feminino", "masculino", "nao_informado", "total", "total_vitima")
stopifnot(all(vapply(base[inteiras], \(x) all(x == round(x), na.rm = TRUE),
                     logical(1))))

sinesp_vde_data <- base |>
  mutate(across(c(feminino, masculino, nao_informado, total, total_vitima),
                as.integer)) |>
  select(uf, municipio, cod_ibge, ano, mes, evento, abrangencia, agente, arma,
         faixa_etaria, feminino, masculino, nao_informado, total, total_peso,
         total_vitima) |>
  arrange(uf, municipio, ano, mes, evento, abrangencia, agente, arma,
          faixa_etaria)

rm(base)
invisible(gc())

# vec_duplicate_any() compara as linhas por hash, coluna a coluna;
# anyDuplicated() num data frame monta uma lista R para cada uma das
# 9 milhões de linhas e chegava a 12 GB.
stopifnot(
  !vctrs::vec_duplicate_any(sinesp_vde_data[dimensoes]),
  all(is.na(sinesp_vde_data$cod_ibge) ==
        (sinesp_vde_data$municipio == "NÃO INFORMADO"))
)

sinesp_vde_dicionario <- dicionario

ultimo <- max(sinesp_vde_data$ano * 100L + sinesp_vde_data$mes)
sinesp_vde_meta <- list(
  extraido_em = Sys.Date(),
  fonte = url_pagina,
  periodo_inicio = as.Date("2015-01-01"),
  periodo_fim = as.Date(sprintf("%d-%02d-01", ultimo %/% 100L, ultimo %% 100L)),
  linhas = nrow(sinesp_vde_data),
  linhas_fonte = linhas_fonte,
  arquivos = data.frame(
    ano = anos,
    url = vapply(anos, url_ano, character(1)),
    sha256 = unname(vapply(arquivos, \(f) {
      as.character(openssl::sha256(file(f)))
    }, character(1))),
    linhas = linhas_por_ano
  )
)

url_releases <- Sys.getenv(
  "BRAZILCRIME_DADOS_URL",
  "https://github.com/GiovanniVargette/BrazilCrime/releases"
)
manifesto_publicado <- tryCatch(
  utils::read.csv(paste0(url_releases, "/download/dados/manifesto_parquet.csv")),
  error = function(e) NULL, warning = function(w) NULL
)

# População. Se as fontes estiverem fora do ar, repete a da última release,
# para não atrasar a publicação dos dados do mês.
source("data-raw/populacao.R", encoding = "UTF-8")
sinesp_vde_pop <- tryCatch(
  montar_populacao(unique(na.omit(sinesp_vde_data$cod_ibge))),
  error = function(e) {
    message("Falha ao montar a população (", conditionMessage(e), "); ",
            "repetindo a da última release.")
    stopifnot("Sem release anterior com população" = !is.null(manifesto_publicado))
    destino <- tempfile(fileext = ".parquet")
    utils::download.file(
      paste0(url_releases, "/download/", manifesto_publicado$versao[1],
             "/sinesp_vde_pop.parquet"),
      destino, mode = "wb", quiet = TRUE
    )
    dplyr::as_tibble(nanoparquet::read_parquet(destino))
  }
)
sinesp_vde_meta$populacao <- resumo_populacao(sinesp_vde_pop)

# Publica sempre que o conteúdo mudar (o Ministério corrige meses já
# publicados sem alterar o número de linhas; o IBGE e o DataSUS publicam e
# revisam estimativas). A comparação é com a assinatura do manifesto da
# release mais recente.
assinatura <- rlang::hash(paste(c(sinesp_vde_meta$arquivos$sha256,
                                  rlang::hash(as.data.frame(sinesp_vde_pop))),
                                collapse = ""))
publicada <- if (is.null(manifesto_publicado)) NA else manifesto_publicado$assinatura[1]
mudou <- is.na(publicada) || publicada != assinatura

if (mudou || identical(Sys.getenv("BRAZILCRIME_FORCAR"), "1")) {
  source("data-raw/notas_metodologicas.R", encoding = "UTF-8")
  source("data-raw/publicar_dados.R", encoding = "UTF-8")
  notas <- ler_notas(sinesp_vde_data, dicionario)
  ajustada <- aplicar_notas(sinesp_vde_data, sinesp_vde_cobertura, notas)
  sinesp_vde_meta$cobertura <- ajustada$cobertura
  publicar_dados(ajustada$base, sinesp_vde_meta, dicionario, notas,
                 sinesp_vde_pop, assinatura)

  log_arquivo <- "data-raw/log_extracao.csv"
  log_anterior <- if (file.exists(log_arquivo)) read.csv(log_arquivo) else NULL
  registro <- data.frame(
    extraido_em = as.character(sinesp_vde_meta$extraido_em),
    periodo_fim = format(sinesp_vde_meta$periodo_fim, "%Y-%m"),
    linhas_fonte = sinesp_vde_meta$linhas_fonte,
    linhas = sinesp_vde_meta$linhas,
    assinatura = assinatura
  )
  write.csv(rbind(log_anterior, registro), log_arquivo, row.names = FALSE)
  message("Base atualizada até ", registro$periodo_fim)
} else {
  unlink("data-raw/release/NOVA")
  message("Planilhas e população idênticas às da última release; nada a publicar.")
}
