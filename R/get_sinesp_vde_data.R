#' Public security data from SINESP VDE
#'
#' Returns data from the SINESP VDE database of the Brazilian Ministry of
#' Justice and Public Security, by state and, for part of the indicators, by
#' municipality. It supports filtering by state, city, year, crime category
#' and typology.
#'
#' The function does not query the Ministry's website: it reads a copy of the
#' database that is shipped with the package and updated at each release. Use
#' [sinesp_vde_info()] to see when the copy was extracted and which period it
#' covers. Later corrections made by the Ministry are only incorporated when
#' the package is updated.
#'
#' @param state State to be filtered. Character or vector. Default is "all".
#' @param city Municipality to be filtered: either names (character; requires
#'   `state`) or IBGE codes (numeric, 7 digits). Default is "all".
#' @param year Year(s) of the crime. Integer or vector. Default is "all".
#' @param category Crime category. Character or vector. Default is "all".
#' @param typology Crime typology (e.g., "Furto de veículo"). Character or vector. Default is "all".
#' @param granularity Level of temporal granularity: "month" (default) or "year".
#'   With "year", the counts are summed within each year and the columns `mes`
#'   and `data` are replaced by `n_meses`, the number of months with data in
#'   that year (a value below 12 means the year is incomplete).
#'
#' @details
#' **Counting unit.** Each indicator is counted in a different unit and stores
#' its count in a different column of the source (`total_vitima`, `total` or
#' `total_peso`). The column `valor` always holds the count that applies to the
#' indicator of the row, and `unidade` states its unit. See
#' [sinesp_vde_dicionario] for the full list.
#'
#' **Territorial level.** Only part of the indicators is broken down by
#' municipality (homicide, femicide, robbery followed by death, suicide and a
#' few others). Thefts, robberies, rape, deaths caused by state agents, drug and
#' firearm seizures, missing persons and fire department indicators exist only
#' as state totals. The column `nivel_territorial` identifies each row:
#' \itemize{
#'   \item `"municipio"`: count for the municipality in `municipio`/`cod_ibge`;
#'   \item `"uf"`: state total of an indicator that has no municipal breakdown
#'     (`municipio` is `"NÃO INFORMADO"` and `cod_ibge` is `NA`);
#'   \item `"municipio nao informado"`: records of a municipal indicator whose
#'     municipality was not reported. They must be added to the municipal rows
#'     to obtain the state total.
#' }
#'
#' **Coverage.** Series do not start in the same month in every state and
#' some have months without data. When part of the series requested does not
#' cover the whole period of the result, the function says so in a message and
#' attaches the affected rows of [sinesp_vde_cobertura] to the result as the
#' attribute `"cobertura"`. Where the source had more than one row for the
#' same place, month, indicator and breakdown, the rows were added together,
#' as instructed by the Ministry.
#'
#' **Breakdowns.** `abrangencia` separates records of the state police forces
#' from those of the Federal Police and the Federal Highway Police; `arma`,
#' `agente` and `faixa_etaria` are filled only for the indicators listed in
#' [sinesp_vde_dicionario]. Add the rows up when a total is needed.
#'
#' @return A data frame with one row per place, indicator, breakdown and month
#'   (`granularity = "month"`) or year (`granularity = "year"`). Besides the
#'   columns of the source, it has `cod_ibge` (IBGE municipality code),
#'   `categoria`, `unidade`, `valor` and `nivel_territorial`.
#'
#' @seealso [sinesp_vde_info()], [sinesp_vde_dicionario],
#'   [sinesp_vde_cobertura]
#'
#' @examples
#' \donttest{
#' dados <- get_sinesp_vde_data(state = "SP", year = 2020:2022)
#' }
#' @export
get_sinesp_vde_data <- function(state = 'all', city = "all",
                                year = 'all', category = "all",
                                typology = 'all', granularity = 'month') {

  uf <- municipio <- ano <- mes <- categoria <- evento <- cod_ibge <- NULL
  granularity <- match.arg(granularity, c("month", "year"))
  df <- sinesp_vde_data

  # A categoria vem do dicionário de indicadores, que cobre todos os eventos
  # da base (o script de atualização falha se algum ficar sem classificação).
  df$categoria <- sinesp_vde_dicionario$categoria[
    match(df$evento, sinesp_vde_dicionario$evento)
  ]
  df <- dplyr::relocate(df, categoria, .before = evento)

  if (is.character(city) && !identical(city, "all") && identical(state, "all")) {
    stop("To select a city, it is necessary to select a state first.")
  }

  if (!identical(state, "all")) {
    df <- dplyr::filter(df, tolower(uf) %in% tolower(state))
  }
  if (!identical(category, "all")) {
    df <- dplyr::filter(df, tolower(categoria) %in% tolower(category))
  }
  if (!identical(typology, "all")) {
    df <- dplyr::filter(df, tolower(evento) %in% tolower(typology))
  }

  # Séries (UF x indicador x abrangência) pedidas, antes dos filtros de ano e
  # município, para avaliar a cobertura mesmo quando o período pedido não tem
  # nenhuma linha.
  series <- dplyr::distinct(
    df, dplyr::across(dplyr::all_of(c("uf", "evento", "abrangencia")))
  )

  if (!identical(year, "all")) {
    df <- dplyr::filter(df, ano %in% year)
  }
  if (!identical(city, "all") && !identical(city, FALSE)) {
    # Indicadores sem desagregação municipal somem ao filtrar por município:
    # avisa quando o usuário pediu explicitamente algum deles.
    if (!identical(typology, "all") || !identical(category, "all")) {
      so_uf <- intersect(
        unique(df$evento),
        sinesp_vde_dicionario$evento[sinesp_vde_dicionario$nivel_territorial == "uf"]
      )
      if (length(so_uf) > 0) {
        warning("These indicators are only available as state totals and were ",
                "dropped by the `city` filter: ", toString(so_uf),
                ". See `sinesp_vde_dicionario`.", call. = FALSE)
      }
    }

    if (is.numeric(city)) {
      df <- dplyr::filter(df, cod_ibge %in% city)
    } else {
      df <- dplyr::filter(df, tolower(municipio) %in% tolower(city))
    }
  }

  df <- add_dictionary_columns(df)

  if (granularity == "year") {
    df <- summarise_by_year(df)
  } else {
    # Criar coluna 'data' (primeiro dia do mês de referência)
    df$data <- as.Date(sprintf("%d-%02d-01", as.integer(df$ano), as.integer(df$mes)))
  }

  incompletas <- incomplete_series(df, series, year)
  if (nrow(incompletas) > 0) {
    attr(df, "cobertura") <- incompletas
  }

  message(
    "SINESP VDE data extracted on ", format(sinesp_vde_meta$extraido_em),
    ", covering ", format(sinesp_vde_meta$periodo_inicio, "%Y-%m"), " to ",
    format(sinesp_vde_meta$periodo_fim, "%Y-%m"), "."
  )
  if (nrow(incompletas) > 0) {
    message(
      nrow(incompletas), " series (state x indicator) in this result do not ",
      "cover the whole period requested. See attr(x, \"cobertura\") and ",
      "?sinesp_vde_cobertura."
    )
  }
  return(df)
}

#' Information about the copy of the SINESP VDE database in the package
#'
#' [get_sinesp_vde_data()] reads a copy of the SINESP VDE database stored in
#' the package. This function reports when that copy was extracted from the
#' Ministry of Justice and Public Security and which period it covers.
#'
#' @return A list with:
#' \describe{
#'   \item{extraido_em}{Date on which the spreadsheets were downloaded.}
#'   \item{fonte}{Address of the page of the Ministry that publishes them.}
#'   \item{periodo_inicio, periodo_fim}{First and last month covered.}
#'   \item{linhas}{Number of rows of the copy in the package.}
#'   \item{linhas_fonte}{Number of rows of the source, before repeated rows
#'     were added together.}
#'   \item{arquivos}{Data frame with the address, SHA-256 hash and number of
#'     rows of each yearly spreadsheet.}
#' }
#' @examples
#' sinesp_vde_info()$periodo_fim
#' @export
sinesp_vde_info <- function() {
  sinesp_vde_meta
}

# Séries (UF x indicador x abrangência) da consulta que não cobrem todo o
# período pedido: começam depois, terminam antes ou não têm dado algum.
incomplete_series <- function(df, series, year) {
  inicio <- sinesp_vde_meta$periodo_inicio
  fim <- sinesp_vde_meta$periodo_fim
  if (!identical(year, "all")) {
    inicio <- max(inicio, as.Date(sprintf("%d-01-01", as.integer(min(year)))))
    fim <- min(fim, as.Date(sprintf("%d-12-01", as.integer(max(year)))))
  }

  # com filtro de município, só interessam os indicadores que restaram
  if (nrow(df) > 0) {
    series <- series[series$evento %in% unique(df$evento), , drop = FALSE]
  }

  cob <- merge(sinesp_vde_cobertura, series,
               by = c("uf", "evento", "abrangencia"))
  incompleta <- is.na(cob$primeiro_mes) |
    cob$primeiro_mes > inicio | cob$ultimo_mes < fim
  cob <- cob[incompleta, , drop = FALSE]
  rownames(cob) <- NULL
  cob
}

# Colunas de contagem da base do Sinesp VDE
count_cols <- c("feminino", "masculino", "nao_informado",
                "total", "total_peso", "total_vitima", "valor")

# Acrescenta as colunas derivadas do dicionário de indicadores:
# unidade de contagem, valor (a contagem que vale para o indicador da linha)
# e nível territorial da linha.
add_dictionary_columns <- function(df) {
  dic <- sinesp_vde_dicionario
  i <- match(df$evento, dic$evento)
  coluna <- dic$coluna_contagem[i]

  valor <- as.numeric(df$total)
  vitima <- coluna == "total_vitima"
  peso <- coluna == "total_peso"
  valor[vitima] <- df$total_vitima[vitima]
  valor[peso] <- df$total_peso[peso]

  nivel <- dic$nivel_territorial[i]
  nivel[nivel == "municipio" & is.na(df$cod_ibge)] <- "municipio nao informado"

  df$unidade <- dic$unidade[i]
  df$valor <- valor
  df$nivel_territorial <- nivel
  df
}

# Soma que devolve NA quando todos os valores são NA (em vez de 0),
# para não transformar "indicador sem essa contagem" em zero.
sum_or_na <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

# Agrega os dados mensais por ano, mantendo todas as demais dimensões.
summarise_by_year <- function(df) {
  mes <- NULL
  contagens <- intersect(count_cols, names(df))
  grupos <- setdiff(names(df), c(contagens, "mes", "data"))

  df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grupos))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(contagens), sum_or_na),
      n_meses = dplyr::n_distinct(mes),
      .groups = "drop"
    )
}
