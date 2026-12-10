#' get_sinesp_vde_data Function
#'
#' This function collects criminal data from the SINESP VDE database (2015–2024).
#' It supports filtering by state, city, year, crime category and typology.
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
#' @seealso [sinesp_vde_dicionario], [sinesp_vde_cobertura]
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
  if (!identical(year, "all")) {
    df <- dplyr::filter(df, ano %in% year)
  }
  if (!identical(category, "all")) {
    df <- dplyr::filter(df, tolower(categoria) %in% tolower(category))
  }
  if (!identical(typology, "all")) {
    df <- dplyr::filter(df, tolower(evento) %in% tolower(typology))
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

  message("Query completed.")
  return(df)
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
