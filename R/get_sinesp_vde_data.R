#' get_sinesp_vde_data Function
#'
#' This function collects criminal data from the SINESP VDE database (2015–2024).
#' It supports filtering by state, city, year, crime category and typology.
#'
#' @param state State to be filtered. Character or vector. Default is "all".
#' @param city City to be filtered. Character or vector. Default is "all".
#' @param year Year(s) of the crime. Integer or vector. Default is "all".
#' @param category Crime category. Character or vector. Default is "all".
#' @param typology Crime typology (e.g., "Furto de veículo"). Character or vector. Default is "all".
#' @param granularity Level of temporal granularity: "month" (default) or "year".
#'   With "year", the counts are summed within each year and the columns `mes`
#'   and `data` are replaced by `n_meses`, the number of months with data in
#'   that year (a value below 12 means the year is incomplete).
#'
#' @return A data frame with the filtered data, one row per month
#'   (`granularity = "month"`) or per year (`granularity = "year"`).
#'
#' @examples
#' \donttest{
#' dados <- get_sinesp_vde_data(state = "SP", year = 2020:2022)
#' }
#' @export
get_sinesp_vde_data <- function(state = 'all', city = "all",
                                year = 'all', category = "all",
                                typology = 'all', granularity = 'month') {

  uf <- municipio <- ano <- mes <- categoria <- evento <- NULL
  granularity <- match.arg(granularity, c("month", "year"))
  df <- sinesp_vde_data

  # A categoria vem do dicionário de indicadores, que cobre todos os eventos
  # da base (o script de atualização falha se algum ficar sem classificação).
  df$categoria <- sinesp_vde_dicionario$categoria[
    match(df$evento, sinesp_vde_dicionario$evento)
  ]
  df <- dplyr::relocate(df, categoria, .before = evento)

  # --- Função de filtro mais robusta
  filter_data <- function(df, category, typology, city, state, year) {
    if (!identical(state, "all")) {
      df <- df |>
        dplyr::filter(tolower(uf) %in% tolower(state))

      if (!identical(city, "all") && !identical(city, FALSE)) {
        df <- df |>
          dplyr::filter(tolower(municipio) %in% tolower(city))
      }
    } else {
      if (!identical(city, "all")) {
        stop("To select a city, it is necessary to select a state first.")
      }
    }

    if (!identical(year, "all")) {
      df <- df |>
        dplyr::filter(ano %in% year)
    }

    if (!identical(category, "all")) {
      df <- df |>
        dplyr::filter(tolower(categoria) %in% tolower(category))
    }

    if (!identical(typology, "all")) {
      df <- df |>
        dplyr::filter(tolower(evento) %in% tolower(typology))
    }

    df
  }

  # --- Aplicar filtros
  df <- filter_data(df, category, typology, city, state, year)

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
                "total", "total_peso", "total_vitima")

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
