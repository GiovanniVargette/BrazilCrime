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
#' @param state State abbreviation(s) to be filtered (e.g., "SP"). Character
#'   or vector. Default is "all".
#' @param city Municipality to be filtered: either names (character; requires
#'   `state`) or IBGE codes (numeric, 7 digits). Default is "all".
#' @param year Year(s) of the crime. Integer or vector. Default is "all".
#' @param category Crime category (see the column `categoria` of
#'   [sinesp_vde_dicionario]). Character or vector. Default is "all".
#' @param typology Crime typology (e.g., "Furto de veículo"; see the column
#'   `evento` of [sinesp_vde_dicionario]). Character or vector. Default is
#'   "all".
#' @param granularity Level of temporal granularity: "month" (default) or "year".
#'   With "year", the counts are summed within each year and the columns `mes`
#'   and `data` are replaced by `n_meses`, the number of months with data in
#'   that year (a value below 12 means the year is incomplete).
#' @param pop_source Population used to compute rates: `NULL` (default, no
#'   rates), `"datasus"` or `"ibge"`. See the section *Population and rates*
#'   and [sinesp_vde_pop].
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
#' **Population and rates.** With `pop_source`, the result gains the columns
#' `populacao`, `pop_ano` and `taxa_100mil` (`valor` per 100,000 inhabitants),
#' using the population in [sinesp_vde_pop]. It also gains
#' `populacao_feminina`, `populacao_masculina`, `taxa_feminina_100mil`
#' (`feminino` per 100,000 women) and `taxa_masculina_100mil` (`masculino`
#' per 100,000 men). Only `"datasus"` has population by sex, and only victim
#' indicators have the columns `feminino` and `masculino`; otherwise these
#' rates are `NA`.
#' \itemize{
#'   \item `"datasus"` (recommended for time series): estimates revised by the
#'     Ministry of Health (Ripsa) after the 2022 Census, consistent with the
#'     IBGE population projections, so the series has no break in 2022;
#'   \item `"ibge"`: official IBGE estimates and the 2022 Census count. The
#'     series drops between 2021 and 2022, when the estimates were replaced by
#'     the Census, and IBGE published no estimate for 2023.
#' }
#' The rules for joining population and counts are:
#' \itemize{
#'   \item municipal rows use the population of the municipality (matched by
#'     `cod_ibge`); state rows (`nivel_territorial == "uf"`) and rows of the
#'     Federal Police and Federal Highway Police use the population of the
#'     state;
#'   \item rows with `nivel_territorial == "municipio nao informado"` have no
#'     population and get `NA`;
#'   \item each year uses the population of that year. When the source has no
#'     figure for it (2023 in `"ibge"`, the most recent year in `"datasus"`),
#'     the latest earlier year is used and recorded in `pop_ano`;
#'   \item monthly rows use the population of the year, so monthly rates are
#'     not annualized: multiply by 12 or use `granularity = "year"`;
#'   \item the rate keeps the counting unit of the indicator (victims,
#'     occurrences, kg...; see `unidade`).
#' }
#' To compute the rate of a state from municipal indicators, add up all its
#' rows (including those of unknown municipality) and divide by the population
#' of the state in [sinesp_vde_pop], not by the sum of the municipalities
#' present in the result.
#'
#' Names given in `state`, `city`, `category` and `typology` are matched
#' ignoring case and accents. A value that does not exist in the database is
#' an error, so that a typo does not silently return an empty result.
#'
#' @return A data frame with one row per place, indicator, breakdown and month
#'   (`granularity = "month"`) or year (`granularity = "year"`). Besides the
#'   columns of the source, it has `cod_ibge` (IBGE municipality code),
#'   `categoria`, `unidade`, `valor` and `nivel_territorial`.
#'
#' @seealso [sinesp_vde_info()], [sinesp_vde_dicionario],
#'   [sinesp_vde_cobertura], [sinesp_vde_pop]
#'
#' @examples
#' \donttest{
#' dados <- get_sinesp_vde_data(state = "SP", year = 2020:2022)
#'
#' # homicide rates per 100,000 inhabitants (and per 100,000 women and men)
#' # in Recife
#' recife <- get_sinesp_vde_data(state = "PE", city = 2611606,
#'                               typology = "Homic\u00eddio doloso",
#'                               granularity = "year", pop_source = "datasus")
#' }
#' @export
get_sinesp_vde_data <- function(state = 'all', city = "all",
                                year = 'all', category = "all",
                                typology = 'all', granularity = 'month',
                                pop_source = NULL) {

  uf <- municipio <- ano <- mes <- categoria <- evento <- cod_ibge <- NULL
  granularity <- match.arg(granularity, c("month", "year"))
  if (!is.null(pop_source)) {
    pop_source <- match.arg(pop_source, c("datasus", "ibge"))
  }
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

  dic <- sinesp_vde_dicionario

  if (!identical(state, "all")) {
    state <- match_values(state, unique(df$uf), "state")
    df <- dplyr::filter(df, uf %in% state)
  }
  if (!identical(category, "all")) {
    category <- match_values(category, unique(dic$categoria), "category")
    df <- dplyr::filter(df, categoria %in% category)
  }
  if (!identical(typology, "all")) {
    typology <- match_values(typology, dic$evento, "typology")
    df <- dplyr::filter(df, evento %in% typology)
  }

  # Séries (UF x indicador x abrangência) pedidas, antes dos filtros de ano e
  # município, para avaliar a cobertura mesmo quando o período pedido não tem
  # nenhuma linha.
  series <- dplyr::distinct(
    df, dplyr::across(dplyr::all_of(c("uf", "evento", "abrangencia")))
  )

  if (!identical(year, "all")) {
    anos <- unique(sinesp_vde_data$ano)
    # Aceita anos escritos como texto ("2023"), como no uso anterior do pacote.
    if (is.character(year)) year <- suppressWarnings(as.numeric(year))
    if (!is.numeric(year) || !all(year %in% anos)) {
      stop("`year` must be \"all\" or years between ", min(anos), " and ",
           max(anos), ".", call. = FALSE)
    }
    df <- dplyr::filter(df, ano %in% year)
  }
  if (!identical(city, "all") && !identical(city, FALSE)) {
    # Indicadores sem desagregação municipal somem ao filtrar por município:
    # avisa quando o usuário pediu explicitamente algum deles em `typology`.
    if (!identical(typology, "all")) {
      so_uf <- intersect(
        unique(df$evento),
        dic$evento[dic$nivel_territorial == "uf"]
      )
      if (length(so_uf) > 0) {
        warning("These indicators are only available as state totals and were ",
                "dropped by the `city` filter: ", toString(so_uf),
                ". See `sinesp_vde_dicionario`.", call. = FALSE)
      }
    }

    if (is.numeric(city)) {
      desconhecidos <- setdiff(city, sinesp_vde_data$cod_ibge)
      if (length(desconhecidos) > 0) {
        stop("Unknown IBGE municipality code in `city`: ",
             toString(desconhecidos), ".", call. = FALSE)
      }
      df <- dplyr::filter(df, cod_ibge %in% city)
    } else {
      municipios <- unique(sinesp_vde_data$municipio[sinesp_vde_data$uf %in% state])
      city <- match_values(city, setdiff(municipios, "N\u00c3O INFORMADO"), "city")
      df <- dplyr::filter(df, municipio %in% city)
    }
  }

  df <- add_dictionary_columns(df)

  if (granularity == "year") {
    df <- summarise_by_year(df)
  } else {
    # Criar coluna 'data' (primeiro dia do mês de referência)
    df$data <- month_start(df$ano, df$mes)
  }

  if (!is.null(pop_source)) {
    df <- add_population(df, pop_source)
  }

  incompletas <- incomplete_series(df, series, year)
  if (nrow(incompletas) > 0) {
    attr(df, "cobertura") <- incompletas
  }
  notas <- applicable_notes(df, series, year)
  if (nrow(notas) > 0) {
    attr(df, "notas") <- notas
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
  if (nrow(notas) > 0) {
    message(
      nrow(notas), " methodological notes from the states apply to this ",
      "result. See attr(x, \"notas\") and ?sinesp_vde_notas."
    )
    zeros <- unique(paste(notas$uf, notas$evento)[notas$tipo == "indisponivel"])
    if (length(zeros) > 0) {
      message(
        "Some series include periods the state reports as unavailable. Zeros ",
        "recorded by the source in them are shown as NA: ",
        toString(utils::head(zeros, 5)),
        if (length(zeros) > 5) paste(" and", length(zeros) - 5, "more"), "."
      )
    }
  }
  if (!is.null(pop_source)) {
    population_message(df, pop_source, granularity)
  }
  return(df)
}

# Mensagem sobre a fonte de população e os anos substituídos
population_message <- function(df, pop_source, granularity) {
  trocados <- unique(df$ano[!is.na(df$pop_ano) & df$pop_ano != df$ano])
  message(
    "Rates per 100,000 inhabitants use population from ",
    c(datasus = "DataSUS/Ripsa", ibge = "IBGE")[[pop_source]], ".",
    if (length(trocados) > 0) {
      paste0(" Years without a population figure (", toString(sort(trocados)),
             ") use the latest earlier year (see `pop_ano`).")
    },
    if (granularity == "month") " Monthly rates are not annualized.",
    if (pop_source == "ibge") " IBGE has no population by sex: rates by sex are NA.",
    " See ?sinesp_vde_pop."
  )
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

# Notas metodológicas das UFs que valem para as séries e anos da consulta.
# As notas são dos gestores estaduais: não valem para as polícias federais.
applicable_notes <- function(df, series, year) {
  series <- series[series$abrangencia == "Estadual", , drop = FALSE]
  if (nrow(df) > 0) {
    series <- series[series$evento %in% unique(df$evento), , drop = FALSE]
  }
  notas <- sinesp_vde_notas
  notas <- notas[paste(notas$uf, notas$evento) %in%
                   paste(series$uf, series$evento), , drop = FALSE]
  if (!identical(year, "all")) {
    ano_inicio <- as.integer(format(notas$inicio, "%Y"))
    ano_fim <- as.integer(format(notas$fim, "%Y"))
    ano_inicio[is.na(ano_inicio)] <- -Inf
    ano_fim[is.na(ano_fim)] <- Inf
    vale <- vapply(seq_along(ano_fim), function(i) {
      any(year >= ano_inicio[i] & year <= ano_fim[i])
    }, logical(1))
    notas <- notas[vale, , drop = FALSE]
  }
  rownames(notas) <- NULL
  notas
}

# Acrescenta população e taxa por 100 mil habitantes. Linhas municipais usam a
# população do município; as demais (UF e polícias federais), a da UF; linhas
# de município não informado ficam sem população. Anos sem população na fonte
# usam o ano anterior mais recente, registrado em `pop_ano`.
add_population <- function(df, fonte) {
  pop <- BrazilCrime::sinesp_vde_pop
  pop <- pop[pop$fonte == fonte, , drop = FALSE]
  municipal <- df$nivel_territorial == "municipio"
  chave_pop <- ifelse(pop$nivel == "municipio", pop$cod_ibge, pop$uf)
  chave_df <- ifelse(municipal, df$cod_ibge, df$uf)
  chave_df[df$nivel_territorial == "municipio nao informado"] <- NA

  # Para cada ano da consulta, o ano de população usado em cada lugar: o mesmo
  # ano ou, se faltar, o anterior mais recente.
  df$pop_ano <- NA_integer_
  for (a in unique(as.integer(df$ano))) {
    disponivel <- pop$ano <= a
    ultimo <- tapply(pop$ano[disponivel], chave_pop[disponivel], max)
    linhas <- as.integer(df$ano) == a
    df$pop_ano[linhas] <- as.integer(ultimo[as.character(chave_df[linhas])])
  }
  k <- match(paste(chave_df, df$pop_ano), paste(chave_pop, pop$ano))
  df$populacao <- pop$populacao[k]
  df$taxa_100mil <- df$valor / df$populacao * 1e5
  # Taxas por sexo: só a fonte "datasus" traz população por sexo, e só os
  # indicadores de vítimas têm as colunas feminino e masculino.
  df$populacao_feminina <- pop$populacao_feminina[k]
  df$populacao_masculina <- pop$populacao_masculina[k]
  df$taxa_feminina_100mil <- as.numeric(df$feminino) / df$populacao_feminina * 1e5
  df$taxa_masculina_100mil <- as.numeric(df$masculino) / df$populacao_masculina * 1e5
  attr(df, "pop_fonte") <- fonte
  df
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

# Agrega os dados mensais por ano, mantendo todas as demais dimensões.
# Usa rowsum() em vez de summarise() por grupo: a base tem milhões de grupos.
# Colunas sem nenhum valor no grupo continuam NA (em vez de virar zero), para
# não transformar "indicador sem essa contagem" em zero.
summarise_by_year <- function(df) {
  contagens <- intersect(count_cols, names(df))
  grupos <- setdiff(names(df), c(contagens, "mes", "data"))

  agrupado <- dplyr::group_by(df, dplyr::across(dplyr::all_of(grupos)))
  id <- dplyr::group_indices(agrupado)
  out <- as.data.frame(dplyr::group_keys(agrupado))
  if (nrow(df) == 0) {
    out[contagens] <- lapply(df[contagens], function(x) x[0])
    out$n_meses <- integer(0)
    return(dplyr::as_tibble(out))
  }

  valores <- as.matrix(as.data.frame(lapply(df[contagens], as.numeric)))
  tem_valor <- !is.na(valores)
  valores[!tem_valor] <- 0
  somas <- rowsum(valores, id)
  somas[rowsum(tem_valor + 0L, id) == 0] <- NA

  inteiras <- vapply(df[contagens], is.integer, logical(1))
  for (col in contagens) {
    out[[col]] <- if (inteiras[[col]]) as.integer(somas[, col]) else somas[, col]
  }
  out$n_meses <- tabulate(id[!duplicated(id * 13L + as.integer(df$mes))],
                          nbins = nrow(out))
  dplyr::as_tibble(out)
}

# Primeiro dia do mês como Date. Converte só as combinações distintas de ano e
# mês: as.Date() sobre milhões de strings leva mais de um minuto.
month_start <- function(ano, mes) {
  chave <- as.integer(ano) * 12L + as.integer(mes) - 1L
  unicas <- unique(chave)
  datas <- as.Date(sprintf("%d-%02d-01", unicas %/% 12L, unicas %% 12L + 1L))
  datas[match(chave, unicas)]
}

# Remove acentos e caixa para comparar nomes digitados pelo usuário.
normalize_text <- function(x) {
  com <- "\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7\u00f1"
  sem <- "aaaaaeeeeiiiiooooouuuucn"
  x <- chartr(com, sem, tolower(enc2utf8(as.character(x))))
  gsub("\\s+", " ", trimws(x))
}

# Converte os valores digitados para a grafia da base, ignorando acentos e
# caixa. Valores inexistentes geram erro (com sugestão, quando há nome parecido).
match_values <- function(x, validos, arg) {
  i <- match(normalize_text(x), normalize_text(validos))
  if (anyNA(i)) {
    ruins <- x[is.na(i)]
    parecidos <- unique(unlist(lapply(ruins, function(r) {
      validos[agrep(normalize_text(r), normalize_text(validos), max.distance = 0.2)]
    })))
    dica <- if (length(parecidos) > 0 && length(parecidos) <= 5) {
      paste0(" Did you mean: ", toString(parecidos), "?")
    } else if (length(validos) <= 40) {
      paste0(" Valid values: ", toString(sort(validos)), ".")
    } else {
      ""
    }
    stop("Unknown value in `", arg, "`: ", toString(ruins), ".", dica,
         call. = FALSE)
  }
  validos[i]
}
