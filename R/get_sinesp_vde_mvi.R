#' Intentional violent deaths (MVI and CVLI)
#'
#' Adds up the indicators of the SINESP VDE database that make up intentional
#' violent deaths, following the definition of the Brazilian Public Security
#' Yearbook (Anuário Brasileiro de Segurança Pública) of the Brazilian Forum on
#' Public Security.
#'
#' By state (`level = "uf"`), the result is the MVI (*mortes violentas
#' intencionais*): victims of intentional homicide, femicide, robbery followed
#' by death (*latrocínio*), bodily injury followed by death and deaths caused
#' by state agents. Deaths caused by state agents exist only as state totals,
#' so by municipality (`level = "municipio"`) the result is the CVLI (*crimes
#' violentos letais intencionais*), the same sum without them.
#'
#' Only records of the state police forces (`abrangencia == "Estadual"`) are
#' used, as in the Yearbook. State totals include the victims whose
#' municipality was not reported.
#'
#' A month in which any component has no data (`NA`, or no row because the
#' series had not started) has no total: summing the remaining components would
#' understate the deaths. With `granularity = "year"`, the yearly figures add up
#' only the months with a total, counted in `n_meses`; keep `n_meses == 12` to
#' compare complete years. The components are summed over the same months, so
#' they always add up to `valor`.
#'
#' States define and count the components differently (see
#' [sinesp_vde_notas]). In Mato Grosso, for example, femicides were counted as
#' homicides until 2018 and the source reports femicide as unavailable for
#' those years, so the MVI is `NA` there; the homicide column alone already
#' includes them.
#'
#' @inheritParams get_sinesp_vde_data
#' @param level `"uf"` (default) for state totals (MVI) or `"municipio"` for
#'   municipalities (CVLI). Selecting `city` implies `"municipio"`.
#' @param granularity `"year"` (default) or `"month"`.
#'
#' @return `NULL` if the database cannot be obtained. Otherwise, a data frame
#'   with one row per place and year (or month), with the
#'   victims of each component (`homicidio_doloso`, `feminicidio`,
#'   `latrocinio`, `lesao_corporal_seguida_de_morte` and, by state,
#'   `morte_intervencao_agente`), the total in `valor`, the total of female and
#'   male victims in `feminino` and `masculino`, and `indicador` (`"MVI"` or
#'   `"CVLI"`). With `pop_source`, it also has the population and rates
#'   described in [get_sinesp_vde_data()]. The attributes `"cobertura"` and
#'   `"notas"` list incomplete series and methodological notes of the
#'   components, as in [get_sinesp_vde_data()].
#'
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_pop()]
#'
#' @examples
#' # sample bundled with the package (Acre), works offline
#' get_sinesp_vde_mvi(year = 2023, pop_source = "datasus",
#'                    data_version = "amostra")
#'
#' \donttest{
#' if (interactive()) {
#'   # MVI per 100,000 inhabitants by state
#'   mvi <- get_sinesp_vde_mvi(year = 2023, pop_source = "datasus")
#'
#'   # CVLI in the municipalities of Pernambuco
#'   cvli_pe <- get_sinesp_vde_mvi(state = "PE", level = "municipio",
#'                                 year = 2023, pop_source = "datasus")
#' }
#' }
#' @export
get_sinesp_vde_mvi <- function(state = "all", city = "all", year = "all",
                               level = "uf", granularity = "year",
                               pop_source = NULL, data_version = "latest") {
  level <- match.arg(level, c("uf", "municipio"))
  granularity <- match.arg(granularity, c("year", "month"))
  if (!is.null(pop_source)) {
    pop_source <- match.arg(pop_source, c("datasus", "ibge"))
  }
  if (!identical(city, "all")) level <- "municipio"

  componentes <- c(
    homicidio_doloso = "Homic\u00eddio doloso",
    feminicidio = "Feminic\u00eddio",
    latrocinio = "Roubo seguido de morte (latroc\u00ednio)",
    lesao_corporal_seguida_de_morte = "Les\u00e3o corporal seguida de morte",
    morte_intervencao_agente = "Morte por interven\u00e7\u00e3o de Agente do Estado"
  )
  if (level == "municipio") componentes <- componentes[-5]

  df <- get_sinesp_vde_data(state = state, city = city, year = year,
                            typology = unname(componentes),
                            granularity = "month",
                            data_version = data_version)
  if (is.null(df)) return(invisible(NULL))
  cobertura <- attr(df, "cobertura")
  notas <- attr(df, "notas")

  df <- df[df$abrangencia == "Estadual", , drop = FALSE]
  if (level == "municipio") {
    df <- df[df$nivel_territorial == "municipio", , drop = FALSE]
    lugar <- c("uf", "municipio", "cod_ibge")
  } else {
    lugar <- "uf"
  }
  df$componente <- names(componentes)[match(df$evento, componentes)]
  medidas <- c("valor", "feminino", "masculino")

  # Soma por lugar, mês e componente (NA quando nenhuma linha tem valor)
  por_comp <- sum_groups(df, c(lugar, "ano", "mes", "componente"), medidas)

  # Uma coluna por componente; componente sem linha no mês fica NA
  chave_mes <- c(lugar, "ano", "mes")
  out <- unique(por_comp[chave_mes])
  id_out <- do.call(paste, c(out, sep = "\r"))
  id_comp <- do.call(paste, c(por_comp[chave_mes], sep = "\r"))
  total <- list(valor = 0, feminino = 0, masculino = 0)
  for (nome in names(componentes)) {
    linhas <- por_comp$componente == nome
    j <- match(id_out, id_comp[linhas])
    out[[nome]] <- por_comp$valor[linhas][j]
    for (m in medidas) total[[m]] <- total[[m]] + por_comp[[m]][linhas][j]
  }
  for (m in medidas) out[[m]] <- total[[m]]

  if (granularity == "year") {
    # Só os meses com total entram na soma anual, inclusive nos componentes
    sem_total <- is.na(out$valor)
    out[sem_total, c(names(componentes), medidas)] <- NA
    out$n_meses <- as.integer(!sem_total)
    out <- sum_groups(out, c(lugar, "ano"),
                      c(names(componentes), medidas, "n_meses"))
    out$n_meses[is.na(out$n_meses)] <- 0L
  } else {
    out$data <- month_start(out$ano, out$mes)
  }

  out$indicador <- if (level == "uf") "MVI" else "CVLI"
  out$unidade <- "v\u00edtimas"
  out <- out[, c(lugar, intersect(c("ano", "mes", "data"), names(out)),
                 "indicador", "unidade", names(componentes), medidas,
                 intersect("n_meses", names(out)))]

  if (!is.null(pop_source)) {
    out$nivel_territorial <- level
    if (level == "uf") out$cod_ibge <- NA_integer_
    pop <- ler_pop(resolver_versao(data_version))
    if (is.null(pop)) return(invisible(NULL))
    out <- add_population(out, pop_source, pop)
    out$nivel_territorial <- NULL
    if (level == "uf") out$cod_ibge <- NULL
    population_message(out, pop_source, granularity)
  }

  out <- dplyr::as_tibble(out)
  if (!is.null(cobertura)) attr(out, "cobertura") <- cobertura
  if (!is.null(notas)) attr(out, "notas") <- notas
  if (!is.null(pop_source)) attr(out, "pop_fonte") <- pop_source
  out
}

# Soma as colunas `medidas` por grupo. Grupo sem nenhum valor fica NA.
sum_groups <- function(df, grupos, medidas) {
  agrupado <- dplyr::group_by(df, dplyr::across(dplyr::all_of(grupos)))
  id <- dplyr::group_indices(agrupado)
  out <- as.data.frame(dplyr::group_keys(agrupado))
  if (nrow(df) == 0) {
    out[medidas] <- lapply(medidas, function(m) numeric(0))
    return(out)
  }
  valores <- as.matrix(as.data.frame(lapply(df[medidas], as.numeric)))
  tem <- !is.na(valores)
  valores[!tem] <- 0
  somas <- rowsum(valores, id)
  somas[rowsum(tem + 0L, id) == 0] <- NA
  out[medidas] <- as.data.frame(somas)
  out
}
