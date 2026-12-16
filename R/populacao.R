# Tabela de população publicada em cada versão da base.

#' Population of municipalities and states
#'
#' Resident population by year, used by [get_sinesp_vde_data()] and
#' [get_sinesp_vde_mvi()] to compute rates per 100,000 inhabitants (argument
#' `pop_source`). It can also be joined to the data by `cod_ibge`
#' (municipalities) or `uf` (states).
#'
#' The table is part of each dated copy of the database (see
#' [sinesp_vde_info()]): `data_version` returns the population of that copy,
#' the same one used for the rates of [get_sinesp_vde_data()] with the same
#' `data_version`. It is downloaded and kept in the cache like the counts.
#'
#' Two sources are available, and they differ mainly around the 2022 Census:
#' \describe{
#'   \item{`"datasus"`}{Municipal estimates for 2000 to 2024 revised by the
#'     Ministry of Health, following the method of the Interagency Network of
#'     Information for Health (Ripsa), after the 2022 Census. They add up to the
#'     IBGE population projections for the states (2024 revision), so the
#'     series has no break in 2022. The 2025 figures are the official IBGE
#'     estimates distributed by the Ministry of Health. State totals are the sum
#'     of the municipalities.}
#'   \item{`"ibge"`}{Official IBGE estimates sent to the Federal Court of
#'     Accounts (TCU) and, for 2022, the Census count. The national total falls
#'     from 213.3 million in 2021 to 203.1 million in 2022 because the Census
#'     counted fewer people than estimated, and IBGE published no estimate for
#'     2023. State totals are those published by IBGE.}
#' }
#' Years missing from a source are not filled in this table:
#' [get_sinesp_vde_data()] uses the latest earlier year and reports it in
#' `pop_ano`. The monthly update of the database downloads the population
#' again, so new estimates (IBGE publishes them by the end of August; the
#' Ministry of Health has no fixed date) and revisions enter the next copy.
#'
#' @param data_version `"latest"` (default), a version such as
#'   `"dados-2026-12-16"` or `"amostra"` (Acre only; see
#'   [get_sinesp_vde_data()]).
#'
#' @return `NULL` if the table cannot be downloaded. Otherwise, a data frame
#'   with one row per source, place and year:
#' \describe{
#'   \item{fonte}{`"datasus"` or `"ibge"`.}
#'   \item{nivel}{`"municipio"` or `"uf"`.}
#'   \item{uf}{State abbreviation.}
#'   \item{cod_ibge}{IBGE municipality code (`NA` in state rows).}
#'   \item{ano}{Year (from 2015).}
#'   \item{populacao}{Resident population on July 1 (Census: reference date
#'     of the Census, August 1, 2022).}
#'   \item{populacao_masculina, populacao_feminina}{Population by sex
#'     (`"datasus"` only; `NA` in `"ibge"`).}
#' }
#' @source Ministry of Health, DataSUS, "Estudo de estimativas populacionais
#'   para os municípios brasileiros, desagregadas por sexo e idade, 2000-2024"
#'   (<ftp://ftp.datasus.gov.br/dissemin/publicos/IBGE/POPSVS/>); IBGE, SIDRA
#'   tables 6579 (population estimates) and 4714 (2022 Census),
#'   <https://sidra.ibge.gov.br>.
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_info()]
#' @examples
#' pop_ac <- sinesp_vde_pop("amostra")
#' subset(pop_ac, fonte == "datasus" & nivel == "uf")
#'
#' \donttest{
#' if (interactive()) {
#'   pop <- sinesp_vde_pop()
#'   subset(pop, nivel == "uf" & uf == "SP" & ano >= 2020)
#' }
#' }
#' @export
sinesp_vde_pop <- function(data_version = "latest") {
  v <- resolver_versao(data_version)
  if (is.null(v)) return(invisible(NULL))
  ler_pop(v)
}
