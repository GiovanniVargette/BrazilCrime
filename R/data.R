#' Dictionary of the SINESP VDE indicators
#'
#' One row per indicator (`evento`) of the SINESP VDE database, stating how it
#' is counted, in which column the count is stored and at which territorial
#' level it is available. Only some indicators are broken down by
#' municipality; the others exist only as state totals.
#'
#' @format A data frame with one row per indicator and the columns:
#' \describe{
#'   \item{evento}{Name of the indicator, exactly as in the source.}
#'   \item{categoria}{Category used by the `category` argument of
#'     [get_sinesp_vde_data()].}
#'   \item{unidade}{Counting unit: victims (`"vítimas"`), occurrences
#'     (`"ocorrências"`), kilograms (`"kg"`), firearms (`"armas"`), arrest
#'     warrants (`"mandados"`), people (`"pessoas"`), among others.}
#'   \item{coluna_contagem}{Column of the source that holds the count for this
#'     indicator: `total_vitima`, `total` or `total_peso`.}
#'   \item{nivel_territorial}{`"municipio"` if the indicator is broken down by
#'     municipality, `"uf"` if it exists only as a state total.}
#'   \item{desagregacoes}{Additional breakdowns available for the indicator:
#'     `sexo` (columns `feminino`, `masculino`, `nao_informado`), `arma`,
#'     `agente`, `faixa_etaria` and `abrangencia` (state police, Federal
#'     Police or Federal Highway Police).}
#' }
#' @source Compiled by the package authors from the SINESP VDE database,
#'   Ministry of Justice and Public Security.
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_cobertura]
#' @examples
#' # Indicators available by municipality
#' subset(sinesp_vde_dicionario, nivel_territorial == "municipio")
"sinesp_vde_dicionario"

#' Coverage of the SINESP VDE series by state and indicator
#'
#' Coverage computed from the copy of the SINESP VDE database shipped with the
#' package: first and last month with data for each state, indicator and
#' reporting body. Series do not start in the same month in every state, and
#' some have months without data.
#'
#' @format A data frame with one row per state, indicator and `abrangencia`:
#' \describe{
#'   \item{uf}{State abbreviation.}
#'   \item{evento}{Indicator.}
#'   \item{abrangencia}{Reporting body: `"Estadual"`, `"Polícia Federal"` or
#'     `"Polícia Rodoviária Federal"`.}
#'   \item{primeiro_mes, ultimo_mes}{First and last month with a non-missing
#'     count (`NA` if the series has no data at all).}
#'   \item{meses_com_dado, meses_sem_dado}{Number of months with and without
#'     a non-missing count. Zeros that the source records in periods the state
#'     reports as unavailable count as missing (see [sinesp_vde_notas]).}
#'   \item{meses_com_linhas_somadas}{Number of months in which the source had
#'     more than one row for the same place, indicator and breakdown. Those rows
#'     were added together.}
#' }
#' @source Computed from the SINESP VDE database, Ministry of Justice and
#'   Public Security.
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_dicionario]
"sinesp_vde_cobertura"

#' Methodological notes of the states
#'
#' Summary, by state and indicator, of the methodological notes that state
#' managers send to the Ministry of Justice and Public Security.
#' [get_sinesp_vde_data()] warns when a note applies to the series requested.
#'
#' Only ten states have published notes (AL, AM, BA, CE, ES, MA, MT, RJ, RS and
#' TO). The absence of a note does not mean that a series is comparable.
#'
#' @format A data frame with one row per note, state and indicator:
#' \describe{
#'   \item{uf}{State abbreviation.}
#'   \item{evento}{Indicator.}
#'   \item{inicio, fim}{First and last month to which the note applies (`NA`
#'     if it applies from the beginning or up to the end of the series).}
#'   \item{tipo}{`"indisponivel"` (the state reports no data for the period,
#'     zeros recorded by the source are replaced by `NA`), `"cobertura parcial"` (only part of
#'     the state or of the records), `"definicao"` (what is counted differs),
#'     `"data de contagem"` (counted by date of report instead of date of the
#'     fact) or `"valor atipico"`.}
#'   \item{nota}{Summary of the note, in Portuguese, written by the package
#'     authors.}
#' }
#' @source Summarised from the notes on the
#'   [Ministry's page](https://www.gov.br/mj/pt-br/assuntos/sua-seguranca/seguranca-publica/estatistica/dados-nacionais-1/base-de-dados-e-notas-metodologicas-dos-gestores-estaduais-sinesp-vde-2022-e-2023),
#'   updated on 2026-12-01.
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_cobertura]
"sinesp_vde_notas"

#' Population of municipalities and states
#'
#' Resident population by year, used by [get_sinesp_vde_data()] to compute
#' rates per 100,000 inhabitants (argument `pop_source`). It can also be joined
#' to the data by `cod_ibge` (municipalities) or `uf` (states).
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
#' `pop_ano`. The table is updated once a year, when new estimates are
#' published.
#'
#' @format A data frame with one row per source, place and year:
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
#' @seealso [get_sinesp_vde_data()]
"sinesp_vde_pop"
