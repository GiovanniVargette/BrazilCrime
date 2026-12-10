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
#'     a non-missing count.}
#'   \item{meses_com_linhas_somadas}{Number of months in which the source had
#'     more than one row for the same place, indicator and breakdown. Following
#'     the Ministry's guidance, those rows were added together.}
#' }
#' @source Computed from the SINESP VDE database, Ministry of Justice and
#'   Public Security.
#' @seealso [get_sinesp_vde_data()], [sinesp_vde_dicionario]
"sinesp_vde_cobertura"
