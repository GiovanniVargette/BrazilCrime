#' br_crime_predict Function
#'
#' Performs automatic ARIMA modeling and forecasting on crime time series data.
#'
#' @param dados Data.frame com uma unica serie temporal (um evento, uma UF e um
#'   municipio), contendo as colunas evento, uf, municipio, data e uma coluna
#'   com os valores numericos. Nao pode haver periodos repetidos nem faltando.
#' @param ts_col Nome da coluna (string) com os dados da serie temporal (ex: "total_vitima").
#' @param freq Frequencia temporal: "monthly" ou "yearly". Padrao e "monthly".
#' @param h Horizonte da previsao, em periodos (meses ou anos, conforme `freq`). Padrao: 12.
#' @param level Nivel de confianca do intervalo de previsao. Padrao: 95.
#'
#' @details A transformacao de Box-Cox e escolhida automaticamente
#'   (`lambda = "auto"` em [forecast::auto.arima()]).
#'
#' @return Lista com modelo ajustado, previsao e grafico ggplot2.
#' @importFrom stats ts setNames
#' @importFrom utils globalVariables
#' @export

br_crime_predict <- function(dados, ts_col, freq = "monthly", h = 12, level = 95) {
  if (missing(dados) || missing(ts_col)) {
    stop("Voce deve fornecer o data.frame 'dados' e o nome da coluna da serie temporal ('ts_col')")
  }

  # Verificar colunas obrigatórias
  if (!all(c("data", "evento", "municipio", "uf") %in% names(dados))) {
    stop("O data.frame 'dados' deve conter as colunas: data, evento, municipio e uf")
  }

  freq <- match.arg(freq, c("monthly", "yearly"))

  if (!ts_col %in% names(dados) || !is.numeric(dados[[ts_col]])) {
    stop("'ts_col' deve ser o nome de uma coluna numerica de 'dados'")
  }

  # Converter data
  if (is.character(dados$data)) {
    dados$data <- as.Date(paste0(substr(dados$data, 1, 7), "-01"))
  } else if (inherits(dados$data, "Date")) {
    dados$data <- as.Date(format(dados$data, "%Y-%m-01"))
  } else {
    stop("A coluna 'data' deve estar no formato 'YYYY-MM' ou ser do tipo Date")
  }

  # A funcao modela uma unica serie: mais de um evento ou local, periodos
  # repetidos ou faltando gerariam uma serie sem sentido.
  for (col in c("evento", "uf", "municipio")) {
    if (length(unique(dados[[col]])) != 1) {
      stop("'dados' deve conter uma unica serie: a coluna '", col,
           "' tem mais de um valor. Filtre ou agregue antes de prever.")
    }
  }
  if (anyDuplicated(dados$data) > 0) {
    stop("'dados' tem mais de uma linha por periodo. Agregue os valores ",
         "(por exemplo, somando as desagregacoes) antes de prever.")
  }

  dados <- dados[order(dados$data), ]
  passo <- if (freq == "monthly") "month" else "year"
  esperado <- seq.Date(min(dados$data), max(dados$data), by = passo)
  if (!identical(as.numeric(dados$data), as.numeric(esperado))) {
    stop("A serie tem periodos faltando entre ", format(min(dados$data), "%Y-%m"),
         " e ", format(max(dados$data), "%Y-%m"), ".")
  }

  # Série numérica
  ts_data <- dados[[ts_col]]

  # Conversão para objeto ts
  message("Convertendo dados para objeto 'ts'")
  start_year <- as.integer(format(min(dados$data), "%Y"))
  start_period <- if (freq == "monthly") as.integer(format(min(dados$data), "%m")) else 1
  frequency <- if (freq == "monthly") 12 else 1

  ts_obj <- ts(ts_data, start = c(start_year, start_period), frequency = frequency)

  # Ajuste do modelo ARIMA com BIC fixado
  model <- forecast::auto.arima(
    ts_obj,
    lambda = "auto",
    stepwise = TRUE,
    trace = FALSE,
    approximation = FALSE,
    allowdrift = TRUE,
    allowmean = TRUE,
    ic = "bic"
  )

  # Previsão
  fcast <- forecast::forecast(model, h = h, level = level)

  # Preparar datas futuras: comecam no periodo seguinte ao ultimo observado
  future_dates <- seq.Date(from = max(dados$data), by = passo, length.out = h + 1)[-1]
  full_dates <- c(dados$data, future_dates)

  # Preparar data.frame do gráfico
  df_plot <- data.frame(
    date = full_dates,
    value = c(ts_data, rep(NA, h)),
    fitted = c(as.numeric(model$fitted), rep(NA, h)),
    forecast = c(rep(NA, length(ts_data)), as.numeric(fcast$mean)),
    lower = c(rep(NA, length(ts_data)), fcast$lower[, 1]),
    upper = c(rep(NA, length(ts_data)), fcast$upper[, 1])
  )


  # Metadados para o título
  tipo_crime <- unique(dados$evento)
  localidade <- paste0(unique(dados$municipio), " - ", unique(dados$uf))
  conf_label <- paste0("Intervalo de confian\u00e7a (", level, "%)")


  p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = date)) +
    ggplot2::geom_line(ggplot2::aes(y = value, color = "Valor real (observado)"), linewidth = 0.9, na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(y = forecast, color = "Valor previsto"), linetype = "dashed", linewidth = 1.2, na.rm = TRUE) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = conf_label), alpha = 0.25, na.rm = TRUE) +
    ggplot2::labs(
      title = paste0(tipo_crime),
      subtitle = paste0(localidade),
      y = "Quantidade",
      x = "",
      color = "",
      fill = ""
    ) +
    ggplot2::scale_color_manual(values = c("Valor real (observado)" = "#1B9E77", "Valor previsto" = "#D95F02")) +
    ggplot2::scale_fill_manual(values = setNames("#7570B3", conf_label)) +
    ggplot2::scale_x_date(date_labels = "%b %Y", date_breaks = "6 months") +
    ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(
      legend.position = "bottom",
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )

  print(p)

  return(list(model = model, forecast = fcast, plot = p, data = df_plot))

}

# Evitar notas no R CMD check sobre variáveis do ggplot2
globalVariables(c(
  "value", "forecast", "lower", "upper"
))
