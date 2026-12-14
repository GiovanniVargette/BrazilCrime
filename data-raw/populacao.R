# Grava no pacote a tabela de população usada para calcular taxas.
#
# Uso (a partir da raiz do pacote):
#   Rscript data-raw/populacao.R
#
# Fontes (totais por ano; na fonte "datasus", também por sexo):
#   - "datasus": estimativas revisadas pela Ripsa e publicadas pelo Ministério da
#     Saúde, por município, de 2000 a 2024, compatíveis com o Censo 2022 e com as
#     Projeções da População do IBGE (revisão 2024). O arquivo de 2025 do mesmo
#     diretório traz a estimativa oficial do IBGE de 2025, distribuída por sexo e
#     idade pelo Ministério. Nota técnica:
#     ftp://ftp.datasus.gov.br/dissemin/publicos/IBGE/doc/NT-POPULACAO-RESIDENTE-2000-2024.pdf
#   - "ibge": estimativas oficiais do IBGE enviadas ao TCU (SIDRA, tabela 6579) e
#     população do Censo 2022 (SIDRA, tabela 4714). O IBGE não publicou
#     estimativa para 2023.
#
# A população das UFs é a soma dos municípios ("datasus") ou o valor que o IBGE
# publica para a UF ("ibge").
#
# Os anos disponíveis são lidos nas próprias fontes (diretório do DataSUS e
# lista de períodos da tabela 6579 do SIDRA), então um ano novo entra sozinho.
# O IBGE publica as estimativas até o fim de agosto; o DataSUS, sem data fixa
# (o arquivo de 2025 saiu em outubro de 2025). O workflow
# .github/workflows/atualizar-populacao.yaml roda este script de setembro a
# novembro e abre um pull request quando a tabela muda.
#
# Os arquivos baixados ficam em data-raw/raw-populacao/ (ignorado pelo git).
# Variáveis de ambiente:
#   BRAZILCRIME_USAR_CACHE=1 .. reaproveita os arquivos já baixados
#   BRAZILCRIME_DADOS_URL ..... endereço das releases de dados, usado para
#                               conferir os municípios da base (padrão: GitHub)

local({
  options(timeout = 600)
  primeiro_ano <- 2015
  usar_cache <- identical(Sys.getenv("BRAZILCRIME_USAR_CACHE"), "1")
  dir_bruto <- "data-raw/raw-populacao"
  dir.create(dir_bruto, showWarnings = FALSE)

  baixar <- function(url, destino) {
    if (!usar_cache || !file.exists(destino)) {
      message("Baixando ", url)
      utils::download.file(url, destino, mode = "wb", quiet = TRUE)
    }
    destino
  }

  # ---- Anos disponíveis -------------------------------------------------------
  ftp_datasus <- "ftp://ftp.datasus.gov.br/dissemin/publicos/IBGE/POPSVS/"
  lista <- readLines(ftp_datasus, warn = FALSE)
  anos_datasus <- 2000 + as.integer(
    sub(".*POPSBR(\\d{2})\\.zip$", "\\1", grep("POPSBR\\d{2}\\.zip$", lista, value = TRUE))
  )
  anos_datasus <- sort(anos_datasus[anos_datasus >= primeiro_ano])

  periodos <- jsonlite::fromJSON(
    "https://servicodados.ibge.gov.br/api/v3/agregados/6579/periodos"
  )
  anos_ibge <- sort(as.integer(periodos$id))
  # 2022 vem do Censo (tabela 4714)
  anos_ibge <- anos_ibge[anos_ibge >= primeiro_ano & anos_ibge != 2022]
  message("Anos no DataSUS: ", paste(range(anos_datasus), collapse = "-"),
          "; no IBGE: ", paste(anos_ibge, collapse = ", "))

  # ---- DataSUS / Ripsa -------------------------------------------------------
  ler_datasus <- function(ano) {
    nome <- sprintf("POPSBR%02d.zip", ano %% 100)
    zip <- baixar(
      paste0(ftp_datasus, nome),
      file.path(dir_bruto, nome)
    )
    dbf <- utils::unzip(zip, exdir = tempdir())
    d <- foreign::read.dbf(dbf, as.is = TRUE)
    unlink(dbf)
    names(d) <- tolower(names(d))
    stopifnot(all(d$ano == ano), all(d$sexo %in% c("1", "2")))
    # sexo: 1 = masculino, 2 = feminino
    tot <- tapply(as.numeric(d$pop), list(d$cod_mun, d$sexo), sum)
    data.frame(cod_ibge = as.integer(rownames(tot)), ano = as.integer(ano),
               populacao = as.integer(tot[, "1"] + tot[, "2"]),
               populacao_masculina = as.integer(tot[, "1"]),
               populacao_feminina = as.integer(tot[, "2"]))
  }
  datasus <- do.call(rbind, lapply(anos_datasus, ler_datasus))

  # ---- IBGE (SIDRA) ----------------------------------------------------------
  sidra <- function(tabela, nivel, variavel, anos, arquivo) {
    url <- sprintf("https://apisidra.ibge.gov.br/values/t/%d/%s/all/v/%d/p/%s",
                   tabela, nivel, variavel, paste(anos, collapse = ","))
    destino <- file.path(dir_bruto, arquivo)
    if (!usar_cache || !file.exists(destino)) {
      message("Baixando ", url)
      writeLines(readLines(url, warn = FALSE, encoding = "UTF-8"), destino,
                 useBytes = TRUE)
    }
    d <- jsonlite::fromJSON(destino)[-1, ]
    data.frame(codigo = as.integer(d$D1C), ano = as.integer(d$D3C),
               populacao = suppressWarnings(as.integer(d$V)))
  }
  rotulo <- paste(range(anos_ibge), collapse = "-")
  ibge_mun <- rbind(
    sidra(6579, "n6", 9324, anos_ibge, paste0("sidra_6579_mun_", rotulo, ".json")),
    sidra(4714, "n6", 93, 2022, "sidra_4714_mun_2022.json")
  )
  ibge_uf <- rbind(
    sidra(6579, "n3", 9324, anos_ibge, paste0("sidra_6579_uf_", rotulo, ".json")),
    sidra(4714, "n3", 93, 2022, "sidra_4714_uf_2022.json")
  )

  # ---- Montagem ----------------------------------------------------------------
  siglas <- c(
    "11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA",
    "16" = "AP", "17" = "TO", "21" = "MA", "22" = "PI", "23" = "CE",
    "24" = "RN", "25" = "PB", "26" = "PE", "27" = "AL", "28" = "SE",
    "29" = "BA", "31" = "MG", "32" = "ES", "33" = "RJ", "35" = "SP",
    "41" = "PR", "42" = "SC", "43" = "RS", "50" = "MS", "51" = "MT",
    "52" = "GO", "53" = "DF"
  )
  uf_de <- function(codigo) unname(siglas[substr(codigo, 1, 2)])

  por_sexo <- function(d, coluna) {
    if (coluna %in% names(d)) d[[coluna]] else NA_integer_
  }
  municipios <- function(d, fonte) {
    data.frame(fonte = fonte, nivel = "municipio", uf = uf_de(d$cod_ibge),
               cod_ibge = d$cod_ibge, ano = d$ano, populacao = d$populacao,
               populacao_masculina = por_sexo(d, "populacao_masculina"),
               populacao_feminina = por_sexo(d, "populacao_feminina"))
  }
  ufs <- function(d, fonte) {
    data.frame(fonte = fonte, nivel = "uf", uf = uf_de(d$codigo),
               cod_ibge = NA_integer_, ano = d$ano, populacao = d$populacao,
               populacao_masculina = por_sexo(d, "populacao_masculina"),
               populacao_feminina = por_sexo(d, "populacao_feminina"))
  }

  datasus_uf <- aggregate(
    cbind(populacao, populacao_masculina, populacao_feminina) ~ cod_ibge + ano,
    transform(datasus, cod_ibge = cod_ibge %/% 100000), sum
  )
  names(datasus_uf)[1] <- "codigo"

  pop <- rbind(
    municipios(datasus, "datasus"),
    ufs(datasus_uf, "datasus"),
    municipios(transform(ibge_mun, cod_ibge = codigo), "ibge"),
    ufs(ibge_uf, "ibge")
  )
  pop <- pop[pop$ano >= primeiro_ano & !is.na(pop$populacao), ]
  pop <- pop[order(pop$fonte, pop$nivel, pop$uf, pop$cod_ibge, pop$ano), ]
  rownames(pop) <- NULL

  # ---- Validação ---------------------------------------------------------------
  # Todo município da base precisa ter população. Os códigos vêm da release de
  # dados local mais recente (data-raw/release/) ou, se não houver, da
  # publicada no GitHub.
  codigos_da_base <- function() {
    locais <- sort(list.files("data-raw/release", "^dados-", full.names = TRUE))
    if (length(locais) > 0) {
      pasta <- locais[length(locais)]
      arquivos <- list.files(pasta, "^sinesp_vde_\\d{4}\\.rds$", full.names = TRUE)
    } else {
      base_url <- Sys.getenv("BRAZILCRIME_DADOS_URL",
                             "https://github.com/GiovanniVargette/BrazilCrime/releases")
      manifesto <- utils::read.csv(paste0(base_url, "/download/dados/manifesto.csv"))
      anos <- manifesto[grepl("^sinesp_vde_\\d{4}\\.rds$", manifesto$arquivo), ]
      arquivos <- vapply(seq_len(nrow(anos)), function(i) {
        destino <- file.path(tempdir(), anos$arquivo[i])
        utils::download.file(
          paste0(base_url, "/download/", anos$versao[i], "/", anos$arquivo[i]),
          destino, mode = "wb", quiet = TRUE
        )
        destino
      }, character(1))
    }
    stopifnot(length(arquivos) > 0)
    unique(unlist(lapply(arquivos, function(a) stats::na.omit(readRDS(a)$cod_ibge))))
  }
  sem_pop <- setdiff(codigos_da_base(), pop$cod_ibge)
  stopifnot(
    !anyNA(pop$uf),
    !anyDuplicated(pop[c("fonte", "nivel", "uf", "cod_ibge", "ano")]),
    all(pop$populacao > 0),
    with(pop[pop$fonte == "datasus", ],
         all(populacao == populacao_masculina + populacao_feminina)),
    all(is.na(pop$populacao_feminina[pop$fonte == "ibge"])),
    length(unique(pop$uf)) == 27,
    length(sem_pop) == 0
  )
  # A soma dos municípios do IBGE deve bater com o total da UF
  soma <- aggregate(populacao ~ uf + ano,
                    pop[pop$fonte == "ibge" & pop$nivel == "municipio", ], sum)
  confere <- merge(soma, pop[pop$fonte == "ibge" & pop$nivel == "uf", ],
                   by = c("uf", "ano"))
  stopifnot(nrow(confere) == nrow(soma),
            all(abs(confere$populacao.x / confere$populacao.y - 1) < 0.001))

  # Só em data/: as funções leem BrazilCrime::sinesp_vde_pop, sem cópia
  # interna, para não aumentar o tamanho do pacote.
  sinesp_vde_pop <- dplyr::as_tibble(pop)
  save(sinesp_vde_pop, file = "data/sinesp_vde_pop.rda",
       compress = "xz", version = 3)
  message("Tabela de população gravada: ", nrow(sinesp_vde_pop), " linhas.")
})
