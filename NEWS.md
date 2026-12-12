# BrazilCrime 0.3.0.9000

## Correções

* `get_sinesp_vde_data()`: o argumento `granularity` era ignorado e
  `granularity = "year"` devolvia dados mensais. Agora os dados são somados por
  ano, e a nova coluna `n_meses` indica anos incompletos.
* Os eventos "Estupro de vulnerável" e "Mortes no trânsito" ficavam sem
  categoria e eram descartados ao filtrar por `category`. Todos os eventos da
  base agora são classificados por um dicionário.
* As colunas `feminino`, `masculino` e `nao_informado` estavam gravadas como
  texto; `mes` passa a ser inteiro.
* `get_sinesp_vde_data()` e `br_crime_predict()` usavam `lubridate` e `stringr`
  sem declará-los em `Imports`, o que causava erro para quem não os tivesse
  instalados.
* `br_crime_predict()`: as datas da previsão começavam no último mês observado
  em vez do seguinte, e com `freq = "yearly"` eram geradas mês a mês.

## Novidades

* Base atualizada até outubro de 2026, com a coluna `abrangencia`, que separa
  registros das polícias estaduais, da Polícia Federal e da Polícia Rodoviária
  Federal.
* Nova coluna `cod_ibge`, com o código do IBGE do município. O argumento `city`
  também aceita códigos.
* Novas colunas `unidade`, `valor` e `nivel_territorial` no resultado de
  `get_sinesp_vde_data()`.
* Novo conjunto de dados `sinesp_vde_dicionario`: unidade de contagem, coluna de
  contagem, nível territorial e desagregações de cada indicador.
* Novo conjunto de dados `sinesp_vde_cobertura`: primeiro e último mês com dado
  por UF e indicador. A função avisa quando a consulta inclui séries
  incompletas.
* Novo conjunto de dados `sinesp_vde_notas`: resumo das notas metodológicas de
  dez estados. A função avisa quando alguma afeta a consulta, sobretudo em
  períodos indisponíveis.
* Novo argumento `pop_source` em `get_sinesp_vde_data()`: acrescenta
  população e taxa por 100 mil habitantes, com população do DataSUS/Ripsa
  (`"datasus"`) ou do IBGE (`"ibge"`). As populações ficam no novo conjunto de
  dados `sinesp_vde_pop`.
* Com `pop_source = "datasus"`, também taxas por 100 mil mulheres e por 100 mil
  homens (`taxa_feminina_100mil`, `taxa_masculina_100mil`).
* Nova função `get_sinesp_vde_mvi()`: mortes violentas intencionais (MVI) por
  UF e crimes violentos letais intencionais (CVLI) por município, com taxas.
* Nova função `sinesp_vde_info()`: data de extração, período coberto e hash das
  planilhas de origem da cópia da base que acompanha o pacote.

## Mudanças de comportamento

* Valores inexistentes em `state`, `city`, `category`, `typology` ou `year`
  geram erro em vez de um resultado vazio. Os nomes são comparados sem
  diferenciar maiúsculas e acentos.
* Pedir um município para um indicador que só existe por UF gera um aviso.
* Linhas repetidas da fonte (mesmo local, mês, indicador e desagregação) são
  somadas.
* Zeros que a fonte grava em períodos que o estado declara indisponíveis viram
  `NA` (feminicídio em MT até 2018, por exemplo).
* `br_crime_predict()` recusa dados que não formam uma única série regular.
* A mensagem "Query completed." foi substituída pela data de extração e pelo
  período coberto pela base.
