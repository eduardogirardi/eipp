#' Une os dados de campo ao cadastro florestal
#'
#' Esta função une os dados de campo (saída da \code{\link{read_dc}}) ao
#' cadastro florestal (saída da \code{\link{read_cad}}), trazendo para cada
#' árvore medida as informações cadastrais do seu talhão (data de plantio,
#' material genético, espaçamento, área plantada etc.). \cr
#' \cr
#' A união é feita pelo \strong{identificador de talhão} (\code{it}). \cr
#'
#' @section Identificadores:
#' No pacote, os registros são identificados por três conjuntos de variáveis,
#' usados como parâmetros das funções: \cr
#' \cr
#' \strong{it} - identificador de talhão: \code{regiao}, \code{projeto},
#' \code{talhao}, \code{ciclo}, \code{rotacao} \cr
#' \strong{ip} - identificador de parcela: \code{it} + \code{parcela} \cr
#' \strong{im} - identificador de medição: \code{ip} + \code{data_medicao}
#' (aaaammdd) \cr
#' \cr
#' Os valores padrão seguem os nomes gerados por \code{\link{read_dc}} e
#' \code{\link{read_cad}}. Para usar outra combinação, basta informar um
#' vetor com os nomes das variáveis (ex.: \code{it = c("projeto", "talhao")}).
#'
#' @section Verificações:
#' A função avisa (\code{warning}) quando encontra problemas no cadastro: \cr
#' \cr
#' \strong{Talhões duplicados no cadastro} - quando o mesmo \code{it} aparece
#' em mais de uma linha do cadastro, apenas a primeira linha é mantida. O aviso
#' informa quantos talhões estavam duplicados. \cr
#' \strong{Talhões sem cadastro} - talhões dos dados de campo que não existem
#' no cadastro são \strong{removidos} do resultado (a união é do tipo
#' \code{inner_join}). O aviso informa quantos talhões e quantas linhas foram
#' perdidos, e lista os talhões. \cr
#' \cr
#' Variáveis que existem nas duas bases e não fazem parte do \code{it} recebem
#' os sufixos \code{.x} (campo) e \code{.y} (cadastro), como na
#' \code{\link[dplyr]{inner_join}}.
#'
#' @param dc dataframe com os dados de campo - saída da \code{\link{read_dc}}
#' @param cad dataframe com o cadastro florestal - saída da \code{\link{read_cad}}
#' @param it vetor com os nomes das variáveis que identificam o talhão, usadas
#'   para unir as bases. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao")}
#' @param ... outros argumentos da \code{\link[dplyr]{inner_join}} (ex.: \code{suffix})
#'
#' @return um tibble com os dados de campo e, à direita, as variáveis do
#'   cadastro. Contém apenas as linhas cujo talhão existe no cadastro
#'
#' @seealso \code{\link{read_dc}}, \code{\link{read_cad}}
#'
#' @examples
#' \dontrun{
#'  dc  <- read_dc("dados_campo.xlsx")
#'  cad <- read_cad("cadastro.xlsx")
#'
#'  # uniao pelo identificador de talhao padrao
#'  dt <- cad_join(dc, cad)
#'
#'  # uniao por outro identificador
#'  dt <- cad_join(dc, cad, it = c("projeto", "talhao", "ciclo", "rotacao"))
#' }
#'
#' @export
cad_join <- function(dc, cad, it = c("regiao", "projeto", "talhao", "ciclo", "rotacao"), ...){

  #verifica se as variaveis do it existem nas duas bases
  falta_dc  <- setdiff(it, names(dc))
  falta_cad <- setdiff(it, names(cad))
  if (length(falta_dc) > 0) {
    stop("Variaveis do 'it' ausentes nos dados de campo: ", paste(falta_dc, collapse = ", "))
  }
  if (length(falta_cad) > 0) {
    stop("Variaveis do 'it' ausentes no cadastro: ", paste(falta_cad, collapse = ", "))
  }

  #remove talhoes duplicados no cadastro
  dup <- duplicated(cad[it])
  if (any(dup)) {
    n_dup <- nrow(unique(cad[dup, it, drop = FALSE]))
    warning("PROBLEMA com o cadastro: ", n_dup, " talhao(oes) duplicado(s). ",
            "Mantida apenas a primeira linha de cada. VERIFIQUE o cadastro florestal.",
            call. = FALSE)
    cad <- cad[!dup, , drop = FALSE]
  }

  #talhoes do campo sem cadastro
  sem_cad <- dplyr::anti_join(dc, cad, by = it)
  if (nrow(sem_cad) > 0) {
    talhoes <- unique(sem_cad[it])
    lista <- apply(talhoes, 1, function(x) paste(trimws(x), collapse = " | "))
    warning("PROBLEMA com o cadastro: ", nrow(talhoes), " talhao(oes) dos dados de campo sem cadastro (",
            nrow(sem_cad), " linha(s) removida(s)). VERIFIQUE o cadastro florestal.\n",
            paste(utils::head(lista, 20), collapse = "\n"),
            if (length(lista) > 20) paste0("\n... e mais ", length(lista) - 20) else "",
            call. = FALSE)
  }

  #junta dados de campo com o cadastro
  dt <- dplyr::inner_join(dc, cad, by = it, ...)

  return(dt)
}
