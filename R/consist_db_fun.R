#' Verificação de consistência dos dados de campo
#'
#' Confere os códigos e as regras de coleta dos dados de campo já unidos ao
#' cadastro (saída de \code{\link{cad_join}}) e marca os problemas encontrados
#' em uma nova coluna \strong{inconsistencia}. Com \code{edit = TRUE}, a função
#' também corrige os problemas que têm correção automática.
#'
#' @section Problemas verificados:
#' \itemize{
#'   \item \strong{fuste_duplicado} - mais de uma linha com o mesmo \code{im} + linha + arvore + fuste.
#'   \item \strong{codigo_inexistente} - \code{cod1} ou \code{cod2} fora da tabela de códigos de \code{\link{read_dc}}, incluindo os reservados (E, J, K, L, O, R, S, W, X, Z).
#'   \item \strong{codigo_B_inconsistente} - árvore com mais de um fuste em que algum fuste não tem B; árvore com B e um só fuste; ou árvore sem o fuste 1. Todas as linhas da árvore são marcadas.
#'   \item \strong{falta_cap} - CAP vazio ou zero em código que exige CAP. Só C (caída) e F (falha) dispensam o CAP; árvore sem código conta como N.
#'   \item \strong{falta_altura} - altura vazia ou zero em árvore com código H ou Q.
#' }
#' Quando uma linha tem mais de um problema, eles aparecem separados por
#' vírgula. Linhas sem problema ficam com \code{NA}. Os códigos são comparados
#' em letras maiúsculas e sem espaços (\code{"n "} é lido como N).
#'
#' @section Correções com edit = TRUE:
#' \itemize{
#'   \item \strong{fuste duplicado} - fica só a primeira linha de cada fuste; as demais são removidas.
#'   \item \strong{código inexistente} - o código é apagado (vira \code{NA}).
#'   \item \strong{B faltante} - em árvores com mais de um fuste, B é adicionado aos fustes sem B: em \code{cod1} se estiver vazio ou for N; senão em \code{cod2} se estiver vazio ou for N. Se os dois campos tiverem outros códigos, o fuste não é alterado.
#' }
#' As correções são feitas nessa ordem e as verificações são refeitas no
#' final. Assim, \strong{inconsistencia} mostra só os problemas que
#' continuam, e a nova coluna \strong{correcao} mostra o que foi alterado em
#' cada linha (\code{codigo_removido}, \code{B_adicionado}). Os problemas
#' \code{falta_cap}, \code{falta_altura}, B em árvore de um só fuste e árvore
#' sem fuste 1 não têm correção automática.
#'
#' @param bd data frame com os dados de campo unidos ao cadastro - saída de
#'   \code{\link{cad_join}}.
#' @param im identificador de medição. Padrão: regiao, projeto, talhao, ciclo,
#'   rotacao, parcela, dt_med.
#' @param edit \code{FALSE} (padrão) só marca os problemas; \code{TRUE} também
#'   aplica as correções automáticas.
#'
#' @return O data frame \code{bd} com a coluna \strong{inconsistencia} no final
#'   e, com \code{edit = TRUE}, também a coluna \strong{correcao}. Um resumo
#'   com o número de linhas de cada problema e de cada correção é mostrado no
#'   console.
#'
#' @seealso \code{\link{read_dc}} (tabela de códigos), \code{\link{cad_join}},
#'   \code{\link{cal_var}}
#'
#' @examples
#' \dontrun{
#' bd <- cad_join(read_dc("campo.xlsx"), read_cad("cadastro.xlsx"))
#'
#' # so verifica
#' bd <- consist_db(bd)
#' dplyr::filter(bd, !is.na(inconsistencia))
#'
#' # verifica e corrige o que for possivel
#' bd <- consist_db(bd, edit = TRUE)
#' }
#'
#' @export

consist_db <- function(bd,
                       im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                       edit = FALSE){

  # 1. verificacao das variaveis ---------------------------------------------

  # colunas de que a funcao precisa (unique tira repeticoes)
  req <- unique(c(im, "linha", "arvore", "fuste", "cap", "alt", "cod1", "cod2"))

  # colunas necessarias que nao existem em bd; se faltar alguma, para com erro
  falta <- setdiff(req, names(bd))
  if (length(falta) > 0) {
    stop("bd nao possui as variaveis: ", paste(falta, collapse = ", "), call. = FALSE)
  }

  # apaga as colunas de resultado de uma execucao anterior (se existirem)
  bd$inconsistencia <- NULL
  bd$correcao <- NULL

  # identificador de arvore: medicao + linha + arvore
  ia <- c(im, "linha", "arvore")


  # 2. correcoes (so com edit = TRUE) ----------------------------------------

  if (edit) {

    # numero de linhas antes das correcoes (para contar os duplicados removidos)
    n0 <- nrow(bd)

    # anotacoes das correcoes: um texto por linha, comecando vazio (NA)
    corr <- rep(NA_character_, n0)


    # 2a. codigos inexistentes ----

    # TRUE quando o codigo esta preenchido e nao esta na lista de validos
    rem1 <- !is.na(pad_cod_cdb(bd$cod1)) & !(pad_cod_cdb(bd$cod1) %in% cod_validos_cdb)
    rem2 <- !is.na(pad_cod_cdb(bd$cod2)) & !(pad_cod_cdb(bd$cod2) %in% cod_validos_cdb)

    # apaga os codigos inexistentes
    bd$cod1[rem1] <- NA
    bd$cod2[rem2] <- NA

    # anota as linhas em que algum codigo foi apagado
    corr[rem1 | rem2] <- "codigo_removido"


    # 2b. fustes duplicados ----

    # leva as anotacoes para dentro da base, para que acompanhem as linhas
    # quando as duplicadas forem removidas
    bd$.corr <- corr

    # mantem so a primeira linha de cada arvore + fuste (.keep_all mantem
    # todas as colunas)
    bd <- bd %>%
      dplyr::distinct(dplyr::across(tidyselect::all_of(c(ia, "fuste"))), .keep_all = TRUE)

    # numero de linhas removidas
    n_dup <- n0 - nrow(bd)


    # 2c. B faltante em arvores com mais de um fuste ----

    bd <- bd %>%
      # colunas temporarias: codigos padronizados e se o fuste ja tem B
      dplyr::mutate(.c1 = pad_cod_cdb(cod1),
                    .c2 = pad_cod_cdb(cod2),
                    .b = .c1 %in% "B" | .c2 %in% "B") %>%
      # por arvore: precisa de B quando a arvore tem mais de um fuste e
      # este fuste ainda nao tem B
      dplyr::group_by(dplyr::across(tidyselect::all_of(ia))) %>%
      dplyr::mutate(.add_b = dplyr::n_distinct(fuste) > 1 & !.b) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        # B vai para cod1 se ele estiver vazio ou for N
        .em1 = .add_b & (is.na(.c1) | .c1 %in% "N"),
        # senao, vai para cod2 se ele estiver vazio ou for N
        # (se os dois tiverem outros codigos, o fuste nao e alterado)
        .em2 = .add_b & !.em1 & (is.na(.c2) | .c2 %in% "N"),
        # grava o B no campo escolhido; nas demais linhas mantem o codigo
        cod1 = ifelse(.em1, "B", cod1),
        cod2 = ifelse(.em2, "B", cod2),
        # anota "B_adicionado", juntando com uma anotacao anterior se houver
        .corr = dplyr::case_when(
          (.em1 | .em2) & !is.na(.corr) ~ paste(.corr, "B_adicionado", sep = ", "),
          (.em1 | .em2) ~ "B_adicionado",
          TRUE ~ .corr)) %>%
      # apaga as colunas temporarias
      dplyr::select(-c(.c1, .c2, .b, .add_b, .em1, .em2))

    # traz as anotacoes de volta para o vetor corr e apaga a coluna temporaria
    corr <- bd$.corr
    bd$.corr <- NULL
  }


  # 3. verificacoes (sempre; depois das correcoes, se edit = TRUE) -----------

  # nomes dos problemas, na ordem em que aparecem na coluna inconsistencia
  tipos <- c("fuste_duplicado", "codigo_inexistente", "codigo_B_inconsistente",
             "falta_cap", "falta_altura")

  # copia de trabalho: as verificacoes sao feitas em x, sem alterar bd
  x <- bd %>%
    # codigos padronizados (maiusculas, sem espacos)
    dplyr::mutate(.c1 = pad_cod_cdb(cod1),
                  .c2 = pad_cod_cdb(cod2)) %>%

    # fuste duplicado: mais de uma linha com a mesma arvore + fuste
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(ia, "fuste")))) %>%
    dplyr::mutate(fuste_duplicado = dplyr::n() > 1) %>%
    dplyr::ungroup() %>%

    dplyr::mutate(
      # codigo inexistente: cod1 ou cod2 preenchido e fora da lista de validos
      codigo_inexistente = (!is.na(.c1) & !(.c1 %in% cod_validos_cdb)) |
                           (!is.na(.c2) & !(.c2 %in% cod_validos_cdb)),
      # falta CAP: CAP vazio ou <= 0 em arvore que nao e C nem F
      falta_cap = (is.na(cap) | cap <= 0) &
                  !(.c1 %in% c("C", "F")) & !(.c2 %in% c("C", "F")),
      # falta altura: codigo H ou Q com altura vazia ou <= 0
      falta_altura = (.c1 %in% c("H", "Q") | .c2 %in% c("H", "Q")) &
                     (is.na(alt) | alt <= 0),
      # temporaria: o fuste tem B?
      .b = .c1 %in% "B" | .c2 %in% "B") %>%

    # codigo B inconsistente, avaliado por arvore (todas as linhas da arvore
    # recebem o mesmo resultado)
    dplyr::group_by(dplyr::across(tidyselect::all_of(ia))) %>%
    dplyr::mutate(
      # numero de fustes da arvore
      .nf = dplyr::n_distinct(fuste),
      # marcado se: varios fustes e algum sem B; um so fuste com B;
      # ou nenhum fuste numero 1
      codigo_B_inconsistente = (.nf > 1 & !all(.b)) |
                               (.nf == 1 & any(.b)) |
                               !any(fuste %in% 1)) %>%
    dplyr::ungroup()

  # matriz TRUE/FALSE: uma linha por registro, uma coluna por problema
  m <- as.matrix(x[, tipos])
  m[is.na(m)] <- FALSE

  # para cada linha da matriz, junta os nomes dos problemas TRUE em um texto
  # ("codigo_inexistente, falta_cap"); sem problema, fica NA
  bd$inconsistencia <- apply(m, 1, function(r) {
    if (any(r)) paste(tipos[r], collapse = ", ") else NA_character_
  })


  # 4. resumo no console -----------------------------------------------------

  # correcoes: grava a coluna correcao e conta cada tipo de correcao
  if (edit) {
    bd$correcao <- corr
    n_rem <- sum(grepl("codigo_removido", corr))
    n_b <- sum(grepl("B_adicionado", corr))
    message("Correcoes: ", n_dup, " linha(s) de fuste duplicado removida(s), ",
            n_rem, " linha(s) com codigo removido, ",
            n_b, " fuste(s) com B adicionado.")
  }

  # problemas: numero de linhas com cada problema (TRUE conta como 1)
  n_tipo <- colSums(m)
  if (sum(n_tipo) == 0) {
    message("Nenhuma inconsistencia encontrada.")
  } else {
    # mostra so os problemas que aparecem
    n_tipo <- n_tipo[n_tipo > 0]
    message("Linhas com inconsistencia: ", sum(!is.na(bd$inconsistencia)),
            " de ", nrow(bd), "\n",
            paste0("  ", names(n_tipo), ": ", n_tipo, collapse = "\n"))
  }

  return(bd)
}


# funcoes e objetos internos (sem @export: usados so dentro do pacote) ---------

# lista dos codigos validos (tabela da read_dc)
cod_validos_cdb <- c("A", "B", "C", "D", "F", "G", "H", "I", "M", "N",
                     "P", "Q", "T", "U", "V", "Y")

# padroniza os codigos para comparacao
pad_cod_cdb <- function(cod) {
  # texto, sem espacos nas pontas e em maiusculas ("n " -> "N")
  cod <- toupper(trimws(as.character(cod)))
  # texto vazio vira NA
  cod[cod == ""] <- NA_character_
  cod
}
