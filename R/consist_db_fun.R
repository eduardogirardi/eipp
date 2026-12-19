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
#'   \item \strong{falta_cap} - CAP vazio ou zero em código que exige CAP. Só C (caída), F (falha) e M (morta ou seca) dispensam o CAP; árvore sem código conta como N.
#'   \item \strong{falta_altura} - altura vazia ou zero em árvore com código H ou Q.
#'   \item \strong{codigo_vazio} - \code{cod1} e \code{cod2} vazios. O correto é N em \code{cod1}.
#'   \item \strong{cod2_sem_cod1} - código em \code{cod2} com \code{cod1} vazio. O código deve estar em \code{cod1}.
#'   \item \strong{N_com_outro_codigo} - N junto com outro código. Fuste N não recebe outro código: com N em \code{cod1}, \code{cod2} deve ficar vazio.
#'   \item \strong{codigo_repetido} - o mesmo código em \code{cod1} e \code{cod2}.
#' }
#' Quando uma linha tem mais de um problema, eles aparecem separados por
#' vírgula. Linhas sem problema ficam com \code{NA}. Os códigos são comparados
#' em letras maiúsculas e sem espaços (\code{"n "} é lido como N).
#'
#' @section Preenchimento correto de cod1 e cod2:
#' \tabular{lll}{
#'   \strong{cod1} \tab \strong{cod2} \tab \strong{situação} \cr
#'   N  \tab NA \tab fuste normal \cr
#'   B  \tab NA \tab um código \cr
#'   B  \tab H  \tab dois códigos \cr
#'   NA \tab NA \tab errado: deve ser N / NA \cr
#'   NA \tab B  \tab errado: deve ser B / NA \cr
#'   N  \tab B  \tab errado: deve ser B / NA \cr
#'   B  \tab B  \tab errado: deve ser B / NA
#' }
#'
#' @section Correções com edit = TRUE:
#' \itemize{
#'   \item \strong{código inexistente} - o código é apagado (vira \code{NA}).
#'   \item \strong{posição dos códigos} - nesta ordem: código de \code{cod2} com \code{cod1} vazio vai para \code{cod1} (\code{codigo_movido}); código repetido em \code{cod2} é apagado (\code{codigo_repetido_removido}); N junto com outro código é apagado e o outro código fica em \code{cod1} (\code{N_removido}); \code{cod1} e \code{cod2} vazios recebem N em \code{cod1} (\code{N_adicionado}).
#'   \item \strong{fuste duplicado} - fica só a primeira linha de cada fuste; as demais são removidas.
#'   \item \strong{B faltante} - em árvores com mais de um fuste, B é adicionado aos fustes sem B: em \code{cod1} se estiver vazio ou for N; senão em \code{cod2} se estiver vazio ou for N. Se os dois campos tiverem outros códigos, o fuste não é alterado.
#' }
#' As correções são feitas nessa ordem e as verificações são refeitas no
#' final. Assim, \strong{inconsistencia} mostra só os problemas que
#' continuam, e a nova coluna \strong{correcao} mostra o que foi alterado em
#' cada linha (\code{codigo_removido}, \code{codigo_movido},
#' \code{codigo_repetido_removido}, \code{N_removido}, \code{N_adicionado},
#' \code{B_adicionado}). Os problemas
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


    # 2b. posicao dos codigos em cod1 e cod2 ----

    # codigos padronizados e reorganizados (ver arruma_cod_cdb no final)
    a <- arruma_cod_cdb(pad_cod_cdb(bd$cod1), pad_cod_cdb(bd$cod2))

    # linhas alteradas por alguma regra
    mud <- a$movido | a$repetido | a$n_outro | a$vazio

    # grava os codigos reorganizados so nas linhas alteradas
    bd$cod1[mud] <- a$c1[mud]
    bd$cod2[mud] <- a$c2[mud]

    # anota cada regra aplicada
    corr <- anota_cdb(corr, a$movido, "codigo_movido")
    corr <- anota_cdb(corr, a$repetido, "codigo_repetido_removido")
    corr <- anota_cdb(corr, a$n_outro, "N_removido")
    corr <- anota_cdb(corr, a$vazio, "N_adicionado")


    # 2c. fustes duplicados ----

    # leva as anotacoes para dentro da base, para que acompanhem as linhas
    # quando as duplicadas forem removidas
    bd$.corr <- corr

    # mantem so a primeira linha de cada arvore + fuste (.keep_all mantem
    # todas as colunas)
    bd <- bd %>%
      dplyr::distinct(dplyr::across(tidyselect::all_of(c(ia, "fuste"))), .keep_all = TRUE)

    # numero de linhas removidas
    n_dup <- n0 - nrow(bd)


    # 2d. B faltante em arvores com mais de um fuste ----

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
        # B vai para cod1 se ele estiver vazio ou for N (N nao fica junto com outro codigo)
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
  tipos <- c("fuste_duplicado", "codigo_inexistente", "codigo_vazio",
             "cod2_sem_cod1", "N_com_outro_codigo", "codigo_repetido",
             "codigo_B_inconsistente", "falta_cap", "falta_altura")

  # copia de trabalho: as verificacoes sao feitas em x, sem alterar bd
  x <- bd %>%
    # codigos padronizados (maiusculas, sem espacos)
    dplyr::mutate(.c1 = pad_cod_cdb(cod1),
                  .c2 = pad_cod_cdb(cod2)) %>%

    # posicao dos codigos (avaliada nos codigos como estao na base)
    dplyr::mutate(
      # cod1 e cod2 vazios (o correto e N em cod1)
      codigo_vazio = is.na(.c1) & is.na(.c2),
      # codigo em cod2 com cod1 vazio
      cod2_sem_cod1 = is.na(.c1) & !is.na(.c2),
      # N junto com outro codigo (em qualquer um dos campos)
      N_com_outro_codigo = (.c1 %in% "N" & !is.na(.c2) & !(.c2 %in% "N")) |
                           (.c2 %in% "N" & !is.na(.c1) & !(.c1 %in% "N")),
      # mesmo codigo em cod1 e cod2
      codigo_repetido = !is.na(.c1) & !is.na(.c2) & .c1 == .c2) %>%

    # para as demais verificacoes os codigos sao comparados ja reorganizados
    # (cod1 e cod2 vazios contam como N / NA)
    # (.c1n guarda o novo cod1 para que o novo cod2 use o cod1 original)
    dplyr::mutate(.c1n = arruma_cod_cdb(.c1, .c2)$c1,
                  .c2 = arruma_cod_cdb(.c1, .c2)$c2,
                  .c1 = .c1n) %>%

    # fuste duplicado: mais de uma linha com a mesma arvore + fuste
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(ia, "fuste")))) %>%
    dplyr::mutate(fuste_duplicado = dplyr::n() > 1) %>%
    dplyr::ungroup() %>%

    dplyr::mutate(
      # codigo inexistente: cod1 ou cod2 preenchido e fora da lista de validos
      codigo_inexistente = (!is.na(.c1) & !(.c1 %in% cod_validos_cdb)) |
                           (!is.na(.c2) & !(.c2 %in% cod_validos_cdb)),
      # falta CAP: CAP vazio ou <= 0 em arvore que nao e C, F nem M
      falta_cap = (is.na(cap) | cap <= 0) &
                  !(.c1 %in% c("C", "F", "M")) & !(.c2 %in% c("C", "F", "M")),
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
    n_pos <- sum(grepl("codigo_movido|codigo_repetido_removido|N_removido|N_adicionado", corr))
    message("Correcoes: ", n_dup, " linha(s) de fuste duplicado removida(s), ",
            n_rem, " linha(s) com codigo removido, ",
            n_pos, " linha(s) com codigos reorganizados, ",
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

# reorganiza cod1 e cod2 conforme as regras de preenchimento
# (recebe os codigos ja padronizados; devolve os codigos novos e, para cada
# regra, um vetor TRUE/FALSE com as linhas em que ela foi aplicada)
arruma_cod_cdb <- function(c1, c2) {
  # 1. codigo so em cod2: passa para cod1
  movido <- is.na(c1) & !is.na(c2)
  c1[movido] <- c2[movido]
  c2[movido] <- NA_character_
  # 2. mesmo codigo nos dois campos: apaga o cod2
  repetido <- !is.na(c1) & !is.na(c2) & c1 == c2
  c2[repetido] <- NA_character_
  # 3. N junto com outro codigo: apaga o N e o outro codigo fica em cod1
  n1 <- c1 %in% "N" & !is.na(c2)
  c1[n1] <- c2[n1]
  c2[n1] <- NA_character_
  n2 <- c2 %in% "N" & !is.na(c1)
  c2[n2] <- NA_character_
  # 4. sem codigo: N em cod1
  vazio <- is.na(c1) & is.na(c2)
  c1[vazio] <- "N"
  list(c1 = c1, c2 = c2, movido = movido, repetido = repetido,
       n_outro = n1 | n2, vazio = vazio)
}

# acrescenta uma anotacao ao texto de correcao das linhas marcadas
anota_cdb <- function(corr, marca, texto) {
  corr[marca] <- ifelse(is.na(corr[marca]), texto, paste(corr[marca], texto, sep = ", "))
  corr
}
