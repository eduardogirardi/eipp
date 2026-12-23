# Aplicacao dos coeficientes hipsometricos e calculo das alturas.
# Funcao interna, usada pela fit_hip e pela apply_hip: a regra de aplicacao e a
# regra das alturas (hest, hobs, hqbr, h) ficam escritas em um lugar so.
#
# bd        - base no nivel de fuste (saida da cal_var)
# hip_coefs - tabela de coeficientes (saida da fit_hip)
# ordem     - lista com a ordem de prioridade; cada item e c(modelo, nivel)

aplica_coef_hip <- function(bd, hip_coefs, ordem){

  # --------------------------------------------------------------------------
  # 1. preparacao ------------------------------------------------------------
  # --------------------------------------------------------------------------

  #se a base ja tem alturas estimadas (saida de fit_hip ou apply_hip):
  #a altura medida (hobs) volta a ser o h de entrada
  if ("hobs" %in% names(bd)) {
    bd <- bd %>%
      dplyr::mutate(h = tidyr::replace_na(hobs, 0))
  }

  #remove as colunas de uma execucao anterior
  cols_saida <- c("hobs", "hest", "hqbr", "hip_model", "hip_nivel",
                  "b0_hip", "b1_hip", "b2_hip", "b3_hip")
  bd <- bd %>%
    dplyr::select(-tidyselect::any_of(cols_saida))

  #codigos padronizados (maiusculas, sem espacos), usados no codigo Q
  bd <- bd %>%
    dplyr::mutate(.c1 = pad_cod_cdb(cod1),
                  .c2 = pad_cod_cdb(cod2))

  #chaves (variaveis do estrato) de cada modelo/nivel, gravadas no ajuste
  chaves_est <- hip_coefs %>%
    dplyr::distinct(modelo, nivel, chaves)

  # --------------------------------------------------------------------------
  # 2. aplicacao na ordem de prioridade -------------------------------------
  # --------------------------------------------------------------------------

  #colunas que recebem o ajuste escolhido
  bd <- bd %>%
    dplyr::mutate(hip_model = NA_character_,
                  hip_nivel = NA_character_,
                  b0_hip = NA_real_,
                  b1_hip = NA_real_,
                  b2_hip = NA_real_,
                  b3_hip = NA_real_)

  for (o in ordem) {

    #modelo e nivel deste passo
    mod <- o[1]
    niv <- o[2]

    #chaves deste modelo/nivel gravadas no ajuste; sem ajuste, passa ao proximo
    ch <- chaves_est$chaves[chaves_est$modelo == mod & chaves_est$nivel == niv]
    if (length(ch) == 0) next
    ch <- strsplit(ch, ",")[[1]]

    #.est = texto do estrato do fuste com as mesmas chaves do ajuste
    #(ex.: "R_P_T1_1_1_4"), o mesmo texto que nomeia o ajuste na hip_coefs
    bd <- bd %>%
      tidyr::unite(".est", tidyselect::all_of(ch), sep = "_", remove = FALSE)

    #coeficientes deste modelo e nivel
    #(distinct: um ajuste por estrato, mesmo que hip_coefs tenha linhas repetidas)
    cf <- hip_coefs %>%
      dplyr::filter(modelo == mod & nivel == niv) %>%
      dplyr::distinct(estrato, .keep_all = TRUE) %>%
      dplyr::select(estrato, .b0 = b0, .b1 = b1, .b2 = b2, .b3 = b3)

    #junta os coeficientes pelo texto do estrato
    #(by: coluna .est da base = coluna estrato de cf)
    bd <- bd %>%
      dplyr::left_join(cf, by = c(".est" = "estrato"))

    #.usa = fuste ainda sem ajuste, com dap e com ajuste neste passo
    #(scolforo tambem precisa de hdom e dg da parcela)
    bd <- bd %>%
      dplyr::mutate(.usa = is.na(hip_model) & !is.na(.b0) & !is.na(dap) & dap > 0)

    if (mod == "scolforo") {
      bd <- bd %>%
        dplyr::mutate(.usa = .usa & !is.na(hdom) & hdom > 0 & !is.na(dg) & dg > 0)
    }

    #grava o ajuste nos fustes marcados e remove as colunas temporarias
    bd <- bd %>%
      dplyr::mutate(hip_model = dplyr::if_else(.usa, mod, hip_model),
                    hip_nivel = dplyr::if_else(.usa, niv, hip_nivel),
                    b0_hip = dplyr::if_else(.usa, .b0, b0_hip),
                    b1_hip = dplyr::if_else(.usa, .b1, b1_hip),
                    b2_hip = dplyr::if_else(.usa, .b2, b2_hip),
                    b3_hip = dplyr::if_else(.usa, .b3, b3_hip)) %>%
      dplyr::select(-.b0, -.b1, -.b2, -.b3, -.usa, -.est)
  }


  # --------------------------------------------------------------------------
  # 3. alturas ---------------------------------------------------------------
  # --------------------------------------------------------------------------

  bd <- bd %>%
    #hest pelo modelo escolhido; dap = 0 -> 0; sem ajuste -> NA
    dplyr::mutate(hest = dplyr::case_when(
                    is.na(dap) | dap <= 0 ~ 0,
                    hip_model == "curtis" ~ exp(b0_hip + b1_hip/dap),
                    hip_model == "scolforo" ~ exp(b0_hip + b1_hip*log(hdom) +
                                                    b2_hip*log(dg/dap) + b3_hip/dap),
                    TRUE ~ NA_real_),
                  hest = round(hest, 4),
                  #estimativas abaixo de 1,6 m sao zeradas
                  hest = dplyr::if_else(!is.na(hest) & hest < 1.6, 0, hest)) %>%
    #hobs = altura medida (0 de entrada vira NA)
    dplyr::mutate(hobs = dplyr::if_else(!is.na(h) & h > 0, h, NA_real_),
                  #.q = fuste quebrado (codigo Q)
                  .q = .c1 %in% "Q" | .c2 %in% "Q",
                  #altura da quebra (so fustes Q):
                  #medida -> altura medida, limitada a altura total estimada
                  #sem altura medida (hobs NA ou 0) e com dap -> 66% da altura total estimada
                  hqbr = dplyr::case_when(
                    .q & !is.na(hobs) ~ pmin(hobs, hest, na.rm = TRUE),
                    .q & is.na(hobs) & dap > 0 ~ round(0.66 * hest, 4),
                    TRUE ~ NA_real_),
                  #altura final:
                  #fuste nao quebrado com altura medida -> altura medida
                  #sem altura medida ou quebrado (Q) -> altura total estimada
                  h = dplyr::case_when(
                    !is.na(hobs) & !.q ~ hobs,
                    TRUE ~ hest)) %>%
    #organiza as colunas: alturas juntas, ajuste no final
    dplyr::relocate(hobs, hest, .before = h) %>%
    dplyr::relocate(hqbr, .after = h) %>%
    dplyr::relocate(hip_model, hip_nivel, b0_hip, b1_hip, b2_hip, b3_hip,
                    .after = tidyselect::last_col()) %>%
    #remove as colunas temporarias
    dplyr::select(-.c1, -.c2, -.q)

  return(bd)
}
