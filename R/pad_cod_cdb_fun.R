# Padroniza os codigos qualitativos (cod1 e cod2) para comparacao.
# Funcao interna, usada pela cal_var, consist_db, fit_hip e aplica_coef_hip:
# a regra de padronizacao fica escrita em um lugar so.
#
# cod - vetor com os codigos qualitativos

pad_cod_cdb <- function(cod) {
  # texto, sem espacos nas pontas e em maiusculas ("n " -> "N")
  cod <- toupper(trimws(as.character(cod)))
  # texto vazio vira NA
  cod[cod == ""] <- NA_character_
  cod
}
