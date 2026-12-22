#' Aplicação do Scolforo já ajustado em uma base nova
#'
#' Estima as alturas de uma base nova com as equações de Scolforo ajustadas
#' antes pela \code{\link{fit_hip}}. Os estratos que não têm Scolforo ajustado
#' recebem o modelo de Curtis, ajustado com as alturas medidas da própria base
#' nova. \cr
#' A altura medida é mantida; a estimada só entra quando a medida falta.
#'
#' @section Etapas:
#' \enumerate{
#'   \item \strong{Scolforo pré-ajustado}: da \code{hip_coefs} são usados
#'         \strong{apenas} os coeficientes do Scolforo; os de Curtis são
#'         ignorados. São aplicados nos fustes com \strong{dap}, \strong{hdom}
#'         e \strong{dg} > 0 cujo estrato existe na \code{hip_coefs}.
#'   \item \strong{Curtis nos demais}: os estratos com fustes que não receberam
#'         o Scolforo passam pela \code{\link{fit_hip}} com
#'         \code{model = "curtis"}, que ajusta e aplica na sequência medição,
#'         talhão e estrato, com as mesmas validações.
#'   \item \strong{Junção}: cada fuste fica com o Scolforo quando ele foi
#'         aplicado; senão, com o Curtis.
#' }
#' Uma parcela sem \strong{hdom} (por exemplo, sem nenhuma altura medida) não
#' pode receber o Scolforo, mesmo que o seu estrato tenha o modelo ajustado. Os
#' fustes dessa parcela recebem o Curtis, ajustado com as árvores medidas das
#' outras parcelas do mesmo talhão ou estrato. As demais parcelas continuam com
#' o Scolforo.
#'
#' Fustes sem nenhum dos dois modelos ficam com \strong{hest} = \code{NA}
#' (a função avisa quantos são). Para o Curtis, a base nova precisa ter alturas
#' medidas nos estratos sem Scolforo.
#'
#' @section Estratificação:
#' \itemize{
#'   \item \strong{Scolforo}: não é escolhida na \code{apply_hip}. É a mesma do
#'         ajuste, lida da coluna \strong{chaves} da \code{hip_coefs}.
#'   \item \strong{Curtis}: como o ajuste é feito na base nova, é definida pelos
#'         parâmetros \code{ie}, \code{im} e \code{it}, como na
#'         \code{\link{fit_hip}} (a \strong{classe_idade} entra nos níveis
#'         talhao e estrato).
#' }
#' A base nova precisa ter todas essas variáveis. As do Scolforo devem ter os
#' mesmos valores usados no ajuste (ex.: o mesmo nome de material genético).
#'
#' @section Alturas:
#' \strong{hobs}, \strong{hest}, \strong{h} e \strong{hqbr} seguem as mesmas
#' regras da \code{\link{fit_hip}} (ver a seção Alturas dessa função).
#'
#' @param bd dataframe com as variáveis de árvore e de parcela da base nova -
#'   saída da \code{\link{cal_var}}.
#' @param hip_coefs tabela de coeficientes do ajuste anterior -
#'   \code{attr(x, "hip_coefs")} da saída da \code{\link{fit_hip}}. Precisa ter
#'   pelo menos um modelo de Scolforo.
#' @param ie vetor com as variáveis do estrato do Curtis. Padrão:
#'   \code{c("especie", "material_genetico")}.
#' @param im vetor com as variáveis do identificador de medição, usado no Curtis
#'   por medição. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med")}.
#' @param it vetor com as variáveis do identificador de talhão, usado no Curtis
#'   por talhão. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao")}.
#' @param n_min número mínimo de árvores para ajustar o Curtis nos estratos sem
#'   Scolforo. Padrão 8.
#'
#' @return A base \code{bd} no nível de fuste, na mesma ordem de linhas, com as
#' mesmas colunas da saída da \code{\link{fit_hip}}: \strong{hobs},
#' \strong{hest}, \strong{h}, \strong{hqbr}, \strong{hip_model},
#' \strong{hip_nivel} e \strong{b0_hip} a \strong{b3_hip}. \cr
#' Atributos da base:
#' \itemize{
#'   \item \code{attr(resultado, "hip_coefs")} - coeficientes do Scolforo
#'         recebidos e do Curtis ajustado nesta base;
#'   \item \code{attr(resultado, "hip_models")} - lista com os \code{lm} do
#'         Curtis ajustados nesta base (vazia quando o Scolforo cobre todos os
#'         fustes).
#' }
#'
#' @seealso \code{\link{fit_hip}}
#'
#' @examples
#' \dontrun{
#' #ajuste com a base de inventario
#' fit <- fit_hip(bd, model = "scolforo")
#' hip_coefs <- attr(fit, "hip_coefs")
#'
#' #base nova: scolforo ja ajustado e curtis nos estratos sem scolforo
#' bd_nova <- cal_var(cad_join(read_dc("campo_novo.xlsx"), read_cad("cadastro.xlsx")))
#' bd_nova <- apply_hip(bd_nova,
#'                      hip_coefs = hip_coefs,
#'                      ie = c("especie", "material_genetico"))
#' }
#'
#' @export
#'

# Etapas:
# 0 - verifica a tabela de coeficientes, a estratificacao e as variaveis da base
# 1 - aplica o scolforo pre-ajustado
# 2 - ajusta e aplica o curtis nos demais estratos: fit_hip(model = "curtis")
# 3 - junta os dois resultados
# 4 - resumo no console

apply_hip <- function(bd,
                      hip_coefs,
                      ie = c("especie", "material_genetico"),
                      im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                      it = c("regiao", "projeto", "talhao", "ciclo", "rotacao"),
                      n_min = 8){

  # 0. verificacao -----------------------------------------------------------

  #colunas necessarias na tabela de coeficientes
  req_cf <- c("modelo", "nivel", "estrato", "chaves", "b0", "b1", "b2", "b3")
  falta_cf <- setdiff(req_cf, names(hip_coefs))
  if (length(falta_cf) > 0) {
    stop("hip_coefs nao possui as colunas: ", paste(falta_cf, collapse = ", "),
         ". Use attr(x, \"hip_coefs\") da saida de fit_hip().", call. = FALSE)
  }

  #so os coeficientes do scolforo sao aplicados
  cf_scolforo <- hip_coefs %>%
    dplyr::filter(modelo == "scolforo" & nivel == "estrato")
  if (nrow(cf_scolforo) == 0) {
    stop("hip_coefs nao tem nenhum modelo de scolforo. ",
         "Para ajustar so o curtis use fit_hip(model = \"curtis\").", call. = FALSE)
  }

  #estratificacao do scolforo: chaves gravadas no ajuste (uma so)
  ch_scolforo <- unique(cf_scolforo$chaves)
  if (length(ch_scolforo) > 1) {
    stop("hip_coefs tem mais de uma estratificacao para o scolforo.", call. = FALSE)
  }
  ch_scolforo <- strsplit(ch_scolforo, ",")[[1]]

  #variaveis da base usadas pela funcao:
  #as do estrato do scolforo, as do curtis (ie, im, it) e as dos modelos
  req <- unique(c(ch_scolforo, im, it, ie, "dt_med", "classe_idade", "dap", "h", "hdom", "dg", "cod1", "cod2"))
  falta <- setdiff(req, names(bd))
  if (length(falta) > 0) {
    stop("A base nao possui as variaveis: ", paste(falta, collapse = ", "),
         ". Estrato do scolforo: ", paste(ch_scolforo, collapse = ", "),
         "; estrato do curtis (ie): ", paste(ie, collapse = ", "), ".", call. = FALSE)
  }

  #.lin = numero da linha, para juntar os resultados na ordem original
  #.est_ie = texto do estrato do curtis (ie)
  bd <- bd %>%
    dplyr::mutate(.lin = dplyr::row_number()) %>%
    tidyr::unite(".est_ie", tidyselect::all_of(ie), sep = "_", remove = FALSE)


  # 1. scolforo pre-ajustado -------------------------------------------------

  #aplica os coeficientes e calcula as alturas (funcao interna, a mesma da fit_hip)
  res <- aplica_coef_hip(bd, hip_coefs = cf_scolforo,
                         ordem = list(c("scolforo", "estrato")))

  #fustes com dap que ficaram sem scolforo e os estratos (ie) deles
  sem <- res %>%
    dplyr::filter(!is.na(dap) & dap > 0 & is.na(hip_model))
  est_sem <- unique(sem$.est_ie)


  # 2. curtis nos demais estratos --------------------------------------------

  cf_curtis <- NULL
  mod_curtis <- list()

  if (nrow(sem) > 0) {

    message("Scolforo nao cobre ", nrow(sem), " fuste(s), em ", length(est_sem),
            " estrato(s). Ajuste do curtis nesses estratos:")

    #o ajuste usa todas as arvores medidas dos estratos (nao so os fustes sem
    #scolforo): uma parcela sem alturas aproveita as outras do talhao
    #(o aviso de fustes sem ajuste e dado no final, ja com o scolforo)
    res_curtis <- withCallingHandlers(
      bd %>%
        dplyr::filter(.est_ie %in% est_sem) %>%
        fit_hip(model = "curtis", ie = ie, im = im, it = it, n_min = n_min),
      warning = function(w) {
        if (grepl("sem ajuste valido", conditionMessage(w))) invokeRestart("muffleWarning")
      })

    #coeficientes e modelos do curtis ajustados nesta base
    #(a fit_hip tambem testa o scolforo; aqui ele nao e usado)
    cf_curtis <- attr(res_curtis, "hip_coefs") %>%
      dplyr::filter(modelo == "curtis")
    mod_curtis <- attr(res_curtis, "hip_models")
    mod_curtis <- mod_curtis[startsWith(names(mod_curtis), "curtis")]


    # 3. junta os resultados -------------------------------------------------

    #fustes sem scolforo vem do curtis; os demais ficam como estao
    res <- dplyr::bind_rows(
      res %>% dplyr::filter(!.lin %in% sem$.lin),
      res_curtis %>% dplyr::filter(.lin %in% sem$.lin)) %>%
      dplyr::arrange(.lin)
  }

  #remove as colunas temporarias
  res <- res %>%
    dplyr::select(-.lin, -.est_ie)


  # 4. resumo no console -----------------------------------------------------

  #fustes estimados por modelo e nivel (resultado final)
  rs <- res %>%
    dplyr::filter(!is.na(hip_model) & is.na(hobs)) %>%
    dplyr::count(hip_model, hip_nivel)
  if (nrow(rs) > 0) {
    message("Resultado final - fustes com altura estimada: ",
            paste0(rs$hip_model, "/", rs$hip_nivel, " = ", rs$n, collapse = "; "))
  }

  #fustes com dap sem nenhum modelo
  n_sem <- sum(!is.na(res$dap) & res$dap > 0 & is.na(res$hip_model))
  if (n_sem > 0) {
    warning(n_sem, " fuste(s) com dap > 0 sem scolforo e sem curtis valido: hest = NA.",
            call. = FALSE)
  }

  #guarda os modelos e a tabela de coeficientes como atributos da base
  attr(res, "hip_models") <- mod_curtis
  attr(res, "hip_coefs") <- dplyr::bind_rows(cf_scolforo, cf_curtis)

  return(res)
}
