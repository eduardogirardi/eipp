#' Intensidade amostral por estrato
#'
#' Calcula, para cada estrato, o número de parcelas medidas, a área plantada
#' e a intensidade amostral (hectares por parcela).
#'
#' @section Cálculo:
#' \itemize{
#'   \item \strong{n_plot} - número de medições distintas (\code{im}) no estrato - [n]
#'   \item \strong{area_plantada} - soma da área plantada dos talhões distintos (\code{it}) do estrato - [ha]
#'   \item \strong{int_amostral} - \code{area_plantada / n_plot} - [ha/parcela]
#' }
#' Cada talhão entra uma única vez na soma de área, mesmo que tenha várias
#' parcelas.
#'
#' @param x data frame com os dados de campo e do cadastro: saída de
#'   \code{\link{cad_join}} ou de \code{\link{cal_var}}. Precisa conter as
#'   variáveis de \code{im}, \code{ie}, \code{it} e \code{area_plantada}.
#' @param im identificador de medição. Padrão: regiao, projeto, talhao, ciclo,
#'   rotacao, parcela, dt_med.
#' @param ie variáveis que definem o estrato. Padrão: especie,
#'   material_genetico, regime_manejo, classe_idade.
#' @param it identificador de talhão. Padrão: regiao, projeto, talhao, ciclo,
#'   rotacao.
#'
#' @return Um data frame com uma linha por estrato e as colunas de \code{ie},
#'   \code{n_plot}, \code{area_plantada} e \code{int_amostral}.
#'
#' @seealso \code{\link{cal_var}}, \code{\link{consistency}}
#'
#' @examples
#' \dontrun{
#' ia <- samp_int(bd)
#' }
#'
#' @export

samp_int <- function(x,
                     im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                     ie = c("especie", "material_genetico", "regime_manejo", "classe_idade"),
                     it = c("regiao", "projeto", "talhao", "ciclo", "rotacao")){

  #verifica a presenca das variaveis
  falta <- setdiff(unique(c(im, ie, it, "area_plantada")), names(x))
  if (length(falta) > 0) {
    stop("A base nao possui as variaveis: ", paste(falta, collapse = ", "), call. = FALSE)
  }

  n_plot <- x %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(ie))) %>%
    dplyr::summarise(n_plot = dplyr::n_distinct(dplyr::across(tidyselect::all_of(im))),
                     .groups = "drop")

  area <- x %>%
    dplyr::distinct(dplyr::across(tidyselect::all_of(unique(c(it, ie, "area_plantada"))))) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(ie))) %>%
    dplyr::summarise(area_plantada = sum(area_plantada, na.rm = TRUE),
                     .groups = "drop")

  int_sam <- n_plot %>%
    dplyr::left_join(area, by = ie) %>%
    dplyr::mutate(n_plot = tidyr::replace_na(n_plot, 0),
                  int_amostral = area_plantada / n_plot)

  return(int_sam)
}
