#' Cálculo das variáveis de árvore e de parcela
#'
#' Calcula, a partir dos dados de campo unidos ao cadastro (saída da
#' \code{\link{cad_join}}), as variáveis de cada árvore e de cada medição de
#' parcela usadas no ajuste hipsométrico e no resumo de parcelas. \cr
#' As variáveis de parcela são calculadas para cada medição (\code{im}) e
#' repetidas em todas as linhas dessa medição.
#'
#' @section Variáveis de entrada:
#' Além das variáveis do \code{im}, são usadas: \strong{forma}, \strong{lado1},
#' \strong{lado2}, \strong{inc1} e \strong{inc2} (só com \code{cor_area = TRUE}),
#' \strong{linha}, \strong{arvore}, \strong{fuste}, \strong{cap} [cm],
#' \strong{alt} [m], \strong{cod1}, \strong{cod2}, \strong{dt_med} e
#' \strong{dt_plt}. Ver \code{\link{read_dc}} e \code{\link{read_cad}}.
#'
#' @section Variáveis calculadas por árvore:
#' \itemize{
#'   \item \strong{dap} - diâmetro a 1,3 m = cap / \eqn{\pi} - [cm]. CAP vazio vira 0
#'   \item \strong{g} - área transversal - [m²]
#'   \item \strong{h} - altura total (= alt) - [m]. Altura vazia vira 0
#' }
#'
#' @section Variáveis calculadas por parcela:
#' \itemize{
#'   \item \strong{area_parc} - área da parcela - [m²]
#'   \item \strong{dg} - diâmetro médio quadrático - [cm]
#'   \item \strong{ab} - área basal - [m²/ha]
#'   \item \strong{hdom} - altura dominante - [m]
#'   \item \strong{ddom} - diâmetro dominante - [cm]
#'   \item \strong{ano_plt} - ano de plantio
#'   \item \strong{idade} - idade na medição (dt_med - dt_plt) - [anos]
#'   \item \strong{classe_idade} - idade arredondada - [anos]
#'   \item \strong{covas}, \strong{arvores}, \strong{fustes} - densidade - [n/ha]
#'   \item \strong{c_A} ... \strong{c_Y} - proporção de cada código qualitativo - [\%]
#'   \item \strong{n_assmann}, \strong{n_tree} - só com \code{by.assmann = TRUE}:
#'     número de árvores esperado e usado no cálculo de Assmann
#' }
#'
#' @section Área da parcela:
#' \itemize{
#'   \item Retangular: \strong{lado1} x \strong{lado2}
#'   \item Circular (\strong{forma} = \code{"C"}): \eqn{\pi} x \strong{lado1}², com
#'     \strong{lado1} = raio
#'   \item Com \code{cor_area = TRUE}, a área é multiplicada pelo cosseno da maior
#'     inclinação entre \strong{inc1} e \strong{inc2}. Inclinação vazia é
#'     considerada 0°
#' }
#'
#' @section Altura e diâmetro dominantes:
#' \itemize{
#'   \item \strong{Método híbrido} (\code{by.assmann = FALSE}): média das árvores
#'     com código \strong{H} (em cod1 ou cod2) e altura medida. Nas medições sem
#'     árvore H, usa o princípio de Assmann
#'   \item \strong{Assmann} (\code{by.assmann = TRUE}): ignora o código H. Usa a
#'     média das árvores de maior CAP entre as que têm altura medida, na
#'     proporção de 1 árvore a cada 100 m² de parcela (100 árvores/ha)
#' }
#'
#' @section Códigos qualitativos:
#' Antes dos cálculos, \strong{cod1} e \strong{cod2} são padronizados em letras
#' maiúsculas e sem espaços (o resultado também sai padronizado). A tabela de
#' códigos está em \code{\link{read_dc}}. \cr
#' \cr
#'
#' Árvores sem código em cod1 são contadas como \strong{N} (normal). O código
#' \strong{B} deve ser informado em todos os fustes da árvore. Códigos sem
#' descrição na tabela são ignorados nas proporções.
#'
#' @param x dataframe com os dados de campo unidos ao cadastro - saída da
#'   \code{\link{cad_join}}
#' @param by.assmann \code{FALSE} (padrão) calcula hdom e ddom pelo método
#'   híbrido; \code{TRUE} usa apenas o princípio de Assmann. Ver seção
#'   \strong{Altura e diâmetro dominantes}
#' @param cor_area \code{TRUE} corrige a área da parcela pela inclinação. Padrão:
#'   \code{FALSE}. Ver seção \strong{Área da parcela}
#' @param im vetor com os nomes das variáveis que identificam a medição. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med")}
#'
#' @return o mesmo dataframe de entrada, com as variáveis de árvore e de parcela
#'   acrescentadas
#'
#' @seealso \code{\link{read_dc}}, \code{\link{read_cad}}, \code{\link{cad_join}}
#'
#' @examples
#' \dontrun{
#'  dc  <- read_dc("dados_campo.xlsx")
#'  cad <- read_cad("cadastro.xlsx")
#'  dt  <- cad_join(dc, cad)
#'
#'  # metodo hibrido, sem correcao de area
#'  dt <- cal_var(dt)
#'
#'  # apenas Assmann, com correcao de area pela inclinacao
#'  dt <- cal_var(dt, by.assmann = TRUE, cor_area = TRUE)
#' }
#'
#' @export
#'
#etapas do calculo:
#1 - padroniza os codigos qualitativos
#2 - calcula dap, g e h
#3 - calcula a area da parcela
#4 - calcula hdom e ddom
#5 - calcula dg e ab
#6 - calcula ano de plantio e idade
#7 - calcula densidade (covas, arvores e fustes)
#8 - calcula a proporcao dos codigos qualitativos

cal_var <- function(x,
                    by.assmann = FALSE,
                    cor_area = FALSE,
                    im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med")){


  # padroniza codigos qualitativos ------------------------------------------

  pad_cod <- function(cod) {
    cod <- toupper(trimws(as.character(cod)))
    cod[cod == ""] <- NA_character_
    cod
  }

  x <- x %>%
    dplyr::mutate(cod1 = pad_cod(cod1),
                  cod2 = pad_cod(cod2))


  # calulo dap, g, h --------------------------------------------------------

  x <- x %>%
    dplyr::mutate(dap =  round(cap/(pi), 4),
                  dap = tidyr::replace_na(dap, 0),
                  g = round(pi*(dap/200)^2, 4),
                  h = round(alt, 4),
                  h = tidyr::replace_na(h, 0))


  # calcula da area da parcela ----------------------------------------------

  if (cor_area){
    #inclinacao vazia e considerada 0 grau
    x <- x %>%
      dplyr::mutate(inc_max = tidyr::replace_na(pmax(inc1, inc2, na.rm = TRUE), 0),
                    area_parc = dplyr::case_when(forma == "C" ~ (((lado1)^2) * pi) * cos(pracma::deg2rad(inc_max)),
                                                 TRUE ~ ((lado1) * (lado2)) * cos(pracma::deg2rad(inc_max)))) %>%
      dplyr::select(-inc_max)
  } else {
    x <- x %>%
      dplyr::mutate(area_parc = dplyr::case_when(forma == "C" ~ (((lado1)^2) * pi),
                                                 TRUE ~ ((lado1) * (lado2))))
  }

  x <- x %>%
    dplyr::mutate(area_parc = round(area_parc, 4))


  # Calculando hdom, ddom ---------------------------------------------------

  #codigos removidos do calculo do hdom e ddom
  cs <- c("A", "C", "D", "F", "G", "I", "M", "P", "Q", "T", "U", "V", "Y")

  #principio de assmann: media das n arvores de maior cap entre as que tem altura medida
  #n = 1 arvore a cada 100 m2 de parcela
  hdom_assmann <- function(df) {
    df %>%
      dplyr::mutate(n_assmann = round(area_parc/100)) %>%
      dplyr::filter(h > 0 &
                      !is.na(n_assmann) &
                      !cod1 %in% cs &
                      !cod2 %in% cs) %>%
      dplyr::group_by(dplyr::across(tidyselect::all_of(im))) %>%
      dplyr::group_modify(~ .x %>%
                            dplyr::slice_max(cap, n = dplyr::first(.x$n_assmann))) %>%
      dplyr::summarise(n_assmann = max(n_assmann, na.rm = TRUE),
                       n_tree = dplyr::n(),
                       hdom_ass = mean(h, na.rm = TRUE),
                       ddom_ass = mean(dap, na.rm = TRUE)) %>%
      dplyr::ungroup()
  }

  if(by.assmann){

    ## calculo pelo metodo assmann
    hdomtemp <- hdom_assmann(x) %>%
      dplyr::rename(hdom = hdom_ass, ddom = ddom_ass)

    x <- x %>%
      dplyr::left_join(hdomtemp, by = im)


  }else{

    ## calculo pelo metodo hibrido, prioriza pelo codigo H, na falta deste tenta pelo metodo de assmann
    x <- x %>%
      dplyr::group_by(dplyr::across(tidyselect::all_of(im))) %>%
      dplyr::mutate(hdom = mean(h[(cod1 == "H" | cod2 == "H") &
                                    h != 0 &
                                    !cod1 %in% cs &
                                    !cod2 %in% cs] , na.rm = TRUE)) %>%
      dplyr::mutate(ddom = mean(dap[(cod1 == "H" | cod2 == "H") &
                                      h != 0 &
                                      !cod1 %in% cs &
                                      !cod2 %in% cs] , na.rm = TRUE)) %>%
      dplyr::ungroup()


    #é necessario verificar se existe parcelas a serem calculada pelo metodos assmann

    n_obs <- nrow(x %>%
                    dplyr::filter(hdom == 0 | is.na(hdom)) %>%
                    dplyr::filter(!cod1 %in% cs &
                                    !cod2 %in% cs))

    if(n_obs > 0){
      hdomtemp <- hdom_assmann(x %>%
                                 dplyr::filter(hdom == 0 | is.na(hdom)))

      x <- x %>%
        dplyr::left_join(hdomtemp, by = im) %>%
        dplyr::mutate(hdom = dplyr::case_when(hdom == 0 | is.na(hdom) ~ hdom_ass,
                                              TRUE ~ hdom),
                      ddom = dplyr::case_when(ddom == 0 | is.na(ddom) ~ ddom_ass,
                                              TRUE ~ ddom)) %>%
        dplyr::select(-n_assmann, -n_tree, -hdom_ass, -ddom_ass)
    }
  }

  x <- x %>%
    dplyr::mutate(hdom = round(hdom, 4),
                  ddom = round(ddom, 4))

  # calculo do dg e ab ------------------------------------------------------

  #codigos removidos - eliminam o volume (caida, falha, morta e outra especie)
  cs_vol <- c("C", "F", "M", "Y")
  x <- x %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(im))) %>%
    dplyr::mutate(dg = sqrt(mean(dap[dap > 0 &
                                       !cod1 %in% cs_vol &
                                       !cod2 %in% cs_vol]^2 , na.rm = TRUE)),
                  ab = (sum(g[!cod1 %in% cs_vol &
                                !cod2 %in% cs_vol])*10000)/area_parc) %>%
    dplyr::ungroup()

  x <- x %>%
    dplyr::mutate(dg = round(dg, 4),
                  ab = round(ab, 4))



  # data e ano de plt -------------------------------------------------------

  x <- x %>%
    dplyr::mutate(ano_plt = format(dt_plt, "%Y"), .after = dt_plt)


  # calculo da idade --------------------------------------------------------

  x <- x %>%
    dplyr::mutate(idade = round(as.numeric(difftime(dt_med, dt_plt,  units = "days"))/365.25, 4),
                  classe_idade = round(idade))


  # calculo densidade -------------------------------------------------------

  cod_cova <- c("Y")
  cod_fuste <- c("F", "M", "C", "Y")
  #para calculo percentual de caidas
  cod_percC <- c("F", "M", "Y")


  x <- x %>%
    dplyr::mutate(id_temp = paste(linha, arvore, fuste, sep = "_")) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(im)))) %>%
    dplyr::mutate(covas_parc = dplyr::n_distinct(id_temp[!cod1 %in% cod_cova &
                                                           !cod2 %in% cod_cova &
                                                           fuste == 1]),
                  arvores_parc = dplyr::n_distinct(id_temp[!cod1 %in% cod_fuste &
                                                             !cod2 %in% cod_fuste &
                                                             fuste == 1]),
                  fustes_parc = dplyr::n_distinct(id_temp[!cod1 %in% cod_fuste &
                                                            !cod2 %in% cod_fuste]),
                  percC_parc = dplyr::n_distinct(id_temp[!cod1 %in% cod_percC &
                                                           !cod2 %in% cod_percC &
                                                           fuste == 1]),
                  covas = round((10000*covas_parc)/max(area_parc),0),
                  arvores = round((10000*arvores_parc)/max(area_parc),0),
                  fustes = round((10000*fustes_parc)/max(area_parc),0)) %>%
    dplyr::ungroup()



  # codigos qualitativos ----------------------------------------------------


  # numero codigos 1
  #arvores sem codigo sao contadas como N (normal) antes da contagem,
  #para nao gerar duas linhas de N na mesma medicao
  cods <- x %>%
    dplyr::mutate(cod1 = tidyr::replace_na(cod1, "N")) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(im, "cod1")))) %>%
    dplyr::tally() %>%
    dplyr::ungroup() %>%
    dplyr::rename(cod = cod1, n1 = n)

  # numero codigos 2
  #so conta o cod2 quando ele e diferente do cod1 (cod1 vazio conta como N),
  #para que o mesmo codigo em cod1 e cod2 seja contado uma vez so no fuste
  temp_cods <- x %>%
    dplyr::filter(!is.na(cod2) & cod2 != tidyr::replace_na(cod1, "N")) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(im, "cod2")))) %>%
    dplyr::tally() %>%
    dplyr::ungroup() %>%
    dplyr::rename(cod = cod2, n2 = n)

  # numero de codigos em cod1 e cod2 (cada codigo uma vez por fuste)
  cods <- dplyr::full_join(cods, temp_cods, by = c(im, "cod")) %>%
    dplyr::mutate(n1 = tidyr::replace_na(n1, 0),
                  n2 = tidyr::replace_na(n2, 0))

  # correcao do codigo B - conta quantos codigos B estao repetidos em cada arvore
  # (o codigo B deve ser informado em todos os fustes da arvore)
  temp_codb <- x %>%
    dplyr::filter(fuste > 1) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(im)))) %>%
    dplyr::tally(name = "temp_codb") %>%
    dplyr::ungroup() %>%
    dplyr::mutate(cod = "B")

  # numero total de codigos
  cods <- dplyr::left_join(cods, temp_codb, by = c(im, "cod")) %>%
    dplyr::mutate(temp_codb = tidyr::replace_na(temp_codb, 0)) %>%
    dplyr::mutate(n = (n1 + n2) - temp_codb) %>%
    dplyr::mutate(n = dplyr::case_when(n < 0 ~ 0,
                                       TRUE ~ n)) %>%
    dplyr::select(-n1, -n2, -temp_codb )

  # trasendo o n de covas, fuste e arvores para a base de codigos
  cods <- dplyr::left_join(cods,
                           dplyr::distinct(dplyr::select(x,
                                                         tidyselect::all_of(c(im, "covas_parc", "arvores_parc", "fustes_parc", "percC_parc")))),
                           by = im)



  #calculo da proporcao de cada codigo
  #codigos conforme tabela de codigos qualitativos da read_dc
  #os codigos sem descricao (E, J, K, L, O, R, S, W, X, Z) sao ignorados
  #arvores sem codigo em cod1 sao contadas como N (normal)
  cods <- cods %>%
    dplyr::mutate(prop_cod = dplyr::case_when(cod == "A" ~ round((n / fustes_parc)*100, 2), #bifurcada acima de 1.3
                                              cod == "B" ~ round((n / arvores_parc)*100, 2), #bifurcada abaixo de 1.3
                                              cod == "C" ~ round((n / percC_parc)*100, 2), #caida deitada
                                              cod == "D" ~ round((n / fustes_parc)*100, 2), #dominada
                                              cod == "F" ~ round((n / covas_parc)*100, 2), #falha
                                              cod == "G" ~ round((n / fustes_parc)*100, 2), #geada
                                              cod == "H" ~ round((n / fustes_parc)*100, 2), #dominante
                                              cod == "I" ~ round((n / fustes_parc)*100, 2), #inclinada
                                              cod == "M" ~ round((n / covas_parc)*100, 2), #morta ou seca
                                              cod == "N" ~ round((n / fustes_parc)*100, 2), #normal
                                              cod == "P" ~ round((n / fustes_parc)*100, 2), #praga doenca
                                              cod == "Q" ~ round((n / fustes_parc)*100, 2), #quebrada
                                              cod == "T" ~ round((n / fustes_parc)*100, 2), #torta
                                              cod == "U" ~ round((n / fustes_parc)*100, 2), #fox tail
                                              cod == "V" ~ round((n / fustes_parc)*100, 2), #atacada por vespa
                                              cod == "Y" ~ round((n / covas_parc)*100, 2))) #outra especie

  cd <- c("c_A", #bifurcada acima de 1.3
          "c_B", #bifurcada abaixo de 1.3
          "c_C", #caida deitada
          "c_D", #dominada
          "c_F", #falha
          "c_G", #geada
          "c_H", #dominante
          "c_I", #inclinada
          "c_M", #morta ou seca
          "c_N", #normal
          "c_P", #praga doenca
          "c_Q", #quebrada
          "c_T", #torta
          "c_U", #fox tail
          "c_V", #atacada por vespa
          "c_Y") #outra especie


  cods <- cods %>%
    dplyr::select(-covas_parc, -arvores_parc, -fustes_parc, -percC_parc,  -n) %>%
    dplyr::mutate(cod = paste0("c_", cod)) %>%
    dplyr::filter(cod %in% cd) %>%
    dplyr::mutate(cod = factor(cod, levels = cd)) %>%
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(im)))) %>%
    tidyr::complete(cod, fill = list(prop_cod = 0)) %>%
    tidyr::pivot_wider(names_from = cod, values_from = prop_cod) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(dplyr::across(tidyselect::starts_with("c_"), ~ dplyr::case_when(is.infinite(.) | is.nan(.) ~ 0,
                                                                                  TRUE ~ .)))


  #join cods
  x <- x %>%
    dplyr::left_join(cods, by = im)

  #remove campos temporarios
  x <- x %>%
    dplyr::select(-id_temp, -covas_parc, -arvores_parc, -fustes_parc, -percC_parc)

  # ordena os campos
  x <- x %>%
    dplyr::arrange(dplyr::across(tidyselect::all_of(c(im, "linha", "arvore", "fuste"))))

  return(x)
}
