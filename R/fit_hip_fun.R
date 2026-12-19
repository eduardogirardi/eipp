#' Ajuste e aplicação das equações hipsométricas
#'
#' Ajusta as equações hipsométricas de Curtis e de Scolforo, remove os ajustes
#' com coeficientes distorcidos, monta a tabela de coeficientes e estatísticas
#' e estima a altura dos fustes sem altura medida com o ajuste válido de maior
#' prioridade. \cr
#' A altura medida é mantida; a estimada só entra quando a medida falta. \cr
#' Opcionalmente gera um relatório html com as tabelas e os gráficos dos ajustes.
#'
#' @section Etapas:
#' \enumerate{
#'   \item \strong{Ajuste dos modelos} (objeto \code{hip_models}, com
#'         \code{split} por estrato, \code{purrr::discard} e \code{purrr::map(lm)}):
#'     \itemize{
#'       \item ajusta todos os modelos possíveis: Curtis por medição, por
#'             talhão e por estrato, sempre dentro da classe de idade, e
#'             Scolforo por estrato (\code{ie});
#'       \item remove os ajustes com coeficientes distorcidos (ver Validação).
#'     }
#'   \item \strong{Tabela de coeficientes e estatísticas} (objeto
#'         \code{hip_coefs}), montada a partir de \code{hip_models}.
#'   \item \strong{Aplicação} do ajuste válido de maior prioridade em cada fuste.
#'   \item \strong{Relatório} html (opcional, \code{report = TRUE}).
#' }
#'
#' @section Modelos:
#' \itemize{
#'   \item \strong{curtis}: \deqn{\ln(h) = b_0 + b_1 \frac{1}{dap}}
#'   \item \strong{scolforo} (Scolforo simplificado):
#'     \deqn{\ln(h) = b_0 + b_1 \ln(H_{dom}) + b_2 \ln\left(\frac{D_g}{dap}\right) + b_3 \frac{1}{dap}}
#' }
#' Unidades: \strong{h}, \strong{hdom} [m]; \strong{dap}, \strong{dg} [cm].
#'
#' @section Estratificações:
#' \tabular{lll}{
#'   \strong{nível} \tab \strong{curtis} \tab \strong{scolforo} \cr
#'   medicao \tab \code{im} + \strong{classe_idade} \tab - \cr
#'   talhao  \tab \code{it} + \strong{classe_idade} \tab - \cr
#'   estrato \tab \code{ie} + \strong{classe_idade} \tab \code{ie}
#' }
#' No Curtis todas as estratificações levam a \strong{classe_idade}: o modelo
#' não tem uma variável que represente a idade, então cada ajuste fica dentro
#' de uma classe de idade. No Scolforo esse papel é do \strong{hdom}, e o
#' estrato é só o \code{ie}. Quando o \code{ie} já tem a classe_idade, ela
#' não é repetida.
#'
#' @section Árvores usadas no ajuste:
#' Fustes com \strong{h} > 0, \strong{dap} > 0 e com \strong{cod1} e
#' \strong{cod2} vazios ou iguais a \strong{B}, \strong{D}, \strong{H} ou
#' \strong{N} (coluna "ajuste hipsométrico" da tabela de códigos da
#' \code{\link{read_dc}}). No Scolforo também é preciso \strong{hdom} > 0 e
#' \strong{dg} > 0.
#'
#' @section Validação:
#' Um modelo só é ajustado quando o grupo tem pelo menos \code{n_min} árvores e
#' variação nas variáveis do modelo. Depois do ajuste, ficam só os modelos sem
#' coeficientes distorcidos:
#' \tabular{lll}{
#'   \strong{modelo} \tab \strong{variação mínima} \tab \strong{coeficientes} \cr
#'   curtis   \tab 2 valores distintos de dap
#'            \tab \eqn{b_1 < 0}: a altura cresce com o dap \cr
#'   scolforo \tab 2 valores distintos de dap; 3 de hdom e 3 de dg
#'            \tab \eqn{b_1 > 0}: a altura cresce com o hdom
#' }
#'
#' @section Ordem de aplicação:
#' Cada fuste recebe o primeiro ajuste válido da sequência:
#' \itemize{
#'   \item \strong{model = "curtis"}: curtis medição, curtis talhão, curtis estrato;
#'   \item \strong{model = "scolforo"}: scolforo estrato, curtis medição,
#'         curtis talhão, curtis estrato.
#' }
#' Fustes sem ajuste válido em nenhum passo ficam com \strong{hest} = \code{NA}
#' (a função avisa quantos são).
#' O Scolforo só é aplicado em fustes de parcelas com \strong{hdom} > 0 e
#' \strong{dg} > 0.
#'
#' @section Alturas:
#' \itemize{
#'   \item \strong{hobs} - altura medida - [m]. \code{NA} quando não medida
#'   \item \strong{hest} - altura estimada pelo modelo - [m].
#'         Vale 0 quando \strong{dap} = 0 ou quando a estimativa é menor que 1,6 m;
#'         \code{NA} quando nenhum ajuste válido cobre o fuste
#'   \item \strong{h} - altura final - [m] = \strong{hobs}; quando não há
#'         altura medida, \strong{hest}
#'   \item \strong{hqbr} - altura da quebra - [m]. Só para fustes com
#'         código \strong{Q}: a altura medida é a da quebra, limitada a
#'         \strong{hest}; sem altura medida (vazia ou 0), 66\% de \strong{hest}
#'         (\code{NA} quando o fuste não tem dap).
#'         Nesses fustes \strong{h} = \strong{hest} (altura total)
#' }
#'
#' @param bd dataframe com as variáveis de árvore e de parcela - saída da
#'   \code{\link{cal_var}}.
#' @param model modelo de prioridade na aplicação: \code{"curtis"} (padrão) ou
#'   \code{"scolforo"}. Ver Ordem de aplicação.
#' @param ie vetor com as variáveis do estrato. Padrão:
#'   \code{c("especie", "material_genetico", "regime_manejo", "classe_idade")}.
#' @param im vetor com as variáveis do identificador de medição. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med")}.
#' @param it vetor com as variáveis do identificador de talhão. Padrão:
#'   \code{c("regiao", "projeto", "talhao", "ciclo", "rotacao")}.
#' @param n_min número mínimo de árvores para ajustar um modelo. Padrão 8.
#' @param report \code{TRUE} gera o relatório \strong{ajuste_hipsometrico.html}
#'   em \code{path_outputs}. Padrão \code{FALSE}.
#' @param path_outputs pasta onde o relatório é salvo. Obrigatório com
#'   \code{report = TRUE}.
#'
#' @return A base \code{bd} no nível de fuste, com as colunas:
#' \itemize{
#'   \item \strong{hobs}, \strong{hest}, \strong{h} e \strong{hqbr} (ver Alturas);
#'   \item \strong{b0_hip}, \strong{b1_hip}, \strong{b2_hip}, \strong{b3_hip} -
#'         coeficientes usados na estimativa (\strong{b2_hip} e \strong{b3_hip}
#'         são \code{NA} no Curtis);
#'   \item \strong{hip_model} - modelo usado (\code{"curtis"} ou \code{"scolforo"});
#'   \item \strong{hip_nivel} - estratificação do ajuste usado (\code{"medicao"},
#'         \code{"talhao"} ou \code{"estrato"}).
#' }
#' Os ajustes ficam em dois atributos da base:
#' \itemize{
#'   \item \code{attr(resultado, "hip_models")} - lista com os modelos
#'         válidos: um item por modelo e estratificação
#'         (\code{curtis_medicao}, \code{curtis_talhao}, \code{curtis_estrato},
#'         \code{scolforo_estrato});
#'         cada item é uma lista de \code{lm}, um por estrato, com o nome do
#'         estrato (valores das chaves separados por "_");
#'   \item \code{attr(resultado, "hip_coefs")} - tabela com uma linha por
#'         modelo válido: modelo, nivel, estrato, coeficientes (b0 a b3) e
#'         estatísticas (n_arv, r2, syx, syx_pct).
#' }
#'
#' @examples
#' \dontrun{
#' dc  <- read_dc("dados_campo.xlsx")
#' cad <- read_cad("cadastro.xlsx")
#'
#' bd <- cad_join(dc, cad)
#' bd <- cal_var(bd)
#'
#' #curtis: medicao -> talhao -> estrato
#' bd <- fit_hip(bd)
#'
#' #scolforo por estrato e curtis quando nao houver scolforo valido, com relatorio
#' bd <- fit_hip(bd,
#'               model = "scolforo",
#'               ie = c("especie", "material_genetico", "regime_manejo"),
#'               report = TRUE,
#'               path_outputs = "resultados/hipsometria")
#'
#' #coeficientes e estatisticas dos ajustes
#' hip_coefs <- attr(bd, "hip_coefs")
#' }
#'
#' @export
#'

# Etapas:
# 0 - verifica parametros e variaveis e define as arvores do ajuste
# 1 - ajuste dos modelos (hip_models)
#     1.1 - ajusta todos os modelos possiveis
#     1.2 - remove os modelos com coeficientes distorcidos
# 2 - tabela de coeficientes e estatisticas (hip_coefs)
# 3 - aplicacao do ajuste valido e calculo das alturas
# 4 - resumo no console e relatorio

fit_hip <- function(bd,
                    model = "curtis",
                    ie = c("especie", "material_genetico"),
                    im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                    it = c("regiao", "projeto", "talhao", "ciclo", "rotacao"),
                    n_min = 8,
                    report = FALSE,
                    path_outputs = NULL){

  # 0. verificacao e arvores do ajuste ---------------------------------------

  #o modelo deve ser "curtis" ou "scolforo"
  model <- match.arg(model, c("curtis", "scolforo"))

  #o relatorio precisa de uma pasta de saida
  if (report && is.null(path_outputs)) {
    stop("Informe path_outputs para gerar o relatorio (report = TRUE).", call. = FALSE)
  }

  #variaveis usadas pela funcao
  req <- unique(c(im, it, ie, "dt_med", "classe_idade", "dap", "h", "hdom", "dg", "cod1", "cod2"))
  falta <- setdiff(req, names(bd))
  if (length(falta) > 0) {
    stop("A base nao possui as variaveis: ", paste(falta, collapse = ", "),
         ". Use a saida de cal_var().", call. = FALSE)
  }

  #se a funcao ja rodou nesta base, h tem alturas estimadas:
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

  #codigos que entram no ajuste hipsometrico (tabela da read_dc)
  cod_aj <- c("B", "D", "H", "N")


  # padroniza os codigos para comparacao
  pad_cod_cdb <- function(cod) {
    # texto, sem espacos nas pontas e em maiusculas ("n " -> "N")
    cod <- toupper(trimws(as.character(cod)))
    # texto vazio vira NA
    cod[cod == ""] <- NA_character_
    cod
  }

  #.aj = fuste entra no ajuste:
  #altura e dap medidos e cod1/cod2 vazios ou de ajuste
  #(.c1/.c2 sao os codigos padronizados: maiusculas, sem espacos)
  bd <- bd %>%
    dplyr::mutate(.c1 = pad_cod_cdb(cod1),
                  .c2 = pad_cod_cdb(cod2),
                  .aj = !is.na(h) & h > 0 &
                    !is.na(dap) & dap > 0 &
                    (is.na(.c1) | .c1 %in% cod_aj) &
                    (is.na(.c2) | .c2 %in% cod_aj))

  #campos de estrato (texto com os valores das chaves, ex.: "R_P_T1_1_1")
  #um para cada estratificacao; sao usados no split e na aplicacao
  #no curtis todas as estratificacoes levam a classe_idade (o curtis nao tem
  #variavel de idade, entao cada ajuste fica dentro de uma classe de idade)
  bd <- bd %>%
    #curtis por medicao: im + classe_idade
    tidyr::unite(".est_medicao", tidyselect::all_of(unique(c(im, "classe_idade"))),
                 sep = "_", remove = FALSE) %>%
    #curtis por talhao: it + classe_idade
    tidyr::unite(".est_talhao", tidyselect::all_of(unique(c(it, "classe_idade"))),
                 sep = "_", remove = FALSE) %>%
    #curtis por estrato: ie + classe_idade
    tidyr::unite(".est_estrato_idade", tidyselect::all_of(unique(c(ie, "classe_idade"))),
                 sep = "_", remove = FALSE) %>%
    #scolforo por estrato: ie (o hdom representa a idade)
    tidyr::unite(".est_estrato", tidyselect::all_of(ie), sep = "_", remove = FALSE)

  #base de ajuste: so os fustes marcados, com as variaveis dos modelos
  base <- bd %>%
    dplyr::filter(.aj) %>%
    dplyr::mutate(dg_dap = dg/dap,
                  inv_dap = 1/dap)


  # 1. ajuste dos modelos ----------------------------------------------------

  # 1.1 ajusta todos os modelos possiveis ----

  #hip_models: lista com um item por modelo/estratificacao;
  #cada item e uma lista de lm, um por estrato (nome = texto do estrato)
  hip_models <- list()

  #curtis por medicao (im + classe_idade)
  hip_models$curtis_medicao <- base %>%
    split(.$.est_medicao) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #curtis por talhao (it + classe_idade: nao junta idades diferentes)
  hip_models$curtis_talhao <- base %>%
    split(.$.est_talhao) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #curtis por estrato (ie + classe_idade)
  hip_models$curtis_estrato <- base %>%
    split(.$.est_estrato_idade) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #scolforo por estrato (ie): precisa de hdom e dg, com variacao
  hip_models$scolforo_estrato <- base %>%
    dplyr::filter(!is.na(dg) & dg > 0) %>%
    dplyr::filter(!is.na(hdom) & hdom > 0) %>%
    split(.$.est_estrato) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::discard(~ length(unique(.x$dg)) <= 2) %>%
    purrr::discard(~ length(unique(.x$hdom)) <= 2) %>%
    purrr::map(~ stats::lm(log(h) ~ log(hdom) + log(dg_dap) + inv_dap, data = .))

  #numero de modelos ajustados em cada item
  n_ajustados <- purrr::map_int(hip_models, length)


  # 1.2 remove os modelos com coeficientes distorcidos ----

  #curtis: fica com b1 < 0 (coeficiente de inv_dap; altura cresce com o dap)
  for (k in c("curtis_medicao", "curtis_talhao", "curtis_estrato")) {
    hip_models[[k]] <- hip_models[[k]] %>%
      purrr::keep(~ !anyNA(stats::coef(.x)) && stats::coef(.x)[["inv_dap"]] < 0)
  }

  #scolforo: fica com b1 > 0 (coeficiente de log(hdom); altura cresce com o hdom)
  #(o primeiro keep descarta ajustes com algum coeficiente NA)
  hip_models$scolforo_estrato <- hip_models$scolforo_estrato %>%
    purrr::keep(~ !anyNA(stats::coef(.x))) %>%
    purrr::keep(~ stats::coef(.x)[["log(hdom)"]] > 0)

  #numero de modelos ajustados, removidos e validos (resumo e relatorio)
  n_validos <- purrr::map_int(hip_models, length)
  hip_removidos <- dplyr::tibble(item = names(hip_models),
                                 ajustados = n_ajustados,
                                 removidos = n_ajustados - n_validos,
                                 validos = n_validos) %>%
    tidyr::separate(item, into = c("modelo", "nivel"), sep = "_")


  # 2. tabela de coeficientes e estatisticas ---------------------------------

  #uma linha por modelo valido: coeficientes pela posicao na formula
  #(curtis: b0, b1 = inv_dap; scolforo: b0, b1 = log(hdom), b2 = log(dg_dap), b3 = inv_dap)
  #r2 na escala log (do lm); syx [m] e syx_pct [%] com as alturas na escala
  #original: syx = raiz(soma((h - exp(ajustado))^2) / (n - numero de coeficientes))
  #(h observado = exp(ajustado + residuo))
  hip_coefs <- purrr::imap_dfr(hip_models, function(lst, item) {
    purrr::imap_dfr(lst, function(m, estrato) {
      b <- unname(stats::coef(m))
      hobs <- exp(stats::fitted(m) + stats::residuals(m))
      hfit <- exp(stats::fitted(m))
      syx <- sqrt(sum((hobs - hfit)^2) / (length(hobs) - length(b)))
      dplyr::tibble(modelo = sub("_.*", "", item),
                    nivel = sub(".*_", "", item),
                    estrato = estrato,
                    n_arv = length(hobs),
                    b0 = b[1], b1 = b[2], b2 = b[3], b3 = b[4],
                    r2 = summary(m)$r.squared,
                    syx = syx,
                    syx_pct = syx / mean(hobs) * 100)
    })
  })

  #garante as colunas mesmo sem nenhum modelo valido
  hip_coefs <- dplyr::bind_rows(
    dplyr::tibble(modelo = character(), nivel = character(), estrato = character(),
                  n_arv = integer(), b0 = double(), b1 = double(), b2 = double(),
                  b3 = double(), r2 = double(), syx = double(), syx_pct = double()),
    hip_coefs)


  # 3. aplicacao do ajuste valido --------------------------------------------

  #ordem de prioridade (modelo e nivel)
  if (model == "scolforo") ordem <- list(c("scolforo", "estrato"),
                                         c("curtis", "medicao"),
                                         c("curtis", "talhao"),
                                         c("curtis", "estrato"))

  if (model == "curtis") ordem <- list(c("curtis", "medicao"),
                                       c("curtis", "talhao"),
                                       c("curtis", "estrato"))

  #colunas que recebem o ajuste escolhido
  bd <- bd %>%
    dplyr::mutate(hip_model = NA_character_,
                  hip_nivel = NA_character_,
                  b0_hip = NA_real_,
                  b1_hip = NA_real_,
                  b2_hip = NA_real_,
                  b3_hip = NA_real_)

  #campo de estrato de cada modelo/nivel
  campos <- c(curtis_medicao = ".est_medicao",
              curtis_talhao = ".est_talhao",
              curtis_estrato = ".est_estrato_idade",
              scolforo_estrato = ".est_estrato")

  for (o in ordem) {

    #modelo, nivel e campo de estrato deste passo
    mod <- o[1]
    niv <- o[2]
    est_col <- campos[[paste(mod, niv, sep = "_")]]

    #coeficientes deste modelo e nivel
    cf <- hip_coefs %>%
      dplyr::filter(modelo == mod & nivel == niv) %>%
      dplyr::select(estrato, .b0 = b0, .b1 = b1, .b2 = b2, .b3 = b3)

    #junta os coeficientes pelo texto do estrato
    bd <- bd %>%
      dplyr::left_join(cf, by = stats::setNames("estrato", est_col))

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
      dplyr::select(-.b0, -.b1, -.b2, -.b3, -.usa)
  }

  #alturas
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
                    .after = tidyselect::last_col())


  # 4. resumo e relatorio ----------------------------------------------------

  #modelos ajustados, removidos e validos
  if (nrow(hip_removidos) == 0) {
    message("Nenhum modelo ajustado (poucas arvores ou pouca variacao).")
  } else message("Modelos (ajustados / removidos / validos): ",
          paste0(hip_removidos$modelo, "/", hip_removidos$nivel, " = ",
                 hip_removidos$ajustados, " / ", hip_removidos$removidos, " / ",
                 hip_removidos$validos, collapse = "; "))

  #fustes estimados por modelo e nivel
  rs <- bd %>%
    dplyr::filter(!is.na(hip_model) & is.na(hobs)) %>%
    dplyr::count(hip_model, hip_nivel)
  if (nrow(rs) > 0) {
    message("Fustes com altura estimada: ",
            paste0(rs$hip_model, "/", rs$hip_nivel, " = ", rs$n, collapse = "; "))
  }

  #fustes com dap sem ajuste valido
  n_sem <- sum(!is.na(bd$dap) & bd$dap > 0 & is.na(bd$hip_model))
  if (n_sem > 0) {
    warning(n_sem, " fuste(s) com dap > 0 sem ajuste valido: hest = NA.", call. = FALSE)
  }

  #base de ajuste com as estimativas (usada nos graficos do relatorio)
  base <- bd %>%
    dplyr::filter(.aj)

  #remove as colunas temporarias
  bd <- bd %>%
    dplyr::select(-.c1, -.c2, -.aj, -.q, -.est_medicao, -.est_talhao, -.est_estrato_idade, -.est_estrato)

  #relatorio html (opcional): usa hip_coefs, hip_removidos, base e bd
  if (report) {
    dir.create(path_outputs, recursive = TRUE, showWarnings = FALSE)
    out <- file.path(normalizePath(path_outputs), "ajuste_hipsometrico.html")

    #arquivos intermediarios em pasta temporaria
    tmp <- tempfile("fit_hip_")
    dir.create(tmp)

    rmarkdown::render(input = system.file("rmd", "fit_hip.Rmd", package = "eipp"),
                      output_file = out,
                      intermediates_dir = tmp,
                      knit_root_dir = tmp,
                      envir = environment(),
                      quiet = TRUE)

    message("Relatorio salvo em: ", out)
  }

  #guarda os modelos e a tabela de coeficientes como atributos da base
  attr(bd, "hip_models") <- hip_models
  attr(bd, "hip_coefs") <- hip_coefs

  return(bd)
}
