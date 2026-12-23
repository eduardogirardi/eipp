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
#'   medicao \tab \code{im} \tab - \cr
#'   talhao  \tab \code{it} + \strong{classe_idade} \tab - \cr
#'   estrato \tab \code{ie} + \strong{classe_idade} \tab \code{ie}
#' }
#' O Curtis não tem uma variável que represente a idade, então cada ajuste
#' precisa ficar dentro de uma classe de idade. Por isso os níveis talhao e
#' estrato levam a \strong{classe_idade}. No nível medicao ela não é
#' necessária: cada medição tem uma só data (\strong{dt_med}) e, portanto, uma
#' só idade. No Scolforo esse papel é do \strong{hdom}, e o estrato é só o
#' \code{ie}. Quando o \code{ie} já tem a classe_idade, ela não é repetida.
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
#' Fustes sem ajuste válido em nenhum passo ficam com \strong{hest} = \code{NA}.
#' A função não emite aviso nesse caso; para conferir quais são, use
#' \code{dplyr::filter(resultado, is.na(hest))}.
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
#'   \code{c("especie", "material_genetico")}.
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
#'         modelo válido: modelo, nivel, estrato, chaves (variáveis que formam
#'         o estrato, separadas por vírgula), coeficientes (b0 a b3) e
#'         estatísticas (n_arv, r2, syx, syx_pct). É a entrada da
#'         \code{\link{apply_hip}}, que aplica os coeficientes do Scolforo em
#'         uma base nova com a mesma estratificação (chaves gravadas).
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
# 3 - aplicacao do ajuste valido e calculo das alturas (aplica_coef_hip)
# 4 - relatorio

fit_hip <- function(bd,
                    model = "curtis",
                    ie = c("especie", "material_genetico"),
                    im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                    it = c("regiao", "projeto", "talhao", "ciclo", "rotacao"),
                    n_min = 8,
                    report = FALSE,
                    path_outputs = NULL){

  # --------------------------------------------------------------------------
  # 0. verificacao e arvores do ajuste ---------------------------------------
  # --------------------------------------------------------------------------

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

  #variaveis (chaves) de cada estratificacao
  #o curtis nao tem variavel de idade, entao cada ajuste deve ficar dentro de
  #uma classe de idade: talhao e estrato levam a classe_idade; na medicao ela
  #seria redundante (o im tem a dt_med, ou seja, uma so idade);
  #no scolforo o hdom representa a idade
  #(as chaves ficam gravadas na hip_coefs: a apply_hip usa as mesmas)
  chaves_est <- list(curtis_medicao = im,
                     curtis_talhao = unique(c(it, "classe_idade")),
                     curtis_estrato = unique(c(ie, "classe_idade")),
                     scolforo_estrato = ie)

  #campos de estrato (texto com os valores das chaves, ex.: "R_P_T1_1_1_4")
  #um para cada estratificacao; sao usados no split
  bd <- bd %>%
    tidyr::unite(".est_medicao", tidyselect::all_of(chaves_est$curtis_medicao),
                 sep = "_", remove = FALSE) %>%
    tidyr::unite(".est_talhao", tidyselect::all_of(chaves_est$curtis_talhao),
                 sep = "_", remove = FALSE) %>%
    tidyr::unite(".est_estrato_idade", tidyselect::all_of(chaves_est$curtis_estrato),
                 sep = "_", remove = FALSE) %>%
    tidyr::unite(".est_estrato", tidyselect::all_of(chaves_est$scolforo_estrato),
                 sep = "_", remove = FALSE) %>%
    #o unite cria a coluna antes da primeira variavel unida: leva para o final
    dplyr::relocate(.est_medicao, .est_talhao, .est_estrato_idade, .est_estrato,
                    .after = dplyr::last_col())

  #base de ajuste: so os fustes marcados, com as variaveis dos modelos
  bd_aj <- bd %>%
    dplyr::filter(.aj) %>%
    dplyr::mutate(dg_dap = dg/dap,
                  inv_dap = 1/dap)

  # --------------------------------------------------------------------------
  # 1. ajuste dos modelos ----------------------------------------------------
  # --------------------------------------------------------------------------

  # 1.1 ajusta todos os modelos possiveis ----

  #hip_models: lista com um item por modelo/estratificacao;
  #cada item e uma lista de lm, um por estrato (nome = texto do estrato)
  hip_models <- list()

  #curtis por medicao (im)
  hip_models$curtis_medicao <- bd_aj %>%
    split(.$.est_medicao) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #curtis por talhao (it + classe_idade: nao junta idades diferentes)
  hip_models$curtis_talhao <- bd_aj %>%
    split(.$.est_talhao) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #curtis por estrato (ie + classe_idade)
  hip_models$curtis_estrato <- bd_aj %>%
    split(.$.est_estrato_idade) %>%
    purrr::discard(~ nrow(.x) < n_min) %>%
    purrr::discard(~ length(unique(.x$dap)) < 2) %>%
    purrr::map(~ stats::lm(log(h) ~ inv_dap, data = .))

  #scolforo por estrato (ie): precisa de hdom e dg, com variacao
  hip_models$scolforo_estrato <- bd_aj %>%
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



  # --------------------------------------------------------------------------
  # 2. tabela de coeficientes e estatisticas ---------------------------------
  # --------------------------------------------------------------------------

  #uma linha por modelo valido; o lm fica guardado na coluna mod
  hip_coefs <- purrr::imap_dfr(hip_models, ~ dplyr::tibble(item = .y,
                                                           estrato = names(.x),
                                                           mod = unname(.x))) %>%
    #nome do item -> modelo e nivel ("curtis_medicao" -> "curtis" e "medicao")
    tidyr::separate(item, into = c("modelo", "nivel"), sep = "_", remove = FALSE) %>%
    #extrai as informacoes de cada modelo
    dplyr::mutate(
      #variaveis que formam o estrato, separadas por virgula
      chaves = purrr::map_chr(item, ~ paste(chaves_est[[.x]], collapse = ",")),
      n_arv = purrr::map_int(mod, stats::nobs),
      #coeficientes pela posicao na formula (no curtis, b2 e b3 ficam NA)
      #curtis: b0, b1 = inv_dap
      #scolforo: b0, b1 = log(hdom), b2 = log(dg_dap), b3 = inv_dap
      b0 = purrr::map_dbl(mod, ~ unname(stats::coef(.x))[1]),
      b1 = purrr::map_dbl(mod, ~ unname(stats::coef(.x))[2]),
      b2 = purrr::map_dbl(mod, ~ unname(stats::coef(.x))[3]),
      b3 = purrr::map_dbl(mod, ~ unname(stats::coef(.x))[4]),
      #r2 na escala log (do lm)
      r2 = purrr::map_dbl(mod, ~ summary(.x)$r.squared),
      #syx [m] e syx_pct [%] com as alturas na escala original:
      #raiz(soma((h - exp(ajustado))^2) / (n - numero de coeficientes))
      #(.x$model[[1]] = log(h) observado)
      syx = purrr::map_dbl(mod, ~ sqrt(sum((exp(.x$model[[1]]) - exp(stats::fitted(.x)))^2) /
                                         stats::df.residual(.x))),
      syx_pct = syx / purrr::map_dbl(mod, ~ mean(exp(.x$model[[1]]))) * 100) %>%
    #remove as colunas auxiliares
    dplyr::select(-item, -mod)

  #garante as colunas mesmo sem nenhum modelo valido
  hip_coefs <- dplyr::bind_rows(
    dplyr::tibble(modelo = character(), nivel = character(), estrato = character(),
                  chaves = character(), n_arv = integer(), b0 = double(), b1 = double(), b2 = double(),
                  b3 = double(), r2 = double(), syx = double(), syx_pct = double()),
    hip_coefs)


  # --------------------------------------------------------------------------
  # 3. aplicacao do ajuste valido --------------------------------------------
  # --------------------------------------------------------------------------

  #modelos ajustados, removidos e validos
  if (nrow(hip_removidos) == 0) {
    message("Nenhum modelo ajustado (poucas arvores ou pouca variacao).")
  }

  #remove as colunas temporarias do ajuste (a aplica_coef_hip monta as suas);
  #.aj fica para separar as arvores do ajuste no relatorio
  bd <- bd %>%
    dplyr::select(-.c1, -.c2, -.est_medicao, -.est_talhao, -.est_estrato_idade, -.est_estrato)

  #ordem de prioridade (cada c() e um passo: modelo e nivel)
  if (model == "scolforo") ordem <- list(c("scolforo", "estrato"),
                                         c("curtis", "medicao"),
                                         c("curtis", "talhao"),
                                         c("curtis", "estrato"))

  if (model == "curtis") ordem <- list(c("curtis", "medicao"),
                                       c("curtis", "talhao"),
                                       c("curtis", "estrato"))

  #aplica os coeficientes validos nessa ordem e calcula as alturas
  #(funcao interna, em aplica_coef_hip_fun.R)
  bd <- aplica_coef_hip(bd, hip_coefs = hip_coefs, ordem = ordem)


  # --------------------------------------------------------------------------
  # 4. relatorio -------------------------------------------------------------
  # --------------------------------------------------------------------------

  #base de ajuste com as estimativas (usada nos graficos do relatorio)
  bd_aj <- bd %>%
    dplyr::filter(.aj)

  #remove a coluna temporaria
  bd <- bd %>%
    dplyr::select(-.aj)

  #relatorio html (opcional): usa hip_coefs, hip_removidos, bd_aj e bd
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


  # --------------------------------------------------------------------------
  #guarda os modelos e a tabela de coeficientes como atributos da base
  attr(bd, "hip_models") <- hip_models
  attr(bd, "hip_coefs") <- hip_coefs

  return(bd)
}
