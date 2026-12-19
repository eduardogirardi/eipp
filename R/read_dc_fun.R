#' Leitura dos dados de campo
#'
#' Esta função lê os dados de campo de uma planilha \strong{.xlsx}. \cr
#' São 22 campos obrigatórios, que devem estar ordenados conforme a sequência abaixo: \cr
#' \cr
#' \strong{atividade} - descrição da atividade - character \cr
#' \strong{regiao} - identificação da região - character \cr
#' \strong{projeto} - identificação do projeto - character \cr
#' \strong{talhao} - identificação do talhão - character \cr
#' \strong{ciclo} - identificação do ciclo de plantio - numérico \cr
#' \strong{rotacao} - identificação da rotação de plantio - numérico \cr
#' \strong{parcela} - identificação da parcela - character \cr
#' \strong{dt_med} - data da medição - data \cr
#' \strong{forma} - forma da parcela - character \cr
#' \strong{coordX} - coordenada X - \strong{[utm]} - numérico \cr
#' \strong{coordY} - coordenada Y - \strong{[utm]} - numérico \cr
#' \strong{lado1} - comprimento do lado da parcela - \strong{[m]} - numérico \cr
#' \strong{lado2} - comprimento do lado da parcela - \strong{[m]} - numérico \cr
#' \strong{inc1} - inclinação da parcela - \strong{[°]} - numérico \cr
#' \strong{inc2} - inclinação da parcela - \strong{[°]} - numérico \cr
#' \strong{linha} - número da linha - numérico \cr
#' \strong{arvore} - número da árvore na linha - numérico \cr
#' \strong{fuste} - número do fuste - numérico \cr
#' \strong{cap} - circunferência a 1,3 m - \strong{[cm]} - numérico \cr
#' \strong{alt} - altura total da árvore - \strong{[m]} - numérico \cr
#' \strong{cod1} - código qualitativo 1 - character - ver seção \strong{Códigos qualitativos} \cr
#' \strong{cod2} - código qualitativo 2 - character - ver seção \strong{Códigos qualitativos} \cr
#' \cr
#' \strong{Observação:} para parcelas circulares, informe o \strong{raio} da
#' parcela (em metros) no campo \strong{lado1}. \cr
#' \cr
#' Não importa a nomenclatura dos campos no arquivo xlsx, mas sim a sua posição:
#' as 22 primeiras colunas recebem os nomes acima. \cr
#' \cr
#' \strong{Variáveis adicionais:} qualquer outra variável pode ser incluída
#' após a última coluna obrigatória (\strong{cod2}). Essas variáveis são
#' mantidas no resultado, com o tipo detectado na leitura e os nomes limpos por
#' \code{\link[janitor]{make_clean_names}} (sem acentos, espaços ou
#' caracteres especiais). \cr
#' \cr
#' Os valores \code{"."}, \code{"NA"}, \code{" "} e \code{"-"} são lidos como \code{NA}. \cr
#' O campo \strong{dt_med} aceita data nativa do Excel ou texto nos formatos
#' \code{dd/mm/aaaa} e \code{aaaa-mm-dd}. \cr
#' Valores que não puderem ser convertidos para o tipo do campo viram \code{NA},
#' e a função emite um aviso com a quantidade. \cr
#'
#' @section Códigos qualitativos:
#' Os campos \strong{cod1} e \strong{cod2} recebem os códigos qualitativos da
#' árvore, conforme a tabela abaixo. A tabela indica, para cada código: \cr
#' \cr
#' \strong{CAP} - se é obrigatório coletar o CAP da árvore \cr
#' \strong{Altura} - se é obrigatório coletar a altura da árvore \cr
#' \strong{Hipso} - se a árvore entra no ajuste da relação hipsométrica \cr
#' \strong{Elimina vol.} - se o volume calculado da árvore é descartado \cr
#' \cr
#' \tabular{llcccc}{
#'   \strong{Código} \tab \strong{Descrição} \tab \strong{CAP} \tab \strong{Altura} \tab \strong{Hipso} \tab \strong{Elimina vol.} \cr
#'   A \tab bifurcada acima de 1,3 m \tab x \tab   \tab   \tab   \cr
#'   B \tab bifurcada abaixo de 1,3 m \tab x \tab   \tab x \tab   \cr
#'   C \tab caída/deitada             \tab   \tab   \tab   \tab x \cr
#'   D \tab dominada                  \tab x \tab   \tab x \tab   \cr
#'   F \tab falha                     \tab   \tab   \tab   \tab x \cr
#'   G \tab geada                     \tab x \tab   \tab   \tab   \cr
#'   H \tab dominante                 \tab x \tab x \tab x \tab   \cr
#'   I \tab inclinada                 \tab x \tab   \tab   \tab   \cr
#'   M \tab morta ou seca             \tab   \tab   \tab   \tab x \cr
#'   N \tab normal                    \tab x \tab   \tab x \tab   \cr
#'   P \tab praga/doença              \tab x \tab   \tab   \tab   \cr
#'   Q \tab quebrada                  \tab x \tab x \tab   \tab   \cr
#'   T \tab torta                     \tab x \tab   \tab   \tab   \cr
#'   U \tab fox tail                  \tab x \tab   \tab   \tab   \cr
#'   V \tab atacada por vespa         \tab x \tab   \tab   \tab   \cr
#'   Y \tab outra espécie             \tab x \tab   \tab   \tab x \cr
#' }
#' Os demais códigos (E, J, K, L, O, R, S, W, X, Z) estão reservados e ainda
#' não têm descrição.
#'
#' @param file caminho do arquivo xlsx contendo os dados de campo
#' @param sheet aba a ser lida, pelo nome ou pela posição. Padrão: a primeira aba
#' @param skip número de linhas a pular antes do cabeçalho. Padrão: 0
#' @param guess_max número máximo de linhas usadas para detectar o tipo das colunas
#' @param ... outros argumentos da \code{\link[readxl]{read_xlsx}} (ex.: \code{range})
#'
#' @return um tibble com as variáveis padronizadas, nos tipos descritos acima,
#'   seguidas das variáveis adicionais
#'
#' @seealso \code{\link{read_cad}}
#'
#' @examples
#' \dontrun{
#'  dc <- read_dc("dados_campo.xlsx")
#'  dc <- read_dc("dados_campo.xlsx", sheet = "IFC")
#' }
#'
#' @export
read_dc <- function(file, sheet = 1, skip = 0, guess_max = 100000, ...){

  dc <- readxl::read_xlsx(file,
                          sheet = sheet,
                          skip = skip,
                          na = c(".", "NA", " ", "-"),
                          guess_max = guess_max,
                          .name_repair = janitor::make_clean_names,
                          ...)

  #defini o nome e o tipo das principais variaveis
  dc_types <- c(atividade = "chr",
                regiao = "chr",
                projeto = "chr",
                talhao = "chr",
                ciclo = "num",
                rotacao = "num",
                parcela = "chr",
                dt_med = "date",
                forma = "chr",
                coordX = "num",
                coordY = "num",
                lado1 = "num",
                lado2 = "num",
                inc1 = "num",
                inc2 = "num",
                linha = "num",
                arvore = "num",
                fuste = "num",
                cap = "num",
                alt = "num",
                cod1 = "chr",
                cod2 = "chr")

  dc_names <- names(dc_types)

  #ajustando os nomes da variaveis conforme o numero de variais do input
  if (ncol(dc) < length(dc_names)) {
    stop("Falta variaveis no arquivo de campo: esperado ", length(dc_names),
         " colunas, encontrado ", ncol(dc), ". Consultar documentacao.")
  }
  names(dc)[seq_along(dc_names)] <- dc_names

  #ajusta o tipo de cada variavel
  for (v in dc_names) {
    dc[[v]] <- switch(dc_types[[v]],
                      chr  = as_chr_dc(dc[[v]]),
                      num  = as_num_dc(dc[[v]], v),
                      date = as_date_dc(dc[[v]], v))
  }

  return(dc)
}


#converte para character sem notacao cientifica (ex.: 1e+05)
as_chr_dc <- function(x) {
  if (is.numeric(x)) {
    return(ifelse(is.na(x), NA_character_, format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)))
  }
  as.character(x)
}


#converte para numerico, aceitando virgula decimal, e avisa sobre falhas
as_num_dc <- function(x, var) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  x[x == ""] <- NA
  out <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  n_fail <- sum(!is.na(x) & is.na(out))
  if (n_fail > 0) {
    warning(n_fail, " valor(es) de '", var, "' nao puderam ser convertidos para numero e viraram NA.",
            call. = FALSE)
  }
  out
}


#converte para Date: data do Excel, dd/mm/aaaa, aaaa-mm-dd ou numero de serie do Excel
as_date_dc <- function(x, var) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(floor(x), origin = "1899-12-30"))

  x   <- trimws(as.character(x))
  x[x == ""] <- NA
  out <- rep(as.Date(NA), length(x))

  br  <- !is.na(x) & grepl("^\\d{1,2}/\\d{1,2}/\\d{4}", x)
  iso <- !is.na(x) & grepl("^\\d{4}-\\d{2}-\\d{2}", x)
  ser <- !is.na(x) & grepl("^\\d+(\\.\\d+)?$", x)

  out[br]  <- as.Date(sub("^(\\d{1,2}/\\d{1,2}/\\d{4}).*$", "\\1", x[br]), format = "%d/%m/%Y")
  out[iso] <- as.Date(substr(x[iso], 1, 10), format = "%Y-%m-%d")
  out[ser] <- as.Date(floor(as.numeric(x[ser])), origin = "1899-12-30")

  n_fail <- sum(!is.na(x) & is.na(out))
  if (n_fail > 0) {
    warning(n_fail, " valor(es) de '", var, "' nao puderam ser convertidos para data e viraram NA.",
            call. = FALSE)
  }
  out
}
