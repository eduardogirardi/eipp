#' Leitura dos dados cadastrais
#'
#' Esta função lê os dados cadastrais dos talhões de uma planilha \strong{.xlsx}. \cr
#' São 13 campos obrigatórios, que devem estar ordenados conforme a sequência abaixo: \cr
#' \cr
#' \strong{regiao} - identificação da região - character \cr
#' \strong{projeto} - identificação do projeto - character \cr
#' \strong{talhao} - identificação do talhão - character \cr
#' \strong{ciclo} - identificação do ciclo de plantio - numérico \cr
#' \strong{rotacao} - identificação da rotação de plantio - numérico \cr
#' \strong{data_plantio} - data de plantio - data \cr
#' \strong{genero} - gênero - character \cr
#' \strong{especie} - espécie - character \cr
#' \strong{material_genetico} - material genético - character \cr
#' \strong{sistema_propagacao} - sistema de propagação - character \cr
#' \strong{regime_manejo} - regime de manejo - character \cr
#' \strong{espacamento} - espaçamento de plantio - character \cr
#' \strong{area_plantada} - área plantada do talhão - \strong{[ha]} - numérico \cr
#' \cr
#' Não importa a nomenclatura dos campos no arquivo xlsx, mas sim a sua posição:
#' as 13 primeiras colunas recebem os nomes acima. \cr
#' \cr
#' \strong{Variáveis adicionais:} qualquer outra variável pode ser incluída
#' após a última coluna obrigatória (\strong{area_plantada}), por exemplo para
#' estratificação. Essas variáveis são mantidas no resultado, com o tipo
#' detectado na leitura e os nomes limpos por
#' \code{\link[janitor]{make_clean_names}} (sem acentos, espaços ou
#' caracteres especiais). \cr
#' \cr
#' Os valores \code{"."}, \code{"NA"}, \code{" "} e \code{"-"} são lidos como \code{NA}. \cr
#' O campo \strong{data_plantio} aceita data nativa do Excel ou texto nos formatos
#' \code{dd/mm/aaaa} e \code{aaaa-mm-dd}. \cr
#' Valores que não puderem ser convertidos para o tipo do campo viram \code{NA},
#' e a função emite um aviso com a quantidade. \cr
#'
#' @param file caminho do arquivo xlsx contendo os dados cadastrais
#' @param sheet aba a ser lida, pelo nome ou pela posição. Padrão: a primeira aba
#' @param skip número de linhas a pular antes do cabeçalho. Padrão: 0
#' @param guess_max número máximo de linhas usadas para detectar o tipo das colunas
#' @param ... outros argumentos da \code{\link[readxl]{read_xlsx}} (ex.: \code{range})
#'
#' @return um tibble com as variáveis padronizadas, nos tipos descritos acima,
#'   seguidas das variáveis adicionais
#'
#' @seealso \code{\link{read_dc}}
#'
#' @examples
#' \dontrun{
#'  cad <- read_cad("cadastro.xlsx")
#'  cad <- read_cad("cadastro.xlsx", sheet = "talhoes")
#' }
#'
#' @export
read_cad <- function(file, sheet = 1, skip = 0, guess_max = 100000, ...){

  cad <- readxl::read_xlsx(file,
                           sheet = sheet,
                           skip = skip,
                           na = c(".", "NA", " ", "-"),
                           guess_max = guess_max,
                           .name_repair = janitor::make_clean_names,
                           ...)

  #defini o nome e o tipo das variaveis obrigatorias
  cad_types <- c(regiao = "chr",
                 projeto = "chr",
                 talhao = "chr",
                 ciclo = "num",
                 rotacao = "num",
                 data_plantio = "date",
                 genero = "chr",
                 especie = "chr",
                 material_genetico = "chr",
                 sistema_propagacao = "chr",
                 regime_manejo = "chr",
                 espacamento = "chr",
                 area_plantada = "num")

  cad_names <- names(cad_types)

  #ajustando os nomes da variaveis conforme o numero de variaveis do input
  if (ncol(cad) < length(cad_names)) {
    stop("Falta variaveis no arquivo de cadastro: esperado ", length(cad_names),
         " colunas, encontrado ", ncol(cad), ". Consultar documentacao.")
  }
  names(cad)[seq_along(cad_names)] <- cad_names

  #ajusta o tipo de cada variavel
  #as funcoes as_chr_dc, as_num_dc e as_date_dc estao em read_dc_fun.R
  for (v in cad_names) {
    cad[[v]] <- switch(cad_types[[v]],
                       chr  = as_chr_dc(cad[[v]]),
                       num  = as_num_dc(cad[[v]], v),
                       date = as_date_dc(cad[[v]], v))
  }

  return(cad)
}
