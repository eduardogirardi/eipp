#' Relatório de consistência
#'
#' Gera um relatório em HTML para conferir os dados de campo antes do
#' processamento. O relatório é salvo como \code{consistencia.html} na pasta
#' indicada.
#'
#' @section Conteúdo do relatório:
#' \itemize{
#'   \item \strong{Fustes duplicados} - árvores (\code{im} + linha + arvore) com mais de um fuste 1.
#'   \item \strong{Intensidade amostral} - parcelas, área plantada e hectares por parcela em cada estrato (\code{\link{samp_int}}).
#'   \item \strong{Códigos qualitativos} - tabela cruzada de \code{cod2} (linhas) por \code{cod1} (colunas). Vazio aparece como ".".
#'   \item \strong{Lados, área e inclinação} - por medição.
#'   \item \strong{Covas, árvores e fustes} - densidades por hectare de cada medição.
#'   \item \strong{Histograma de classes diamétricas} - classes de 5 cm por estrato, sem os códigos que eliminam o volume (C, F, M, Y) e sem DAP zero.
#'   \item \strong{Relação d/h} - dispersão DAP x altura por estrato, só com árvores de altura medida e códigos que entram no ajuste hipsométrico (B, D, H, N ou sem código).
#' }
#' Os códigos seguem a tabela da seção "Códigos qualitativos" de \code{\link{read_dc}}.
#'
#' @param bd data frame com as variáveis calculadas: saída de \code{\link{cal_var}}.
#' @param path_outputs pasta onde o relatório será salvo. É criada se não existir.
#' @param im identificador de medição. Padrão: regiao, projeto, talhao, ciclo,
#'   rotacao, parcela, dt_med.
#' @param ie variáveis que definem o estrato. Padrão: especie,
#'   material_genetico, regime_manejo, classe_idade.
#' @param it identificador de talhão. Padrão: regiao, projeto, talhao, ciclo,
#'   rotacao.
#'
#' @return O caminho do arquivo HTML gerado, de forma invisível.
#'
#' @seealso \code{\link{cal_var}}, \code{\link{samp_int}}
#'
#' @examples
#' \dontrun{
#' bd <- cal_var(cad_join(read_dc("campo.xlsx"), read_cad("cadastro.xlsx")))
#' consistency(bd, path_outputs = "outputs")
#' }
#'
#' @export

consistency <- function(bd,
                        path_outputs,
                        im = c("regiao", "projeto", "talhao", "ciclo", "rotacao", "parcela", "dt_med"),
                        ie = c("especie", "material_genetico", "regime_manejo", "classe_idade"),
                        it = c("regiao", "projeto", "talhao", "ciclo", "rotacao")){

  #verifica as variaveis usadas no relatorio
  req <- unique(c(im, ie, it, "linha", "arvore", "fuste", "cod1", "cod2",
                  "lado1", "lado2", "area_parc", "inc1", "inc2",
                  "covas", "arvores", "fustes", "dap", "h", "idade", "area_plantada"))
  falta <- setdiff(req, names(bd))
  if (length(falta) > 0) {
    stop("A base nao possui as variaveis: ", paste(falta, collapse = ", "),
         ". Use a saida de cal_var().", call. = FALSE)
  }

  #cria a pasta de saida
  dir.create(path_outputs, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(normalizePath(path_outputs), "consistencia.html")

  #renderiza o rmd (arquivos intermediarios em pasta temporaria)
  tmp <- tempfile("consistency_")
  dir.create(tmp)

  rmarkdown::render(input = system.file("rmd", "consistency.Rmd", package = "eipp"),
                    output_file = out,
                    intermediates_dir = tmp,
                    knit_root_dir = tmp,
                    envir = environment(),
                    quiet = TRUE)

  invisible(out)
}
