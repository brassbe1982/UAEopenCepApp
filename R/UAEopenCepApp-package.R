#' UAEopenCepApp: a Shiny platform for trade agreements
#'
#' The screens, accounts, projects and background runs of the platform. All models and
#' calculations are in the package UAEopenCepa. Start with create_example_platform() and
#' run_app().
#' @keywords internal
"_PACKAGE"

#' @import shiny
#' @import UAEopenCepa
#' @importFrom stats setNames
#' @importFrom utils getFromNamespace write.csv
NULL

# UAEopenCepa writes the reports with packages that it only suggests. One function from
# each makes sure that they are installed with the platform.
#' @importFrom flextable flextable
#' @importFrom ggplot2 ggplot
#' @importFrom htmltools htmlEscape
#' @importFrom officer read_docx
#' @importFrom processx run
#' @importFrom writexl write_xlsx
NULL
