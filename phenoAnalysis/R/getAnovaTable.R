#' Generates the anova table
#'
#' @param modelOut the anova model output of merModLmerTest class
#' @param tableType a character vector indicating type of anova table output. Defaults to 'html' for web display and 'text' for saving in a file (pass the file name to the 'out' argument to save output in a file) .
#' @param traitName the trait name to be used in the table title, optional.
#' @param ... arguments to be passed to \code{\link[stargazer]{stargazer}}.
#' @seealso see \code{\link[stargazer]{stargazer}} to modify the table output.
#' @return a stargazer formatted anova table of chosen type, html type by default.
#'   The values have 4 significant digits, so a trait with small values keeps
#'   them. The p value has 3 significant digits, and a p value below 0.001
#'   shows as <0.001, not 0.
#' @export
#'

getAnovaTable <- function(modelOut, tableType=NULL, traitName=NULL, ...) {

  if (class(modelOut)[1] == 'lmerModLmerTest') {
    anovaTable <- formatAnovaTable(anova(modelOut))

    if (is.null(tableType)) {
      tableType <- 'text'
    }

   title <- paste0('ANOVA result: ', traitName)

    table <- capture.output(stargazer(anovaTable,
              type= tableType,
              title=title,
              summary=FALSE,
              header=FALSE,
              ...))

    return(table)

    }
}

# The ANOVA table as text: 4 significant digits for the sums of squares, mean
# squares, degrees of freedom and F value, and the p value with 3 significant
# digits, or <0.001 below 0.001, as is easier to read than 1.04e-08.
formatAnovaTable <- function(anovaTable) {

  anovaTable <- as.data.frame(anovaTable)
  for (column in names(anovaTable)) {
    values <- anovaTable[[column]]
    if (column == 'Pr(>F)') {
      anovaTable[[column]] <- vapply(values, format.pval, character(1), digits=3, eps=0.001)
    } else {
      anovaTable[[column]] <- vapply(values, format, character(1), digits=4)
    }
  }

  anovaTable
}
