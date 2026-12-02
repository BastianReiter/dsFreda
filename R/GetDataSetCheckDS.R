
#' GetDataSetCheckDS
#'
#' Checks out a data set (\code{list} of \code{data.frames}) and returns an informative list object. Options:
#' \enumerate{
#'    \item The data set can be inspected naively without passing any additional information about it
#'    \item Meta data like required table and feature names as well as eligible value sets can be passed explicitly
#'    \item A module identifier from a list of registered FREDA Modules can be passed ('CCP' / 'P21' / ...), which leads to meta data being taken from a linked package }
#'
#' Server-side AGGREGATE method
#'
#' @param DataSetName.S \code{string} - Name of Data Set object (list) on server, usually "SourceDataSet", "RefinedDataSet" or "EnrichedDataSet"
#' @param FREDAModule.S Optional \code{string} - Name of a FREDA Module object, identifying a defined data model with the corresponding meta data and processing settings (Examples: 'dsCCPhos::FREDAModule.CCP' / 'dsFredaP21::FREDAModule.P21')
#' @param RequiredTableNames.S Optional \code{character vector} - Names of required tables
#' @param RequiredFeatureNames.S Optional \code{list} of \code{character vectors} - Names of required features - Default: \code{names(Table)}
#' @param EligibleValueSets.S Optional \code{list} of \code{character vectors} containing sets of eligible values for corresponding feature.
#' @param Stage.S Optional \code{string} - Indicating transformation stage of addressed data set. This is relevant for which names and values to look up in FREDAModule meta data. Options: 'Source' / 'Refined' / 'Augmented'
#'
#' @return A \code{list} containing meta data about tables in a data set
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetDataSetCheckDS <- function(DataSetName.S,
                              FREDAModule.S = NULL,
                              RequiredTableNames.S = NULL,
                              RequiredFeatureNames.S = NULL,
                              EligibleValueSets.S = NULL,
                              Stage.S = NULL)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # DataSetName.S <- "SourceDataSet"
  # FREDAModule.S <- "dsCCPhos::FREDAModule.CCP"
  # RequiredTableNames.S <- NULL
  # RequiredFeatureNames.S <- NULL
  # EligibleValueSets.S <- NULL
  # Stage.S <- "Source"

  # --- Argument Validation ---
  assert_that(is.string(DataSetName.S))
  if (!is.null(FREDAModule.S)) { assert_that(is.string(Stage.S), Stage.S %in% c("Source", "Refined", "Enriched")) }
  if (!is.null(RequiredTableNames.S)) { assert_that(is.character(RequiredTableNames.S)) }
  if (!is.null(RequiredFeatureNames.S)) { assert_that(is.list(RequiredFeatureNames.S)) }
  if (!is.null(EligibleValueSets.S)) { assert_that(is.list(EligibleValueSets.S)) }

#-------------------------------------------------------------------------------

  # Get local object: Parse expression and evaluate
  DataSet <- eval(parse(text = DataSetName.S), envir = parent.frame())

  # Get meta data from package-owned objects
  if (!is.null(FREDAModule.S)) { FREDAModule <- eval(parse(text = FREDAModule.S), envir = parent.frame()) } else { FREDAModule <- NULL }

#-------------------------------------------------------------------------------

  # Call FREDA function
  Return <- Freda::GetDataSetCheck(DataSet = DataSet,
                                   FREDAModule = FREDAModule,
                                   RequiredTableNames = RequiredTableNames.S,
                                   RequiredFeatureNames = RequiredFeatureNames.S,
                                   EligibleValueSets = EligibleValueSets.S,
                                   Stage = Stage.S)

#-------------------------------------------------------------------------------
  return(Return)
}
