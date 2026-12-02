
#' RefineDataDS
#'
#' Transforms Source Data Set (SDS) into Refined Data Set (RDS) while tracking data set transformation.
#'
#' Server-side ASSIGN method
#'
#' @param SourceDataSetName.S \code{character} - Name of Source Data Set object (list) on server - Default: 'SourceDataSet'
#' @param FREDAModulePointer.S \code{string} - Expression pointing to a FREDA Module object, which contains meta data and processing settings (Examples: 'dsCCPhos::FREDAModule.CCP' / 'dsFredaP21::FREDAModule.P21')
#' @param Profile.RefinementProcess.S \code{string} - "Default"
#' @param Profile.DataRemediation.S \code{string} - "Default"
#' @param Profile.Dictionary.S \code{string} - "Default"
#' @param Profile.FeatureRequirements.S \code{string} - "Default"
#' @param Profile.FeatureTracking.S \code{string} - "Default"
#' @param Profile.FuzzyStringMatching.S \code{string} - "Default"
#' @param Profile.PrimaryTableCleaning.S \code{string} - "Default"
#' @param Profile.RecordSubsumption.S \code{string} - "Default"
#' @param Profile.SecondaryTableCleaning.S \code{string} - "Default"
#' @param Profile.StringExtraction.S \code{string} - "Default"
#' @param Profile.TableNormalization.S \code{string} - "Default"
#' @param Profile.TransformativeExpressions.S \code{string} - "Default"
#'
#' @return A \code{list} containing the following objects:
#'         \itemize{\item DataSet \code{list}
#'                  \item NonconformingRecords \code{list}
#'                  \item AffectedRootSubjects \code{list}
#'                      \itemize{ \item HadNonconformingRecords
#'                                \item HadRemovedRecords }
#'                  \item Report \code{list}
#'                      \itemize{ \item Settings
#'                                \item Process
#'                                \item Log
#'                                \item Counter
#'                                    \itemize{ \item Summary
#'                                                  \itemize{ \item DataSetLevel
#'                                                            \item TableLevel }
#'                                              \item Extensive
#'                                                  \itemize{ \item StageLevel
#'                                                            \item Details }}
#'                                \item DataHarmonization
#'                                    \itemize{ \item Reports
#'                                                  \itemize{ \item DataSetLevel
#'                                                            \item TableLevel
#'                                                            \item FeatureLevel
#'                                                            \item ValueLevel
#'                                                            \item ValueSets }
#'                                              \item Monitors
#'                                                  \itemize{ \item TableLevel
#'                                                            \item FeatureLevel
#'                                                            \item ValueLevel }}}
#'                  \item Messages \code{list}}
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
RefineDataDS <- function(SourceDataSetName.S = "SourceDataSet",
                         FREDAModulePointer.S,
                         Profile.RefinementProcess.S = "Default",
                         Profile.DataRemediation.S = "Default",
                         Profile.Dictionary.S = "Default",
                         Profile.FeatureRequirements.S = "Default",
                         Profile.FeatureTracking.S = "Default",
                         Profile.FuzzyStringMatching.S = "Default",
                         Profile.PrimaryTableCleaning.S = "Default",
                         Profile.RecordSubsumption.S = "Default",
                         Profile.SecondaryTableCleaning.S = "Default",
                         Profile.StringExtraction.S = "Default",
                         Profile.TableNormalization.S = "Default",
                         Profile.TransformativeExpressions.S = "Default")
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SourceDataSetName.S <- "SourceDataSet"
  # FREDAModulePointer.S <- "CCP"
  # Profile.RefinementProcess.S <- "Default"
  # Profile.DataRemediation.S <- "Default"
  # Profile.Dictionary.S <- "Default"
  # Profile.FeatureRequirements.S <- "Default"
  # Profile.FeatureTracking.S <- "Default"
  # Profile.FuzzyStringMatching.S <- "Default"
  # Profile.PrimaryTableCleaning.S <- "Default"
  # Profile.RecordSubsumption.S <- "Default"
  # Profile.SecondaryTableCleaning.S <- "Default"
  # Profile.StringExtraction.S <- "Default"
  # Profile.TableNormalization.S <- "Default"
  # Profile.TransformativeExpressions.S <- "Default"

  # --- Argument Validation ---
  assert_that(is.string(SourceDataSetName.S),
              is.string(FREDAModulePointer.S),
              is.string(Profile.RefinementProcess.S),
              is.string(Profile.DataRemediation.S),
              is.string(Profile.Dictionary.S),
              is.string(Profile.FeatureRequirements.S),
              is.string(Profile.FeatureTracking.S),
              is.string(Profile.FuzzyStringMatching.S),
              is.string(Profile.PrimaryTableCleaning.S),
              is.string(Profile.RecordSubsumption.S),
              is.string(Profile.SecondaryTableCleaning.S),
              is.string(Profile.StringExtraction.S),
              is.string(Profile.TableNormalization.S),
              is.string(Profile.TransformativeExpressions.S))

  # Get local objects
  SourceDataSet <- eval(parse(text = SourceDataSetName.S), envir = parent.frame())
  FREDAModule <- eval(parse(text = FREDAModulePointer.S), envir = parent.frame())

#-------------------------------------------------------------------------------

  # Call FREDA function
  Return <- Freda::RefineData(SourceDataSet = SourceDataSet,
                              FREDAModule = FREDAModule,
                              Profile.RefinementProcess = Profile.RefinementProcess.S,
                              Profile.DataRemediation = Profile.DataRemediation.S,
                              Profile.Dictionary = Profile.Dictionary.S,
                              Profile.FeatureRequirements = Profile.FeatureRequirements.S,
                              Profile.FeatureTracking = Profile.FeatureTracking.S,
                              Profile.FuzzyStringMatching = Profile.FuzzyStringMatching.S,
                              Profile.PrimaryTableCleaning = Profile.PrimaryTableCleaning.S,
                              Profile.RecordSubsumption = Profile.RecordSubsumption.S,
                              Profile.SecondaryTableCleaning = Profile.SecondaryTableCleaning.S,
                              Profile.StringExtraction = Profile.StringExtraction.S,
                              Profile.TableNormalization = Profile.TableNormalization.S,
                              Profile.TransformativeExpressions = Profile.TransformativeExpressions.S)

#-------------------------------------------------------------------------------
  return(Return)
}

