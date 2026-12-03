
#' PrepareSourceDataDS
#'
#' Perform basic preparatory transformations on SourceDataSet prior to Refinement:
#' \itemize{  \item Feature name harmonization
#'            \item Add ID feature (running number) for tables without primary key feature
#'            \item Type- or format-conversion of features }
#'
#' Server-side ASSIGN method
#'
#' @param SourceDataSetName.S \code{string} - Name of Source Data Set object (list) on server - Default: 'P21.SourceDataSet'
#' @param FREDAModulePointer.S \code{string} - Expression pointing to a FREDA Module object, which contains meta data and processing settings (Examples: 'dsCCPhos::FREDAModule.CCP' / 'dsFredaP21::FREDAModule.P21')
#' @param FeatureNames.Dictionary.S Optional \code{list} containing dictionary data for Source feature name harmonization (Form: \code{list(Department = c(FAB = "Fachabteilung"))})
#' @param FeatureNames.FuzzyStringMatching.Run.S \code{logical} - Whether to use fuzzy string matching to harmonize Source feature names
#' @param FeatureNames.FuzzyStringMatching.PreferredMethod.S \code{logical} - Selects the method \code{stringdist()} uses (see \code{stringdist} documentation) - Default: 'jw'
#' @param FeatureNames.FuzzyStringMatching.Tolerance.S \code{logical} - Number between 0 and 1 relating to normalized distance between to strings (1 meaning furthest distance, 0 meaning no distance). If a string in 'Vector' is not similar enough to any of the 'EligibleStrings' and its minimal harmonized distance exceeds this number, it is set \code{NA}. - Default: 0.2
#' @param AddIDFeature.Do.S \code{logical} - Whether to add an ID feature (running number) to tables
#' @param AddIDFeature.IDFeatureName.S \code{string} - The name of the new ID feature
#' @param AddIDFeature.OverwriteExistingIDFeature.S \code{logical} - Whether to overwrite an existing feature with the same name
#' @param Conversion.IntoCharacter.S \code{string} - Controls conversion of certain features in data set tables into character type. One of 'None' / 'All' / 'Date'. - Default: 'None'
#' @param Conversion.IntoDate.S \code{list} - An encoded string representing a list with character vectors containing date formats used in argument 'tryFormats' in function \code{base::as.Date}. List element should be either '.All' for all date features or specific date feature names. - Default: \code{NULL}
#' @param Conversion.IntoPOSIXct.S \code{list} - An encoded string representing a list with character vectors containing datetime formats used in argument 'tryFormats' in function \code{base::as.POSIXct}. List element should be either '.All' for all datetime features or specific datetime feature names. - Default: \code{NULL}
#' @param RecodeFeatureNames \code{logical} - Indicating whether (after primary harmonization) feature names should be recoded from 'source' to 'refined' feature names according to FREDAModule-specific meta data
#'
#' @return A \code{list} containing
#'          \itemize{ \item The input SourceDataSet (\code{list}) with harmonized (and optionally refined) feature names
#'                    \item The original input SourceDataSet (\code{list})
#'                    \item Messages (\code{character vector}) }
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
PrepareSourceDataDS <- function(SourceDataSetName.S,
                                FREDAModulePointer.S,
                                FeatureNames.Dictionary.S = list(),
                                FeatureNames.FuzzyStringMatching.Run.S = FALSE,
                                FeatureNames.FuzzyStringMatching.PreferredMethod.S = "jw",
                                FeatureNames.FuzzyStringMatching.Tolerance.S = 0.2,
                                AddIDFeature.Do.S = FALSE,
                                AddIDFeature.IDFeatureName.S = "ID",
                                AddIDFeature.OverwriteExistingIDFeature.S = FALSE,
                                Conversion.IntoCharacter.S = "None",
                                Conversion.IntoDate.S = NULL,
                                Conversion.IntoPOSIXct.S = NULL,
                                RecodeFeatureNames.S = FALSE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # SourceDataSetName.S <- "P21.SourceDataSet"
  # FREDAModulePointer.S <- "dsFredaP21::FREDAModule.P21"
  # FeatureNames.Dictionary.S <- list(Department = c(FAB = "Fachabteilung"))
  # FeatureNames.FuzzyStringMatching.Run.S <- TRUE
  # FeatureNames.FuzzyStringMatching.PreferredMethod.S <- "jw"
  # FeatureNames.FuzzyStringMatching.Tolerance.S <- 0.2
  # AddIDFeature.Do.S <- FALSE
  # AddIDFeature.IDFeatureName.S <- "ID"
  # AddIDFeature.OverwriteExistingIDFeature.S <- FALSE
  # Conversion.IntoCharacter.S <- "None"
  # Conversion.IntoDate.S <- NULL
  # Conversion.IntoPOSIXct.S <- .encode_tidy_eval("list('.All' = c('%Y%m%d%H%M', '%Y%m%d', '%Y-%m-%d'))", .get_encode_dictionary())
  # RecodeFeatureNames.S <- TRUE

  # --- Argument Validation ---
  assert_that(is.string(SourceDataSetName.S),
              is.string(FREDAModulePointer.S),
              is.list(FeatureNames.Dictionary.S),
              is.flag(FeatureNames.FuzzyStringMatching.Run.S),
              is.string(FeatureNames.FuzzyStringMatching.PreferredMethod.S),
              is.number(FeatureNames.FuzzyStringMatching.Tolerance.S),
              is.flag(AddIDFeature.Do.S),
              is.string(Conversion.IntoCharacter.S),
              is.flag(RecodeFeatureNames.S))
  if (FeatureNames.FuzzyStringMatching.Tolerance.S < 0 | FeatureNames.FuzzyStringMatching.Tolerance.S > 1) { stop("ERROR: Value of argument 'FeatureNames.FuzzyStringMatching.Tolerance.S' must be between 0 and 1.") }
  if (!is.null(AddIDFeature.IDFeatureName.S)) { assert_that(is.string(AddIDFeature.IDFeatureName.S)) }
  if (!is.null(AddIDFeature.OverwriteExistingIDFeature.S)) { assert_that(is.flag(AddIDFeature.OverwriteExistingIDFeature.S)) }
  if (!(Conversion.IntoCharacter.S %in% c("None", "All", "Date"))) { stop("ERROR: Value of argument 'Conversion.IntoCharacter.S' must be one of 'None' / 'All' / 'Date'.") }
  if (!is.null(Conversion.IntoDate.S)) { assert_that(is.string(Conversion.IntoDate.S)) }
  if (!is.null(Conversion.IntoPOSIXct.S)) { assert_that(is.string(Conversion.IntoPOSIXct.S)) }

#-------------------------------------------------------------------------------

  # Get local objects
  SourceDataSet <- eval(parse(text = SourceDataSetName.S), envir = parent.frame())
  FREDAModule <- eval(parse(text = FREDAModulePointer.S), envir = parent.frame())
  # Save a 'backup' of the input data set (this will be part of output so changes to feature names can be tracked)
  OriginalSourceDataSet <- SourceDataSet

  # Decode string 'Conversion.IntoDate.S' and recreate list object from the result
  if (length(Conversion.IntoDate.S) > 0)
  {
      Conversion.IntoDate.S <- eval(parse(text = .decode_tidy_eval(Conversion.IntoDate.S, .get_encode_dictionary())))
      assert_that(is.list(Conversion.IntoDate.S))
  }
  # Decode string 'Conversion.IntoDate.S' and recreate list object from the result
  if (length(Conversion.IntoPOSIXct.S) > 0)
  {
      Conversion.IntoPOSIXct.S <- eval(parse(text = .decode_tidy_eval(Conversion.IntoPOSIXct.S, .get_encode_dictionary())))
      assert_that(is.list(Conversion.IntoPOSIXct.S))
  }

#-------------------------------------------------------------------------------

  # Call FREDA function
  Return <- Freda::PrepareSourceData(SourceDataSet = SourceDataSet,
                                     FREDAModule = FREDAModule,
                                     FeatureNames.Dictionary = FeatureNames.Dictionary.S,
                                     FeatureNames.FuzzyStringMatching.Run = FeatureNames.FuzzyStringMatching.Run.S,
                                     FeatureNames.FuzzyStringMatching.PreferredMethod = FeatureNames.FuzzyStringMatching.PreferredMethod.S,
                                     FeatureNames.FuzzyStringMatching.Tolerance = FeatureNames.FuzzyStringMatching.Tolerance.S,
                                     AddIDFeature.Do = AddIDFeature.Do.S,
                                     AddIDFeature.IDFeatureName = AddIDFeature.IDFeatureName.S,
                                     AddIDFeature.OverwriteExistingIDFeature = AddIDFeature.OverwriteExistingIDFeature.S,
                                     Conversion.IntoCharacter = Conversion.IntoCharacter.S,
                                     Conversion.IntoDate = Conversion.IntoDate.S,
                                     Conversion.IntoPOSIXct = Conversion.IntoPOSIXct.S,
                                     RecodeFeatureNames = RecodeFeatureNames.S)

#-------------------------------------------------------------------------------
  return(Return)
}
