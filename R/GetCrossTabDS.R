
#' GetCrossTabDS
#'
#' Perform cross tabulation with arbitrary number of table features.
#'
#' Server-side AGGREGATE method
#'
#' @param TableName.S \code{string} - Name of \code{data.frame}
#' @param FeatureNames.S \code{string} - Names of features to be crossed, separated by ','
#' @param RemoveNA.S \code{logical} - Indicating whether missing values should be removed prior to cross tabulation - Default: \code{FALSE}
#'
#' @return A \code{list} containing
#'            \itemize{ \item CrossTab (\code{data.frame})
#'                      \item ChiSq.PValue (\code{numeric}) }
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetCrossTabDS <- function(TableName.S,
                          FeatureNames.S,
                          RemoveNA.S = FALSE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # Table <- AugmentationOutput$AugmentedDataSet$Patient
  # FeaturesNames.S <- c("Sex", "CountDiagnoses")

  # --- Argument Validation ---
  assert_that(is.string(TableName.S),
              is.string(FeatureNames.S),
              is.logical(RemoveNA.S))

#-------------------------------------------------------------------------------

  # Get fixed Freda privacy settings
  PrivacyProfile <- dsFreda::Set.PrivacyProfile.Chosen
  PrivacySettings <- dsFreda::Set.PrivacyProfiles[[PrivacyProfile]]

  # If 'PrivacyProfile' is 'Development' lower NThreshold to -1 which effectively prevents subsequent masking
  if (PrivacyProfile == "Development") { PrivacySettings$NThreshold <- -1 }

  # Get local object: Parse expression and evaluate
  Table <- eval(parse(text = TableName.S), envir = parent.frame())

  # Decode 'FeatureNames.S' and get separate feature names
  FeatureNames <- .decode_tidy_eval(FeatureNames.S, .get_encode_dictionary())
  FeatureNames <- strsplit(FeatureNames, ",")[[1]] %>% str_trim()

  # Check if features are part of 'Table' and if they have a suitable class
  for (featurename in FeatureNames)
  {
      assert_that(featurename %in% names(Table),
                  msg = paste0("'", featurename, "' is not a valid feature name in '", TableName.S, "'."))
      assert_that(class(Table[[featurename]]) %in% c("character", "logical", "factor"),
                  msg = paste0("The specified feature '", featurename, "' is of class '", class(Table[[featurename]]), "' and therefore not suitable."))
  }

#-------------------------------------------------------------------------------

  # Call FREDA function
  Return <- Freda::GetCrossTab(Table = Table,
                               FeatureNames = FeatureNames,
                               RemoveNA = RemoveNA.S)

#-------------------------------------------------------------------------------
  return(Return)
}
