
#' GetSampleStatisticsDS
#'
#' Calculate common sample statistics for a feature of a data.frame.
#'
#' Server-side AGGREGATE method
#'
#' @param TableName.S \code{string} - Name of the table that contains the feature
#' @param FeatureName.S \code{string} - Name of feature
#' @param GroupingFeatureName.S \code{string} - Name of optional grouping feature
#' @param RemoveNA.S \code{logical} - Whether NA values should be removed before calculating statistics
#' @param ReturnECDF.S \code{logical} - Whether an empirical cumulative distribution function should be returned additionally to sample statistics
#'
#' @return A \code{tibble} containing parametric and non-parametric sample statistics
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GetSampleStatisticsDS <- function(TableName.S,
                                  FeatureName.S,
                                  GroupingFeatureName.S = NULL,
                                  RemoveNA.S = TRUE,
                                  ReturnECDF.S = TRUE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # Table <- ADS$Diagnosis
  # FeatureName.S <- "PatientAgeAtDiagnosis"
  # GroupingFeatureName.S <- "TNM.M"
  # RemoveNA.S <- TRUE
  # ReturnECDF.S <- TRUE

  # --- Argument Validation ---
  assert_that(is.string(TableName.S),
              is.string(FeatureName.S),
              is.flag(RemoveNA.S),
              is.flag(ReturnECDF.S))
  if (!is.null(GroupingFeatureName.S)) { assert_that(is.string(GroupingFeatureName.S))
                                         assert_that(GroupingFeatureName.S != FeatureName.S,
                                                     msg = "Values for 'GroupingFeatureName.S' and 'FeatureName.S' can not be identical.") }

#-------------------------------------------------------------------------------

  # Get local object: Parse expression and evaluate
  Table <- eval(parse(text = TableName.S), envir = parent.frame())

  # Stop if 'FeatureName.S' is not part of 'Table' or if does not have a suitable class
  assert_that(FeatureName.S %in% names(Table),
              msg = paste0("'", FeatureName.S, "' is not a valid feature name in '", TableName.S, "'."))
  assert_that(class(Table[[FeatureName.S]]) %in% c("numeric", "integer", "double"),
              msg = paste0("The specified feature '", FeatureName.S, "' is of class '", class(Table[[FeatureName.S]]), "' and therefore not suitable."))

  # Perform corresponding validation for 'GroupingFeatureName.S'
  if (!is.null(GroupingFeatureName.S))
  {
      assert_that(GroupingFeatureName.S %in% names(Table),
                  msg = paste0("'", GroupingFeatureName.S, "' is not a valid feature name in '", TableName.S, "'."))
      assert_that(class(Table[[GroupingFeatureName.S]]) %in% c("character", "logical", "factor"),
                  msg = paste0("The specified grouping feature '", GroupingFeatureName.S, "' is of class '", class(Table[[GroupingFeatureName.S]]), "' and therefore not suitable."))
  }

#-------------------------------------------------------------------------------

  Return <- Freda::GetSampleStatistics(Table = Table,
                                       FeatureName = FeatureName.S,
                                       GroupingFeatureName = GroupingFeatureName.S,
                                       RemoveNA = RemoveNA.S,
                                       ReturnECDF = ReturnECDF.S)

#-------------------------------------------------------------------------------
  return(Return)
}


