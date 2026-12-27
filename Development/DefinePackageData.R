

library(dplyr)
library(usethis)


#===============================================================================
# Privacy Settings
#===============================================================================

MakePrivacyProfile <- function(NThreshold = 5,
                               FilterTable.MinN = 5,
                               GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = NA,
                               GetReportingObject.AllowedObjectNames = NULL,
                               GetTestData.Enable = FALSE,
                               GetTestData.MaxSampleSize = NA,
                               GetTestData.Mode = NA)
{
    list(NThreshold = NThreshold,
         FilterTable.MinN = FilterTable.MinN,
         GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = GetFrequencyTable.Threshold.ProportionUniqueValuesToRows,
         GetReportingObject.AllowedObjectNames = GetReportingObject.AllowedObjectNames,
         GetTestData.Enable = GetTestData.Enable,
         GetTestData.MaxSampleSize = GetTestData.MaxSampleSize,
         GetTestData.Mode = GetTestData.Mode)
}

Set.PrivacyProfiles <- list("Development" = MakePrivacyProfile(NThreshold = NA,
                                                               FilterTable.MinN = NA,
                                                               GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = NA,
                                                               GetReportingObject.AllowedObjectNames = NULL,
                                                               GetTestData.Enable = TRUE,
                                                               GetTestData.MaxSampleSize = NA,
                                                               GetTestData.Mode = "ColumnsConnected"),
                            "Loose" = MakePrivacyProfile(NThreshold = 5,
                                                         FilterTable.MinN = 5,
                                                         GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = 0.05,
                                                         GetReportingObject.AllowedObjectNames = NULL,
                                                         GetTestData.Enable = TRUE,
                                                         GetTestData.MaxSampleSize = 10,
                                                         GetTestData.Mode = "ColumnsDisconnected"),
                            "Strict" = MakePrivacyProfile(NThreshold = 10,
                                                          FilterTable.MinN = 5,
                                                          GetFrequencyTable.Threshold.ProportionUniqueValuesToRows = 0.1,
                                                          GetReportingObject.AllowedObjectNames = NULL,
                                                          GetTestData.Enable = FALSE,
                                                          GetTestData.MaxSampleSize = NA,
                                                          GetTestData.Mode = NA))

# Save data in .rda-file and make it part of package
usethis::use_data(Set.PrivacyProfiles, overwrite = TRUE)

Set.PrivacyProfile.Chosen <- "Development"
usethis::use_data(Set.PrivacyProfile.Chosen, overwrite = TRUE)


#===============================================================================
# Module Register
#===============================================================================

Meta.Modules <- list(CCP = "dsCCPhos",
                     P21 = "dsFredaP21")

# Save data in .rda-file and make it part of package
use_data(Meta.Modules, overwrite = TRUE)

