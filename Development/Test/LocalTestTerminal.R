

library(dplyr)
library(Freda)
library(purrr)


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load CCP test data as Source data set
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SourceDataSet <- readRDS("../Data/CCP/CCPTestData2026.rds")
#SourceDataSet <- readRDS("../Data/CCP/CCPTestData_MH.rds") %>% pluck("Mannheim")

# Rename tables of SourceDataSet (the names are also changed when tables are being loaded into R server sessions)
# vc_Lookup <- dsCCPhos::Meta.Tables$TableName.Refined
# names(vc_Lookup) <- dsCCPhos::Meta.Tables$TableName.Source
# names(SourceDataSet) <- sapply(names(SourceDataSet),
#                             function(TableName) { vc_Lookup[TableName] })


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Perform preparatory operations prior to Refinement
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# SDSPreparation <- PrepareSourceDataDS(SourceDataSetName.S = "SourceDataSet",
#                                    Module.S = "CCP",
#                                    Conversion.IntoCharacter.S = "All",
#                                    #Conversion.DateIntoPOSIXct.S = .encode_tidy_eval("list('.All' = c('%Y%m%d%H%M', '%Y%m%d', '%Y-%m-%d'))", .get_encode_dictionary()),
#                                    RefineFeatureNames.S = TRUE)

# SourceDataSet <- SDSPreparation$SourceDataSet



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Check Tables for existence and completeness
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "SourceDataSet",
                                   FREDAModulePointer.S = "dsCCPhos::FREDAModule.CCP",
                                   Stage.S = "Source")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Refine data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
RefinementOutput <- dsFreda::RefineDataDS(SourceDataSetName.S = "SourceDataSet",
                                          FREDAModulePointer.S = "dsCCPhos::FREDAModule.CCP")

RefinedDataSet <- RefinementOutput$DataSet


FredaGUI::Widget.RefinementReport(RefinementReport = RefinementOutput$Report)

RefinementOutput$Report$Counter$Extensive$SystemicTherapy$StageLevel

Rem <- RefinementOutput$Report$DataHarmonization$DataRemediation

RDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "RefinedDataSet",
                                   Module.S = "CCP",
                                   Stage.S = "Refined")


Test <- GetFrequencyTableDS(TableName.S = "CCP.RDS.Diagnosis",
                            FeatureName.S = "DiagnosisConfirmation")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Enrich data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

EnrichmentOutput <- dsCCPhos::EnrichDataDS(RefinedDataSetName.S = "RefinedDataSet")

EDS <- EnrichmentOutput$EnrichedDataSet

EDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "EDS")


CCP.EDS.Diagnosis <- EDS$Diagnosis


EDS.Patient <- EDS$Patient %>%
                    filter(CountDiagnoses == 1)


Analysis <- JoinTablesDS(TableNameA.S = "EDS$Patient",
                         TableNameB.S = "EDS$Diagnosis",
                         ByStatement.S = "PatientID")

Test <- GetSampleStatisticsDS(TableName.S = "Analysis",
                              FeatureName.S = "PatientAgeAtDiagnosis",
                              GroupingFeatureName.S = "UICCStageCategory",
                              ReturnECDF.S = TRUE)

Test <- GetFrequencyTableDS(TableName.S = "EDS$Diagnosis",
                            FeatureName.S = "DiagnosisID")

#
#
# SampleStatistics <- GetSampleStatisticsDS(TableName.S = "EDS$Patients",
#                                           FeatureName.S = "LastVitalStatus")
# SampleStatistics$Statistics



GetFrequencyTableDS(TableName.S = "CCP.EDS.Diagnosis",
                    FeatureName.S = "ICD10Code")




install.packages("pkgnet")
library(pkgnet)

report <- CreatePackageReport("dsFreda")


