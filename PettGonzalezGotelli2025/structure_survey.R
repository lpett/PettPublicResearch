###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: structure_survey.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Ecosystem structure Structural Equation Models, survey
###############################################################################

# ---- Load libraries ----
library(readxl)
library(plyr)
library(scales)
library(reshape)
library(lavaan)
library(data.table)

# ---- Import pitcher count data ----
# Read count data
FieldMeasurements_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FieldMeasurements_Survey", skip=6))
# Correction
FieldMeasurements_Survey[which(FieldMeasurements_Survey$PlantID == 'GS8'),]$Pitchers<-14

# ---- Import pitcher biomass data ----
PitcherBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PitcherBiomass_Survey", skip=7))

# ---- Import microbe data ----
# Read microbial biomass data
MicrobialBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobialBiomass_Survey", skip=7))
# Rename biomass field
colnames(MicrobialBiomass_Survey)[4]<-"MicroMass"
# Create Unique Identifier
MicrobialBiomass_Survey$PlantID<-paste(MicrobialBiomass_Survey$SiteID, MicrobialBiomass_Survey$PlantID, sep="")

# ---- Import invertebrate count data ----
InvertBiomassAbundance_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertBiomassAbundance_Survey", skip=8))
# Find the sum of all invert types by plantID
InvertBiomassAbundance_Survey<-cast(InvertBiomassAbundance_Survey, PlantID~InvertType, value="Quantity", fun=sum, na.rm=TRUE)
# Remove un-necessary fields
InvertBiomassAbundance_Survey<-InvertBiomassAbundance_Survey[,c(1,2,3,5,6)]

# ---- Import detrital biomass data ----
DetritusBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusBiomass_Survey", skip=6))

# ---- Import Algal count data ----
# Read algal count data
Algal <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "SurveyCount"))
# Find unique SampleID/View combinations
Algalu<-unique(Algal[,c("SampleID", "View")])
# Calculate volume of sample
Algalu$Volume <- (pi * (.25^2)) * .538
# Merge count and volume data
Algalj<-merge(Algal[,c("SampleID", "View","Species", "Quant_in_view")], Algalu, by=c("SampleID", "View"))
# Summarize the volume of each sample and the count of each species
Algaljs<-ddply(Algalj, .(SampleID, Species), summarize, Volume=sum(Volume), Abundance=sum(Quant_in_view))
# Calculate density of each species
Algaljs$Density<-Algaljs$Abundance/Algaljs$Volume
# Create unique Identifier
Algaljs$PlantID<-parse_number(Algaljs$SampleID)
# Read algal species look up table
AlgalType <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "Species Per Year"))
# drop unecessary fields
b<-AlgalType[,c(6,8)]
# rename fields
colnames(b)<-c("Species", "Group")
specieslkup<-b
# Merge algal summary data with species data
Algaljsj<-merge(Algaljs, specieslkup, by="Species")
# Summarize Sample Id and Group by mean density
Algaljsjs<-ddply(Algaljsj, .(SampleID, Group), summarize, Density=sum(Density))
# Summarize by SampleID
Algaljsjss<-ddply(Algaljsj, .(SampleID), summarize, Density=sum(Density))
# Create group ID
Algaljsjss$Group<-"Plankton Density"
# Bind data together
Algaljsjs<-rbind(Algaljsjs, Algaljsjss)
# Set PlantID name
colnames(Algaljsjs)[1]<-"PlantID"
# Convert to wide format
Algaljsjs<-cast(Algaljsjs, PlantID~Group, value='Density')
# Set NA to 0
Algaljsjs[is.na(Algaljsjs)]<-0

# ---- Process microbe data ----
# Read pitcher volume data
PitcherAgeVolume_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PitcherAgeVolume_Survey", skip=8))
# Convert field to numeric
PitcherAgeVolume_Survey$Volume<-as.numeric(PitcherAgeVolume_Survey$Volume)
# Calculate the sum of the first two pitchers
PitcherAgeVolume_SurveyAB<-ddply(PitcherAgeVolume_Survey[which(PitcherAgeVolume_Survey$PitcherID %in% c("A", "B")),], .(SiteID, PlantID), summarize, Volume=sum(Volume, na.rm=TRUE))
PitcherAgeVolume_SurveyAB$PitcherID<-"A/B"
PitcherAgeVolume_SurveyAB$PitcherAge<-"N"
PitcherAgeVolume_Survey<-rbind(PitcherAgeVolume_Survey, PitcherAgeVolume_SurveyAB)
# Merge pitcher volume and pitcher biomass
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Survey, PitcherBiomass_Survey, by=c("PlantID", "PitcherID"), all=TRUE)
# Merge pitcher volume, pitcher biomass to microbial biomass
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, MicrobialBiomass_Survey[,-1], by=c("PlantID", "PitcherID"), all=TRUE)
# Drop unecessary A/Bs
PitcherAgeVolume_Surveyj<-PitcherAgeVolume_Surveyj[which((PitcherAgeVolume_Surveyj$PitcherID != 'A/B') | (PitcherAgeVolume_Surveyj$PitcherID == 'A/B' & !is.na(PitcherAgeVolume_Surveyj$MicroMass))),]
# Normalize microbial biomass by pitcher volume
PitcherAgeVolume_Surveyj$MicroMassmL<-PitcherAgeVolume_Surveyj$MicroMass/PitcherAgeVolume_Surveyj$Volume
PlantIDu<-unique(PitcherAgeVolume_Surveyj[which(PitcherAgeVolume_Surveyj$MicroMassmL>100000),]$PlantID)
PitcherAgeVolume_Surveyj1list<-list()
for(k in 1:length(PlantIDu)){
  PitcherAgeVolume_Surveyj1<-PitcherAgeVolume_Surveyj[which(PitcherAgeVolume_Surveyj$PlantID == PlantIDu[k]),]
  if(!(PitcherAgeVolume_Surveyj1$Volume[1]==0 & PitcherAgeVolume_Surveyj1$Volume[2]==0)){
    PitcherAgeVolume_Surveyj1$MicroMass[2:3] <- PitcherAgeVolume_Surveyj1$MicroMass[1:2]
    PitcherAgeVolume_Surveyj1$MicroMass[1]<-NA
    PitcherAgeVolume_Surveyj1$MicroMassmL<-PitcherAgeVolume_Surveyj1$MicroMass/PitcherAgeVolume_Surveyj1$Volume
    PitcherAgeVolume_Surveyj1list[k]<-list(PitcherAgeVolume_Surveyj1)
  }else if(TRUE){
    PitcherAgeVolume_Surveyj1$MicroMass[3:4] <- PitcherAgeVolume_Surveyj1$MicroMass[2:3]
    PitcherAgeVolume_Surveyj1$MicroMass[1:2]<-NA
    PitcherAgeVolume_Surveyj1$MicroMassmL<-PitcherAgeVolume_Surveyj1$MicroMass/PitcherAgeVolume_Surveyj1$Volume
    PitcherAgeVolume_Surveyj1list[k]<-list(PitcherAgeVolume_Surveyj1)
  }
}
PitcherAgeVolume_Surveyj1list<-do.call('rbind', PitcherAgeVolume_Surveyj1list)
PitcherAgeVolume_Surveyj<-rbind(PitcherAgeVolume_Surveyj[which(!PitcherAgeVolume_Surveyj$PlantID %in% PlantIDu),], PitcherAgeVolume_Surveyj1list)
# Calculate the average pitcher, microbial mass, and sum of volume for each plant.
PitcherAgeVolume_Surveyj<-ddply(PitcherAgeVolume_Surveyj, .(PlantID), summarize, PitcherMass=mean(PitcherMass, na.rm=TRUE), MicroMassmL=mean(MicroMassmL, na.rm=TRUE), Volume=sum(Volume, na.rm=TRUE))

# ---- Continue Merging data ----
# Merge pitcher count, microbial biomass, volume to invert count
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, InvertBiomassAbundance_Survey, by=c("PlantID"), all=TRUE)
# Normalize invert count by pitcher volume
PitcherAgeVolume_Surveyj[,c(5:8)]<-(PitcherAgeVolume_Surveyj[,c(5:8)]/PitcherAgeVolume_Surveyj$Volume)
# Merge Detrital biomass data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, DetritusBiomass_Survey, by=c("PlantID"), all=TRUE)
# Normalize biomass by pitcher volume
PitcherAgeVolume_Surveyj$DetritalMass<-PitcherAgeVolume_Surveyj$DetritalMass/PitcherAgeVolume_Surveyj$Volume
# Merge algae data, drop outlier
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, Algaljsjs[which(Algaljsjs$PlantID!="BWEP3"),], by=c("PlantID"))
# Edit SiteID
PitcherAgeVolume_Surveyj$SiteID<-sub("^([[:alpha:]]*).*", "\\1", PitcherAgeVolume_Surveyj$PlantID)

# ---- Import atmospheric deposition data ----
depsite<-readRDS("depsites.rds")
# Calculate ratio
depsite$molar_ratio_Deposition <- (depsite$Nitrogen.Deposition/14.01*1000) / (depsite$Phosphorus.Deposition/30.97*1000)
# Merge deposition data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, depsite[,c("SiteID", "Phosphorus.Deposition", "Nitrogen.Deposition", "molar_ratio_Deposition")], by=c("SiteID"), all=TRUE)
# Merge pitcher count
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, FieldMeasurements_Survey[,c("PlantID", "Pitchers")], by="PlantID")
# Edit column names
colnames(PitcherAgeVolume_Surveyj)<-gsub(" ", "", colnames(PitcherAgeVolume_Surveyj))

# ---- Fit a structural equation model, survey ----
PitcherAgeVolume_Surveyj1<-PitcherAgeVolume_Surveyj
# Rescale data 0->1 for modeling purposes
PitcherAgeVolume_Surveyj1[,-c(1:2)]<-apply(PitcherAgeVolume_Surveyj1[,-c(1:2)], 2, rescale, c(0, 1))
# User specified model
reg.mod1<-'
  #  decleare regressions
        Pitchers ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
        MicroMassmL ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition #+Rotifera
        #PlanktonDensity ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
        Bacillariophyta + Chlorophyta  + Cyanobacteria  ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
        Wyeomyiasmithii ~ MicroMassmL
        Wyeomyiasmithii ~ Bacillariophyta + Chlorophyta + Cyanobacteria #+ Rotifera
        MicroMassmL + Metriocnemusknabi~ DetritalMass'
#Fit model
reg.fit1 <-sem(reg.mod1, data=PitcherAgeVolume_Surveyj1, estimator='MLR', se="robust.mlr")
# Summarize results
Masssurv<-summary(reg.fit1, rsq =T, standardized=T)
# Extract model results
Masssurv<-Masssurv$pe
# Extract model effects
Masssurv<-Masssurv[which(Masssurv$op == "~" & Masssurv$exo == 0),]
# Add an identifier
Masssurv$set<-"DensSurv"
saveRDS(Masssurv, "Denssurv_1.rds")

