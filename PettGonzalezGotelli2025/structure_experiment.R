###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: structure_experiment.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Ecosystem structure Structural Equation Models, experiment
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
FieldMeasurementsMB_END<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FieldMeasurementsMB_END", skip=5))
FieldMeasurementsMB_END<-cast(FieldMeasurementsMB_END[which(FieldMeasurementsMB_END$set=='End Experiment' & FieldMeasurementsMB_END$CharacteristicID == 'Pitchers'),c("PlantID", "CharacteristicID", "Result")], PlantID~CharacteristicID, Result=sum(Result))

# ---- Import pitcher fluid volume----
# Read Pitcher volume data
PitcherAgeVolume_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "TotalVolumeOfPlantMB_ENDa", skip=5))
# Drop un-necessary fields
PitcherAgeVolume_Survey<-PitcherAgeVolume_Survey[,c(2,3,4)]
# Rename fields
colnames(PitcherAgeVolume_Survey)<-c("PlantID", "PitcherID", "Volume")

# ---- Import detrital biomass data ----
# Read Detrital biomass data
PitcherBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "Pitcher_DetritusMassMB_END", skip=5))

# ---- Import microbe biomass data ----
# Microbial biomass data
MicrobialBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobialBiomassMB_END", skip=5))
# Merge pitcher volume and microbe data
PitcherAgeVolume_Survey<-merge(PitcherAgeVolume_Survey, MicrobialBiomass_Survey, by=c("PlantID", "PitcherID"))
# Normalize microbe biomass by volume
PitcherAgeVolume_Survey$MicroMassmL<-PitcherAgeVolume_Survey$MicrobeMass/PitcherAgeVolume_Survey$Volume
# Summarize volume and microbial biomass
PitcherAgeVolume_Survey<-ddply(PitcherAgeVolume_Survey, .(PlantID), summarize, Volume=sum(Volume, na.rm=TRUE), MicroMassmL=mean(MicroMassmL, na.rm=TRUE))

# ---- Import invertebrate biomass data ----
# Read invertebrate count data
InvertBiomassAbundance_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertPreyMassPitcher_Start_End", skip=5))
# Convert field to numeric
InvertBiomassAbundance_Survey$NumberIndvWeighed<-as.numeric(InvertBiomassAbundance_Survey$NumberIndvWeighed)
# Convert to wide format, keeping only the end of experiment data
InvertBiomassAbundance_Survey<-cast(InvertBiomassAbundance_Survey[which(InvertBiomassAbundance_Survey$set == 'End Experiment'),], PlantID~Species, value="NumberIndvWeighed", fun=sum, na.rm=TRUE)

# ---- Import Algal count data ----
# Read algal count data
Algal <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "MBCount"))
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
b<-AlgalType[,c(1,3)]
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
# Set PlantID name
colnames(Algaljsjs)[1]<-"PlantID"
# Edit PlantID
Algaljsjs$PlantID<-parse_number(Algaljsjs$PlantID)

# ---- Begin data merge ----
# Merge pitcher volume and pitcher detrital biomass 
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Survey, PitcherBiomass_Survey, by=c("PlantID"), all=TRUE)
# Merge Invert Data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, InvertBiomassAbundance_Survey, by=c("PlantID"), all=TRUE)
# Calculate density of invertebrates
PitcherAgeVolume_Surveyj[,c(5:9)]<-(PitcherAgeVolume_Surveyj[,c(5:9)]/PitcherAgeVolume_Surveyj$Volume)
# Convert NA to 0
PitcherAgeVolume_Surveyj[is.na(PitcherAgeVolume_Surveyj)]<-0
# Normalize biomass by pitcher volume 
PitcherAgeVolume_Surveyj$DetritusBMass<-PitcherAgeVolume_Surveyj$DetritusBMass/PitcherAgeVolume_Surveyj$Volume
# Merge algal data, dropping outlier
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, Algaljsjs[which(Algaljsjs$PlantID!=27),], by=c("PlantID"))

# ---- Import experimental deposition data ----
# Read fluid input data
MB_StartInput_END<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
# Create wide format data
MB_StartInput_END<-cast(MB_StartInput_END, PlantID~CharacteristicID, value="Result")[,c("PlantID", "sTN", "sTP")]
# Calculate ratio
MB_StartInput_END$molar_ratio_Deposition <- log((MB_StartInput_END$sTN/14.01*1000) / (MB_StartInput_END$sTP/30.97*1000))
# Set NaN to NA data
MB_StartInput_END$molar_ratio_Deposition[is.na(MB_StartInput_END$molar_ratio_Deposition)]<-NA
# Set ratio for 0/0 ratios. 
MB_StartInput_END[which(fluid$Phosphorus.Deposition == 0),]$molar_ratio_Deposition <- log((min(MB_StartInput_END$sTN[!MB_StartInput_END$sTN==0])/14.01*1000) / (min(MB_StartInput_END$sTP[!MB_StartInput_END$sTN==0])/30.97*1000))

# ---- Continue data merge ----
# Merge experimental deposition data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, MB_StartInput_END, by=c("PlantID"), all=TRUE)
# Edit colume names
colnames(PitcherAgeVolume_Surveyj)<-gsub(" ", "", colnames(PitcherAgeVolume_Surveyj))
# Change field names
colnames(PitcherAgeVolume_Surveyj)[4]<-"PitcherMass"
colnames(PitcherAgeVolume_Surveyj)[5]<-"DetritalMass"
colnames(PitcherAgeVolume_Surveyj)[3]<-"MicroMassmL"
colnames(PitcherAgeVolume_Surveyj)[6]<-"Metriocnemusknabi"
colnames(PitcherAgeVolume_Surveyj)[7]<-"Sarraceniopusgibsoni"
colnames(PitcherAgeVolume_Surveyj)[8]<-"Wyeomyiasmithii"
colnames(PitcherAgeVolume_Surveyj)[9]<-"Prey"
colnames(PitcherAgeVolume_Surveyj)[17]<-"Nitrogen.Deposition"
colnames(PitcherAgeVolume_Surveyj)[18]<-"Phosphorus.Deposition"
colnames(PitcherAgeVolume_Surveyj)[19]<-"molar_ratio_Deposition"


# ---- Process data and fit a structural equation model, experiment ----
# Merge pitcher count data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, FieldMeasurementsMB_END, by="PlantID")
PitcherAgeVolume_Surveyj1<-PitcherAgeVolume_Surveyj
# Convert field to numeric
PitcherAgeVolume_Surveyj1$Pitchers<-as.numeric(as.character(PitcherAgeVolume_Surveyj1$Pitchers))
# Rescale data to 0->1 for modelling purposes
PitcherAgeVolume_Surveyj1[,-c(1)]<-apply(PitcherAgeVolume_Surveyj1[,-c(1)], 2, rescale, c(0, 1))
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
MBSurv<-summary(reg.fit1, rsq =T, standardized=T)
# Extract model results
MBSurv<-MBSurv$pe
# Extract model effects
MBSurv<-MBSurv[which(MBSurv$op == "~" & MBSurv$exo == 0),]
# Add an identifier
MBSurv$set<-"MBDensSurv"
saveRDS(MBSurv, "MBDensSurv_1.rds")

