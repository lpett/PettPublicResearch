###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: biomass_experiment.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Biomass Structural Equation Models, experiment
###############################################################################

# ---- Load libraries ----
library(readxl)
library(plyr)
library(scales)
library(readr)
library(reshape)
library(lavaan)
library(data.table)

# ---- Import pitcher fluid volume and microbe data ----
# Read Pitcher volume data
PitcherAgeVolume_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "TotalVolumeOfPlantMB_ENDa", skip=5))
# Drop un-necessary fields
PitcherAgeVolume_Survey<-PitcherAgeVolume_Survey[,c(2,3,4)]
# Rename fields
colnames(PitcherAgeVolume_Survey)<-c("PlantID", "PitcherID", "Volume")
# Read Microbial biomass data
MicrobialBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobialBiomassMB_END", skip=5))
# Merge Pitcher volume and microbial data
PitcherAgeVolume_Survey<-merge(PitcherAgeVolume_Survey, MicrobialBiomass_Survey, by=c("PlantID", "PitcherID"))
# Normalize Microbial biomass by fluid volume
PitcherAgeVolume_Survey$MicroMassmL<-PitcherAgeVolume_Survey$MicrobeMass/PitcherAgeVolume_Survey$Volume
# Summarize data
PitcherAgeVolume_Survey<-ddply(PitcherAgeVolume_Survey, .(PlantID), summarize, Volume=sum(Volume, na.rm=TRUE), MicroMassmL=mean(MicroMassmL, na.rm=TRUE))

# ---- Import microbe biomass data ----
PitcherBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "Pitcher_DetritusMassMB_END", skip=5))

# ---- Import invertebrate biomass data ----
# Read invertebrate mass data
InvertBiomassAbundance_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertPreyMassPitcher_Start_End", skip=5))
# Convert field to numeric
InvertBiomassAbundance_Survey$Weight<-as.numeric(InvertBiomassAbundance_Survey$Weight)
# Convert the non detect weights with a # approaching 0
InvertBiomassAbundance_Survey$Weight[is.na(InvertBiomassAbundance_Survey$Weight)] <- (0.001*(2^.5))
# Convert data to wide format, keeping only the end experiment data
InvertBiomassAbundance_Survey<-cast(InvertBiomassAbundance_Survey[which(InvertBiomassAbundance_Survey$set == 'End Experiment'),], PlantID~Species, value="Weight", fun=sum, na.rm=TRUE)

# ---- Import detrital biomass data ----
DetritusBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusBiomass_Survey", skip=6))

# ---- Import Algal bio-volume data ----
# Read algal species look up table
AlgalType <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "Species Per Year"))
# Drop unecessary fields
b<-AlgalType[,c(1,3)]
# Rename fields
colnames(b)<-c("Species", "Group")
# Drop empty rows
b<-b[which(!is.na(b$Species)),]
# Read algal measurement data
SurveyBiomass <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "MBBiomass"))
# drop unecessary fields
AlgalType <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "Species Per Year"))
# Convert measurements
SurveyBiomass$Dmm<- (SurveyBiomass$D * (.07/3))
SurveyBiomass$Lmm<- (SurveyBiomass$L * (.07/3))
SurveyBiomass$Wmm<- (SurveyBiomass$W * (.07/3))
# Load biovolume functions
source('D:/pitcherfin11/deliver/algae_fun.R')
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "half ellipsoid"),]$Molly.Bog),]$BioVolume <- halfellipsoid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "half ellipsoid"),]$Molly.Bog),]$Dmm,
                                                                                                                                                            h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "half ellipsoid"),]$Molly.Bog),]$Lmm)

SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sphere"),]$Molly.Bog),]$BioVolume <- sphere(SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sphere"),]$Molly.Bog),]$Dmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "ellipsoid"),]$Molly.Bog),]$BioVolume <- ellipsoid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "ellipsoid"),]$Molly.Bog),]$Dmm,
                                                                                                                                                   h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "ellipsoid"),]$Molly.Bog),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "prolate spheroid"),]$Molly.Bog),]$BioVolume <- prolateSpheroid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "prolate spheroid"),]$Molly.Bog),]$Dmm,
                                                                                                                                                                h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "prolate spheroid"),]$Molly.Bog),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cylinder"),]$Molly.Bog),]$BioVolume <- cylinder(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cylinder"),]$Molly.Bog),]$Dmm,
                                                                                                                                                 h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cylinder"),]$Molly.Bog),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sickle-shaped prism"),]$Molly.Bog),]$BioVolume <- sickleShapedPrism(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sickle-shaped prism"),]$Molly.Bog),]$Dmm,
                                                                                                                                                                     h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sickle-shaped prism"),]$Molly.Bog),]$Lmm,
                                                                                                                                                                     w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "sickle-shaped prism"),]$Molly.Bog),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("cube", "box")),]$Molly.Bog),]$BioVolume <- cube(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("cube", "box")),]$Molly.Bog),]$Dmm,
                                                                                                                                                     h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("cube", "box")),]$Molly.Bog),]$Lmm,
                                                                                                                                                     w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("cube", "box")),]$Molly.Bog),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("2 half ellipsoids")),]$Molly.Bog),]$BioVolume <- halfEllipsoid2(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("2 half ellipsoids")),]$Molly.Bog),]$Dmm,
                                                                                                                                                                     h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("2 half ellipsoids")),]$Molly.Bog),]$Lmm,
                                                                                                                                                                     w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("2 half ellipsoids")),]$Molly.Bog),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 cones"),]$Molly.Bog),]$BioVolume <- cone2(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 cones"),]$Molly.Bog),]$Dmm,
                                                                                                                                             h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 cones"),]$Molly.Bog),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("elliptic prism")),]$Molly.Bog),]$BioVolume <- ellipticprism(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("elliptic prism")),]$Molly.Bog),]$Dmm,
                                                                                                                                                                 h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("elliptic prism")),]$Molly.Bog),]$Lmm,
                                                                                                                                                                 w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 %in% c("elliptic prism")),]$Molly.Bog),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cone+half  sphere"),]$Molly.Bog),]$BioVolume <- coneHalfSphere(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cone+half  sphere"),]$Molly.Bog),]$Dmm,
                                                                                                                                                                h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "cone+half  sphere"),]$Molly.Bog),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 truncated cones"),]$Molly.Bog),]$BioVolume <- coneHalfSphere(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 truncated cones"),]$Molly.Bog),]$Dmm,
                                                                                                                                                                h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...4 == "2 truncated cones"),]$Molly.Bog),]$Lmm)
# Convert biovolume
SurveyBiomass$BioVolume_ul <- SurveyBiomass$BioVolume * 1000
# Create unique ID
SurveyBiomass$PlantID<-parse_number(SurveyBiomass$Sample)
# Summarize biovolume
SurveyBiomasss<-ddply(merge(SurveyBiomass[,c(11, 2, 10)], b, by="Species"), .(PlantID, Group), summarize, BioVolume_ul=sum(BioVolume_ul))
# Convert to wide format
SurveyBiomasss<-cast(SurveyBiomasss, PlantID~Group, value="BioVolume_ul")
# Calculate total plankton volume
SurveyBiomasss$PlankBVol<-rowSums(SurveyBiomasss[,c(2,3,5)], na.rm=TRUE)
# Convert NAs to zeros
SurveyBiomasss[is.na(SurveyBiomasss)]<-0
# Rename field
colnames(SurveyBiomasss)[1]<-"PlantID"

# ---- Merging data and process ----
# Merge Volume and Pitcher biomass data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Survey, PitcherBiomass_Survey, by=c("PlantID"), all=TRUE)
# Merge invert data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, InvertBiomassAbundance_Survey, by=c("PlantID"), all=TRUE)
# Normalize invert data by volume
PitcherAgeVolume_Surveyj[,c(5:9)]<-(PitcherAgeVolume_Surveyj[,c(5:9)]/PitcherAgeVolume_Surveyj$Volume)
# Replace NA data with 0
PitcherAgeVolume_Surveyj[is.na(PitcherAgeVolume_Surveyj)]<-0
# Normalize detritus data by volume
PitcherAgeVolume_Surveyj$DetritusBMass<-PitcherAgeVolume_Surveyj$DetritusBMass/PitcherAgeVolume_Surveyj$Volume
# Merge algal biovolume data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, SurveyBiomasss[which(SurveyBiomasss$PlantID!=27),], by=c("PlantID"))

# ---- Import experimental deposition data ----
# Load plant fluid nutrient data
fluid <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
# Convert data to wide format
fluid<-cast(fluid, PlantID~CharacteristicID, value="Result")
# Rename data fields
colnames(fluid)[c(3,4,10,11)]<-c("Nitrogen.Fluid", "Phosphorus.Fluid", "Nitrogen.Deposition", "Phosphorus.Deposition")
# Read fluid input data
MB_StartInput_END<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
# Create wide format data
MB_StartInput_END<-cast(MB_StartInput_END, PlantID~CharacteristicID, value="Result")[,c("PlantID", "sTN", "sTP")]
# Calculate ratio
MB_StartInput_END$molar_ratio_Deposition <- log((MB_StartInput_END$sTN/14.01*1000) / (MB_StartInput_END$sTP/30.97*1000))
# Set NaN to NA data
MB_StartInput_END$molar_ratio_Deposition[is.na(MB_StartInput_END$molar_ratio_Deposition)]<-NA
MB_StartInput_END[which(fluid$Phosphorus.Deposition == 0),]$molar_ratio_Deposition <- log((min(MB_StartInput_END$sTN[!MB_StartInput_END$sTN==0])/14.01*1000) / (min(MB_StartInput_END$sTN[!MB_StartInput_END$sTN==0])/30.97*1000))

fluidMB<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
fluidMB<-cast(fluidMB, PlantID~CharacteristicID, value="Result")[,c("PlantID", "eTN", "eTP")]
fluidMB$eNP<-fluidMB$eTN/fluidMB$eTP

# ---- Continue Merging data ----
# Merge experimental deposition data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, MB_StartInput_END, by=c("PlantID"), all=TRUE)
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, fluidMB, by=c("PlantID"), all=TRUE)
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

# ---- Process detrital stoichiometry ----
# Read detrital data
detritus <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusN_MB_END", skip=5))
# Change detritus name
colnames(detritus)[2]<-"Nitrogen.Detritus"
# Read detrital data
detrituspLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusP_MB_END", skip=5))
# Calculate detirtial P
detrituspLat$Phosphorus.Detritus <- ((detrituspLat$P...mg.L.) / ((detrituspLat$Weight.mg..40ml/40)*1000))*100
# Merge data
detridata<-merge(detritus, detrituspLat, by=c("PlantID"), all=TRUE)
# Keep necessary fields
detridata<-detridata[,c("PlantID", "Nitrogen.Detritus", "Phosphorus.Detritus")]
# Calculate ratio
detridata$molar_ratio_detritus <- (detridata$Nitrogen.Detritus/14.01*1000) / (detridata$Phosphorus.Detritus/30.97*1000)

# ---- Process data and fit a structural equation model, experiment ----
PitcherAgeVolume_Surveyj1<-PitcherAgeVolume_Surveyj
PitcherAgeVolume_Surveyj1<-merge(PitcherAgeVolume_Surveyj1, detridata, by='PlantID', all.x=TRUE)
# Rescale data 0->1 for modeling purposes
PitcherAgeVolume_Surveyj1[,-c(1)]<-apply(PitcherAgeVolume_Surveyj1[,-c(1)], 2, rescale, c(0, 1))
# Drop Outliers
Q <- quantile(PitcherAgeVolume_Surveyj1$Phosphorus.Deposition, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(PitcherAgeVolume_Surveyj1$Phosphorus.Deposition)
up <-  Q[2]+1.5*iqr # Upper Range
low<- Q[1]-1.5*iqr # Lower Range
PitcherAgeVolume_Surveyj1<- subset(PitcherAgeVolume_Surveyj1, PitcherAgeVolume_Surveyj1$Phosphorus.Deposition > (Q[1] - 1.5*iqr) &PitcherAgeVolume_Surveyj1$Phosphorus.Deposition < (Q[2]+1.5*iqr))
nrow(PitcherAgeVolume_Surveyj1)

Q <- quantile(PitcherAgeVolume_Surveyj1$Nitrogen.Deposition, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(PitcherAgeVolume_Surveyj1$Nitrogen.Deposition)
up <-  Q[2]+1.5*iqr # Upper Range
low<- Q[1]-1.5*iqr # Lower Range
PitcherAgeVolume_Surveyj1<- subset(PitcherAgeVolume_Surveyj1, PitcherAgeVolume_Surveyj1$Nitrogen.Deposition > (Q[1] - 1.5*iqr) &PitcherAgeVolume_Surveyj1$Phosphorus.Deposition < (Q[2]+1.5*iqr))

Q <- quantile(PitcherAgeVolume_Surveyj1$molar_ratio_Deposition, probs=c(.25, .75), na.rm = TRUE)
iqr <- IQR(PitcherAgeVolume_Surveyj1$molar_ratio_Deposition, na.rm=TRUE)
up <-  Q[2]+1.5*iqr # Upper Range
low<- Q[1]-1.5*iqr # Lower Range
PitcherAgeVolume_Surveyj1<- subset(PitcherAgeVolume_Surveyj1, PitcherAgeVolume_Surveyj1$molar_ratio_Deposition > (Q[1] - 1.5*iqr) &PitcherAgeVolume_Surveyj1$Phosphorus.Deposition < (Q[2]+1.5*iqr))
# User specified model
reg.mod1<-'
    #  decleare regressions
          PitcherMass ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
          MicroMassmL ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
          Bacillariophyta  ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
          Chlorophyta~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
          Cyanobacteria  ~ Phosphorus.Deposition + Nitrogen.Deposition + molar_ratio_Deposition
          Wyeomyiasmithii ~ Bacillariophyta + Chlorophyta + Cyanobacteria + MicroMassmL
          MicroMassmL ~ DetritalMass
          Metriocnemusknabi ~ DetritalMass
      '
# Change NaN to NA
PitcherAgeVolume_Surveyj1[is.na(PitcherAgeVolume_Surveyj1)]<-NA
#Fit model
reg.fit1 <-sem(reg.mod1, data=PitcherAgeVolume_Surveyj1, estimator='MLR', se="robust.mlr")
# Summarize results
MBSurv<-summary(reg.fit1, rsq =T, standardized=T)
# Extract model results
MBSurv<-MBSurv$pe
# Extract model effects
MBSurv<-MBSurv[which(MBSurv$op == "~" & MBSurv$exo == 0),]
# Add an identifier
MBSurv$set<-"MBSurv"
saveRDS(MBSurv, "MBSurv_1.rds")




