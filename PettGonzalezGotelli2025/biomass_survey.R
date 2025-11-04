###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: biomass_survey.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Biomass Structural Equation Models, survey
###############################################################################

# ---- Load libraries ----
library(readxl)
library(plyr)
library(scales)
library(reshape)
library(lavaan)
library(data.table)

# ---- Import pitcher biomass data ----
PitcherBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PitcherBiomass_Survey", skip=7))
 
# ---- Import microbe biomass data ----
MicrobialBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobialBiomass_Survey", skip=7))
# Rename biomass field
colnames(MicrobialBiomass_Survey)[4]<-"MicroMass"
# Create Unique Identifier
MicrobialBiomass_Survey$PlantID<-paste(MicrobialBiomass_Survey$SiteID, MicrobialBiomass_Survey$PlantID, sep="")

# ---- Import invertebrate biomass data ----
InvertBiomassAbundance_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertBiomassAbundance_Survey", skip=8))
# Convert field to numeric
InvertBiomassAbundance_Survey$Weight<-as.numeric(InvertBiomassAbundance_Survey$Weight)
# Convert the non detect weights with a # approaching 0
InvertBiomassAbundance_Survey$Weight[is.na(InvertBiomassAbundance_Survey$Weight)] <- (0.001*(2^.5))
# Find the sum of all invert types by plantID
InvertBiomassAbundance_Survey<-cast(InvertBiomassAbundance_Survey, PlantID~InvertType, value="Weight", fun=sum, na.rm=TRUE)
# Drop un-necessary fields
InvertBiomassAbundance_Survey<-InvertBiomassAbundance_Survey[,c(1,2,3,5,6)]

# ---- Import detrital biomass data ----
DetritusBiomass_Survey<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusBiomass_Survey", skip=6))

# ---- Import Algal bio-volume data ----
# Read algal species look up table
AlgalType <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "Species Per Year"))
# drop unecessary fields
b<-AlgalType[,c(6,8)]
# rename fields
colnames(b)<-c("Species", "Group")
# Read algal species look up table
SurveyBiomass <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "SurveyBiomass"))
# drop unecessary fields
AlgalType <- data.frame(read_excel("FinalAlgal_Reviewed2021.xlsx", sheet = "Species Per Year"))
# Convert measurements
SurveyBiomass$Dmm<- (SurveyBiomass$D * (.07/3))
SurveyBiomass$Lmm<- (SurveyBiomass$L * (.07/3))
SurveyBiomass$Wmm<- (SurveyBiomass$W * (.07/3))
# Load biovolume functions
source('D:/pitcherfin11/deliver/algae_fun.R')
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "half ellipsoid"),]$Survey),]$BioVolume <- halfellipsoid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "half ellipsoid"),]$Survey),]$Dmm,
                                                                                                                                                         h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "half ellipsoid"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sphere"),]$Survey),]$BioVolume <- sphere(SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sphere"),]$Survey),]$Dmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "ellipsoid"),]$Survey),]$BioVolume <- ellipsoid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "ellipsoid"),]$Survey),]$Dmm,
                                                                                                                                                h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "ellipsoid"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "prolate spheroid"),]$Survey),]$BioVolume <- prolateSpheroid(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "prolate spheroid"),]$Survey),]$Dmm,
                                                                                                                                                             h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "prolate spheroid"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cylinder"),]$Survey),]$BioVolume <- cylinder(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cylinder"),]$Survey),]$Dmm,
                                                                                                                                              h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cylinder"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sickle-shaped prism"),]$Survey),]$BioVolume <- sickleShapedPrism(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sickle-shaped prism"),]$Survey),]$Dmm,
                                                                                                                                                                  h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sickle-shaped prism"),]$Survey),]$Lmm,
                                                                                                                                                                  w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "sickle-shaped prism"),]$Survey),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("cube", "box")),]$Survey),]$BioVolume <- cube(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("cube", "box")),]$Survey),]$Dmm,
                                                                                                                                                  h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("cube", "box")),]$Survey),]$Lmm,
                                                                                                                                                  w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("cube", "box")),]$Survey),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("2 half ellipsoids")),]$Survey),]$BioVolume <- halfEllipsoid2(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("2 half ellipsoids")),]$Survey),]$Dmm,
                                                                                                                                                                  h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("2 half ellipsoids")),]$Survey),]$Lmm,
                                                                                                                                                                  w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("2 half ellipsoids")),]$Survey),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 cones"),]$Survey),]$BioVolume <- cone2(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 cones"),]$Survey),]$Dmm,
                                                                                                                                          h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 cones"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("elliptic prism")),]$Survey),]$BioVolume <- ellipticprism(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("elliptic prism")),]$Survey),]$Dmm,
                                                                                                                                                              h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("elliptic prism")),]$Survey),]$Lmm,
                                                                                                                                                              w=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 %in% c("elliptic prism")),]$Survey),]$Wmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cone+half  sphere"),]$Survey),]$BioVolume <- coneHalfSphere(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cone+half  sphere"),]$Survey),]$Dmm,
                                                                                                                                                             h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "cone+half  sphere"),]$Survey),]$Lmm)
SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 truncated cones"),]$Survey),]$BioVolume <- coneHalfSphere(d=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 truncated cones"),]$Survey),]$Dmm,
                                                                                                                                                             h=SurveyBiomass[which(SurveyBiomass$Species %in% AlgalType[which(AlgalType$HillebrandShape...9 == "2 truncated cones"),]$Survey),]$Lmm)
# Convert biovolume
SurveyBiomass$BioVolume_ul <- SurveyBiomass$BioVolume * 1000
# Create unique ID
SurveyBiomass$SiteID<-sub("^([[:alpha:]]*).*", "\\1", SurveyBiomass$Sample)
# Summarize biovolume
SurveyBiomasss<-ddply(merge(SurveyBiomass[,c(11,2,1, 10)], b, by="Species"), .(Sample, Group), summarize, BioVolume_ul=sum(BioVolume_ul))
# Convert to wide format
SurveyBiomasss<-cast(SurveyBiomasss, Sample~Group, value="BioVolume_ul")
# Calculate total plankton volume
SurveyBiomasss$PlankBVol<-rowSums(SurveyBiomasss[,c(2,3,5,8)], na.rm=TRUE)
# Convert NAs to zeros
SurveyBiomasss[is.na(SurveyBiomasss)]<-0
# Rename field
colnames(SurveyBiomasss)[1]<-"PlantID"

# ---- Process microbial biomass and begin Merging data ----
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
# Merge pitcher biomass, microbial biomass, volume to invert biomass.
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, InvertBiomassAbundance_Survey, by=c("PlantID"), all=TRUE)
# Normalize invert biomass by pitcher volume
PitcherAgeVolume_Surveyj[,c(5:8)]<-(PitcherAgeVolume_Surveyj[,c(5:8)]/PitcherAgeVolume_Surveyj$Volume)
# Merge Detrital biomass data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, DetritusBiomass_Survey, by=c("PlantID"), all=TRUE)
# Normalize biomass by pitcher volume
PitcherAgeVolume_Surveyj$DetritalMass<-PitcherAgeVolume_Surveyj$DetritalMass/PitcherAgeVolume_Surveyj$Volume
# Merge algae data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, SurveyBiomasss, by=c("PlantID"))
# Edit SiteID
PitcherAgeVolume_Surveyj$SiteID<-sub("^([[:alpha:]]*).*", "\\1", PitcherAgeVolume_Surveyj$PlantID)

# ---- Import atmospheric deposition data ----
depsite<-readRDS("depsites.rds")
# Calculate ratio
depsite$molar_ratio_Deposition <- log((depsite$Nitrogen.Deposition/14.01*1000) / (depsite$Phosphorus.Deposition/30.97*1000))
# Merge depositional data
PitcherAgeVolume_Surveyj<-merge(PitcherAgeVolume_Surveyj, depsite[,c("SiteID", "Phosphorus.Deposition", "Nitrogen.Deposition", "molar_ratio_Deposition")], by=c("SiteID"), all=TRUE)
# Edit column names
colnames(PitcherAgeVolume_Surveyj)<-gsub(" ", "", colnames(PitcherAgeVolume_Surveyj))

# ---- Fit a structural equation model, survey ----
PitcherAgeVolume_Surveyj1<-PitcherAgeVolume_Surveyj
# Rescale data 0->1 for modeling purposes
PitcherAgeVolume_Surveyj1[,-c(1:2)]<-apply(PitcherAgeVolume_Surveyj1[,-c(1:2)], 2, rescale, c(0, 1))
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
Masssurv<-summary(reg.fit1, rsq =T, standardized=T)
# Extract model results
Masssurv<-Masssurv$pe
# Extract model effects
Masssurv<-Masssurv[which(Masssurv$op == "~" & Masssurv$exo == 0),]
# Add an identifier
Masssurv$set<-"MassSurv"
saveRDS(Masssurv, "Masssurv_2.rds")


