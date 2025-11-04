###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: stoichiometry_survey.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Stoichiometric Structural Equation Models, survey
###############################################################################

# ---- Load libraries ----
library(readxl)
library(plyr)
library(scales)
library(reshape)
library(lavaan)
library(data.table)

# ---- Process plant tissue nutrient data ----
# Load plant tissue N data from the survey
tissueN<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueN_Survey", skip=5))
# Rename fields
colnames(tissueN)[2]<-"Nitrogen.Tissue"
# Edit SiteID names
tissueN$SiteID<-gsub("[^a-zA-Z]", "", tissueN$SampleID)
# re-scale tissue Nitrogen to 0->1 for modeling purposes
tissueN$Nitrogen.Tissue<-rescale(tissueN$Nitrogen.Tissue, c(0, 1))
# Load plant tissue P data from the survey
tissueP <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_Survey", skip=5))
# Convert mg/l data to percent Phosphorus
tissueP$Phosphorus.Tissue <- ((tissueP$P.mgL.PlantTissue * (1/1000) * (40)) / (tissueP$Mass*1000))*100
# Edit SiteID names
tissueP$SiteID<-gsub("[^a-zA-Z]", "", tissueP$SampleID)
# re-scale tissue Nitrogen to 0->1 for modeling purposes
tissueP$Phosphorus.Tissue<-rescale(tissueP$Phosphorus.Tissue, c(0, 1))
# Summarize SampleID and SiteID by average N tissue content
tissueNss<-ddply(tissueN, .(SampleID), summarize, Nitrogen.Tissue=mean(Nitrogen.Tissue, na.rm=TRUE))
# Summarize SampleID and SiteID by average P tissue content
tissuePss<-ddply(tissueP, .(SampleID, SiteID), summarize, Phosphorus.Tissue=mean(Phosphorus.Tissue, na.rm=TRUE))
# Merge N and P data
tissueNP<-merge(tissueNss, tissuePss, by="SampleID")

# ---- Import atmospheric deposition data ----
depsite<-readRDS("depsites.rds")
# Rescale data 0->1 for modeling purposes
depsite$Nitrogen.Deposition<-rescale(depsite$Nitrogen.Deposition, c(0, 1))

# ---- Process plant fluid nutrient data from the survey ----
# Load plant fluid nutrient data
fluid <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&P_Survey", skip=6))
# Convert data to numeric
fluid[,-c(1,2)]<-apply(fluid[,-c(1,2)], 2, as.numeric)
# Fill NA TP data with Phosphate data
fluid$Total.Phosphorous[is.na(fluid$Total.Phosphorous)]<-fluid$Phosphate.P[is.na(fluid$Total.Phosphorous)]
# Rename fields
colnames(fluid)[c(6,7)]<-c("Nitrogen.Fluid", "Phosphorus.Fluid")
# create sample ID field
fluid$SampleID<-paste(fluid$SiteID, fluid$PlantID, sep="")
# Rescale data 0->1 for modeling purposes
fluid$Nitrogen.Fluid<-rescale(fluid$Nitrogen.Fluid, c(0, 1))
fluid$Phosphorus.Fluid<-rescale(fluid$Phosphorus.Fluid, c(0, 1))

# ---- Begin data merge ----
# merge Tissue and deposition data
tissueNPj<-merge(tissueNP, depsite[,c(1,4,5)], by="SiteID")
# merge Tissue, deposition data to fluid data
tissueNPj<-merge(tissueNPj, fluid[,c(6:8)], by="SampleID")

# ---- Process microbe nutrient data ----
# Load microbial Nitrogen data
microbenLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeN_Survey", skip=6))
# Correct improperly imputed nitrogen concentration
microbenLat[which(microbenLat$Nnitrogen.p>30),]$Nnitrogen.p<-3.589127
# Produce unique identifier
microbenLat$PitcherSampleID<-paste(microbenLat$Site, microbenLat$PlantID, microbenLat$PitcherID, sep="")
# Produce replicate identifier
microbenLat$Var2<- as.character(unlist(lapply(table(microbenLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Calculate the average microbe Nitrogen for each plant
microbenLats <- ddply(microbenLat, .(Site, PlantID), summarize, Nitrogen.p=mean(Nnitrogen.p, na.rm=TRUE))
# Load microbial Phosphorus data
microbePLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeP_Survey", skip=6))[,1:5]
# Convert mg/l data to percent Phosphorus
microbePLat$Posphorus.p <- ((microbePLat$Phosphorus.mg.l.) / (((microbePLat$Weight.of.Sample.in.g.*1000)/40)*1000))*100
# Produce Sample identifier
microbePLat$PitcherSampleID<-paste(microbePLat$Site, microbePLat$PlantID, microbePLat$PitcherID, sep="")
# Produce replicate identifier
microbePLat$Var2<- as.character(unlist(lapply(table(microbePLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Calculate the average microbe Phosphorus for each plant
microbePLats <- ddply(microbePLat, .(Site, PlantID), summarize, Posphorus.p=mean(Posphorus.p, na.rm=TRUE), microbe.wgt=sum(Weight.of.Sample.in.g., na.rm=TRUE))
# Merge microbial N and P data
microdata<-merge(microbenLats, microbePLats, by=c("Site", "PlantID"), all=TRUE) 
# Change field names
colnames(microdata)[c(1,3,4)]<-c("SiteID", "Nitrogen.Micro", "Phosphorus.Micro")
# Create unique Sample ID
microdata$SampleID<-paste(microdata$SiteID, microdata$PlantID, sep="")
# Rescale data 0->1 for modeling purposes
microdata$Nitrogen.Micro<-rescale(microdata$Nitrogen.Micro, c(0, 1))
microdata$Phosphorus.Micro<-rescale(microdata$Phosphorus.Micro, c(0, 1))

# ---- Continue data merge ----
# Merge Tissue, deposition, fluid data to microbial data
tissueNPj<-merge(tissueNPj, microdata[,c(6,3,4)], by="SampleID", all.x=TRUE)

# ---- Process detritus nutrient data ----
# Load detrital nitrogen data
detritus <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusN_Survey", skip=5))
# Rename field
colnames(detritus)[3]<-"Nitrogen.Detritus"
# Load detrital Phosphorus data
detrituspLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusP_Survey", skip=5))
# Convert mg/l data to percent Phosphorus
detrituspLat$Phosphorus.Detritus <- ((detrituspLat$P.mg.l) / ((detrituspLat$weight.g..40ml*1000/40)*1000))*100
# Merge detrital N and P data
detridata<-merge(detritus, detrituspLat, by=c("SiteID", "PlantID"), all=TRUE)
# Create unique identifier
detridata$SampleID<-paste(detridata$SiteID, detridata$PlantID, sep="")
# Keep necessary fields
detridata<-detridata[,c("SampleID", "Nitrogen.Detritus", "Phosphorus.Detritus")]

# ---- Continue data merge ----
# Merge Tissue, deposition, fluid, microbial data to detrital data
tissueNPj<-merge(tissueNPj, detridata, by="SampleID", all.x=TRUE)

# ---- Process invertebrate nutrient data ----
# Load invertebrate nitrogen data
invertnLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertN_Survey", skip=7))
# Convert data to wide format
invertnLatc<-cast(invertnLat, Site+PlantID~InvertType, value='nitrogen.p', fun=mean)
# convert NaN to NA
invertnLatc[is.na(invertnLatc)]<-NA
# rename fields
colnames(invertnLatc)[c(1, 3,4,5,6)]<-c("SiteID", "FfletchN", "MknabiN", "PreyN", "WsmithiiN")
# Load invertebrate phosphorus data
invertpLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertP_Survey", skip=7))
# Convert mg/l data to percent Phosphorus
invertpLat$Posphorus.p <- ((invertpLat$Phosphorus.mg.l.) / (((invertpLat$Weight.g.*1000)/40)*1000))*100
# Convert data to wide format
invertpLatc<-cast(invertpLat, Site+PlantID~InvertType, value='Posphorus.p', fun=mean)
# convert NaN to NA
invertpLatc[is.na(invertpLatc)]<-NA
# rename fields
colnames(invertpLatc)[c(1, 3,4,5,6)]<-c("SiteID", "FfletchP", "MknabiP", "PreyP", "WsmithiiP")
# Merge Invertebrate N and P data
invertdata<-merge(invertnLatc, invertpLatc, by=c("SiteID", "PlantID"), all=TRUE)
# Create unique identifier
invertdata$SampleID<-paste(invertdata$SiteID, invertdata$PlantID, sep="")
# Keep necessary fields
invertdata<-invertdata[,c("SampleID", "WsmithiiP", "WsmithiiN", "MknabiP", "MknabiN")]
# rescale nutrient data 0->1 for modeling processes
invertdata$WsmithiiP<-rescale(invertdata$WsmithiiP, c(0, 1))
invertdata$WsmithiiN<-rescale(invertdata$WsmithiiN, c(0, 1))

# ---- Continue data merge ----
# Merge Tissue, deposition, fluid, microbial, detrital data to invertdata
tissueNPj<-merge(tissueNPj, invertdata, by="SampleID", all.x=TRUE)

# ---- Fit a structural equation model for Nitrogen, survey ----
# user specified model
reg.mod1<-'
  #  decleare regressions
      Nitrogen.Tissue + Nitrogen.Micro ~ Nitrogen.Fluid
      Nitrogen.Fluid ~ Nitrogen.Deposition
      Nitrogen.Tissue ~ Nitrogen.Deposition
      Nitrogen.Fluid ~ Nitrogen.Detritus
      Nitrogen.Micro ~ Nitrogen.Detritus
      WsmithiiN ~ Nitrogen.Micro
      MknabiN ~ Nitrogen.Detritus'
# Fit model
reg.fit1 <-sem(reg.mod1, data = tissueNPj, missing='ML', estimator = 'MLR')
# Summarize model
reg.fit11 <- summary(reg.fit1, standardized =T, rsq =T)
# Extract model results
Nsurvcoords<-reg.fit11$pe
# Extract effects
Nsurvcoords<-Nsurvcoords[which(Nsurvcoords$op == "~" & Nsurvcoords$exo == 0),]
# Add an identifier
Nsurvcoords$set<-"NSurv"
  
# ---- Fit a structural equation model for Phosphorus, survey ----
  # user specified model
  reg.mod1<-'
  #  decleare regressions
      Phosphorus.Tissue + Phosphorus.Micro ~ Phosphorus.Fluid
      Phosphorus.Fluid ~ Phosphorus.Deposition
      Phosphorus.Tissue ~ Phosphorus.Deposition
      Phosphorus.Fluid ~ Phosphorus.Detritus
      Phosphorus.Micro ~ Phosphorus.Detritus
      WsmithiiP ~ Phosphorus.Micro
      MknabiP ~ Phosphorus.Detritus'
  # Fit model
  reg.fit1 <-sem(reg.mod1, data =tissueNPj, missing='ML', estimator = 'MLR')
  # Summarize model
  reg.fit11<-summary(reg.fit1, standardized =T, rsq =T)
  # Extract model results
  Psurvcoords<-reg.fit11$pe
  # Extract effects
  Psurvcoords<-Psurvcoords[which(Psurvcoords$op == "~" & Psurvcoords$exo == 0),]
  # Add an identifier
  Psurvcoords$set<-"PSurv"

# ---- Package stoichiometry model results, survey ----
DataSurv<-rbind(Psurvcoords, Nsurvcoords)
saveRDS(DataSurv, "DataSurv.rds")
