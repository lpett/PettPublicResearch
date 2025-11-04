###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: stoichiometry_survey_np.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Stoichiometric Structural Equation Models, N:P survey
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
# Load plant tissue P data from the survey
tissueP <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_Survey", skip=5))
# Convert mg/l data to percent Phosphorus
tissueP$Phosphorus.Tissue <- ((tissueP$P.mgL.PlantTissue * (1/1000) * (40)) / (tissueP$Mass*1000))*100
# Edit SiteID names
tissueP$SiteID<-gsub("[^a-zA-Z]", "", tissueP$SampleID)
# Summarize SampleID and SiteID by average N tissue content
tissueNss<-ddply(tissueN, .(SampleID), summarize, Nitrogen.Tissue=mean(Nitrogen.Tissue, na.rm=TRUE))
# Summarize SampleID and SiteID by average P tissue content
tissuePss<-ddply(tissueP, .(SampleID, SiteID), summarize, Phosphorus.Tissue=mean(Phosphorus.Tissue, na.rm=TRUE))
# Merge N and P data
tissueNP<-merge(tissueNss, tissuePss, by="SampleID")
# Calculate ratio
tissueNP$molar_ratio_tissue <- (tissueNP$Nitrogen.Tissue/14.01*1000) / (tissueNP$Phosphorus.Tissue/30.97*1000)

# ---- Import atmospheric deposition data ----
depsite<-readRDS("depsites.rds")
# Calculate ratio
depsite$molar_ratio_Deposition <- (depsite$Nitrogen.Deposition/14.01*1000) / (depsite$Phosphorus.Deposition/30.97*1000)

# ---- Process plant fluid nutrient data from the survey ----
# Load plant fluid nutrient data
fluid <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&P_Survey", skip=6))
# Convert data to numeric
fluid[,-c(1,2)]<-apply(fluid[,-c(1,2)], 2, as.numeric)
# Fill NA TP data with Phosphate data
fluid$Total.Phosphorous[is.na(fluid$Total.Phosphorous)]<-fluid$Phosphate.P[is.na(fluid$Total.Phosphorous)]
# Rename fields
colnames(fluid)[c(6,7)]<-c("Nitrogen.Fluid", "Phosphorus.Fluid")
# Create SampleID
fluid$SampleID<-paste(fluid$SiteID, fluid$PlantID, sep="")
# Calculate ratio
fluid$molar_ratio_fluid <- (fluid$Nitrogen.Fluid/14.01*1000) / (fluid$Phosphorus.Fluid/30.97*1000)

# ---- Begin data merge ----
# merge Tissue and deposition data
tissueNPj<-merge(tissueNP, depsite[,c(1,4,5,20)], by="SiteID")
# merge Tissue, deposition data to fluid data
tissueNPj<-merge(tissueNPj, fluid[,c(6:9)], by="SampleID")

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
# Calculate ratio
microdata$molar_ratio_micro <- (microdata$Nitrogen.Micro/14.01*1000) / (microdata$Phosphorus.Micro/30.97*1000)

# ---- Continue data merge ----
# Merge Tissue, deposition, fluid data to microbial data
tissueNPj<-merge(tissueNPj, microdata[,c(6,3,4,7)], by="SampleID", all.x=TRUE)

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
detridata$molar_ratio_detr <- (detridata$Nitrogen.Detritus/14.01*1000) / (detridata$Phosphorus.Detritus/30.97*1000)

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
# Calculate ratio
invertdata$molar_ratio_Wsmithii <- (invertdata$WsmithiiN/14.01*1000) / (invertdata$WsmithiiP/30.97*1000)
invertdata$molar_ratio_Mknabi <- (invertdata$MknabiN/14.01*1000) / (invertdata$MknabiP/30.97*1000)

# ---- Continue data merge ----
# Merge Tissue, deposition, fluid, microbial, detrital data to invertdata
tissueNPj<-merge(tissueNPj, invertdata, by="SampleID", all.x=TRUE)
tissueNPj_1<-tissueNPj

# ---- Process ratio data ----
# keep molar data
tissueNPj<-tissueNPj[,which(colnames(tissueNPj) %like% 'molar')]
# Rescale to 0->1 for modelling processes
tissueNPj<-data.frame(apply(tissueNPj, 2, rescale, c(0, 1)))

# ---- Fit a structural equation model for Nitrogen, survey ----
# user specified model
reg.mod1<-'
  #  decleare regressions
      molar_ratio_tissue ~ molar_ratio_fluid
      molar_ratio_micro ~ molar_ratio_fluid
      molar_ratio_tissue ~ molar_ratio_Deposition
      molar_ratio_fluid ~ molar_ratio_Deposition
      molar_ratio_fluid ~ molar_ratio_detr
      molar_ratio_micro ~ molar_ratio_detr
      molar_ratio_Wsmithii ~ molar_ratio_micro
      molar_ratio_Mknabi ~ molar_ratio_detr'
#Fit model
reg.fit11 <-sem(reg.mod1, data = tissueNPj, missing='ML', estimator = 'MLR')
# Summarize results
reg.fit1 <- summary(reg.fit11, standardized =T, rsq=T)
# Extract model results
NPsurv<-reg.fit1$pe
# Extract effects
NPsurv<-NPsurv[which(NPsurv$op == "~" & NPsurv$exo == 0),]
# Add an identifier
NPsurv$set<-"NPsurv"

# ---- Package stoichiometry model results, N:P survey----
saveRDS(NPsurv, "NPsurv.rds")
  

