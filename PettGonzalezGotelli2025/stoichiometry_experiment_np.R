###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: stoichiometry_experiment_np.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Stoichiometric Structural Equation Models, N:P experiment
###############################################################################

# ---- Load libraries ----
library(readxl)
library(plyr)
library(scales)
library(reshape)
library(lavaan)
library(data.table)

# ---- Process plant tissue nutrient data ----
# Load plant tissue N data from the experiment
tissueN<-data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueN_MB_END", skip=5))
# Rename fields
colnames(tissueN)[1:2]<-c("PlantID", "Nitrogen.Tissue")
# Load plant tissue P data from the experiment
tissuePo <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_MB_END", skip=6))[1:35,]
# Drop un-necessary fields
tissuePo<-tissuePo[,-3]
tissuePo$Phosphorus.Tissue<-as.numeric(tissuePo$Phosphorus.p)
# Load plant tissue P data from the experiment
tissueP <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_MB_END", skip=42))
#Caclulate tissue P content
tissueP$Phosphorus.Tissue <- ((tissueP$mg.l * (1/1000) * (40)) / (tissueP$mass*1000))*100
# Edit PlantID name
tissueP$PlantID<-gsub("MB", "", tissueP$...1)
tissueP$PlantID<-unlist(lapply(strsplit(tissueP$PlantID, " "), function(x) x[[1]]))
# Compile P Tissue data
tissueP<-rbind(tissueP[,c(4,5)], tissuePo[,-2])
# Summarize SampleID and SiteID by average N tissue content
tissueNss<-ddply(tissueN, .(PlantID), summarize, Nitrogen.Tissue=mean(Nitrogen.Tissue, na.rm=TRUE))
# Summarize SampleID and SiteID by average P tissue content
tissuePss<-ddply(tissueP, .(PlantID), summarize, Phosphorus.Tissue=mean(Phosphorus.Tissue, na.rm=TRUE))
# Merge N and P data
tissueNP<-merge(tissueNss, tissuePss, by="PlantID")
# Calculate ratio
tissueNP$molar_ratio_tissue <- log((tissueNP$Nitrogen.Tissue/14.01*1000) / (tissueNP$Phosphorus.Tissue/30.97*1000))

# ---- Process plant fluid nutrient data from the survey ----
# Load plant fluid nutrient data
fluid <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
# Cast data to wide format
fluid<-cast(fluid, PlantID~CharacteristicID, value="Result")
# Rename fields
colnames(fluid)[c(3,4,10,11)]<-c("Nitrogen.Fluid", "Phosphorus.Fluid", "Nitrogen.Deposition", "Phosphorus.Deposition")
# Calculate ratios and transform data
fluid$molar_ratio_fluid <- log((fluid$Nitrogen.Fluid/14.01*1000) / (fluid$Phosphorus.Fluid/30.97*1000))
fluid$molar_ratio_Deposition <- log((fluid$Nitrogen.Deposition/14.01*1000) / (fluid$Phosphorus.Deposition/30.97*1000))
fluid$molar_ratio_Deposition[is.na(fluid$molar_ratio_Deposition)]<-NA
# Set 0s to minimum for log transform
fluid[which(fluid$Phosphorus.Deposition == 0),]$molar_ratio_Deposition <- log((min(fluid$Nitrogen.Deposition[!fluid$Nitrogen.Deposition==0])/14.01*1000) / (min(fluid$Phosphorus.Deposition[!fluid$Phosphorus.Deposition==0])/30.97*1000))
# Merge Tissue and fluid data
tissueNPj<-merge(tissueNP, fluid, by="PlantID")

# ---- Process microbe nutrient data ----
# Load microbial Nitrogen data
microbenLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeN_MB_END", skip=7))
# Create unique identifier
microbenLat$PitcherSampleID<-paste(microbenLat$PlantID, microbenLat$PitcherID, sep="")
# Create replicate identifier
microbenLat$Var2<- as.character(unlist(lapply(table(microbenLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Load microbial Phosphorus data
microbePLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeP_MB_END", skip=6))
# Convert mg/l data to percent Phosphorus
microbePLat$Posphorus.p <- ((microbePLat$Pmg.l) / (((microbePLat$Weight.of.Sample..g.*1000)/40)*1000))*100
# Create unique identifier
microbePLat$PitcherSampleID<-paste(microbePLat$PlantID, microbePLat$PitcherID, sep="")
# Create replicate identifier
microbePLat$Var2<- as.character(unlist(lapply(table(microbePLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Calculate the average microbe Phosphorus for each plant
microbePLats <- ddply(microbePLat, .(PlantID), summarize, Posphorus.p=mean(Posphorus.p, na.rm=TRUE))
# Calculate the average microbe Nitrogen for each plant
microbenLats <- ddply(microbenLat, .(PlantID), summarize, FinalNitrogen.p=mean(FinalNitrogen.p, na.rm=TRUE))
# Merge microbial N and P data
microdata<-merge(microbenLats, microbePLats, by=c("PlantID"), all=TRUE) 
# Rename fields
colnames(microdata)[c(1:3)]<-c("PlantID", "Nitrogen.Micro", "Phosphorus.Micro")
#Calculate ratio
microdata$molar_ratio_micro <- log((microdata$Nitrogen.Micro/14.01*1000) / (microdata$Phosphorus.Micro/30.97*1000))
tissueNPj<-merge(tissueNPj, microdata, by="PlantID", all.x=TRUE)

# ---- Process detritus nutrient data ----
# Load detrital nitrogen data
detritus <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusN_MB_END", skip=5))
# Rename field
colnames(detritus)[2]<-"Nitrogen.Detritus"
# Load detrital Phosphorus data
detrituspLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusP_MB_END", skip=5))
# Convert mg/l data to percent Phosphorus
detrituspLat$Phosphorus.Detritus <- ((detrituspLat$P...mg.L.) / ((detrituspLat$Weight.mg..40ml/40)*1000))*100
# Merge detrital N and P data
detridata<-merge(detritus, detrituspLat, by=c("PlantID"), all=TRUE)
# Keep necessary fields
detridata<-detridata[,c("PlantID", "Nitrogen.Detritus", "Phosphorus.Detritus")]
# Calculate ratio
detridata$molar_ratio_detr <- log((detridata$Nitrogen.Detritus/14.01*1000) / (detridata$Phosphorus.Detritus/30.97*1000))
#Merge data
tissueNPj<-merge(tissueNPj, detridata, by="PlantID", all.x=TRUE)

# ---- Process invertebrate nutrient data ----
# Load invertebrate nitrogen data
invertnLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertN_MB_END", skip=6))
# Convert data to wide format
invertnLatc<-cast(invertnLat, PlantID~InvertType, value='Nitrogen.p', fun=mean)
# convert NaN to NA
invertnLatc[is.na(invertnLatc)]<-NA
# rename fields
colnames(invertnLatc)[c(1:3)]<-c("PlantID",  "MknabiN", "WsmithiiN")
# Load invertebrate phosphorus data
invertpLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "InvertP_MB_END", skip=6))
# Convert mg/l data to percent Phosphorus
invertpLat$Posphorus.p <- ((invertpLat$P.mg.l.) / (((invertpLat$Weight.g.*1000)/40)*1000))*100
# Convert data to wide format
invertpLatc<-cast(invertpLat, PlantID~InvertType, value='Posphorus.p', fun=mean)
# convert NaN to NA
invertpLatc[is.na(invertpLatc)]<-NA
# rename fields
colnames(invertpLatc)[c(1:3)]<-c("PlantID", "MknabiP", "WsmithiiP")
# Merge Invertebrate N and P data
invertdata<-merge(invertnLatc, invertpLatc, by=c("PlantID"), all=TRUE)
# Calculate ratio
invertdata$molar_ratio_Wsmithii <- log((invertdata$WsmithiiN/14.01*1000) / (invertdata$WsmithiiP/30.97*1000))
invertdata$molar_ratio_Mknabi <- log((invertdata$MknabiN/14.01*1000) / (invertdata$MknabiP/30.97*1000))
tissueNPj<-merge(tissueNPj, invertdata, by="PlantID", all.x=TRUE)

# ---- Process ratio data ----
# keep molar data
tissueNPj<-tissueNPj[,which(colnames(tissueNPj) %like% 'molar')]
# Remove outliers
tissueNPj[c(29),]$molar_ratio_fluid<-NA
tissueNPj[c(9),]$molar_ratio_micro<-NA
# Rescale data for modelign processes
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
#set NaNs to NA
tissueNPj[is.na(tissueNPj)]<-NA
#Fit model
reg.fit1 <-sem(reg.mod1, data = tissueNPj, missing='ML', estimator = 'MLR', se='robust.mlr')
# summary model 
NPbog<-summary(reg.fit1, rsq =T, standardized=T)
# Extract model results
NPbog<-NPbog$pe
# Extract effects
NPbog<-NPbog[which(NPbog$op == "~" & NPbog$exo == 0),]
# Add an identifier
NPbog$set<-"NPbog"

# ---- Package stoichiometry model results, N:P experiment ----
saveRDS(NPbog, "NPbog.rds")



