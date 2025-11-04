###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: stoichiometry_experiment.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Stoichiometric Structural Equation Models, experiment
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
# Calculate the average plant tissue Nitrogen for each plant
tissueNs<-ddply(tissueN, .(PlantID), summarize, Nitrogen.Tissue=mean(Nitrogen.Tissue, na.rm=TRUE))
# Rescale plant tissue nitrogen to 0->1 for modeling purposes.
tissueN$Nitrogen.Tissue<-rescale(tissueN$Nitrogen.Tissue, c(0, 1))
# Load plant tissue P data from the experiment 
tissuePo <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_MB_END", skip=6))[1:35,]
# Drop unecessary field
tissuePo<-tissuePo[,-3]
# Convert field to numeric
tissuePo$Phosphorus.Tissue<-as.numeric(tissuePo$Phosphorus.p)
# Load plant tissue P data from the experiment
tissueP <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "PlantTissueP_MB_END", skip=42))
# Convert mg/l data to percent Phosphorus
tissueP$Phosphorus.Tissue <- ((tissueP$mg.l * (1/1000) * (40)) / (tissueP$mass*1000))*100
# Edit PlantID names
tissueP$PlantID<-gsub("MB", "", tissueP$...1)
tissueP$PlantID<-unlist(lapply(strsplit(tissueP$PlantID, " "), function(x) x[[1]]))
# Compile phosphorus tissue data
tissueP<-rbind(tissueP[,c(4,5)], tissuePo[,-2])
# Rescale plant tissue phosphorus to 0->1 for modeling purposes.
tissueP$Phosphorus.Tissue<-rescale(tissueP$Phosphorus.Tissue, c(0, 1))
# Calculate the average plant tissue Phosphorus for each plant
tissueNss<-ddply(tissueN, .(PlantID), summarize, Nitrogen.Tissue=mean(Nitrogen.Tissue, na.rm=TRUE))
tissuePss<-ddply(tissueP, .(PlantID), summarize, Phosphorus.Tissue=mean(Phosphorus.Tissue, na.rm=TRUE))
# Merge plant tissue N & P data
tissueNP<-merge(tissueNss, tissuePss, by="PlantID", all.x=TRUE)

# ---- Process plant fluid nutrient data ----
# Load plant fluid nutrient data
fluid <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "FluidN&PMB_StartInput_END", skip=7))
# Convert data to wide format
fluid<-cast(fluid, PlantID~CharacteristicID, value="Result")
# Rename data fields
colnames(fluid)[c(3,4,10,11)]<-c("Nitrogen.Fluid", "Phosphorus.Fluid", "Nitrogen.Deposition", "Phosphorus.Deposition")
# Merge plant tissue and fluid nutrient data.
tissueNPj<-merge(tissueNP, fluid, by="PlantID", all.x=TRUE)

# ---- Process microbe nutrient data ----
# Load microbial Nitrogen data
microbenLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeN_MB_END", skip=7))
# Produce unique identifier
microbenLat$PitcherSampleID<-paste(microbenLat$PlantID, microbenLat$PitcherID, sep="")
# Produce new variable names
microbenLat$Var2<- as.character(unlist(lapply(table(microbenLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Load microbial Phosphorus data
microbePLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "MicrobeP_MB_END", skip=6))
# Convert mg/l data to percent Phosphorus
microbePLat$Posphorus.p <- ((microbePLat$Pmg.l) / (((microbePLat$Weight.of.Sample..g.*1000)/40)*1000))*100
# Produce unique identifier
microbePLat$PitcherSampleID<-paste(microbePLat$PlantID, microbePLat$PitcherID, sep="")
#microbePLat<-microbePLat[order(microbePLat$PitcherSampleID),]
# Produce new variable names
microbePLat$Var2<- as.character(unlist(lapply(table(microbePLat$PitcherSampleID), function(x) c("trial1", "trial2", "trial3")[1:x])))
# Calculate the average microbe Phosphorus for each plant
microbePLats <- ddply(microbePLat, .(PlantID), summarize, Posphorus.p=mean(Posphorus.p, na.rm=TRUE))
microbenLats <- ddply(microbenLat, .(PlantID), summarize, FinalNitrogen.p=mean(FinalNitrogen.p, na.rm=TRUE))
# Merge microbial N and P data
microdata<-merge(microbenLats, microbePLats, by=c("PlantID"), all=TRUE) 
# Rename fields
colnames(microdata)[c(1:3)]<-c("PlantID", "Nitrogen.Micro", "Phosphorus.Micro")
# Merge microbial data to tissue and fluid data
tissueNPj<-merge(tissueNPj, microdata, by="PlantID", all.x=TRUE)
# Rescale data 0->1 for modeling purposes
tissueNPj[,-c(1)]<-apply(tissueNPj[,-c(1)], 2, rescale, c(0, 1))

# ---- Process detritus nutrient data ----
# Load detrital Nitrogen data
detritus <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusN_MB_END", skip=5))
colnames(detritus)[2]<-"Nitrogen.Detritus"
# Load detrital Phosphorus data
detrituspLat <- data.frame(read_excel("Pett_FinalData_1.xlsx", sheet = "DetritusP_MB_END", skip=5))
# Convert mg/l data to percent Phosphorus
detrituspLat$Phosphorus.Detritus <- ((detrituspLat$P...mg.L.) / ((detrituspLat$Weight.mg..40ml/40)*1000))*100
# Merge detrital N and P data
detridata<-merge(detritus, detrituspLat, by=c("PlantID"), all=TRUE)
# Keep necessary fields 
detridata<-detridata[,c("PlantID", "Nitrogen.Detritus", "Phosphorus.Detritus")]
# Merge detritus data to tissue, fluid, and microbe data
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
# rescale nutrient data 0->1 for modeling processes
invertdata[,-1]<-apply(invertdata[,-1], 2, rescale, c(0, 1))
# Merge invertebrate data to detritus, tissue, fluid, and microbe data
tissueNPj<-merge(tissueNPj, invertdata[,c(1,3,5, 2, 4)], by="PlantID", all.x=TRUE)

# ---- Fit a structural equation model for Nitrogen, experiment ----
# user specified model
reg.mod1<-'
  #  decleare regressions
      Nitrogen.Tissue ~ Nitrogen.Fluid
      Nitrogen.Micro ~ Nitrogen.Fluid
      Nitrogen.Fluid ~ Nitrogen.Deposition
      Nitrogen.Tissue ~ Nitrogen.Deposition
      Nitrogen.Fluid ~ Nitrogen.Detritus
      Nitrogen.Micro ~ Nitrogen.Detritus
      WsmithiiN ~ Nitrogen.Micro
      MknabiN ~ Nitrogen.Detritus'
# Fit model
reg.fit1 <-sem(reg.mod1, data = tissueNPj[,c(2,5,12,14,16, 18, 20)], missing='ML', estimator = 'MLR')
# Summarize model
reg.fit11<-summary(reg.fit1, standardized =T, rsq =T)
# Extract model results
Nmbbogoords<-reg.fit11$pe
# Extract effects
Nmbbogoords<-Nmbbogoords[which(Nmbbogoords$op == "~" & Nmbbogoords$exo == 0),]
# Add an identifier
Nmbbogoords$set<-"Nmbbog"

# ---- Fit a structural equation model for Phosphorus, experiment ----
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
reg.fit1 <-sem(reg.mod1, data = tissueNPj, missing='ML', estimator = 'MLR')
# Summarize model
Pmmbog<-summary(reg.fit1, standardized =T, rsq =T)
# Extract model results
Pmmbogoords<-Pmmbog$pe
# Extract effects
Pmmbogoords<-Pmmbogoords[which(Pmmbogoords$op == "~" & Pmmbogoords$exo == 0),]
# Add an identifier
Pmmbogoords$set<-"Pmbbog"

# ---- Package stoichiometry model results, experiment ----
Datambog<-rbind(Pmmbogoords, Nmbbogoords)
saveRDS(Datambog, "Datambog.rds")