###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: compile.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Compiles model results from: stoichiometry_experiment.R (Stoichiometric Structural Equation Models, experiment)
#                                           stoichiometry_survey.R (Stoichiometric Structural Equation Models, survey)
#                                           stoichiometry_survey_np.R (Stoichiometric Structural Equation Models, N:P survey)
#                                           stoichiometry_experiment_np.R (Stoichiometric Structural Equation Models, N:P experiment)
#                                           biomass_survey.R (Biomass Structural Equation Models, survey)    
#                                           biomass_experiment.R (Biomass Structural Equation Models, experiment)
#                                           structure_survey.R (Ecosystem structure Structural Equation Models, survey)
#                                           structure_experiment.R (Ecosystem structure Structural Equation Models, experiment)
#
#              to produces tables for appendix and base information for figures. 
###############################################################################

# ---- Load libraries ----
library(data.table)
library(reshape)

# ---- Compile stoichiometry model results from ----
# Load experiment results
stoich_mb<-readRDS('Datambog.rds')
# Create a field identifying nutrients, default Nitrogen (N)
stoich_mb$set1<-'N'
# Set field to Phosphorus if the data is for Phosphorus (P)
stoich_mb[which(stoich_mb$set %like% 'Pmbbog'),]$set1<-'P'
# Load survey results
stoich_s<-readRDS('DataSurv.rds')
# Create a field identifying nutrients, default Nitrogen (N)
stoich_s$set1<-'N'
# Set field to Phosphorus if the data is for Phosphorus (P)
stoich_s[which(stoich_s$set %like% 'PSurv'),]$set1<-'P'
# Merge the survey and experiment results by modeled components and nutrient
stoich_all<-merge(stoich_s, stoich_mb, by=c('lhs', 'rhs', 'set1'), all=TRUE)
# Subset the table by Nutrients, then drop un-necessary fields.
stoich_alln<-stoich_all[which(stoich_all$set1 == 'N'),-c(3,4,5,10,12,13,14,15,20,22,23)]
stoich_allp<-stoich_all[which(stoich_all$set1 == 'P'),-c(3,4,5,10,12,13,14,15,20,22,23)]
stoich_alln<-stoich_alln[c(7,5,2,6,3,4,8,1),]
stoich_allp<-stoich_allp[c(7,5,2,6,3,4,8,1),]
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
stoich_alln$category<-'Discordant'
# Query for concordant relationships
stoich_alln[which(stoich_alln[,6]>=0.05 & stoich_alln[,11]>=0.05),]$category<-'Concordant'
# Query for concordant-significant relationships
stoich_alln[which(((stoich_alln[,6]<0.05 | stoich_alln[,11]<0.05) & ((stoich_alln[,7] < 0 & stoich_alln[,12] < 0) | (stoich_alln[,7] > 0 & stoich_alln[,12] > 0)))),]$category<-'Concordant significant'
# Write stoichiometry model results for N
write.csv(stoich_n, 'stoich_n_111.csv')
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
stoich_allp$category<-'Discordant'
# Query for concordant relationships
stoich_allp[which(stoich_allp[,6]>=0.05 & stoich_allp[,11]>=0.05),]$category<-'Concordant'
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
stoich_allp[which(((stoich_allp[,6]<0.05 | stoich_allp[,11]<0.05) & ((stoich_allp[,7] < 0 & stoich_allp[,12] < 0) | (stoich_allp[,7] > 0 & stoich_allp[,12] > 0)))),]$category<-'Concordant significant'
# Write stoichiometry model results for P
write.csv(stoich_n, 'stoich_p_111.csv')
# Load experiment/survey NP ratio model results
# stoich_np<-readRDS('DatamNP_1.rds') #<-old
NPsurv<-readRDS('NPsurv.rds')
NPbog<-readRDS('NPbog.rds')
stoich_np<-rbind(NPsurv, NPbog)
# Merge the survey and experiment NP results by modeled components
stoich_np<-merge(stoich_np[1:8,c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], stoich_np[-c(1:8),c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], by=c('lhs', 'rhs'))
# Drop un-necessary fields.
stoich_np<-stoich_np[c(7,4,1,6,2,3,8,5),]
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
stoich_np$category<-'Discordant'
# Query for concordant relationships
stoich_np[which(stoich_np[,6]>=0.05 & stoich_np[,11]>=0.05),]$category<-'Concordant'
# Query for concordant-significant relationships
stoich_np[which(((stoich_np[,6]<0.05 | stoich_np[,11]<0.05) & ((stoich_np[,7] < 0 & stoich_np[,12] < 0) | (stoich_np[,7] > 0 & stoich_np[,12] > 0)))),]$category<-'Concordant significant'
# Write stoichiometry model results for NP
write.csv(stoich_np, 'stoich_np_111.csv')

# ---- Compile biomass model results from ----
# Load survey results
mass_survey<-readRDS('Masssurv_2.rds')
# Load experiment results
mass_molly<-readRDS('MBSurv_1.rds')
# Merge the survey and experiment biomass model results by modeled components
mass_np_1<-merge(mass_survey[,c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], mass_molly[,c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], by=c('lhs', 'rhs'))
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
mass_np_1$category<-'Discordant'
# Query for concordant relationships
mass_np_1[which(mass_np_1[,6]>=0.05 & mass_np_1[,11]>=0.05),]$category<-'Concordant'
# Query for concordant-significant relationships
mass_np_1[which(((mass_np_1[,6]<0.05 | mass_np_1[,11]<0.05) & ((mass_np_1[,7] < 0 & mass_np_1[,12] < 0) | (mass_np_1[,7] > 0 & mass_np_1[,12] > 0)))),]$category<-'Concordant significant'
# Drop un-necessary fields.
mass_np_1<-mass_np_1[c(18,19,20,10,11,21,2,5,8,13,16,1,4,7,12,15,3,6,9,14,17),]
# Write biomass model results
write.csv(mass_np_1, 'mass_np_11.csv')

# ---- Compile ecosystem structure model results from ----
# Load survey results
density_survey<-readRDS('Denssurv_1.rds')
# Load experiment results
density_molly<-readRDS('MBDensSurv_1.rds')
# Merge the survey and experiment biomass model results by modeled components
dens_np_1<-merge(density_survey[,c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], density_molly[,c('lhs', 'rhs', 'est', 'se', 'z', 'pvalue', 'std.all')], by=c('lhs', 'rhs'))
# Create a field for concordant/discordant/concordant-significant categories, default Discordant
dens_np_1$category<-'Discordant'
# Query for concordant relationships
dens_np_1[which(dens_np_1[,6]>=0.05 & dens_np_1[,11]>=0.05),]$category<-'Concordant'
# Query for concordant-significant relationships
dens_np_1[which(((dens_np_1[,6]<0.05 | dens_np_1[,11]<0.05) & ((dens_np_1[,7] < 0 & dens_np_1[,12] < 0) | (dens_np_1[,7] > 0 & dens_np_1[,12] > 0)))),]$category<-'Concordant significant'
# Drop un-necessary fields.
dens_np_1<-dens_np_1[c(18,19,20,10,11,21,2,5,8,13,16,1,4,7,12,15,3,6,9,14,17),]
# Write ecosystem structure model results
write.csv(dens_np_1, 'dens_np_11.csv')
