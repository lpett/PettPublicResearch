###############################################################################
# Project: Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems
# File: z_test.R
# Author: Lindsey A. Pett
# Date: 2025-11-02
# Description: Z tests to compare slopes between survey and experiment
###############################################################################

# ---- Load libraries ----
library(readxl)

# ---- Z test to compare slopes between survey and experiment for Density ----
density<-data.frame(read_excel('book1.xlsx', sheet=3, skip=1))
density$z <- (density$std.all...5-density$std.all...8)/((density$se...3)^2+(density$se...6)^2)^.5
density1<-density[which(abs(density$z)>1.96),]
density1$responsive<-''
density1[which((abs(density1$std.all...5) > abs(density1$std.all...8))),]$responsive<-'Survey is more responsive'
density1[which((abs(density1$std.all...5) < abs(density1$std.all...8))),]$responsive<-'Experiment is more responsive'

# ---- Z test to compare slopes between survey and experiment for Biomass ----
biomass<-data.frame(read_excel('book1.xlsx', sheet=2, skip=1))
biomass$z <- (biomass$std.all...5-biomass$std.all...8)/((biomass$se...3)^2+(biomass$se...6)^2)^.5
biomass1<-biomass[which(abs(biomass$z)>1.96),]
biomass1$responsive<-''
biomass1[which((abs(biomass1$std.all...5) > abs(biomass1$std.all...8))),]$responsive<-'Survey is more responsive'
biomass1[which((abs(biomass1$std.all...5) < abs(biomass1$std.all...8))),]$responsive<-'Experiment is more responsive'

# ---- Z test to compare slopes between survey and experiment for Stoichiometry ----
stoich<-data.frame(read_excel('book1.xlsx', sheet=1, skip=1))
stoich$z <- (stoich$std.all...5-stoich$std.all...8)/((stoich$se...3)^2+(stoich$se...6)^2)^.5
stoich1<-stoich[which(abs(stoich$z)>1.96),]
stoich1$responsive<-''
stoich1[which((abs(stoich1$std.all...5) > abs(stoich1$std.all...8))),]$responsive<-'Survey is more responsive'
stoich1[which((abs(stoich1$std.all...5) < abs(stoich1$std.all...8))),]$responsive<-'Experiment is more responsive'
