# Experiment and natural variation in N & P inputs elucidates complexity in freshwater ecosystems

This project processes raw data collected during the study and runs several structural equation models and the compiles the results into tables used for publication. 

## Repository structure and recomended run order

| File | Description |
|------|--------------|
| `stoichiometry_experiment.` | Stoichiometric Structural Equation Models, experiment |
| `stoichiometry_survey.R` | Stoichiometric Structural Equation Models, survey |
| `stoichiometry_experiment_np.R` | Stoichiometric Structural Equation Models, N:P experiment |
| `stoichiometry_survey_np.R` | Stoichiometric Structural Equation Models, N:P survey |
| `biomass_experiment.R` | Biomass Structural Equation Models, experiment |
| `biomass_survey.R` | Biomass Structural Equation Models, survey |
| `structure_survey.R` | Ecosystem structure Structural Equation Models, survey |
| `structure_experiment.R` | Ecosystem structure Structural Equation Models, experiment |
| `compile.R` | Compiles model results from scripts above |
| `algae_fun.R` | Functions to calculate algal biovolume |
| `z_test.R.R` | Z tests to compare slopes between survey and experiment |

## Dependencies

- R version 4.2+
- Required packages: `readxl`, `plyr`, `scales`, `reshape`, `lavaan`, `data.table`