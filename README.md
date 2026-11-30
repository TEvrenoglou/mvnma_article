## Identifying compromise solutions across multiple treatment benefit-harm profiles in multivariate network meta-analysis

Theodoros Evrenoglou, Anna Chaimani, Gerta Rücker, Guido Schwarzer

Not submitted.

## Subdirectory *antidepressants*

- R scripts for antidepressants network meta-analysis

- main R script *analysis.R* - must be executed in main directory *mvnma_article*

- R script *combine_plots.R* to combine figures - must be executed in main directory *mvnma_article*


## Subdirectory *toy_example*

- R scripts for toy_example analysis

- main R script *analysis.R* - must be executed in main directory *mvnma_article*

- R script *combine_plots.R* to combine figures - must be executed in main directory *mvnma_article*


## Subdirectory *psoriasis_supplement*

- R script and data set to calculate the area under the spie chart [(Daly et al., 2020)](https://pubmed.ncbi.nlm.nih.gov/33115431/)

## Subdirectory *funcs*

- auxiliary R scripts


## Subdirectory *figures*

- contains Figures 1-4 after running the R scripts *combine_plots.R*

## Subdirectory *simulation*

- R script to perform the simulations study both in terms of data generation as well as in terms of model fitting. Simulation can be executed using the *master.R* file.
- File *sim_helpers.R* contain helpers functions used in the simulation.
- Folder *results_ready* contains all simulation results stored in an .rds file 
named *all_results_v2.rds*