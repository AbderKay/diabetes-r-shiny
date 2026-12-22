# Dataset

`train_model.R` loads `SynthDiabetes2` from the current `mlbench` package and exports the exact analysis data to `SynthDiabetes2_used.csv`.

`SynthDiabetes2` is a fully synthetic dataset created to mimic the structure and missingness pattern of the historic Pima diabetes dataset. No row corresponds to a real person. This synthetic replacement is used because current mlbench documentation notes that the historic Pima dataset was removed from distribution after concerns about the original data's provenance and consent.

Dataset documentation: https://cran.r-universe.dev/mlbench/doc/manual.html

Expected columns: pregnant, glucose, pressure, triceps, insulin, mass, pedigree, age, diabetes.
\nTo create a CSV copy before model training, run `source("data/01_load_dataset.R")`. This requires mlbench 2.1-11 or later.\n