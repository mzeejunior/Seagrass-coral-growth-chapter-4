[README.md](https://github.com/user-attachments/files/37051463/README.md)
# Seagrass-coral-growth-chapter-4# Growth and bleaching of coral fragments in seagrass and bare habitats at Shimoni, Kenya

R code, data and results for an experiment that compared the growth of *Acropora muricata* (previously *A. formosa*) fragments in a seagrass meadow and an adjacent bare area at Shimoni, Kenya.

This work is Chapter 4 of the PhD thesis of Ahmed H. Mohamed (Edinburgh Napier University).

## Design

Three coral trees per habitat with eight fragments per tree (48 fragments). Fragments were measured on 23 December 2021, 10 April 2022, 29 August 2022 and 29 April 2023. Wet weight was measured on the last two dates. There was one site per habitat, so a habitat effect cannot be separated from other differences between the sites.

## Contents

| File | What it does |
|---|---|
| 01_coral_growth.R | Growth, size, wet weight, residuals and number of trees needed |
| 02_water_chemistry.R | Quality control and comparison of pH, dissolved oxygen, temperature and light |
| data/coral_data.csv | Fragment measurements |
| Output/ | Result tables and figures |

Run each script from the main folder, for example `source("01_coral_growth.R")`.

## Coral data

| Column | Meaning | Unit |
|---|---|---|
| 1 Structure | Coral tree: A to C in seagrass, D to F in bare | |
| 2 Position | Position of the fragment on the tree | |
| 3 Species | Coral species | |
| 4 Site | Seagrass or Bare | |
| 5 Date | Date of measurement | day-month-year, e.g. 23-Dec-21 |
| 6 Length | Longest axis of the fragment | cm |
| 7 Width | Mean of two width measurements | cm |
| 8 Wet weight | Weight after shaking off water; 0 or empty = not measured | g |

## Logger data

The logger data are **not included in this version**. They come from the same deployment as Chapter 3, which is under review, and will be added when that paper is accepted. `02_water_chemistry.R` cannot be run until then. The results are in `Output/`.

Code and results for Chapter 3: https://doi.org/10.5281/zenodo.25791626

## Software

R 4.6.1 with tidyverse, lubridate, nlme, lme4, lmerTest, patchwork and writexl.

## Licence

Code: MIT License. Data, tables and figures: CC BY 4.0.

## How to cite

> Mohamed, A. H., Diele, K., Fusi, M., Huxham, M. 2026. Growth and bleaching of coral fragments in seagrass and bare habitats at Shimoni, Kenya: data and R code. Zenodo. DOI to be added

## Contact

Ahmed H. Mohamed, ahmed.mohamed@napier.ac.uk
