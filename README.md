# Replication Materials: The Effect of Angler Education Materials on the Practice of Selective Harvest: Evidence from a Survey Experiment

## Overview

This repository contains the data and code necessary to reproduce the analyses reported in:

Monroe, N. W., Spriggs, J. F., Allen, M. S., and Sass, G. G. *The Effect of Angler Education Materials on the Practice of Selective Harvest: Evidence from a Survey Experiment.*

The replication materials include data preparation procedures, statistical analyses, analysis, figures, and ANOVA and regression models reported in the manuscript.

---
## Repository Structure
.
├── README.md
├── data/
│   └── Angling_Survey_deidentified.csv
├── code/
│   └── angler_replication_annotated.R

```

## Data Availability

The original survey data contained respondent information and therefore cannot be publicly distributed in its raw form.
A deidentified dataset sufficient to reproduce all analyses reported in the manuscript is included in this repository.
No personally identifying information is required to reproduce the results.
---

## Software Requirements

All analyses were conducted in R.

Required packages:

```r
library(ggplot2)
library(ggpubr)
library(dplyr)
library(plyr)
```

The replication script will identify any additional package requirements.

---

## Replication Instructions

1. Download or clone the .csv data.
2. Open R or RStudio.
3. Set the working directory to the repository root.
4. Run "Main_Replication_File.R"
---

## Analytical Workflow

The replication script performs the following steps:

### 1. Data Preparation

- Imports deidentified survey data
- Restricts the sample to completed responses
- Recodes experimental treatment conditions
- Recodes outcome variables
- Constructs treatment indicators used in analysis

### 2. Regression Analysis

Ordinary least squares (OLS) models are estimated for each outcome variable.

### 3. ANOVA Analysis

One-way ANOVA models are estimated for each outcome variable.

### 4. Figure Production

The script reproduces all manuscript figures.
---

## Outcome Variables

The primary outcomes measure respondents' intended behavior when catching fish under different scenarios:

1. Favorite fishery, small fish
2. Favorite fishery, big fish
3. Fishery known for small fish, small fish
4. Fishery known for small fish, big fish

Responses are coded on a five-point scale ranging from definite release to definite harvest.

---

## Notes

All analyses reported in the manuscript can be reproduced directly from the supplied data and code without modification.

Results may vary slightly across R versions or package updates due to differences in numerical precision.

---
