Bayesian Analysis of Online Shopping Purchase Probabilities

1.PROJECT OVERVIEW

This project investigates whether returning visitors have a higher probability
of making a purchase than new visitors. We use a Bayesian Beta-Binomial
model to estimate and compare purchase probabilities for the two groups.

Do returning visitors of an online shop have a higher chance of
making a purchase than new visitors? How sure can we be about the difference?

2.DATASET

Source: UCI Machine Learning Repository
Online Shoppers Purchasing Intention Dataset
https://archive.ics.uci.edu/dataset/468/online+shoppers+purchasing+intention+dataset

Input file: online_shoppers_intention.csv
The original dataset contains 12,330 sessions and 18 variables.
A random sample of 4,000 sessions is selected using seed 1.
After excluding the Other visitor category, 3,980 sessions are used
for the Bayesian comparison.

3. SOFTWARE REQUIREMENTS

R (or RStudio with R installed).
The analysis uses base R. No additional packages are required.

4. HOW TO RUN THE ANALYSIS

1. Place Group3_Analysis.R and online_shoppers_intention.csv
   in the same folder.
2. Open Group3_Analysis.R in RStudio.
3. Set the working directory to the folder containing both files.
4. Run the entire script from beginning to end, or enter:

source("Group3_Analysis.R")

All analysis stages are executed in order. Output folders, figures,
and CSV tables are generated automatically.

5. SCRIPT STRUCTURE

Part 2: Data preparation and exploratory data analysis (EDA).
Part 3: Prior specification and Binomial likelihood construction.
Part 4: Posterior analysis, credible intervals and probability comparison.
Part 5: Prior sensitivity analysis and posterior predictive checks.

6. GENERATED OUTPUTS

EDA_Output/       - Exploratory figures (PDF).
Prior_Output/     - Prior and likelihood figures (PDF).
Posterior_Output/ - Posterior summary, comparison and figures (CSV/PNG).
Part5_Output/     - Sensitivity and predictive check results (CSV/PNG).

The following CSV files are also generated in the working directory:
- online_shoppers_prepared.csv
- visitor_conversion_statistics.csv
- revenue_distribution.csv
- visitor_type_distribution.csv
- descriptive_statistics.csv
- model_input.csv

7. REPRODUCIBILITY

Seed 1 is used for random sampling. Seed 207 is used for posterior
simulation in the sensitivity analysis and posterior predictive checks.
The sensitivity analysis uses 100,000 draws for the difference interval.
The posterior predictive check uses 4,000 simulations per group.
Posterior parameters are calculated analytically, and posterior comparison
probabilities are calculated using numerical integration.

**What I learned:** I learned how a Bayesian model shows not only which group is
higher, but also how sure we can be about the difference. Working in a group also
taught me to keep the code simple so that everyone can run it.
