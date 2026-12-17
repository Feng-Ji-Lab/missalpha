Assumption-Free Bounds for Cronbach's Alpha Under Arbitrary Missingness

Replication materials

The simulation output supplied here is the original record used for the article.
Keep it in its own directory. Run each analysis in a new, writable directory
because the simulation writes a CSV with the same name as the supplied record.

Simulation

The file simulation_expanded_replications.csv contains one row per replication.
The six design factors are target reliability (alpha_true), missing proportion
(p_miss), number of respondents (N), number of items (K), number of response
categories (L) and missingness mechanism (mechanism). Each condition has 10
replications (rep). The remaining columns give the number of missing responses,
complete-data alpha, the smallest alpha returned by the multistart search, the
optimizer return code for that solution and the random seed. There are 9,600 rows.

Run the following from the directory containing the files in a Unix shell.

mkdir simulation_run
cd simulation_run
Rscript --vanilla ../extended_simulation_manski_alpha.R
cd ..

The script uses base R and the parallel package included with R. Each search uses
three fixed starts and 30 random starts. The script writes replication results,
condition means and summaries by design factor. Use R 4.4.2 to reproduce the
original quantile convention. R versions and numerical libraries can affect
optimization results. The lower_bound column records a numerical estimate.
Convergence code 0 indicates normal termination. Code 52 indicates an L-BFGS-B
error. Treat those retained values as search candidates. Even a successful local
search does not establish a global minimum.

Empirical illustration

Run the following in a separate directory with the R packages psych and mice
installed. The analysis was checked using R 4.4.2, psych 2.4.6.26 and mice 3.17.0.

mkdir bfi_run
cd bfi_run
Rscript --vanilla ../bfi_neuroticism_analysis.R
cd ..

This script reads N1 through N5 from psych::bfi. Each item ranges from 1 to 6.
The script writes bfi_neuroticism_alpha_comparison.csv and prints the missingness
counts, variation across 20 imputations and diagnostic range. It verifies both
continuous endpoints by recomputing alpha from the completed item matrices.
The public bfi data can be loaded from psych and are not redistributed here.
