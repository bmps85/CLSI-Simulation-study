# CLSI-Simulation-study

This repository contains the R simulation framework developed for the study
“Performance of the CLSI EP15-A3 Protocol for Precision and Trueness Verification: A Simulation Study.”

The code was developed to evaluate the performance of the CLSI EP15-A3 analytical method verification protocol through Monte Carlo simulations.

## Repository contents

- `Main.R` — Main script coordinating the simulations.
- `Data_generation.R` — Generation of simulated measurements under predefined analytical conditions.
- `EP15_Evaluation_Functions.R` — Evaluation and summarisation of verification outcomes.
- `Scenarios/` — Scripts implementing the simulation scenarios and experimental designs described in the article.
- `Structural_validation.R` — Assessment of whether generated data reproduce their specified parameters.
- `EP15_implementation_Functions.R` — Implementation of calculations and verification procedures derived from CLSI EP15-A3.
- `Others.R` — Additional supporting functions.

## Running the simulations

The code can be executed in R or RStudio.

1. Download or clone the repository.
2. Install the required R packages.
3. Set the working directory to the repository's root directory.
4. Run `Main.R`.

The complete simulation uses 2,000 Monte Carlo repetitions per condition. A reduced number can be specified in `Main.R` for testing purposes, as the full simulations may take several hours.

The scripts must be executed in the specified order to reproduce the reported results. Intermediate files required by subsequent simulations are generated automatically.

## Copyright and distribution restrictions

The file `EP15_implementation_Functions.R` contains computational routines implementing specific calculations and verification procedures derived from the CLSI EP15-A3 guideline.

Permission to make this material publicly available was granted by the Clinical and Laboratory Standards Institute (CLSI) on December 9, 2026, for non-commercial academic purposes or regulatory submissions.

Reprinted with permission from Clinical and Laboratory Standards Institute from: CLSI. User Verification of Precision and Estimation of Bias. 3rd ed. CLSI guideline EP15. Wayne, PA: Clinical and Laboratory Standards Institute; 2014.

These computational routines were developed specifically for academic research and are integrated into the simulation framework. They are not intended to function as a standalone method verification tool or to replace the CLSI guideline.

This repository is an independent research project and is not an official CLSI implementation. The permission granted does not extend to commercial use or confer rights beyond those expressly authorised by CLSI.

## Citation

*[Full reference and DOI of the associated article to be added upon publication.]*
