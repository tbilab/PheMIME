# Phecode-wide Multi-Institutional Multimorbidity Explorer (PheMIME)

> **New version (December 2026):** PheMIME was rebuilt and is available at https://prod.tbilab.org/PheMIME/. It runs fully in the browser. This repository keeps the code of the version published in 2024 ([doi:10.1093/jamia/ocae182](https://doi.org/10.1093/jamia/ocae182)).
>
> **Corrections:** the online database from April 2024 had three errors. The combined similarity values were calculated with a wrong formula, the p-value cutoff in the consistency plot used a wrong column, and about half of the UK Biobank pairs were missing. They are corrected in the new version and listed under "About" in the app. The code in this repository is not changed.

## Introduction

We present Phecode-wide Multi-Institutional Multimorbidity Explorer (PheMIME) which is an interactive visualization tool of phenome-based disease network. By utilizing summary statistics from association analysis to represent the disease multimorbidity strength, a database was collected and computed from association analysis across three institutions: Vanderbilt University Medical Center, Massachusetts General Brigham, and UK Biobank. By framing the association analysis of disease multimorbidity as a network problem, it allows the analysis and inference of the latent disease phenotypes clustering, which extends the pairwise multimorbidity to the multivariate disease clusters. 


The tool takes an input from the selection of the interested disease phenotype and generates plots interactive with the table that either display the pairwise multimorbidity strength within single system or show the consistency of multimorbidity across systems, which gives users the freedom choosing disease phenotypes based on prior knowledge or doing analysis of adding or removing disease phenotypes according to the discovery by associationSubgraphs. The new version of associationSubgraphs embedded into the tool interactive with plots and tables allows tracking the trajectory of forming disease multimorbidity. Finally, the implementation with a use-case in Schizophrenia is demonstrated.


<img src="https://github.com/tbilab/PheMIME/raw/main/vignettes/overall.png"  width="950" height="600">


## Availability and implementation

PheMIME can be accessed at https://prod.tbilab.org/PheMIME/. 

Tutorial with a use-case example is available at https://prod.tbilab.org/PheMIME_supplementary_materials/. 

The source code is available at https://github.com/tbilab/PheMIME.



