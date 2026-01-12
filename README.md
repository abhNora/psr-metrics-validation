# Paper repository: 'Propensity score resemblance metrics for synthetic tabular data: calibration, power, and split-sample evaluation'  

This repository contains the code, cached simulation outputs, and analysis notebooks used in the paper:

> **Propensity score resemblance metrics for synthetic tabular data: calibration, power, and split-sample evaluation**  
> Nora Amama-BenHassun, Daniel Fernández, Jordi Cortés Martínez, Cecilio Angulo

---

## Purpose and scope

**Purpose.** This repository reproduces the simulation and case-study results reported in the manuscript, evaluating three propensity score-based resemblance metrics (pMSE, SPECKS, PO50) under (i) **Type I error** control (null: OD and SD identically distributed) and (ii) **statistical power** under controlled distributional perturbations, including the proposed **split-sample** evaluation.

**How to run.** Run the analysis from the **repository root** (recommended via the RStudio project `psr-metrics-validation.Rproj`).  
- Cached inputs are stored in `03 Workspace/` (`*.RData`) to allow fast reproduction of tables/figures without re-running long simulations.  
- Figures are saved to `06 Figures/`.  
- Main analysis notebooks:
  - `00 Type I error/Type I error analysis.Rmd`
  - `01 Statistical Power/Statistical Power analysis.Rmd`
  - `04 Case study/Case study.Rmd`

---

## Repository structure (high level)

The project is organized as follows:

- **`00 Type I error/`**  
  Simulations and analysis notebook for Type I error calibration under \(H_0\).  
  - `Simulations/` contains scripts to generate simulation outputs  
  - `Type I error analysis.Rmd` produces the reported summaries/figures

- **`01 Statistical Power/`**  
  Simulations and analysis notebook for power under controlled perturbations (mean shift, variance/variability, distributional change, correlation).  
  - `pMSE/Simulations/` and `SPECKS_po50/Simulations/` contain scenario scripts  
  - `Statistical Power analysis.Rmd` produces the reported summaries/figures (and appendix scenarios)

- **`02 Functions/`**  
  Helper functions used across notebooks (summaries, plotting, null densities, etc.).

- **`03 Workspace/`**  
  Cached simulation outputs (`*.RData`) used by the notebooks (recommended path for fast reproduction).

- **`04 Case study/`**  
  Empirical illustration using the Kaggle Body Performance dataset. Includes the case-study notebook and supporting functions.

- **`05 Extra codes/`**  
  Additional exploratory scripts supporting robustness checks and clarifying scenarios.

- **`06 Figures/`**  
  Output directory for generated figures.

- **`renv/`, `renv.lock`**  
  Reproducible R environment (package versions frozen) for consistent results across machines.

> **Workflow overview figure:**  
![Workflow code](https://github.com/user-attachments/assets/896ad6ef-6e61-4b2b-9850-0d0d4f1a956e)

---

## Reproducibility (recommended)

This repository uses `{renv}` to provide an isolated, reproducible package library. 
