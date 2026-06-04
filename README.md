# Pertussis Vaccine and Macrolide Resistance Model

This repository contains a public, reproducible analysis codebase for an
age-structured deterministic pertussis transmission model with SIRWS
immune-boosting dynamics. The model evaluates how vaccine transmission-blocking
effects, routine immunization delivery, infant-protection strategies, and
macrolide resistance interact over a 2025-2050 analysis horizon.

This public repository intentionally excludes private writing materials,
private notes, reference PDFs, and large generated simulation outputs.

## Analyses

1. Country-profile heterogeneity, calibration context, and baseline burden
2. Vaccine mechanism scenarios
3. Macrolide resistance scenarios and resistance-management stress tests
4. Infant-prevention strategy comparisons
5. Selected-parameter uncertainty and rank-acceptability diagnostics
6. Global and structural sensitivity analyses
7. Reporting-rate sensitivity analyses

## Quick Start

Create the recommended conda environment:

```bash
conda create -y -n pertussis_model -c conda-forge python=3.12 numpy pandas scipy pyyaml tqdm joblib numba pyarrow pytest
conda activate pertussis_model
```

Install R dependencies:

```bash
Rscript install_R_packages.R
```

Run the core public workflow:

```bash
make all
```

Limit parallelism when needed:

```bash
make all N_JOBS=8
```

Run only the Python model pipeline:

```bash
python -m src_python.data.build_who_inputs
python -m src_python.data.build_country_inputs
python -m src_python.calibration.run_all --n-jobs 8
python -m src_python.simulation.run_all --n-jobs 8
```

Run validation and tests:

```bash
python -m src_python.utils.validation
pytest
```

## Make Targets

```bash
make data                 # Process raw data into model inputs
make calibrate            # Run country-level calibration
make simulate             # Run core scenario simulations
make bayesian             # Run beta-grid uncertainty analysis
make hindcast             # Run resistance hindcast validation
make extended-diagnostics # Run additional diagnostics and model summary tables
make figures              # Generate main R figures
make validate             # Validate generated outputs
make test                 # Run pytest suite
make clean-stamps         # Force pipeline stages to re-run
```

## Repository Layout

```text
config/                  Model settings and country profiles
data/                    Public raw extracts and processed model inputs
src_python/model/        Deterministic ODE model implementation
src_python/simulation/   Scenario runners and summary generation
src_python/calibration/  Country-level calibration helpers
src_python/data/         Data preparation scripts
src_python/utils/        I/O, metadata, and validation helpers
scripts_R/               Figure-rendering scripts
tests/                   Unit and workflow tests
outputs/                 Generated locally; not committed by default
```

## Notes On Outputs

Large generated outputs are not included in the public repository. Running the
pipeline creates local files under `outputs/`, including simulations, summaries,
figures, calibration artifacts, metadata, and model summary tables.

Scenario runners automatically prefer accepted calibration outputs in
`outputs/calibrations/` when they exist. Without local calibration artifacts,
some outputs should be interpreted as exploratory scenario analyses under the
configured assumptions.

## Data

The included raw and processed inputs are derived from public surveillance,
vaccine schedule, population, and contact-matrix sources. Before redistribution
or archival deposition, review the license and attribution requirements for each
external source.
