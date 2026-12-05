# Beyond ICT Access and Use: Design-Based Evidence on Student Achievement in Thailand from PISA 2022

**Author:** Leigh Pearson  
**ORCID:** [0009-0006-4004-7120](https://orcid.org/0009-0006-4004-7120)

## About this repository

This repository accompanies a manuscript examining ICT-related learning conditions and their adjusted associations with mathematics, reading and science achievement in Thailand using PISA 2022. The study connects theory-led, random-forest-informed candidate selection with design-based survey-weighted regression, using all ten plausible values per achievement domain, final student weights and 80 Fay-adjusted replicate weights. The findings concern observational associations rather than causal effects.

## Repository contents


- `01_data_access/`: instructions for accessing the original PISA data and the earlier research archive.
- `02_metadata_public/`: guide to the study-specific predictor and model documentation.
- `03_scripts/`: selected original R scripts for data preparation, RF-informed candidate assessment, model specification, design-based estimation, validation, moderation and figure generation. The folder contains a script-level README and SHA-256 checksums for the original script copies.
- `04_outputs_public/`: `ESM_2.xlsx`, the supplementary statistical tables accompanying the manuscript.
- `05_docs/`: notes on the analytical workflow and limitations of the shared source code.
- `06_paper/`: manuscript title and citation information.

The manuscript and its two supplementary resources document the study-specific measures, model specifications, statistical results and sensitivity investigations.

## Data access and earlier research

The underlying PISA 2022 data are publicly available and anonymised. The Thailand-specific data file (`PISA2022_THA_Datafile.csv`) is available through [PISA Thailand](https://pisathailand.ipst.ac.th/databases/). The international public-use data and official codebook are available through the [OECD PISA 2022 database](https://www.oecd.org/en/data/datasets/pisa-2022-database.html).

The preceding framework-guided random forest investigation provides the historical data-preparation and predictive-screening context. Its research materials are available in the [Paper 1 GitHub repository](https://github.com/justleigh/pisa_thailand_ict_random_forest_paper) and its [version-specific Zenodo archive](https://doi.org/10.5281/zenodo.19949500). These materials document the earlier stage; they do not by themselves supply every input needed to execute the present study's scripts.

## Scope and limitations

This is a curated research code collection intended to support methodological transparency and auditability, not a self-contained executable replication package. The original scripts retain their project-specific paths, dependencies and provenance checks. Some depend on non-distributed analytical datasets, historical RF outputs, proprietary mapping resources and approved upstream analytical records. Execution from a fresh clone has not been verified.

The complete cross-framework variable mapping and classification resource, cleaned student-level data, and unrelated multilevel research materials are not distributed. The combined synthesis and reporting scripts (17–18) and standalone code for certain supplementary investigations are also not included. These restrictions limit independent end-to-end computational reproduction. See `03_scripts/README.md` for further details. The manuscript and supplementary resources provide study-specific methodological documentation and statistical evidence.

Researchers interested in extending the cross-framework approach are welcome to contact the author about potential collaboration. Enquiries concerning access to materials required for evaluation of the published findings will be considered separately from collaboration requests, subject to applicable access and redistribution restrictions.

## Software and licence

The study used R 4.3.2, including survey 4.4-2, mitools 2.4 and mitml 0.4-5. Figure generation uses ggplot2 and macOS Quartz. This is not a complete package dependency lockfile.

Original code distributed in this repository is licensed under the MIT License (see `LICENSE`). This licence does not extend to third-party data, documentation or other materials for which separate rights or terms apply.

## Citation

Pearson, L. (2026). *Beyond ICT Access and Use: Design-Based Evidence on Student Achievement in Thailand from PISA 2022 — Research Code* (Version v1.0.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.24856552

The [archived release v1.0.0](https://doi.org/10.5281/zenodo.24856552) was published on 5 December 2026. Please cite this version-specific DOI when referring to the archived materials. Journal publication details will be added when available.
