# FDA Regulatory Delay and Clean Food Innovation

## Overview

This project studies whether FDA regulatory delay causally affects the commercialization outcomes of clean food technology firms. I construct a novel dataset linking the FDA's GRAS (Generally Recognized As Safe) Notification Inventory to firm-level outcomes, and use an instrumental variables strategy — exploiting variation in FDA reviewer queue length at the time of submission — to identify the causal effect of review duration on startup survival and scaling.

## Research Question

Does exogenous variation in FDA review duration affect the subsequent survival and commercial outcomes of food technology firms?

## Identification Strategy

Naive regressions of startup outcomes on review duration are biased: weaker submissions take longer *and* predict worse outcomes. I instrument for review duration using the **FDA reviewer queue length at the time of submission** — the number of other GRAS notifications pending when a firm submits. Queue length is plausibly exogenous to individual submission quality (it depends on other firms' timing decisions) but mechanically increases review duration because FDA has finite reviewer capacity.

## Repository Structure

```
├── README.md
├── code/
│   ├── 01_download_clean_gras.R      # Download and clean FDA GRAS inventory
│   ├── 02_construct_queue.R           # Construct queue length instrument
│   ├── 03_merge_firm_data.R           # Link GRAS notifications to firm outcomes
│   ├── 04_analysis.R                  # First stage, OLS, 2SLS estimation
│   └── utils/
│       └── fuzzy_match.R              # Custom fuzzy matching functions
├── data/
│   └── README.md                      # Data sources and access instructions
└── output/
    └── README.md                      # Placeholder for tables and figures
```

## Data Sources

- **FDA GRAS Notification Inventory**: Public, downloadable in Excel format from [FDA CFSAN](https://www.cfsanappsexternal.fda.gov/scripts/fdcc/?set=GRASNotices). Contains 1,100+ notifications since 1998 with submission dates, response dates, notifier names, and outcomes.
- **Crunchbase**: Firm-level funding, survival, and partnership data (accessed via UChicago institutional subscription).
- **USPTO PatentsView**: Patent filings by firm (public, free download) — used for robustness checks.

## Methods

- Instrumental variables (2SLS) with queue length as instrument for review duration
- Covariate balance tests across high/low queue submissions
- Event study around GRAS approval dates
- Kaplan-Meier survival analysis (descriptive)

## Software

- R (primary)
- Packages: `tidyverse`, `fixest`, `ivreg`, `survival`, `stringdist`, `readxl`

## Author

Leyla Kandemir — University of Chicago, Department of Economics  
leylakandemir@uchicago.edu

## Status

Work in progress — part of a course project for BUS 41207 (Causal Inference for Business Applications) and a broader research agenda on sustainability innovation and regulatory barriers.
