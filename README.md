# AI ability as the bridge: a psychometric network analysis of artificial intelligence readiness and evidence-based practice competence in nursing students

R code and de-identified data for the project **"Artificial intelligence and research competences in nursing students, Faculty of Health Sciences, 2026"** (*Inteligencia artificial y competencias investigativas en estudiantes de enfermería, Facultad de Ciencias de la Salud 2026*). Universidad Nacional del Callao (UNAC), Peru. Funded by Faculty Council Resolution No. 319-2026-CF/FCS.

- **Principal investigator:** Ana Lucy Siccha Macassi (ORCID [0000-0002-2911-9772](https://orcid.org/0000-0002-2911-9772))
- **Co-investigators:** Ana Elvira López y Rojas (ORCID [0000-0002-2326-7010](https://orcid.org/0000-0002-2326-7010)); Agustina Pilar Moreno Obregón (ORCID [0000-0002-4737-024X](https://orcid.org/0000-0002-4737-024X))
- **Data analysis:** Fabio Francisco Espichán Jáuregui (ORCID [0000-0001-8684-8114](https://orcid.org/0000-0001-8684-8114))

**DOI:** [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24733841.svg)](https://doi.org/10.5281/zenodo.24733841)

## Study in brief

Cross-sectional study of 233 nursing students (two data-collection waves in 2026). A seven-node Gaussian graphical model links AI readiness (MAIRS-MS: cognition, ability, vision, ethics) with evidence-based practice (EBP) competence (EBP-COQ: attitude, skills, knowledge). The analysis includes EBICglasso estimation on Spearman correlations, expected influence (EI), bridge expected influence (BEI), bootstrap accuracy and stability, four sensitivity analyses and a Network Comparison Test (NCT) between waves. Figures are produced in English and in Spanish (suffix `_es`).

## Structure

```
.
├── ai-ability-bridge-ebp-nursing-network.Rproj          <- open in RStudio (sets the working directory)
├── run_all.R                <- reproduces the whole analysis in order
├── R/
│   ├── 00_packages.R        installs and loads the packages
│   ├── 01_cleaning.R        cleaning and de-identification (needs the raw data, not public)
│   ├── 02_psychometrics.R   descriptives, alpha/omega, CFA (WLSMV), node scores, normality
│   ├── 03_network.R         GGM, EI, BEI, bootstrap (2 x 1000), sensitivity, NCT between waves
│   ├── 04_figures.R         figures F1–F6, PNG (300 dpi) and PDF, English and Spanish
│   └── 05_public_data.R     additional protection of the public data (needs the internal data)
├── data/processed/          de-identified data (input of scripts 02–04)
└── results/
    ├── tables/              T0–T11c (CSV)
    ├── figures/             F1–F6 (PNG and PDF; suffix _es = Spanish)
    ├── network_bootstrap.rds  network and bootstrap objects
    ├── nct_waves.rds        Network Comparison Test (wave 1 vs. wave 2)
    └── sessionInfo.txt      R and package versions
```

## How to reproduce

1. Install R (>= 4.5) and RStudio.
2. Open `ai-ability-bridge-ebp-nursing-network.Rproj`.
3. Run `source("run_all.R")`. Missing packages are installed automatically.

The bootstrap uses 1 core and seed 2026, so the results are reproducible. To edit only the figures, modify and run `R/04_figures.R`; it reads `results/network_bootstrap.rds` and does not repeat the bootstrap. To recompute the bootstrap and the NCT, delete the `.rds` files in `results/` (it takes a few minutes).

## Data

| File | Content |
|---|---|
| `analytic_sample.csv` | n = 233. Sequential ID, data-collection wave (`wave`: 1 = 25 Jun–08 Jul 2026; 2 = 10 Nov–02 Dec 2026), sex, academic cycle (I–IV or V–X), methodology course passed, AI use and tools, and raw responses (1–5) to items M01–M22 (MAIRS-MS) and E01–E25 (EBP-COQ). |
| `sensitivity_sample.csv` | n = 274. No response-variability filter; excluded cases are flagged in `straightliner` (47/47 identical responses) and `near_invariant` (>= 43/47 identical). |
| `node_scores*.csv` | Mean scores of the 7 nodes: main version (n = 233), 25-item EBP-COQ, n = 247 (`node_scores_straightlining_only.csv`, only straightlining excluded) and n = 274 (`node_scores_no_filter.csv`, no variability filter). |

Items are numbered as in the administered form. Negatively worded EBP-COQ items: E09, E11, E15, E16, E18, E22 and E24. The questionnaire was administered in Spanish.

**Data protection.** The raw data contain names and national ID numbers and are not distributed (Peruvian Personal Data Protection Law No. 29733). `01_cleaning.R` and `05_public_data.R` are included for transparency only. To reduce the risk of re-identification, the public data do not include age, the academic cycle is grouped into two levels (I–IV and V–X) and the sex option "Prefer not to say" is coded as missing; every wave x sex x cycle combination contains at least 4 people. These changes do not affect the analyses, which use only the 47 items and the wave, so all results are reproduced exactly. The only difference is table T1, which here does not include age (analytic sample: mean 21.8 years, SD 4.1, range 18–44).

## Analytic decisions

- **Exclusions (325 → 233):** 4 records without consent; 6 minors (17 years old), without consent from a legal representative; 41 duplicate submissions from 37 students (first response kept); 27 cases with the same option in all 47 items (within-person SD = 0); 14 near-invariant cases (>= 43 of 47 items with the same option). Invariant patterns are inconsistent because the EBP-COQ includes negatively worded items.
- **EBP-COQ:** the 7 negatively worded items showed a method effect (negative loadings after recoding; CFA of the 25-item model CFI = 0.66). Nodes are computed with the 18 positively worded items (CFI = 0.95); the 25-item version is kept as a sensitivity analysis.
- **Correlations:** none of the 7 node scores was normally distributed (Shapiro–Wilk p < 0.001 in 6 of 7, p = 0.0003 in the seventh; negative skewness; table T5b), so the network was estimated on Spearman correlations.
- **Network:** EBICglasso with gamma = 0.5; communities AI (COG, ABI, VIS, ETH) and EBP (ATT, SKI, KNO).
- **Stability:** correlation stability coefficient (CS) from case-dropping bootstrap; minimum 0.25, ideal 0.50 (Epskamp et al., 2018).
- **Waves:** 86 cases from wave 1 and 139 from wave 2. Network invariance between waves was tested with the NCT (1000 permutations; Holm-adjusted p).

| Node | Dimension | Spanish label (report) |
|---|---|---|
| COG | Cognition (AI) | COG |
| ABI | Ability (AI) | HAI |
| VIS | Vision (AI) | VIS |
| ETH | Ethics (AI) | ETI |
| ATT | EBP attitude | ACT |
| SKI | EBP skills | HPB |
| KNO | EBP knowledge | CON |

## Methodological reference

Zhu Y, Wen F, Wu J, Huang P, Zhang Y. Identifying highly correlated determinants influencing student nurses' behavioral intention of using generative artificial intelligence (Generative AI): a network analysis. *Nurse Educ Today*. 2025;154:106855. doi:10.1016/j.nedt.2025.106855

## License and citation

- **Code** (`R/`, `run_all.R`): MIT License (`LICENSE`).
- **Data, tables and figures** (`data/`, `results/`): Creative Commons Attribution 4.0 International (CC BY 4.0; `LICENSE-DATA.md`).

**Suggested citation:** Espichán Jáuregui FF, Siccha Macassi AL, López y Rojas AE, Moreno Obregón AP. AI ability as the bridge: a psychometric network analysis of artificial intelligence readiness and evidence-based practice competence in nursing students (code and data) [dataset and software]. Version 1.0. Zenodo; 2026. doi:10.5281/zenodo.24733841
