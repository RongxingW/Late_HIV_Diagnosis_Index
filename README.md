# Late HIV Diagnosis Index

This project contains the code to calculate a Primary Health Network (PHN)–level
composite index of late HIV diagnosis in Australia, and to generate the tables
and figures used in the associated paper. The index combines the proportion of
late diagnoses and the (normalised) number of late diagnoses in each PHN into a
single measure, and compares two periods (2015–2019 vs 2020–2024) across space
and across population subgroups.

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21672392.svg)](https://doi.org/10.5281/zenodo.21672392)

## Aims

The aim of the Late HIV Diagnosis Index is to quantify and map geographic
variation in late HIV diagnosis across Australian PHNs, and to assess how that
variation changed between two periods. For the total population and for key
subgroups, the code produces a composite index per PHN, statistical comparisons
of the index between periods, and a set of publication-ready tables and figures.

## Outputs

Running the analysis reproduces the following paper outputs:

- **Table** – demographics of total notifications and late diagnoses, with
  proportion tests comparing 2015–2019 vs 2020–2024.
- **Table** – CD4-stratified late diagnoses.
- **Figure** – split-period composite-index scatter (2015–2019 vs 2020–2024).
- **Figure** – CD4-stratified late-diagnosis stacked bar by PHN, state, and national.
- **Figure** – two-period composite-index maps (Australia + Greater Sydney zoom).
- **Figure** – PHN reference map with a numbered index table.

## Maintainers and developers

1. [Rongxing Weng](https://github.com/RongxingW); ORCiD ID: [0000-0003-1792-2186](https://orcid.org/0000-0003-1792-2186)


Affiliation: The Kirby Institute, UNSW Sydney, NSW, Australia

For any inquiries, please contact Rweng@kirby.unsw.edu.au or flag an issue.
The code will be updated as required to correct issues or to improve or add
features. Please check for updated versions periodically.

## Project structure

The analysis is contained in two RMarkdown scripts. `0_Setupmodel.Rmd` creates
the project folder skeleton, and `1_Spatial_paper.Rmd` runs the full analysis
top to bottom. Reusable functions live in the `code/` folder and are sourced by
the main script. Project-specific inputs and outputs live under `projects/`.

```bash
├── projects/
│   └── late_hiv_diagnosis/     # specific project name
│       ├── data                # model input data (NOT tracked; see Data availability)
│       │   ├── phn.shp         # PHN boundary shapefile (+ .dbf/.shx/.prj)
│       │   └── ...
│       ├── output              # outputs: tables (.csv)
│       └── figures             # outputs: figures (.png)
├── code/
│   ├── Demographics_total_and_late_diagnoses.R  # Table 1 helpers + proportion tests
│   ├── Demographics_CD4_stratification.R        # Table S1 (CD4-stratified late diagnoses)
│   ├── Scatter_plot_composite_index.R           # composite index + split-period scatter
│   ├── Late_diagnoses_CD4_stratification.R      # late/advanced/CD4<50 summary stats
│   ├── Mapping_Composite_Index.R                # two-period composite-index maps
│   └── PHN_lookups.R                            # fixed PHN code/name/state/number lookups
├── 0_Setupmodel.Rmd            # creates the project folder skeleton
├── 1_Spatial_paper.Rmd         # main analysis (run this)
├── LICENSE
└── README.md
```

The `code/` folder contains the functions used by the main RMarkdown script;
each `.R` file begins with a header describing its purpose, inputs, and outputs.
Code, inputs, and outputs for the analysis are stored within the
`projects/late_hiv_diagnosis/` folder.

## Using the code

To use the code, clone or download this repository to a convenient location on
your computer. You will need the following software and associated packages:

1. R, a free statistical program. (Optional) RStudio, a user interface for R.
2. R packages used by the analysis:

   `tidyverse_2.0.0`, `colorspace_2.1-0`, `ggtext_0.1.2`, `scales_1.4.0`, `shadowtext_0.1.5`,
   `patchwork_1.3.1`, `gtable_0.3.6`, `tmap_4.0`, `sf_1.0-20`, `ggrepel_0.9.6`

  

### Steps to run

1. Run `0_Setupmodel.Rmd` to create
   `projects/late_hiv_diagnosis/{data, output, figures}`.
2. Place the cleaned HIV notification CSV and the PHN shapefile in the
   project's `data/` folder.
3. Open `1_Spatial_paper.Rmd`, check the file paths in the `Initialise` and
   `Input` chunks, and run the chunks top to bottom.

## Data availability

The HIV notification data used by this analysis are **not** publicly available
and are **not included** in this repository, due to privacy and ethics
restrictions.

## Publication

The following publication is associated with this project and used the code in
this repository to generate the results and figures.

(...)

## License

Code in this repository is released under the MIT License (see `LICENSE`).

## Disclaimer

The code has been made publicly available for transparency and replication
purposes and in the hope that it will be useful. We take no responsibility for
results generated with the code or their interpretation, but are happy to assist
with its use and application.
