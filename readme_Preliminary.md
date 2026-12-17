# European and American foulbrood in honey bee colonies: do the conclusions depend on the statistical technique?

Group project in R and statistics. **Preliminary results (first delivery).**

## What is this project?

Foulbrood is a bacterial disease of the brood of honey bees. We use the data of the **European foulbrood (EFB)** study of Gregoris et al. (2026), 219 colonies in six yards followed at three time points, and we ask a methodological question:

> If the same data are analysed with a basic parametric test, a basic non-parametric test, the advanced analysis of the EFB article and the advanced analysis model of the **American foulbrood (AFB)** article (Stephan et al. 2020), do the estimates, the p-values and the biological conclusions change, and why?

We do **not** analyse the AFB data. From the AFB article we take only its analysis model (Bayesian multilevel models with model averaging), to apply it to the EFB data.

## Status

| Part | Content | Status |
|---|---|---|
| **Part 1** | The analyses of the EFB article rebuilt from the raw data, one block per member: A data cleaning and *Varroa*; B EFB over time and between yards; C protein patties; D field symptoms against ddPCR and reliability of the models | **Finished** (reported in `Preliminary-results.qmd`) |
| **Part 2** | The same questions with the four families of technique, and the AFB model applied to the EFB data | **In progress** (plan and next steps are in the report, Sections 5.8 and 8.2) |

## Team

| Member | GitHub user | Part 1 (finished) | Part 2 (in progress) |
|---|---|---|---|
| Hari Valentino | valentino-hari | Part D: field symptoms against ddPCR, reliability of the models | Part B: patties and field-versus-laboratory questions; introduction; methods table |
| Le Thu Thao  | lthaohp | Part C: protein patties | Part A: *Varroa*, EFB over time and between yards; main comparison table; assembly of the report |
| Naima Kaloun | NaimaKaloun | Part B: EFB over time and between yards | Part C: AFB model applied to bacterial load and symptoms; Bayesian software |
| Manshi Negi | mansinegi21 | Part A: data cleaning and *Varroa* | Part D: AFB model applied to adult bees and brood; discussion |

## Content of this folder

```
Foulbrood_project/
├── Foulbrood_project.Rproj          RStudio project (open this file first)
├── readme.md                        this file
├── Preliminary-results.qmd          the report (Quarto): this is the file to render
└── data/
    ├── raw/
    │   └── Supplementary_Data_1.xlsx    original data of the EFB article (never modified)
    └── clean/                           created by the report: efb.rds and varroa.rds (clean copies)
```

Rendering the report creates `Preliminary-results.html`, a single file that contains all text, tables and figures (the code can be opened with the "Show code" buttons).

## How to reproduce the report

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/). Recent versions of RStudio already include Quarto; otherwise install [Quarto](https://quarto.org/docs/get-started/).
2. Unzip the project (or clone the repository) and **keep the folder structure shown above**.
3. Double-click `Foulbrood_project.Rproj`. RStudio opens with the project folder as working directory.
4. Check that the file `data/raw/Supplementary_Data_1.xlsx` exists.
5. Open `Preliminary-results.qmd` and click **Render**. Without RStudio, run in a terminal opened in the project folder: `quarto render Preliminary-results.qmd`.
6. The first time, the report installs the R packages that are missing (internet needed; it can take a few minutes). Later renders usually take less than a minute.

The report reads the raw Excel file, so every table, figure and number in the text is recomputed each time it is rendered.

## Data

* **EFB data (used).** Supplemental Information 1 of Gregoris et al. (2026), an Excel workbook with five sheets: `EFB data TP1-TP3` (one row per colony and time point), `EFB for MB test TP1-TP3` (one row per colony), `Population data TP1-TP2` (adult bees and brood area), `PP data TP3` (patty consumption) and `Varroa data`. The meaning of each column is described in Section 5.1 of the report.
* **AFB data (not used).** The data of Stephan et al. (2020) are in the Zenodo repository (record 3672367); we do not analyse them.

## Software used to test the report

R 4.3.3, Quarto 1.11.9 and the packages `readxl` 1.4.3, `dplyr` 1.1.4, `tidyr` 1.3.1, `ggplot2` 3.4.4, `lme4` 1.1.35.1, `lmerTest` 3.1.3, `DHARMa` 0.5.2 and `knitr` 1.45. The exact versions of the computer that rendered the report are printed in the appendix of the report (`sessionInfo()`).

## If something goes wrong

* **"Excel file of the article not found".** Put `Supplementary_Data_1.xlsx` in the folder `data/raw/` next to `Preliminary-results.qmd` and render again. The error message shows the folder where the report ran and the `.xlsx` files it found.
* **Quarto asks for `rmarkdown` or `knitr`.** Run `install.packages(c("rmarkdown", "knitr"))` in R and render again.
* **A package cannot be installed automatically.** Run `install.packages(c("readxl", "dplyr", "tidyr", "ggplot2", "lme4", "lmerTest", "DHARMa"))` in R and render again.

## References

Gregoris AS, McAfee A, Higo H, Common J, Vinson B, Chapman A, Ibrahim A, Pettis JS, Wolf Veiga P, Castillo C, Foster LJ, Pernal SF, Guarna MM. 2026. European foulbrood disease and protein supplementation in honey bee (*Apis mellifera* L.) colonies pollinating highbush blueberries in British Columbia. *PeerJ* 14:e21338. https://doi.org/10.7717/peerj.21338

Stephan JG, de Miranda JR, Forsgren E. 2020. American foulbrood in a honeybee colony: spore-symptom relationship and feedbacks between disease and colony development. *BMC Ecology* 20:15. https://doi.org/10.1186/s12898-020-00283-w
