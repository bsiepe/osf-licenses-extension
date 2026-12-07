[![DOI](https://zenodo.org/badge/1428340275.svg)](https://doi.org/10.5281/zenodo.23729169)

# Licenses of shared OSF materials in psychology

This repository contains code and data for the project: 
> Siepe, B.S., Heck, D.W., Quintana, D. S. *Open research materials need explicit reuse licences*. PsyArXiv Preprint, https://doi.org/10.31234/osf.io/4rjg3_v1

It extends a previous analysis by Quintana:

> Quintana, D. S. *Shared research materials in psychology are widely downloaded but often
> difficult to reuse*. Materials: https://doi.org/10.5281/zenodo.22805418 (v1.1.0)


The method, coding schemes, results and limitations are described in
[`05_supplement.qmd`](05_supplement.qmd). 

If you want to re-run our analyses, see [Reproducibility](#reproducibility).

# Check your own OSF projects

You can check whether your own OSF projects have a license in two ways:

- Public projects: use the app at https://dsquintana.shinyapps.io/osf-license-check/.
- Private projects: use [`check_osf_licenses.R`](check_osf_licenses.R) (needs `httr2`).
  1. Create a token with the `osf.full_read` scope at https://osf.io/settings/tokens.
  2. Run:

     ```r
     source("check_osf_licenses.R")
     Sys.setenv(OSF_PAT = "your token")
     res <- check_osf_licenses(user = "me")
     res[!res$licensed %in% TRUE, c("title", "url", "owners")]
     ```
- The script returns one row per project, component and registration you contribute to, with its
  license and owners (admin contributors, who can set the license). `"No license"` counts as unlicensed.
- To check specific projects instead, pass links or IDs: `check_osf_licenses(c("https://osf.io/abcde/", "fghij"))`.

# Overview

### Scripts

| Script | Description |
| --- | --- |
| `00_get_materials.R` | Downloads Quintana's materials (v1.1.0) from Zenodo into `materials/` |
| `01_collect_osf_licenses.R` | Crawls OSF and GitHub for licenses, LICENSE files, READMEs and descriptions |
| `02_analyse_licenses.R` | Main analysis: license rates and types, journals, documentation, figures |
| `03_sample_manual_check.R` | Draws the sample for the manual check (run once) |
| `04_evaluate_manual_check.R` | Compares the manual check with the crawled licenses |
| `05_supplement.qmd` | Supplement: method, coding schemes, results tables |
| `check_osf_licenses.R` | Checks the licenses of your own OSF projects (see above) |

### `data/`

- `osf_licenses.csv`: one row per paper and linked OSF object, with the object's OSF license (crawl snapshot)
- `osf_components.csv`: one row per node below each object (the object itself at depth 0), with license, storage and GitHub add-on
- `license_mentions.csv`: one row per README or description that mentions a license, with a link to it and our hand coding
- `license_by_paper.csv`: one row per paper, whether and through which source it is licensed
- `manual_check.csv`, `manual_check_strata.csv`: one row per paper in the manual check sample

[`data/codebook.csv`](data/codebook.csv) describes every column. Files join on `doi` (paper)
and `node_id` (OSF object); for descriptions, `license_mentions.csv` joins
`osf_components.csv` on `text_id` = `component_id`, and `manual_check_strata.csv` joins the sheet on `id`. In the `source` column,
`deposit` means Quintana's materials, `OSF API` and `GitHub API` the value as the API
returned it, `01`, `02`, `03` the script that computed it, and `hand coding` and
`manual check` our own coding.

### `figures/`

Share of licensed papers per journal before and after 2025, and license types.

# Reproducibility

The crawl results are in `data/`, so the analysis does not query OSF. It does need internet
access to download Quintana's materials from Zenodo and the figure font from Google Fonts.
There are two ways to run it, both from the repository root.

### Option 1: Docker and make (recommended)

```sh
make docker
```

This builds an image with R 4.6.1, the package versions in `renv.lock` and Quarto 1.7.34.
Inside it, it downloads Quintana's materials and renders the supplement,
`05_supplement.html`. Rendering runs `02` and `04`, so `data/` and `figures/` are
updated as well.

### Option 2: local R and Quarto

With R 4.6.1 and Quarto, start R in the repository root (this activates renv) and run:

```r
renv::restore()
source("00_get_materials.R")
```

Then render the supplement from the terminal:

```sh
quarto render 05_supplement.qmd
```

If make is installed, `make` downloads the materials and renders the supplement after
`renv::restore()`. `make analysis` and `make manual` run only the scripts.

Alternatively, you can also re-run the other scripts mentioned above with `source()` to 
re-run our crawl, analysis, and manual re-code.


### New crawl

This is not needed to reproduce the results. `01_collect_osf_licenses.R` queries OSF and
GitHub again, which takes a few hours and needs an OSF token stored with
`keyring::key_set("OSF", "OSF_PAT")`. Licenses on OSF change, so a new crawl might not match
the snapshot. By default `01` overwrites the files in `data/` (as does `make crawl`), keeping
the hand coding of passages it finds again. Set `OUT_DIR <- "data/new_crawl"` before
sourcing it to keep the snapshot.

# License

Code is licensed under MIT ([LICENSE](LICENSE)). Data, figures and the text of the
supplement are licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
Data taken from Quintana's deposit (DOIs, journals, OSF links) are licensed under CC BY 4.0
by Daniel S. Quintana.

# Acknowledgments
B.S.S. was supported by the Deutsche Forschungsgemeinschaft (DFG, German Research Foundation) - Project Number 587513463. 
D.W.H. was supported by a Momentum grant (0072523-00) from the Volkswagen Foundation.
D.S.Q. was supported by the Research Council of Norway (324783), the South-Eastern Norway Regional Health Authority (2022059), and the Kavli Trust.

# Contributions
B.S.S.: Conceptualization, Data curation, Formal analysis, Software, Visualization, Writing – original draft, Writing – review & editing. D.W.H.: Conceptualization, Writing – review & editing. D.S.Q.: Conceptualization, Data curation, Software, Writing – review & editing.

# AI Use
Claude Opus 5.5 was used to write and review parts of the code in the online supplement and to provide language feedback on drafts of this article. The authors checked all code and verified the extracted license information against a hand-coded sample of OSF projects, and take full responsibility for the content. 