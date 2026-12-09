# otargen

**Tidy R interface to the [Open Targets
Platform](https://platform.opentargets.org) GraphQL API.**

Query genes, diseases, drugs, variants, and genetic evidence directly
from R and receive analysis-ready tibbles — no manual JSON wrangling
required.

> **Python users:** see the sister package
> [otargenpy](https://github.com/amirfeizi/otargenpy).

------------------------------------------------------------------------

## Installation

**GitHub (recommended — latest features and bug fixes)**

``` r

# install.packages("devtools")
devtools::install_github("amirfeizi/otargen")
```

**CRAN (stable release)**

``` r

install.packages("otargen")
```

> **Tip:** The GitHub version often includes new functions and fixes
> ahead of the CRAN release. We recommend installing from GitHub to get
> the latest updates.

## Open Targets API version

`otargen` 3.0.0 targets the Open Targets Platform 26.12 GraphQL schema.
The default endpoint is `https://api.platform.opentargets.org/graphql`
and follows the current Platform release. You can override it for a
compatible endpoint, such as a pinned release, by setting the
`otargen.api_url` option:

``` r

options(otargen.api_url = "https://api.2612.platform.opentargets.org/graphql")
```

Evidence pagination uses zero-based `index` and `size` arguments.
GraphQL schema errors are raised with their API message so they are
distinguishable from a valid empty result.

------------------------------------------------------------------------

## What’s new in 3.0.0

`otargen` now targets the Open Targets Platform 26.12 GraphQL schema.
Query fields and pagination were updated,
[`gwasCredibleSet()`](https://amirfeizi.github.io/otargen/reference/gwasCredibleSet.md)
and
[`overlapInfoForStudy()`](https://amirfeizi.github.io/otargen/reference/overlapInfoForStudy.md)
now use the current Platform API, and GraphQL errors are surfaced
directly.

**Breaking changes:**
[`chemblQuery()`](https://amirfeizi.github.io/otargen/reference/chemblQuery.md),
[`clinVarQuery()`](https://amirfeizi.github.io/otargen/reference/clinVarQuery.md)
and
[`europePMCQuery()`](https://amirfeizi.github.io/otargen/reference/europePMCQuery.md)
now use zero-based `index` pagination instead of cursors; their cursor
result column is removed. The outputs of
[`gwasCredibleSet()`](https://amirfeizi.github.io/otargen/reference/gwasCredibleSet.md)
and
[`overlapInfoForStudy()`](https://amirfeizi.github.io/otargen/reference/overlapInfoForStudy.md)
have changed.

See [NEWS.md](https://amirfeizi.github.io/otargen/NEWS.md) for the
complete change log.

------------------------------------------------------------------------

## Quick start

Every function takes a single identifier (gene, disease, drug, or
variant) and returns a tidy tibble.

### Drug safety & mechanisms (by ChEMBL ID)

``` r

library(otargen)

# Adverse events reported for imatinib
adverseEventsQuery(chemblId = "CHEMBL941")

# Mechanism of action for imatinib
mechanismsOfActionQuery(chemblId = "CHEMBL941")

# Drug indications with clinical stage info
indicationsQuery(chemblId = "CHEMBL941")

# Clinical reports (Open Targets Mira) behind imatinib's indications
clinicalReportsQuery(chemblId = "CHEMBL941")

# Fetch specific clinical reports by ID
clinicalReportsQuery(reportIds = c("nct00080665", "nct00471497"))
```

### Gene-level queries (by Ensembl ID)

``` r

# Known drugs and clinical candidates targeting TP53
knownDrugsGeneQuery(ensgId = "ENSG00000141510")

# Cancer hallmarks for TP53
hallmarksQuery(ensgId = "ENSG00000141510")

# Protein-protein interactions for TP53 from IntAct
interactionsQuery(ensgId = "ENSG00000141510", sourceDatabase = "intact", size = 25)

# DepMap cancer cell-line essentiality for EGFR
depMapQuery(ensgId = "ENSG00000146648")

# Target safety liabilities for EGFR
safetyQuery(ensgId = "ENSG00000146648")
```

### Target safety check (by Ensembl ID)

[`targetLiability()`](https://amirfeizi.github.io/otargen/reference/targetLiability.md)
bundles genetic constraint, known safety liabilities, and DepMap
essentiality into a single 0–1 safety score with a written rationale,
flagging genes that look risky for full inhibition or knockout versus
ones that may tolerate a partial or tissue-restricted approach.

``` r

# Combined safety score + rationale for a target (TP53)
targetLiability(ensgId = "ENSG00000141510")

# Skip the DepMap essentiality call (one fewer API request)
targetLiability(ensgId = "ENSG00000169174", include_essentiality = FALSE)
```

### Gene + disease evidence (by Ensembl ID + EFO ID)

``` r

# ChEMBL evidence linking PARP1 to breast cancer
chemblQuery(ensemblId = "ENSG00000143799", efoId = "EFO_0000305")

# GWAS credible sets for PCSK9 and hyperlipidemia
gwasCredibleSetsQuery(ensemblId = "ENSG00000169174", efoId = "EFO_0004911")

# ClinVar evidence for BRCA1 and ovarian cancer
clinVarQuery(ensemblId = "ENSG00000012048", efoId = "EFO_0001075")

# Literature evidence from Europe PMC
europePMCQuery(ensemblId = "ENSG00000012048", efoId = "EFO_0001075")
```

### Pharmacogenomics & variants

``` r

# Pharmacogenomics data for a drug
pharmacogenomicsChemblQuery(chemblId = "CHEMBL1016")

# UniProt variants
uniProtVariantsQuery(variantId = "4_1804392_G_A")

# Variant effect predictions
variantEffectPredictorQuery(variantId = "1_154453788_C_T")
```

### Genetics & colocalisation

``` r

# Locus-to-gene predictions for a credible set
locus2GeneQuery(studyLocusId = "fa375739ca2a6b825ce5cc69d117e84b")

# GWAS colocalisation analysis
gwasColocalisation(study_locus_id = "5a86bfd40d2ebecf6ce97bbe8a737512")
```

------------------------------------------------------------------------

## Visualization

Built-in plotting functions turn query results into publication-ready
figures with a single call.

``` r

# Adverse events lollipop chart for imatinib
ae <- adverseEventsQuery(chemblId = "CHEMBL941")
plot_adverse_events(ae)
```

![Adverse-events lollipop chart for imatinib
(CHEMBL941)](reference/figures/adverse-events-example.png)

Adverse-events lollipop chart for imatinib (CHEMBL941)

*Preview of
[`plot_adverse_events()`](https://amirfeizi.github.io/otargen/reference/plot_adverse_events.md)
using live Open Targets Platform 26.12 data retrieved on 8 December
2026.*

``` r

# Protein interaction network for TP53
int <- interactionsQuery(ensgId = "ENSG00000141510", sourceDatabase = "intact", size = 25)
plot_interactions(int)

# Locus-to-gene candidate ranking
l2g <- locus2GeneQuery(studyLocusId = "fa375739ca2a6b825ce5cc69d117e84b")
plot_l2g(l2g)

# GWAS colocalisation scatter plot
coloc <- gwasColocalisation(study_locus_id = "5a86bfd40d2ebecf6ce97bbe8a737512")
plot_colocalisation(coloc)

# Drug indications by clinical trial stage
ind <- indicationsQuery(chemblId = "CHEMBL941")
plot_indications(ind)
```

| Function | Input | Plot type |
|----|----|----|
| `plot_adverse_events` | `adverseEventsQuery` | Lollipop chart with significance threshold |
| `plot_interactions` | `interactionsQuery` | Circular network graph |
| `plot_l2g` | `locus2GeneQuery` | Ranked bar chart of L2G scores |
| `plot_colocalisation` | `gwasColocalisation` | H4 vs variant count scatter |
| `plot_indications` | `indicationsQuery` | Clinical stage bar chart |

------------------------------------------------------------------------

## Available functions (42)

| Category | Functions |
|----|----|
| **Drug queries** | `adverseEventsQuery`, `clinicalReportsQuery`, `indicationsQuery`, `knownDrugsChemblQuery`, `mechanismsOfActionQuery`, `pharmacogenomicsChemblQuery` |
| **Gene / target queries** | `compGenomicsQuery`, `depMapQuery`, `geneOntologyQuery`, `geneticConstraintQuery`, `hallmarksQuery`, `interactionsQuery`, `knownDrugsGeneQuery`, `mousePhenotypesQuery`, `pathwaysQuery`, `pharmacogenomicsGeneQuery`, `safetyQuery` |
| **Target safety** | `targetLiability` |
| **Gene + disease evidence** | `chemblQuery`, `clinVarQuery`, `europePMCQuery`, `geneBurdenQuery`, `genomicsEnglandQuery`, `orphanetQuery`, `uniprotLiteratureQuery` |
| **Variant queries** | `pharmacogenomicsVariantQuery`, `uniProtVariantsQuery`, `variantEffectPredictorQuery`, `variantEffectQuery`, `variantsQuery` |
| **Genetics / GWAS** | `gwasColocalisation`, `gwasCredibleSet`, `gwasCredibleSetsQuery`, `locus2GeneQuery`, `overlapInfoForStudy`, `qtlCredibleSetsQuery`, `sharedTraitStudiesQuery` |
| **Visualization** | `plot_adverse_events`, `plot_colocalisation`, `plot_indications`, `plot_interactions`, `plot_l2g` |

Full documentation: **<https://amirfeizi.github.io/otargen/>**

------------------------------------------------------------------------

------------------------------------------------------------------------

## Citation

If you use `otargen` in your research, please cite:

> Feizi A, Ray D (2023). otargen: an R package for accessing and
> visualizing Open Targets Genetics data. *Bioinformatics*, 39(7).
> <https://doi.org/10.1093/bioinformatics/btad441>

------------------------------------------------------------------------

## Contributing

Bug reports and feature requests: [GitHub
Issues](https://github.com/amirfeizi/otargen/issues)

Contributions are welcome via pull requests on
[GitHub](https://github.com/amirfeizi/otargen).

------------------------------------------------------------------------

## License

MIT
