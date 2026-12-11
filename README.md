# Pancreatic Cancer Genomics & Drug Response Analysis in R

**Thesis-based bioinformatics research | 26 pancreatic cancer cell lines | WES · Reactome · Pharmacogenomics**

This repository contains the historical R scripts developed for the molecular characterization of 26 newly established human pancreatic cancer cell lines. The project connects genomic variation, pathway enrichment, mutational signatures and experimental drug response to investigate inter-cell-line heterogeneity and generate hypotheses about treatment sensitivity.

The work originated from Jae-Hyeon Kim's master's thesis in Tumor Biology, Seoul National University (August 2020). The figure descriptions below refer to the original thesis, not newly regenerated outputs. The seven extracted image assets are pending upload; captions and code mappings are provided here.

## Research design

| Component | Study specification |
|---|---|
| Cohort | 26 cell lines: 21 tissue-derived and 5 organoid-derived |
| Whole-exome sequencing | SureSelect Human All Exon V5, Illumina HiSeq 2500; mean depth 100× |
| Reference genome | GRCh37 / UCSC hg19 |
| RNA sequencing | Approximately 51 million reads reported; fusion analysis in the thesis |
| Drug response | 18 anticancer agents; 72-hour exposure, CellTiter-Glo, area under the dose-response curve (AUC) |
| Protein expression | Western blotting of EGFR/HER2, MAPK and AKT/mTOR signaling components |

## Key findings

- KRAS codon 12 alterations were detected in 22/26 cell lines (84.6%): G12D (13), G12V (5), G12R (4).
- Reactome analysis identified enrichment of cancer-associated PI3K/AKT and oncogenic MAPK pathways.
- COSMIC signature 5 was the most prominent signature reported in the thesis.
- Drug response varied substantially across cell lines; HER2-overexpressing lines generally exhibited higher resistance.
- The thesis reports a positive association between trametinib sensitivity and phosphorylated ERK in KRAS-mutant lines. This is an exploratory in-vitro observation, not a clinically validated predictive biomarker.

## Computational workflow

```mermaid
flowchart TD
    A[Annotated WES variants] --> B[Sample-level filtering]
    B --> C[ClinVar and Cancer Gene Census annotation]
    C --> D[Rule-based variant prioritization]
    D --> E[Gene-by-cell-line mutation matrix]
    E --> F[OncoPrint]
    D --> G[Reactome pathway enrichment]
    A --> H[96-channel mutation spectra and COSMIC signatures]
    I[Drug assay spreadsheets] --> J[Normalized AUC and response visualization]
    F --> K[Biological interpretation]
    G --> K
    H --> K
    J --> K
    L[Western blot and RNA-seq findings] --> K
```

The branches represent analytical relationships, not an automated end-to-end execution graph. WES alignment, variant calling, RNA-seq fusion detection and wet-lab assays are upstream or complementary research procedures described in the thesis, not implemented end-to-end in the R scripts.

## 1. Variant preprocessing and annotation

Annotated variant tables are organized by cell line, filtered using impact and effect fields, and supplemented with ClinVar and Cancer Gene Census information. Rule-based prioritization integrates variant impact, database availability and cancer-gene membership. HGVS coding and protein notation are retained for interpretation.

| Scripts | Purpose |
|---|---|
| `0. VCF library.R`, `0.1 VCF info search.R`, `0.1 Library info search.R` | VCF and annotation exploration |
| `1-1. Sort cell line from total NGS file.R` | Separate sample-level records |
| `1-2. Sorting by Impact, effect except genes.R` | Impact/effect-based filtering |
| `1-3. Cinvar scrawling.R`, `1-4. Cinvar summary.R` | ClinVar retrieval and summarization |
| `1-4. Cancer Gene Census Adding.R` | Cancer gene annotation |
| [`1-5. Census-Clinvar based sorting.R`](1-5.%20Census-Clinvar%20based%20sorting.R) | Rule-based inclusion/exclusion using annotation and impact |
| `1-6. Summarizing Clinvar-Census sorting file.R` | Summarize prioritized records |
| [`1-7. CCLE mutation table.R`](1-7.%20CCLE%20mutation%20table.R) | Format HGVS.c, HGVS.p and ClinVar fields into a comparison-oriented mutation table; does not itself download CCLE data |

The thesis describes BWA-MEM 0.7.12, Picard 1.130, GATK 3.4.0 and SnpEff 4.1g as upstream WES tools. The prioritization rules are historical research heuristics, not a validated clinical variant classification system.

## 2. Mutational landscape — OncoPrint

The mutation tables are converted into gene-by-cell-line matrices and visualized with `ComplexHeatmap::oncoPrint`. Custom `alter_fun` glyphs distinguish missense, frameshift, splice-site, in-frame and other alterations. The figure summarizes recurrent alterations and their distribution across the cohort.

**Relevant scripts:** `3-1 Oncoprint summarize multi.R`, `3-2. Oncoprint matrix. multi.R`, [`3-3. OncoPrint Alter_fun ver.R`](3-3.%20OncoPrint%20Alter_fun%20ver.R), and the single-pathway variants.

<!-- Figure image pending upload: ![OncoPrint of pancreatic cancer genes](assets/figures/figure-03-oncoprint.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 3 (p. 27). Rows represent genes, columns represent cell lines, and marginal bars summarize alteration counts and prevalence. Groups include DNA repair, TGF-beta signaling, chromatin remodeling and ROBO/SLIT signaling. KRAS alterations were observed in 22 cell lines.*

## 3. Reactome pathway enrichment

Gene identifiers are mapped using `org.Hs.eg.db`, followed by `ReactomePA::enrichPathway` and visualization with dot plots, enrichment maps and gene-concept networks. The goal is to move from individual mutations to pathway-level hypotheses.

**Relevant scripts:** `4-1. Reactom Pathway extracted gene simplipying.R`, `4-2. Reactom multi-pathway gene sorting.R`, [`4-3. Gene name transform and Reactome Analysis.R`](4-3.%20Gene%20name%20transform%20and%20Reactome%20Analysis.R).

<!-- Figure image pending upload: ![Reactome enrichment dot plot](assets/figures/figure-04-reactome-enrichment.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 4 (p. 34). Dot size denotes gene count, the horizontal axis shows gene ratio, and color encodes adjusted p-value.*

Selected results from thesis Table 5:

| Pathway | Adjusted p-value |
|---|---:|
| Diseases of signal transduction | 7.06e-5 |
| PI3K/AKT Signaling in Cancer | 0.000373901 |
| Constitutive Signaling by Aberrant PI3K in Cancer | 0.000609944 |
| Oncogenic MAPK signaling | 0.000770565 |
| Extracellular matrix organization | 0.020561207 |

Enrichment indicates overrepresentation of associated genes, not direct measurement of pathway activation. The original script uses `pvalueCutoff=0.05`; identifier mapping and background gene universe need validation before reuse.

## 4. Mutational signatures

Using `MutationalPatterns`, `BSgenome.Hsapiens.UCSC.hg19` and `NMF`, the scripts construct 96-channel substitution-context matrices, explore de novo signatures, fit historical COSMIC reference signatures, and visualize absolute/relative contributions and cosine similarity. Both filtered and unfiltered VCF sets are considered.

**Relevant scripts:** [`5. MutSignatrue.R`](5.%20MutSignatrue.R), `5. Signeture R.R`. The NMF rank exploration uses ranks 2–5, 10 runs and seed 123456; the separate extraction call is not explicitly seeded.

<!-- Figure image pending upload: ![COSMIC signature contributions](assets/figures/figure-05-mutational-signatures.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 5 (p. 37). Stacked bars represent absolute contributions of historical COSMIC signatures for each cell line. Signature 5 was the dominant reported pattern. These historical signature labels should not be silently substituted with current COSMIC definitions.*

## 5. Anticancer drug response analysis

Drug assay spreadsheets are processed using plate-specific layouts. The CTG calculator reads numeric values from the assay workbook, computes control-normalized AUC using the historical formula, and exports plate-level result tables. The repository also contains WST1 and single/multi-drug processing utilities.

**Relevant scripts:** `2-0.1 Drug result for library.R`, `2-0.1 Multi Drug result for library.R`, [`2-1. AUC calculator CTG.R`](2-1.%20AUC%20calculator%20CTG.R), `2-1. AUC calculator WST1.R`, `2-2 Drug Graph.R`, `2. Drug AUC graph_PJH.R`.

<!-- Figure image pending upload: ![Drug response AUC heatmap](assets/figures/figure-06-drug-response-auc.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 6 (p. 42). Hierarchically clustered drug response heatmap across the 26 cell lines and 18 agents. Higher AUC denotes higher resistance according to the thesis.*

The study interprets response heterogeneity in the context of KRAS wild-type, KRAS-mutant and KRAS-mutant/HER2-overexpressing groups. SNU-3752 was an exception to the generally sensitive KRAS wild-type pattern. The heatmap is the original thesis result; exact figure regeneration and the final clustering parameters have not been verified.

## 6. Experimental context and biological validation

The following figures document complementary wet-lab work, rather than outputs of the R pipeline.

### Cell-line establishment and quality control

<!-- Figure image pending upload: ![Phase contrast microscopy](assets/figures/figure-01-cell-morphology.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 1 (p. 16). Phase-contrast microscopy of 26 established lines, with a 50 µm scale bar in SNU-5177. Reported doubling times ranged from 22.6 to 119.5 hours.*

<!-- Figure image pending upload: ![Mycoplasma PCR](assets/figures/figure-02-mycoplasma-qc.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 2 (p. 21). 16S-rRNA-based PCR with positive and negative controls; all 26 lines were reported free of mycoplasma contamination. STR authentication is separately documented in thesis Table 3.*

### Protein expression and signaling

<!-- Figure image pending upload: ![Western blot of signaling proteins](assets/figures/figure-07-western-blot.png) -->

> Original thesis figure: image asset pending upload.

*Thesis Figure 7 (p. 45). Protein expression and phosphorylation profiles include EGFR, HER2, ERK, AKT and mTOR, with beta-actin as loading control. The thesis relates these profiles to drug sensitivity and genotype.*

RNA-seq fusion analysis was also part of the broader research (thesis section 2.7 and Table 7); a complete RNA-seq processing pipeline is not established by the reviewed R scripts.

## Software and reproducibility

Historical environment: R 3.6.3. Representative dependencies include `dplyr`, `tidyr`, `stringr`, `data.table`, `readxl`, `rvest`, `ComplexHeatmap`, `dendsort`, `cluster`, `org.Hs.eg.db`, `clusterProfiler`, `ReactomePA`, `MutationalPatterns`, `BSgenome`, `BSgenome.Hsapiens.UCSC.hg19`, `NMF` and `gridExtra`.

```bash
git clone https://github.com/jh-HOS/panc-by-R.git
cd panc-by-R
```

This is a historical research-code archive, not a packaged or tested workflow. Scripts contain absolute Windows paths (e.g. `E:/R/PANC 2nd/`), rely on external input files and intermediate tables, and may depend on outdated database endpoints. No package lockfile or raw data was observed in the repository root listing. Before execution, supply authorized inputs, replace local paths, validate file-to-sample ordering, confirm package/database versions, check gene identifier mapping and test each stage independently. The scripts have not been rerun for this README revision. No clinical prediction model performance or external validation is claimed.

## Publication and research attribution

- Kim, Jae-Hyeon. *Establishment and Characterization of 26 Human Pancreatic Cancer Cell Lines: Pathway Approach and Mutation Analysis Related to Drug Reactivity*. Master's thesis, Seoul National University, August 2020 (cover date).
- Maeng et al. (2025). *Comprehensive molecular analysis of 26 newly established human pancreatic ductal adenocarcinoma cell lines reveals two clusters with variating drug sensitivities*. Cancer Cell International. [DOI: 10.1186/s12935-025-03671-8](https://doi.org/10.1186/s12935-025-03671-8). Jae-Hyeon Kim is the second listed author; the published contribution statement credits Investigation and Data curation. The thesis and historical R repository are distinct from the software and formal-analysis contributions credited in the 2025 article.

## Figure attribution and reuse

The seven planned image assets are from the 2020 thesis by Jae-Hyeon Kim, extracted from the PDF with page margins and surrounding captions removed; no scientific data were changed. Thesis license: [CC BY-NC-SA 2.0 Korea](https://creativecommons.org/licenses/by-nc-sa/2.0/kr/). This notice applies to the thesis figures, not automatically to the R source code. Commercial reuse or other uses beyond the license require appropriate permission. Confirm any additional institutional or third-party rights before redistribution.

Figure numbering follows the captions in the thesis body (the list of figures reverses Figures 4 and 5). Original thesis pages: 16, 21, 27, 34, 37, 42, 45 (PDF pages 27, 32, 38, 45, 48, 53, 56).