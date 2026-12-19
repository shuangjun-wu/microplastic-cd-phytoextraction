# Microplastics bypass evolved cadmium defences through rhizosphere nitrogen limitation to impair metal-tolerant plants

Source data, supplementary meta-analysis and omics datasets, and analysis/visualisation code accompanying the manuscript:

> **Microplastics bypass evolved cadmium defences through rhizosphere nitrogen limitation to impair metal-tolerant plants**  
> Shuangjun Wu, Shaohua Chu, Yaowei Chi, Xianzhong Ma, Kuan Fang, Ting Xu, Dan Zhang*, Pei Zhou*

## Repository Contents

| File | Description |
|---|---|
| `Source_Data.xlsx` | Source data underlying Figs. 1–6 and Supplementary Figs. 1–11 |
| `Supplementary_Data_1_Meta_Analysis.xlsx` | Effect-size datasets, pooled models, meta-regressions and leave-one-study-out outputs for the two global syntheses (83 MP–Cd studies; 61 MP–nitrogen studies) |
| `Supplementary_Data_2_Omics_Matrices.xlsx` | Multi-organ N/Cd gene TPM matrix (24 libraries), GO deduplication log and 10 taxonomic/functional rhizosphere metagenomic matrices (12 matched pots) |
| `Analysis_Code.zip` | R and Python scripts for meta-analyses, standalone Excel-based model verification (`Verify_Fig1_MP_Cd_from_SuppData1.R` and `Verify_Fig6_MP_N_from_SuppData1.R`), statistical modelling and figure generation (with `README.md` and `session_info.txt`) |

## Raw Sequencing Data

Raw RNA-seq and rhizosphere metagenomic sequencing reads are deposited in the NCBI Sequence Read Archive (SRA) under BioProject accession **PRJNA1398028**.

## Quick Verification

After unzipping `Analysis_Code.zip`, both global meta-analyses can be reproduced directly from `Supplementary_Data_1_Meta_Analysis.xlsx`:

```bash
Rscript Analysis_Code/meta_analysis/Verify_Fig1_MP_Cd_from_SuppData1.R Supplementary_Data_1_Meta_Analysis.xlsx ./out_fig1_check
Rscript Analysis_Code/meta_analysis/Verify_Fig6_MP_N_from_SuppData1.R  Supplementary_Data_1_Meta_Analysis.xlsx ./out_fig6_check
```

## License

Code is released under the MIT License.
