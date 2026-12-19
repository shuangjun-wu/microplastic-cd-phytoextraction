# Microplastics bypass evolved cadmium defences through rhizosphere nitrogen limitation to impair metal-tolerant plants

Shuangjun Wu, Shaohua Chu, Yaowei Chi, Xianzhong Ma, Kuan Fang, Ting Xu, Dan Zhang\*, Pei Zhou\*

## Repository contents

| File | Description |
|---|---|
| `Source_Data.xlsx` | Source data underlying Figs. 1–6 and Supplementary Figs. 1–11 |
| `Supplementary_Data_1_Meta_Analysis.xlsx` | Effect sizes, pooled estimates, meta-regressions and leave-one-study-out results for 83 microplastic–Cd studies and 61 microplastic–nitrogen studies |
| `Supplementary_Data_2_Omics_Matrices.xlsx` | Multi-organ N/Cd gene TPM matrix (24 libraries), GO deduplication log and 10 taxonomic/functional rhizosphere metagenomic matrices (12 matched pots) |
| `Analysis_Code.zip` | R and Python scripts for statistical analysis, model verification and figure generation |

## Raw sequencing data

Raw RNA-seq and rhizosphere metagenomic sequencing reads are deposited in the NCBI Sequence Read Archive (SRA) under BioProject accession **PRJNA1398028**.

## Quick verification

Extract `Analysis_Code.zip` next to `Supplementary_Data_1_Meta_Analysis.xlsx`. Run both commands from the folder containing the workbook to verify the two meta-analyses.

```bash
Rscript Analysis_Code/meta_analysis/Verify_Fig1_MP_Cd_from_SuppData1.R Supplementary_Data_1_Meta_Analysis.xlsx ./out_fig1_check
Rscript Analysis_Code/meta_analysis/Verify_Fig6_MP_N_from_SuppData1.R  Supplementary_Data_1_Meta_Analysis.xlsx ./out_fig6_check
```

## License

Code is released under the MIT License.
