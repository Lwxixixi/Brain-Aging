This repository contains the source code for the data analysis and machine learning modeling presented in the study: "Unveiling the Glymphatic System’s Role in Brain Aging: A Comprehensive Biomarker and Modifiable Intervention Target".


📂 Repository Structure
The codebase is organized into two main modules corresponding to the study's analytical workflow:

```text
.
├── Population characteristics/    # Baseline Description
│   └── Population_characteristics.R # Generates Table S1 (Demographics for all cohorts)
│
├── I. DTI-ALPS Association/       # Part 1: Determinants of DTI-ALPS
│   ├── 1_Data_processing.py       # Data cleaning and imputation (Python)
│   ├── 2_factor_analysis_ml.py    # ML model comparison & SHAP analysis (Python)
│   ├── 3_plot_SHAP_Age.py         # Visualization: Age trajectories & SHAP plots (Python)
│   ├── alps_factors_analysis.R    # Statistical validation: Linear regression (R)
│   └── DTI-ALPS_associtions_visualization.R # Visualization: Circular barplots for factors (R)
│
├── II. Brain age models/          # Part 2: Normative Brain Age Modeling
│   ├── brain_age_model.py         # Core Class: Normative Modeling & Bias Correction (Python)
│   ├── disease_analysis.py        # Prediction of BAG for disease subgroups (Python)
│   └── visualize_predictions.py   # Visualization: Predicted vs. Chronological Age (Python)
│
├── III. BAGs Associations/        # Part 3: Clinical & Biological Associations of BAGs
│   ├── BAG_associations_analysis.R      # Statistical Analysis: Organ aging, Mortality, Proteomics (R)
│   ├── BAG_associations_visualization.R # Visualization: Violin, Lollipop, Volcano, & Trajectory plots (R)
│   └── BAGs_GWAS/                       # Genome-Wide Association Study (Shell)
│       ├── 1_run_gwas.sh                # Step 1: Run GWAS using PLINK2
│       ├── 2_merge.sh                   # Step 2: Merge summary statistics
│       └── 3_clump.sh                   # Step 3: Clumping for independent loci
│
└── README.md
```

🛠️ Requirements
All statistical analyses were conducted using Python (v3.8.3) for machine learning modeling and data preprocessing, and R (v4.5.1) for conventional statistical analyses, Latent Class Growth Analysis (LCGA), and data visualization.
