This repository contains the source code for the data analysis and machine learning modeling presented in the study: "Unveiling the Glymphatic System’s Role in Brain Aging: A Comprehensive Biomarker and Modifiable Intervention Target".


📂 Repository Structure
The codebase is organized into two main modules corresponding to the study's analytical workflow:

```text
.
├── Population characteristics/    # Baseline Description (R)
│   └── Population_characteristics.R # Generates Table S1 (Demographics for all cohorts)
│
├── I. DTI-ALPS Association/       # Part 1: Determinants of DTI-ALPS
│   ├── 1_Data_processing.py       # Data cleaning and imputation (Python)
│   ├── 2_factor_analysis_ml.py    # ML model comparison (XGBoost) & SHAP analysis (Python)
│   ├── 3_plot_SHAP_Age.py         # Visualization of Age trajectories (Python)
│   └── alps_factors_analysis.R    # Linear regression for influencing factors (R)
│
├── II. Brain age models/          # Part 2: Normative Brain Age Modeling
│   ├── brain_age_model.py         # Core Class: Normative Modeling & Bias Correction (Python)
│   ├── disease_analysis.py        # Prediction of BAG for disease subgroups (Python)
│   └── visualize_predictions.py   # Visualization of Predicted vs. Chronological Age (Python)
│
├── III. BAGs Associations/        # Part 3: Clinical & Biological Associations of BAGs
│   └── BAG_associations_analysis.R# Comprehensive statistical analysis of BAGs (R)
│                                  # (Includes: Organ aging, Mortality, Proteomics, Trajectories)
│
└── README.md
```
