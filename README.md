This repository contains the source code for the data analysis and machine learning modeling presented in the study: "Unveiling the Glymphatic System’s Role in Brain Aging: A Comprehensive Biomarker and Modifiable Intervention Target".


📂 Repository Structure
The codebase is organized into two main modules corresponding to the study's analytical workflow:

```text
.
├── DTI-ALPS Association/          # Part 1: Analysis of factors influencing DTI-ALPS
│   ├── 1_Data_processing.py       # Data cleaning and missing value imputation
│   ├── 2_factor_analysis_ml.py    # ML model comparison (XGBoost, LightGBM, etc.) & SHAP analysis
│   ├── 3_plot_SHAP_Age.py         # Visualization of Age trajectories and SHAP dependence plots
│   └── utils_ml.py                # Shared utility functions (Metrics, Training loops, Plotting)
│
├── Brain age models/              # Part 2: Normative Brain Age Modeling (BAG)
│   ├── brain_age_model.py         # Core class for training Normative Models & Bias Correction
│   ├── disease_analysis.py        # Application of the model to disease subgroups & comorbidity analysis
│   └── visualize_predictions.py   # Visualization of predicted age vs. chronological age
│
└── README.md
```
