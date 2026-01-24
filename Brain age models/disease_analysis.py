"""
Disease Analysis Module

This script investigates the association between Brain Age Gap (BAG) and various disease categories.
Workflow:
1. Load the total population dataset.
2. Load the pre-trained BrainAgeModel (scaler, models, bias corrector).
3. Iterate through specific disease lists (Small classes, Combinations, Comorbidities).
4. Predict BAG for each group and aggregate results.
"""

import pandas as pd
import os
import itertools
import warnings
from brain_age_model import BrainAgeModel  # Import the class from the previous file

warnings.filterwarnings('ignore')

# =============================================================================
# Global Configuration
# =============================================================================
CONFIG = {
    # Data Paths
    'DATA_TOTAL': './data/total_population_data.csv',
    'OUTPUT_DIR': './results/disease_analysis_output/',
    'MODEL_DIR': './models/brain_age_model/',

    # Column Definitions
    'ID_COL': 'eid',
    'AGE_COL': 'Age',

    # Analysis Constraints
    'MIN_SAMPLE_SIZE': 20  # Groups smaller than this will be skipped
}

# =============================================================================
# Disease Definitions
# =============================================================================
DISEASE_GROUPS = {
    # 1. Specific Diseases (Small Classes)
    'Specific': [
        'Dementia', 'Parkinsonism', 'Multiple_sclerosis', 'Stroke',
        'Schizophrenia', 'Bipolar_disorder', 'Depression', 'Anxiety_disorders',
        'Cancer', 'Diabetes', 'Hypertension', 'Ischaemic_HD', 'Heart_failure',
        'COPD', 'Respiratory_failure', 'Liver_disease', 'Renal_failure',
        'Osteoarthritis', 'Osteoporosis'
    ],

    # 2. Broad Categories (Big Classes)
    'Broad': [
        'Cancer_Category', 'Diabetes_Category', 'Mental_Diseases', 'Nervous_Diseases',
        'Cardiovascular_Diseases', 'Pulmonary_Diseases', 'Musculoskeletal_Diseases'
    ],

    # 3. Lists for Combination Analysis
    'Cardiovascular_List': ['Hypertension', 'Ischaemic_HD', 'Heart_failure', 'Stroke'],
    'System_List': ['Cardiovascular_Diseases', 'Pulmonary_Diseases', 'Musculoskeletal_Diseases']
}


def analyze_subset(model, df, subset_name, category_type, results_list):
    """
    Helper function to predict BAG for a subset and store summary metrics.
    """
    # Check sample size threshold
    if len(df) < CONFIG['MIN_SAMPLE_SIZE']:
        return

    print(f"  -> Analyzing: {subset_name} (N={len(df)})")

    try:
        # Predict using the pre-trained model
        # Returns DataFrame with [ID, Age, Pred_Age, BAG_Raw, BAG_Corrected]
        pred_results = model.predict(df, CONFIG['ID_COL'], CONFIG['AGE_COL'])

        # Calculate aggregate metrics
        summary = {
            'Category_Type': category_type,
            'Disease_Name': subset_name,
            'Sample_Size': len(pred_results),
            'Mean_BAG_Corrected': pred_results['BAG_Corrected'].mean(),
            'Mean_BAG_Raw': pred_results['BAG_Raw'].mean(),
            'Mean_Chronological_Age': pred_results['Chronological_Age'].mean(),
            'Std_BAG_Corrected': pred_results['BAG_Corrected'].std()
        }
        results_list.append(summary)

    except Exception as e:
        print(f"[ERROR] Analysis failed for {subset_name}: {e}")


def main():
    # 1. Setup
    os.makedirs(CONFIG['OUTPUT_DIR'], exist_ok=True)

    # 2. Load Total Data
    print("[INFO] Loading dataset...")
    if not os.path.exists(CONFIG['DATA_TOTAL']):
        print(f"[ERROR] Data file not found: {CONFIG['DATA_TOTAL']}")
        return

    df_total = pd.read_csv(CONFIG['DATA_TOTAL'])
    df_total.dropna(subset=[CONFIG['AGE_COL']], inplace=True)

    # 3. Initialize Model (Load pre-trained parameters)
    print("[INFO] Loading pre-trained model...")
    brain_model = BrainAgeModel(model_dir=CONFIG['MODEL_DIR'])

    # Attempt to load artifacts; exit if training hasn't happened yet
    if not brain_model._load_artifacts():
        print("[ERROR] Model artifacts missing. Run 'brain_age_model.py' to train first.")
        return

    # Container for all results
    all_results = []

    # =========================================================================
    # A. Specific Diseases Analysis
    # =========================================================================
    print("\n[ANALYSIS] Processing Specific Diseases...")
    for disease in DISEASE_GROUPS['Specific']:
        # Filter: Disease == 1
        subset = df_total[df_total[disease] == 1].copy()
        analyze_subset(brain_model, subset, disease, 'Specific_Disease', all_results)

    # =========================================================================
    # B. Broad Categories Analysis
    # =========================================================================
    print("\n[ANALYSIS] Processing Broad Categories...")
    for category in DISEASE_GROUPS['Broad']:
        subset = df_total[df_total[category] == 1].copy()
        analyze_subset(brain_model, subset, category, 'Broad_Category', all_results)

    # Special Logic: Abdominal Diseases (Liver OR Renal)
    subset_abd = df_total[(df_total['Liver_disease'] == 1) | (df_total['Renal_failure'] == 1)].copy()
    analyze_subset(brain_model, subset_abd, 'Abdominal_Diseases', 'Broad_Category', all_results)

    # =========================================================================
    # C. Cardiovascular Combinations
    # =========================================================================
    print("\n[ANALYSIS] Processing Cardiovascular Combinations...")
    cv_list = DISEASE_GROUPS['Cardiovascular_List']

    # Generate combinations of length 1 to len(cv_list)
    for r in range(1, len(cv_list) + 1):
        for comb in itertools.combinations(cv_list, r):
            comb_name = "_&_".join(comb)

            # Filter: Must have ALL diseases in the combination
            query_str = " & ".join([f"{d} == 1" for d in comb])
            subset = df_total.query(query_str).copy()

            analyze_subset(brain_model, subset, comb_name, 'Cardio_Combination', all_results)

    # =========================================================================
    # D. Cancer Comorbidities (Cancer + X)
    # =========================================================================
    print("\n[ANALYSIS] Processing Cancer Comorbidities...")
    other_diseases = [d for d in DISEASE_GROUPS['Specific'] if d != 'Cancer']

    for disease in other_diseases:
        # Filter: Cancer AND Other Disease
        subset = df_total[(df_total['Cancer'] == 1) & (df_total[disease] == 1)].copy()
        comb_name = f"Cancer_&_{disease}"

        analyze_subset(brain_model, subset, comb_name, 'Cancer_Comorbidity', all_results)

    # =========================================================================
    # E. System Combinations (Skeletal + CV + Pulmonary)
    # =========================================================================
    print("\n[ANALYSIS] Processing System Combinations...")
    sys_list = DISEASE_GROUPS['System_List']

    for r in range(1, len(sys_list) + 1):
        for comb in itertools.combinations(sys_list, r):
            comb_name = "_&_".join(comb)
            query_str = " & ".join([f"{d} == 1" for d in comb])
            subset = df_total.query(query_str).copy()

            analyze_subset(brain_model, subset, comb_name, 'System_Combination', all_results)

    # 4. Save Final Summary
    if all_results:
        summary_df = pd.DataFrame(all_results)
        save_path = os.path.join(CONFIG['OUTPUT_DIR'], 'Disease_Analysis_Summary.xlsx')
        summary_df.to_excel(save_path, index=False)
        print(f"\n[SUCCESS] Analysis complete. Results saved to: {save_path}")
    else:
        print("\n[WARN] No results generated (check data paths or sample sizes).")


if __name__ == "__main__":
    main()