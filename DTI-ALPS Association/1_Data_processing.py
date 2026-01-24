"""
Data Preprocessing and Imputation Pipeline

This script performs missing value analysis and imputation for the study dataset.
Imputation strategy:
1. Low missingness (<= 5%): Mode for categorical, Mean for continuous.
2. High missingness (> 5%): Iterative Logistic Regression for categorical, 
   Iterative Bayesian Ridge for continuous.

Dependencies: pandas, numpy, sklearn, matplotlib, seaborn
"""

import pandas as pd
import numpy as np
import os
from sklearn.experimental import enable_iterative_imputer  # Explicitly enable experimental feature
from sklearn.impute import IterativeImputer
from sklearn.linear_model import LogisticRegression

# =============================================================================
# Configuration
# =============================================================================
CONFIG = {
    # File paths
    'INPUT_FILE': './data/raw_dataset.csv',
    'OUTPUT_FILE': './data/processed_dataset.csv',
    
    # Column definitions (Update these based on your specific dataset structure)
    'ID_COLUMN': 'eid',                  # Participant ID column
    'TARGET_COLUMN': 'ALPS_index',       # The main outcome variable (to be excluded from feature imputation)
    'SPLIT_COLUMN': 'Split_Feature_Name', # The column used to separate continuous (before) and categorical (after) features
    
    # Parameters
    'MISSING_THRESHOLD': 0.05,           # Threshold for distinguishing low vs. high missingness
    'RANDOM_SEED': 42
}

def load_and_audit_data(filepath, id_col, target_col):
    """
    Loads dataset and analyzes missing data patterns.
    """
    if not os.path.exists(filepath):
        raise FileNotFoundError(f"Input file not found: {filepath}")
        
    data = pd.read_csv(filepath)
    print(f"[INFO] Dataset loaded. Shape: {data.shape}")
    
    # Separate identifiers and targets from features to be imputed
    # We only want to impute the predictors/covariates
    cols_to_exclude = [id_col, target_col]
    available_cols = [c for c in cols_to_exclude if c in data.columns]
    
    df_features = data.drop(columns=available_cols, errors='ignore')
    
    # Calculate missing rates
    missing_rate = df_features.isnull().mean()
    
    # Identify features based on missingness threshold
    feat_high_missing = missing_rate[missing_rate > CONFIG['MISSING_THRESHOLD']].index.tolist()
    feat_low_missing = missing_rate[(missing_rate > 0) & (missing_rate <= CONFIG['MISSING_THRESHOLD'])].index.tolist()
    
    print(f"[INFO] Missingness Audit:")
    print(f"       Features with > {CONFIG['MISSING_THRESHOLD']*100}% missing: {len(feat_high_missing)}")
    print(f"       Features with <= {CONFIG['MISSING_THRESHOLD']*100}% missing: {len(feat_low_missing)}")
    
    return data, df_features, feat_high_missing, feat_low_missing

def separate_feature_types(df, split_col_name):
    """
    Separates continuous and categorical features based on column order.
    Assumes continuous variables are to the left of 'split_col_name' and 
    categorical variables are to the right (inclusive).
    """
    if split_col_name not in df.columns:
        raise ValueError(f"Split column '{split_col_name}' not found in features.")
        
    all_feats = df.columns.tolist()
    split_index = df.columns.get_loc(split_col_name)
    
    # Define indices for continuous vs categorical
    # Note: Adjust slicing logic if your dataset structure differs
    cont_feat = all_feats[:split_index]
    class_feat = all_feats[split_index:]
    
    print(f"[INFO] Feature Type Separation:")
    print(f"       Continuous features: {len(cont_feat)}")
    print(f"       Categorical features: {len(class_feat)}")
    
    return cont_feat, class_feat

def execute_imputation(df, feat_low, feat_high, cont_feats, class_feats, seed):
    """
    Executes the imputation strategy.
    """
    df_imputed = df.copy()
    
    # ---------------------------------------------------------
    # 1. Low Missingness (Simple Imputation)
    # ---------------------------------------------------------
    
    # Categorical: Mode
    cols_class_low = [c for c in feat_low if c in class_feats]
    if cols_class_low:
        # Use first mode if multiple exist
        modes = df_imputed[cols_class_low].mode().iloc[0]
        df_imputed[cols_class_low] = df_imputed[cols_class_low].fillna(modes)
        
    # Continuous: Mean
    cols_cont_low = [c for c in feat_low if c in cont_feats]
    if cols_cont_low:
        means = df_imputed[cols_cont_low].mean()
        df_imputed[cols_cont_low] = df_imputed[cols_cont_low].fillna(means)
        
    print(f"[INFO] Completed simple imputation for {len(cols_class_low) + len(cols_cont_low)} features.")

    # ---------------------------------------------------------
    # 2. High Missingness (Iterative/Model-based Imputation)
    # ---------------------------------------------------------
    
    # Categorical: Iterative Logistic Regression
    cols_class_high = [c for c in feat_high if c in class_feats]
    if cols_class_high:
        print(f"[INFO] Starting iterative imputation for {len(cols_class_high)} categorical features...")
        # Note: Using a max_iter of 10 for efficiency
        imp_cat = IterativeImputer(
            estimator=LogisticRegression(max_iter=1000, n_jobs=-1), 
            max_iter=10, 
            random_state=seed
        )
        
        # Fit and transform
        data_imputed = imp_cat.fit_transform(df_imputed[cols_class_high])
        
        # Round to nearest integer to maintain categorical nature
        df_imputed[cols_class_high] = np.round(data_imputed)

    # Continuous: Iterative Bayesian Ridge (Default)
    cols_cont_high = [c for c in feat_high if c in cont_feats]
    if cols_cont_high:
        print(f"[INFO] Starting iterative imputation for {len(cols_cont_high)} continuous features...")
        imp_cont = IterativeImputer(max_iter=10, random_state=seed)
        df_imputed[cols_cont_high] = imp_cont.fit_transform(df_imputed[cols_cont_high])
        
    return df_imputed

def main():
    # 1. Load Data
    raw_data, df_features, missing_high, missing_low = load_and_audit_data(
        CONFIG['INPUT_FILE'], 
        CONFIG['ID_COLUMN'], 
        CONFIG['TARGET_COLUMN']
    )
    
    # 2. Identify Feature Types
    cont_features, class_features = separate_feature_types(
        df_features, 
        CONFIG['SPLIT_COLUMN']
    )
    
    # 3. Perform Imputation
    df_clean = execute_imputation(
        df_features, 
        missing_low, 
        missing_high, 
        cont_features, 
        class_features,
        CONFIG['RANDOM_SEED']
    )
    
    # 4. Reconstruct Dataset
    final_df = df_clean.copy()
    
    # Reattach ID if available
    if CONFIG['ID_COLUMN'] in raw_data.columns:
        final_df.insert(0, CONFIG['ID_COLUMN'], raw_data[CONFIG['ID_COLUMN']])
        
    # Reattach Target if available
    if CONFIG['TARGET_COLUMN'] in raw_data.columns:
        final_df[CONFIG['TARGET_COLUMN']] = raw_data[CONFIG['TARGET_COLUMN']]
    
    # 5. Save
    os.makedirs(os.path.dirname(CONFIG['OUTPUT_FILE']), exist_ok=True)
    final_df.to_csv(CONFIG['OUTPUT_FILE'], index=False)
    print(f"[SUCCESS] Processed data saved to: {CONFIG['OUTPUT_FILE']}")

if __name__ == "__main__":
    main()