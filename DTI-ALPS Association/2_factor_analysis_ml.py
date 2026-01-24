"""
DTI-ALPS Influencing Factors Analysis using Machine Learning

This script performs:
1. Data preprocessing (Standardization & One-Hot Encoding).
2. Comparative analysis of 6 ML algorithms (XGBoost, LightGBM, CatBoost, RF, SVR, Linear).
3. Feature importance interpretation using SHAP values.

Dependencies: xgboost, lightgbm, catboost, shap, sklearn
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import shap
import os
import xgboost as xgb
import lightgbm as lgb
from catboost import CatBoostRegressor
from sklearn.svm import SVR
from sklearn.ensemble import RandomForestRegressor, GradientBoostingRegressor
from sklearn.linear_model import LinearRegression
from sklearn.preprocessing import StandardScaler
from sklearn.model_selection import train_test_split
from sklearn.inspection import permutation_importance

# Import custom utility functions
from utils_ml import evaluate_model

# =============================================================================
# Configuration
# =============================================================================
CONFIG = {
    'INPUT_FILE': './data/processed_dataset.csv',  # Use the output from step 01
    'RESULT_DIR': './results/ml_comparison/',
    'FIGURE_DIR': './figures/shap_plots/',
    'TARGET_COL': 'ALPS_index',
    'ID_COL': 'eid',
    'SPLIT_FEATURE': 'Type_tobacco',  # Feature used to split continuous/categorical
    'TEST_SIZE': 0.2,
    'RANDOM_STATE': 42,
    'FONTS': 'Times New Roman'
}

# Plotting setup
plt.rcParams['font.sans-serif'] = CONFIG['FONTS']
plt.rcParams['axes.unicode_minus'] = False


def preprocess_data(df, target_col, id_col, split_feature):
    """
    Standardizes continuous variables and One-Hot Encodes categorical variables.
    """
    # Remove ID
    if id_col in df.columns:
        df = df.drop(columns=[id_col])

    # Identify feature types based on column position (as per your logic)
    all_cols = [c for c in df.columns if c != target_col]
    target_idx = df.columns.get_loc(split_feature)

    # Assuming columns before split_feature are continuous, and after are categorical
    # Note: Adjust logic if column order changes
    cont_feat = [c for c in all_cols if df.columns.get_loc(c) < target_idx]
    class_feat = [c for c in all_cols if df.columns.get_loc(c) >= target_idx]

    # 1. Standardization
    scaler = StandardScaler()
    df[cont_feat] = scaler.fit_transform(df[cont_feat])

    # 2. One-Hot Encoding
    df = pd.get_dummies(df, columns=class_feat, drop_first=True)

    return df


def get_models_zoo():
    """
    Returns a dictionary of initialized models with hyperparameters.
    """
    models = {
        'XGBoost': xgb.XGBRegressor(
            n_estimators=600, learning_rate=0.01, max_depth=8,
            subsample=0.9, colsample_bytree=0.7,
            reg_alpha=0.01, reg_lambda=0.001,
            gamma=0.1, min_child_weight=5,
            n_jobs=-1, random_state=CONFIG['RANDOM_STATE']
        ),
        'LightGBM': lgb.LGBMRegressor(
            n_estimators=600, learning_rate=0.01,
            n_jobs=-1, random_state=CONFIG['RANDOM_STATE'], verbose=-1
        ),
        'CatBoost': CatBoostRegressor(
            n_estimators=600, learning_rate=0.01,
            verbose=0, random_state=CONFIG['RANDOM_STATE'], allow_writing_files=False
        ),
        'GradientBoosting': GradientBoostingRegressor(
            n_estimators=600, learning_rate=0.01,
            random_state=CONFIG['RANDOM_STATE']
        ),
        'RandomForest': RandomForestRegressor(
            n_estimators=100, n_jobs=-1,
            random_state=CONFIG['RANDOM_STATE']
        ),
        'SVR': SVR(kernel='rbf', C=1.0, epsilon=0.1),
        'LinearRegression': LinearRegression()
    }
    return models


def run_shap_analysis(model, X_train, model_name, out_dir):
    """
    Calculates and plots SHAP values.
    """
    print(f"[INFO] Running SHAP analysis for {model_name}...")

    # Select Explainer based on model type
    if model_name in ['XGBoost', 'LightGBM', 'CatBoost', 'RandomForest', 'GradientBoosting']:
        explainer = shap.TreeExplainer(model)
    elif model_name in ['LinearRegression']:
        explainer = shap.LinearExplainer(model, X_train)
    else:
        print(f"[WARN] SHAP not implemented for {model_name} in this script.")
        return

    # Calculate SHAP values
    shap_values = explainer.shap_values(X_train)

    # 1. Summary Plot
    plt.figure()
    shap.summary_plot(shap_values, X_train, show=False, max_display=15)
    plt.savefig(os.path.join(out_dir, f'shap_summary_{model_name}.pdf'), bbox_inches='tight', dpi=300)
    plt.close()

    # 2. Save SHAP values
    shap_df = pd.DataFrame(shap_values, columns=X_train.columns)
    shap_df.to_csv(os.path.join(out_dir, f'shap_values_{model_name}.csv'), index=False)

    print(f"[SUCCESS] SHAP plots and data saved for {model_name}.")


def main():
    # Setup directories
    os.makedirs(CONFIG['RESULT_DIR'], exist_ok=True)
    os.makedirs(CONFIG['FIGURE_DIR'], exist_ok=True)

    # 1. Load and Preprocess
    print("[INFO] Loading data...")
    raw_data = pd.read_csv(CONFIG['INPUT_FILE'])

    # Separate Features and Target
    df_processed = preprocess_data(
        raw_data.copy(),
        CONFIG['TARGET_COL'],
        CONFIG['ID_COL'],
        CONFIG['SPLIT_FEATURE']
    )

    X = df_processed.drop(columns=[CONFIG['TARGET_COL']])
    y = df_processed[CONFIG['TARGET_COL']]

    # 2. Split Data
    print("[INFO] Splitting data...")
    X_train, X_test, y_train, y_test = train_test_split(
        X, y, test_size=CONFIG['TEST_SIZE'], random_state=CONFIG['RANDOM_STATE']
    )

    # Save split datasets for reproducibility
    X_train.to_csv(os.path.join(CONFIG['RESULT_DIR'], 'train_set.csv'), index=False)
    X_test.to_csv(os.path.join(CONFIG['RESULT_DIR'], 'test_set.csv'), index=False)

    # 3. Model Training & Comparison
    models = get_models_zoo()
    results = []

    best_model = None
    best_mae = float('inf')
    best_model_name = ''

    for name, model in models.items():
        print(f"[INFO] Training {name}...")
        model.fit(X_train, y_train)

        # Evaluate
        metrics = evaluate_model(model, X_test, y_test, name)
        results.append(metrics)
        print(f"       -> MAE: {metrics['MAE']:.4f}, R2: {metrics['R2']:.4f}")

        # Track best model (Minimize MAE)
        if metrics['MAE'] < best_mae:
            best_mae = metrics['MAE']
            best_model = model
            best_model_name = name

    # Save comparison results
    results_df = pd.DataFrame(results)
    results_df.to_csv(os.path.join(CONFIG['RESULT_DIR'], 'model_performance_comparison.csv'), index=False)
    print("\n[RESULT] Model comparison completed. Best model: ", best_model_name)

    # 4. Feature Importance & SHAP (for the best model)
    # Usually we interpret the best performing model (XGBoost in your paper)
    run_shap_analysis(best_model, X_train, best_model_name, CONFIG['FIGURE_DIR'])

    # Optional: Feature Importance for SVR/Linear if needed (simplified)
    if 'SVR' in models:
        # Permutation importance for SVR
        print("[INFO] Calculating Permutation Importance for SVR...")
        perm_importance = permutation_importance(models['SVR'], X_test, y_test, n_repeats=5, random_state=42)
        perm_df = pd.DataFrame({
            'Feature': X.columns,
            'Importance': perm_importance.importances_mean
        }).sort_values(by='Importance', ascending=False)
        perm_df.to_csv(os.path.join(CONFIG['RESULT_DIR'], 'feature_importance_SVR.csv'), index=False)


if __name__ == "__main__":
    main()