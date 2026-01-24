"""
Machine Learning Utility Module

This module provides helper functions for:
1. Model training and evaluation (XGBoost specific and general).
2. Feature importance analysis (SHAP and Gain).
3. Visualization of model results and interpretability.

Dependencies: pandas, numpy, sklearn, xgboost, shap, matplotlib
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import shap
import warnings

from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.preprocessing import MinMaxScaler, StandardScaler
from sklearn.model_selection import RandomizedSearchCV
from xgboost import XGBRegressor

# Suppress warnings for cleaner output
warnings.filterwarnings('ignore')

# Set plotting style settings globally
plt.rcParams['font.sans-serif'] = ['Times New Roman']
plt.rcParams['axes.unicode_minus'] = False

# =============================================================================
# 1. Model Training & Evaluation
# =============================================================================

def train_xgboost_model(params, X_train, y_train, X_valid, y_valid, verbose=False):
    """
    Trains an XGBoost Regressor with early stopping.
    """
    xgb_model = XGBRegressor(**params)
    
    xgb_model.fit(
        X_train, y_train,
        early_stopping_rounds=10,
        eval_set=[(X_valid, y_valid)],
        verbose=verbose
    )
    return xgb_model

def evaluate_model_performance(model, X_test, y_test):
    """
    Evaluates regression model performance.
    Returns a dictionary with MAE, RMSE, and R2.
    """
    predictions = model.predict(X_test)
    
    mae = mean_absolute_error(y_test, predictions)
    mse = mean_squared_error(y_test, predictions)
    rmse = np.sqrt(mse)
    r2 = r2_score(y_test, predictions)
    
    return {
        'MAE': mae,
        'RMSE': rmse,
        'R2': r2
    }


# =============================================================================
# 2. Feature Importance & Selection
# =============================================================================

def extract_feature_importance(model, feature_names):
    """
    Extracts native feature importance (Gain/Weight) from XGBoost model.
    """
    # Set feature names for the booster
    model.get_booster().feature_names = list(feature_names)
    
    # Get importance
    importances = model.feature_importances_
    
    df_imp = pd.DataFrame({
        'Feature': feature_names,
        'Importance': importances
    })
    
    # Normalize importance (0-1) for better visualization
    scaler = MinMaxScaler()
    df_imp['Normalized_Importance'] = scaler.fit_transform(df_imp[['Importance']])
    
    # Sort
    df_imp = df_imp.sort_values(by='Importance', ascending=False).reset_index(drop=True)
    
    return df_imp

def calculate_shap_importance(model, X_data):
    """
    Calculates mean absolute SHAP values for global feature importance.
    """
    explainer = shap.TreeExplainer(model)
    shap_values = explainer.shap_values(X_data)
    
    # Calculate mean absolute SHAP value for each feature
    mean_abs_shap = np.mean(np.abs(shap_values), axis=0)
    
    df_shap = pd.DataFrame({
        'Feature': X_data.columns,
        'Mean_Abs_SHAP': mean_abs_shap
    })
    
    df_shap = df_shap.sort_values(by='Mean_Abs_SHAP', ascending=False).reset_index(drop=True)
    
    return df_shap, shap_values

def recursive_feature_addition(import_df, df_train, df_val, target_col, params, max_feats=50):
    """
    Iteratively adds top features and calculates MAE to find the optimal feature set.
    """
    mae_history = []
    
    # Sort features by importance (from import_df)
    sorted_features = import_df['Feature'].tolist()
    
    limit = min(len(sorted_features), max_feats)
    
    print(f"[INFO] Starting Recursive Feature Addition for top {limit} features...")
    
    for i in range(limit):
        current_feats = sorted_features[:i+1]
        
        X_train_sub = df_train[current_feats]
        y_train = df_train[target_col]
        X_val_sub = df_val[current_feats]
        y_val = df_val[target_col]
        
        # Train temp model
        model = XGBRegressor(**params)
        model.fit(X_train_sub, y_train, verbose=False)
        
        # Evaluate
        metrics = evaluate_model_performance(model, X_val_sub, y_val)
        
        metrics['Num_Features'] = i + 1
        metrics['Added_Feature'] = sorted_features[i]
        mae_history.append(metrics)
        
        if (i + 1) % 5 == 0:
            print(f"       Features: {i+1}, MAE: {metrics['MAE']:.5f}")

    return pd.DataFrame(mae_history)

# =============================================================================
# 3. Visualization
# =============================================================================

def plot_dual_axis_importance(mae_df, top_n=25, save_path=None):
    """
    Plots Feature Importance (Bar) and MAE change (Line) on dual axes.
    """
    plot_data = mae_df.head(top_n)
    
    features = plot_data['Feature']
    # Use Normalized importance if available, else generic importance
    if 'Normalized_Importance' in plot_data.columns:
        importance = plot_data['Normalized_Importance']
    elif 'Mean_Abs_SHAP' in plot_data.columns:
        importance = plot_data['Mean_Abs_SHAP']
    else:
        importance = plot_data['Importance'] # Fallback
        
    mae_values = plot_data['MAE']
    
    fig, ax1 = plt.subplots(figsize=(12, 6))
    
    # Bar plot for Importance (Left Axis)
    colors = plt.cm.RdPu(np.linspace(0.8, 0.2, top_n)) # Gradient color
    ax1.bar(features, importance, color=colors, alpha=0.8, label='Importance')
    ax1.set_ylabel('Relative Importance', fontweight='bold', fontsize=12)
    ax1.set_xlabel('Predictors', fontweight='bold', fontsize=12)
    ax1.tick_params(axis='x', rotation=45)
    
    # Line plot for MAE (Right Axis)
    ax2 = ax1.twinx()
    ax2.plot(features, mae_values, color='black', marker='o', linewidth=2, linestyle='--', label='MAE')
    ax2.set_ylabel('Mean Absolute Error (MAE)', fontweight='bold', fontsize=12)
    
    # Adjust layout
    plt.title(f'Top {top_n} Features: Importance vs. Predictive Power', fontsize=14)
    plt.tight_layout()
    
    if save_path:
        plt.savefig(save_path, dpi=300)
        print(f"[INFO] Plot saved to {save_path}")
    
    plt.close()

def plot_shap_summary(model, X_data, save_path=None, max_display=20):
    """
    Generates SHAP summary plot (Beeswarm).
    """
    explainer = shap.TreeExplainer(model)
    shap_values = explainer.shap_values(X_data)
    
    plt.figure(figsize=(10, 8))
    shap.summary_plot(shap_values, X_data, max_display=max_display, show=False)
    
    if save_path:
        plt.savefig(save_path, dpi=300, bbox_inches='tight')
        print(f"[INFO] SHAP summary plot saved to {save_path}")
        
    plt.close()

def plot_partial_dependence(model, X_data, feature_name, save_path=None, color='#1f77b4'):
    """
    Plots SHAP partial dependence for a single feature.
    """
    explainer = shap.TreeExplainer(model)
    shap_values = explainer(X_data)
    
    plt.figure(figsize=(8, 6))
    
    # Create dependence plot
    # Note: We access the axes to customize colors if needed
    shap.dependence_plot(
        feature_name, 
        shap_values.values, 
        X_data, 
        interaction_index=None, 
        show=False,
        ax=plt.gca()
    )
    
    # Customize style
    plt.gca().collections[0].set_color(color)
    plt.ylabel(f'SHAP value for {feature_name}', fontsize=12)
    plt.grid(True, linestyle='--', alpha=0.5)
    
    if save_path:
        plt.savefig(save_path, dpi=300)
        # Also save as PDF for vector graphics
        plt.savefig(save_path.replace('.png', '.pdf'), format='pdf')
        print(f"[INFO] Dependence plot saved to {save_path}")
        
    plt.close()

def standardize_features(df):
    """
    Standardizes continuous features (Z-score).
    """
    # Identify continuous columns (float/int) vs categorical (object/category)
    # This is a basic heuristic; for production, explicit lists are safer.
    continuous_vars = df.select_dtypes(include=['float64', 'int64']).columns
    
    if len(continuous_vars) > 0:
        scaler = StandardScaler()
        df[continuous_vars] = scaler.fit_transform(df[continuous_vars])
        
    return df