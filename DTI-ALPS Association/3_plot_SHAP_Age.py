"""
Visualization Analysis Module

This script generates publication-ready figures for:
1. Age-related trajectories of the target index (Line plot with Confidence Intervals).
2. Non-linear relationship between Age and the target index using SHAP values (Scatter plot).

Dependencies: pandas, matplotlib, seaborn
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
from matplotlib.ticker import FormatStrFormatter, MultipleLocator
import os
import warnings

# Suppress warnings for cleaner output
warnings.filterwarnings('ignore')

# =============================================================================
# Global Configuration
# =============================================================================
CONFIG = {
    # File Paths (Generic Placeholders)
    'INPUT_DATA': './data/study_cohort_data.csv',  # Main dataset
    'SHAP_DIR': './results/shap_analysis/',  # Directory containing SHAP CSV files
    'OUTPUT_DIR': './figures/publication_plots/',  # Output directory for figures

    # File Naming Patterns for SHAP values
    # Expected format example: 'shap_values_Female.csv'
    'SHAP_FILE_PATTERN': 'shap_values_{group}.csv',

    # Column Mapping
    'COL_AGE': 'Age',
    'COL_TARGET': 'ALPS',  # Target variable (e.g., ALPS index)
    'COL_SEX': 'Sex',  # Sex column (0/1)

    # Visual Style Settings
    'FONT_FAMILY': 'Times New Roman',
    'LABEL_SIZE': 14,
    'TICK_SIZE': 12,
    'FIG_SIZE': (5, 3.5),

    # Color Palette
    'COLORS': {
        'Female': '#F5867F',  # Light Red/Pink
        'Male': '#6B98C4',  # Light Blue
        'Overall': '#FFBC80',  # Orange
        'Ref_Line': 'darkgrey'  # Reference lines
    }
}


def setup_plot_environment():
    """Configures global matplotlib settings and creates output directories."""
    plt.rcParams['font.sans-serif'] = CONFIG['FONT_FAMILY']
    plt.rcParams['axes.unicode_minus'] = False

    if not os.path.exists(CONFIG['OUTPUT_DIR']):
        os.makedirs(CONFIG['OUTPUT_DIR'])
        print(f"[INFO] Created output directory: {CONFIG['OUTPUT_DIR']}")


# =============================================================================
# Plot 1: Age vs Target Trajectory (Line Plot with CI)
# =============================================================================
def plot_age_trajectory(df):
    """
    Generates a line plot showing the mean target value across age groups
    with 95% confidence intervals, stratified by gender.
    """
    print("[INFO] Generating Age vs Target Trajectory Plot...")

    # Create a copy for plotting to avoid modifying the original dataframe
    plot_df = df.copy()

    # Map numeric sex to labels
    plot_df['Gender_Label'] = plot_df[CONFIG['COL_SEX']].apply(lambda x: 'Female' if x == 0 else 'Male')

    plt.figure(figsize=CONFIG['FIG_SIZE'])

    # 1. Plot Gender-stratified data (Mean + 95% CI)
    sns.lineplot(
        x=CONFIG['COL_AGE'],
        y=CONFIG['COL_TARGET'],
        hue='Gender_Label',
        data=plot_df,
        palette=[CONFIG['COLORS']['Female'], CONFIG['COLORS']['Male']],
        linewidth=1.5
    )

    # 2. Plot Overall Trend (Dashed Line)
    sns.lineplot(
        x=plot_df[CONFIG['COL_AGE']],
        y=plot_df[CONFIG['COL_TARGET']],
        color=CONFIG['COLORS']['Overall'],
        linestyle='--',
        linewidth=1.5,
        label='Overall'
    )

    # 3. Aesthetics & Formatting
    ax = plt.gca()
    sns.despine(top=True, right=True)  # Remove top and right box lines

    # Labels
    plt.xlabel('Chronological Age (years)', fontsize=CONFIG['LABEL_SIZE'], fontweight='bold')
    plt.ylabel('DTI-ALPS Index', fontsize=CONFIG['LABEL_SIZE'], fontweight='bold')

    # Axis Limits and Ticks
    plt.xlim(left=43, right=84)
    ax.xaxis.set_major_locator(MultipleLocator(5))

    # Adjust Y-axis (Customize these limits based on your data range)
    ax.set_ylim(bottom=1, top=2)
    ax.yaxis.set_major_locator(MultipleLocator(0.2))
    ax.yaxis.set_major_formatter(FormatStrFormatter('%.2f'))

    # Tick styling
    plt.xticks(fontsize=CONFIG['TICK_SIZE'])
    plt.yticks(fontsize=CONFIG['TICK_SIZE'])
    ax.tick_params(axis='both', width=0.5, length=6)

    # Spines styling
    ax.spines['bottom'].set_linewidth(0.5)
    ax.spines['left'].set_linewidth(0.5)

    # Legend
    plt.legend(fontsize=CONFIG['LABEL_SIZE'] - 2, loc='upper right', frameon=False)

    # Layout Adjustment
    plt.subplots_adjust(left=0.2, right=0.9, top=0.9, bottom=0.2)

    # Save
    save_path = os.path.join(CONFIG['OUTPUT_DIR'], 'Figure_Age_Trajectory.pdf')
    plt.savefig(save_path, format='pdf', dpi=300)
    plt.show()
    print(f"[SUCCESS] Plot saved to {save_path}")


# =============================================================================
# Plot 2: Age vs SHAP Value (Scatter Plot)
# =============================================================================
def plot_age_shap_scatter(df):
    """
    Generates a scatter plot of SHAP values for Age, illustrating the
    non-linear contribution of Age to the target variable.
    """
    print("[INFO] Generating Age vs SHAP Value Scatter Plot...")

    plt.figure(figsize=CONFIG['FIG_SIZE'])
    ax = plt.gca()

    # Define groups to iterate over
    groups = [
        {'label': 'Female', 'sex_val': 0, 'file_suffix': 'Female'},
        {'label': 'Male', 'sex_val': 1, 'file_suffix': 'Male'}
    ]

    data_plotted = False

    for group in groups:
        label = group['label']

        # Construct filename dynamically
        filename = CONFIG['SHAP_FILE_PATTERN'].format(group=group['file_suffix'])
        shap_file_path = os.path.join(CONFIG['SHAP_DIR'], filename)

        if os.path.exists(shap_file_path):
            data_plotted = True
            shap_data = pd.read_csv(shap_file_path)

            # Filter raw data for this group to match x-axis (Age)
            # IMPORTANT: Ensure the SHAP file rows align exactly with this filtered raw data
            raw_group_data = df[df[CONFIG['COL_SEX']] == group['sex_val']].reset_index(drop=True)

            # Check for alignment
            if len(raw_group_data) == len(shap_data):
                x_age = raw_group_data[CONFIG['COL_AGE']]

                # Assuming the SHAP file has a column named after the feature (e.g., 'Age')
                y_shap = shap_data[CONFIG['COL_AGE']]

                # Scatter Plot
                plt.scatter(
                    x_age, y_shap,
                    alpha=0.6, s=15,
                    color=CONFIG['COLORS'][label],
                    label=label,
                    edgecolors='none'
                )
            else:
                print(f"[WARNING] Row count mismatch for {label}. Raw: {len(raw_group_data)}, SHAP: {len(shap_data)}")
        else:
            print(f"[WARNING] SHAP file not found: {shap_file_path}")

    if not data_plotted:
        print("[ERROR] No SHAP data found. Skipping plot generation.")
        return

    # Reference Line at y=0
    plt.axhline(y=0, color=CONFIG['COLORS']['Ref_Line'], linestyle='--', linewidth=0.8)

    # Labels
    plt.xlabel('Chronological Age (years)', fontsize=CONFIG['LABEL_SIZE'], fontweight='bold')
    plt.ylabel('SHAP value for Age', fontsize=CONFIG['LABEL_SIZE'], fontweight='bold')

    # Axis Limits and Ticks
    plt.xlim(left=43, right=84)
    ax.xaxis.set_major_locator(MultipleLocator(5))

    # Adjust Y-axis (Customize based on SHAP value range)
    plt.ylim(bottom=-0.15, top=0.15)
    ax.yaxis.set_major_locator(MultipleLocator(0.05))

    plt.xticks(fontsize=CONFIG['TICK_SIZE'])
    plt.yticks(fontsize=CONFIG['TICK_SIZE'])

    # Spines styling
    sns.despine(top=True, right=True)
    ax.tick_params(axis='both', width=0.5, length=3)
    ax.spines['bottom'].set_linewidth(0.5)
    ax.spines['left'].set_linewidth(0.5)

    # Layout
    plt.subplots_adjust(left=0.25, right=0.95, top=0.9, bottom=0.25)

    # Save
    save_path = os.path.join(CONFIG['OUTPUT_DIR'], 'Figure_Age_SHAP_Scatter.pdf')
    plt.savefig(save_path, format='pdf', dpi=300)
    plt.show()
    print(f"[SUCCESS] Plot saved to {save_path}")


def main():
    # 1. Setup Environment
    setup_plot_environment()

    # 2. Load Data
    if os.path.exists(CONFIG['INPUT_DATA']):
        df = pd.read_csv(CONFIG['INPUT_DATA'])
        print(f"[INFO] Dataset loaded successfully. Shape: {df.shape}")

        # 3. Generate Visualizations
        plot_age_trajectory(df)
        plot_age_shap_scatter(df)

    else:
        print(f"[ERROR] Input data file not found at: {CONFIG['INPUT_DATA']}")


if __name__ == "__main__":
    main()