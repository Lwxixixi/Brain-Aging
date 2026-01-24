"""
Prediction Visualization Module

This script generates scatter plots comparing Chronological Age vs. Predicted Age.
It includes:
1. Automatic calculation of MAE and Pearson's r.
2. Custom color mapping based on prediction error (distance from regression line).
3. Support for different organ systems with specific color palettes.
"""

import pandas as pd
import matplotlib.pyplot as plt
from scipy import stats
from matplotlib.lines import Line2D
import numpy as np
import os
from matplotlib.colors import LinearSegmentedColormap
import warnings

warnings.filterwarnings('ignore')

# =============================================================================
# Global Configuration
# =============================================================================
CONFIG = {
    # Input file (Result from brain_age_model.py or similar)
    # Ensure this CSV has 'Chronological_Age' and 'Predicted_Brain_Age' columns
    'INPUT_FILE': './results/disease_analysis/summary_predictions.csv',
    'OUTPUT_DIR': './figures/prediction_scatter_plots/',

    # Column Mapping
    'COL_TRUE': 'Chronological_Age',
    'COL_PRED': 'Predicted_Brain_Age',

    # Visual Settings
    'FONT_FAMILY': 'Times New Roman',
    'FONT_SIZE': 8,
    'LABEL_SIZE': 8,
    'TICK_SIZE': 8,
    'LEGEND_SIZE': 8,
    'FIG_SIZE': (8, 6),
    'DPI': 300,

    # Axis Limits settings
    'AGE_MIN': 40,
    'AGE_MAX': 90,
    'TICK_STEP': 10
}

# Color Palettes for different systems
COLOR_MAPS = {
    'Cardiovascular': ['#C00000', '#D67878', '#E4A6A6'],
    'Cognition': ['#5271BE', '#92A5D6', '#C2CDE8'],
    'Mental': ['#8C8C8C', '#BABABA', '#CDCDCD'],
    'Musculoskeletal': ['#E48B48', '#EBA875', '#F2C5A4'],
    'Pulmonary': ['#4CB290', '#76C4AA', '#A7D9C8'],
    'Brain_Vascular': ['#8A81BD', '#C4C0DE', '#E5E3F1'],
    # Custom Blue/Red maps are defined in code for 'Brain'
}


def setup_plot_style():
    plt.rcParams['font.size'] = CONFIG['FONT_SIZE']
    plt.rcParams['font.sans-serif'] = CONFIG['FONT_FAMILY']
    plt.rcParams['axes.unicode_minus'] = False


def get_brain_colors(distances, above_line):
    """
    Generates diverging colors (Red above line, Blue below line) for Brain system.
    """
    # Define custom colormaps
    cmap_blue = LinearSegmentedColormap.from_list('custom_blue', ['#E6E6E6', '#ABCAE7', '#6DA3D5', '#377EBF'])
    cmap_red = LinearSegmentedColormap.from_list('custom_red', ['#E7E5E3', '#FEC4A6', '#ED7657', '#B12D2D'])

    norm = plt.Normalize(distances.min(), distances.max())

    colors = [cmap_red(norm(dist)) if above else cmap_blue(norm(dist))
              for dist, above in zip(distances, above_line)]
    return colors


def get_system_colors(system_name, distances):
    """
    Generates gradient colors for other systems based on distance.
    """
    palette = COLOR_MAPS.get(system_name, ['#8C8C8C', '#BABABA', '#CDCDCD'])  # Default to grey
    cmap = LinearSegmentedColormap.from_list('custom_system', palette)
    norm = plt.Normalize(distances.min(), distances.max())
    return cmap(norm(distances))


def plot_prediction_scatter(df, system_name, group_name, output_dir):
    """
    Main plotting function.
    """
    x = df[CONFIG['COL_TRUE']]
    y = df[CONFIG['COL_PRED']]

    # 1. Calculate Metrics
    mae = np.mean(np.abs(y - x))
    r_value_corr = x.corr(y, method='pearson')

    print(f"[INFO] Plotting {group_name} - {system_name} | MAE: {mae:.4f} | R: {r_value_corr:.4f}")

    # 2. Linear Regression (for trend line)
    slope, intercept, _, _, _ = stats.linregress(x, y)
    line = slope * x + intercept

    # 3. Calculate Distances for Coloring
    # Vertical distance from the regression line
    distances = np.abs(y - line)
    above_line = y > line

    # 4. Determine Colors
    if 'Brain' in system_name:
        colors = get_brain_colors(distances, above_line)
    else:
        colors = get_system_colors(system_name, distances)

    # 5. Create Plot
    fig, ax = plt.subplots(figsize=CONFIG['FIG_SIZE'])

    # Scatter points
    ax.scatter(
        x, y,
        c=colors,
        alpha=0.6,
        s=150,
        label='_nolegend_'
    )

    # Trend line
    ax.plot(
        x, line,
        color='dimgray',
        linewidth=2,
        label='_nolegend_'
    )

    # Legend (Statistics only)
    legend_elements = [
        Line2D([0], [0], linestyle='None', marker=None, color='none', label=f'$r$ = {r_value_corr:.2f}'),
        Line2D([0], [0], linestyle='None', marker=None, color='none', label=f'MAE = {mae:.2f}')
    ]

    plt.legend(
        handles=legend_elements,
        loc='lower right',
        frameon=False,
        fontsize=CONFIG['LEGEND_SIZE']
    )

    # 6. Axis Formatting
    # Set limits based on group type (flexible logic)
    min_val, max_val = CONFIG['AGE_MIN'], CONFIG['AGE_MAX']
    tick_step = CONFIG['TICK_STEP']

    if '60_down' in group_name:
        max_val = 65
        tick_step = 5
    elif '60_up' in group_name:
        min_val = 50

    ax.set_xlim(left=min_val, right=max_val)
    ax.set_ylim(bottom=min_val, top=max_val)

    ax.xaxis.set_major_locator(plt.MultipleLocator(tick_step))
    ax.yaxis.set_major_locator(plt.MultipleLocator(tick_step))

    # Spines styling
    ax.spines['top'].set_visible(False)
    ax.spines['right'].set_visible(False)
    ax.spines['left'].set_linewidth(0.75)
    ax.spines['bottom'].set_linewidth(0.75)

    ax.tick_params(axis='both', width=0.75, length=6, labelsize=CONFIG['TICK_SIZE'])

    # Labels
    ax.set_xlabel('Chronological Age (years)', fontsize=CONFIG['LABEL_SIZE'])
    ax.set_ylabel('Predicted Age (years)', fontsize=CONFIG['LABEL_SIZE'])

    # 7. Save
    save_path = os.path.join(output_dir, f'{group_name}_{system_name}_scatter')
    os.makedirs(output_dir, exist_ok=True)

    plt.subplots_adjust(left=0.2, right=0.9, top=0.9, bottom=0.2)

    plt.savefig(save_path + '.png', dpi=CONFIG['DPI'], bbox_inches='tight')
    plt.savefig(save_path + '.pdf', format='pdf', bbox_inches='tight')

    plt.close()


def main():
    setup_plot_style()

    # -------------------------------------------------------------------------
    # Example: How to run for a specific file
    # -------------------------------------------------------------------------

    # Case 1: If you want to load a single specific file (like in your original code)
    # Update this path to your actual result file
    target_file = CONFIG['INPUT_FILE']

    if os.path.exists(target_file):
        df = pd.read_csv(target_file)

        # NOTE: Ensure column names match your CSV.
        # Your original code used 'true_age' and 'predicted_age'
        # If the file from brain_age_model.py uses different names, rename them here:
        if 'true_age' in df.columns:
            df.rename(columns={'true_age': CONFIG['COL_TRUE'], 'predicted_age': CONFIG['COL_PRED']}, inplace=True)

        # Define System and Group for labeling/coloring
        # You can loop this if you have multiple files
        system_name = 'Brain_Vascular'
        group_name = 'All'

        plot_prediction_scatter(df, system_name, group_name, CONFIG['OUTPUT_DIR'])

        print(f"[SUCCESS] Figure saved to {CONFIG['OUTPUT_DIR']}")
    else:
        print(f"[ERROR] Input file not found: {target_file}")


if __name__ == "__main__":
    main()