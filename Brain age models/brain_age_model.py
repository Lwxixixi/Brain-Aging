"""
Brain Age Modeling Module

This script defines the BrainAgeModel class, which encapsulates the entire workflow:
1. Training: Normative modeling on healthy controls using XGBoost (10-Fold CV).
2. Bias Correction: Learning linear bias (GAP ~ Age) from healthy controls.
3. Prediction: Applying the trained ensemble and bias correction to new data.
4. Artifact Management: Saving/Loading models, scalers, and feature lists.
"""

import os
import pickle
import numpy as np
import pandas as pd
from xgboost import XGBRegressor
from sklearn.preprocessing import StandardScaler
from sklearn.model_selection import KFold
from sklearn.linear_model import LinearRegression
from sklearn.metrics import mean_absolute_error, r2_score
import warnings

# Suppress warnings for cleaner output
warnings.filterwarnings('ignore')


class BrainAgeModel:
    def __init__(self, model_dir='./models/brain_age_model/', n_folds=10, seed=27):
        """
        Initialize the Brain Age Model manager.
        """
        self.model_dir = model_dir
        self.n_folds = n_folds
        self.seed = seed

        # Core components
        self.scaler = StandardScaler()
        self.bias_corrector = LinearRegression()
        self.features = []
        self.models = []

        # Create directory for artifacts
        os.makedirs(self.model_dir, exist_ok=True)

    def train(self, df, id_col, age_col, disease_status_col):
        """
        Trains the normative model using Healthy Controls (disease_status_col == 0).
        Saves all artifacts (scaler, models, bias corrector) to disk.
        """
        print(f"[INFO] Starting Normative Model Training...")

        # 1. Filter Healthy Controls
        df_healthy = df[df[disease_status_col] == 0].reset_index(drop=True)
        print(f"[INFO] Healthy Control Sample Size: N={len(df_healthy)}")

        # 2. Define Feature List (Exclude metadata columns)
        cols_to_exclude = [id_col, age_col, disease_status_col]
        self.features = [c for c in df_healthy.columns if c not in cols_to_exclude]

        # Save feature list to ensure consistency during prediction
        self._save_artifact('feature_names.pkl', self.features)

        # Prepare Training Data
        X = df_healthy[self.features].values
        y = df_healthy[age_col].values

        # 3. Standardization
        X_scaled = self.scaler.fit_transform(X)
        self._save_artifact('scaler.pkl', self.scaler)

        # 4. 10-Fold Cross-Validation Training
        kf = KFold(n_splits=self.n_folds, shuffle=True, random_state=self.seed)

        # Array to store Out-Of-Fold (OOF) predictions for bias correction
        oof_predictions = np.zeros(len(df_healthy))
        self.models = []

        print(f"[INFO] Training XGBoost Ensemble ({self.n_folds} folds)...")
        for fold, (train_idx, val_idx) in enumerate(kf.split(X_scaled)):
            X_train, X_val = X_scaled[train_idx], X_scaled[val_idx]
            y_train, y_val = y[train_idx], y[val_idx]

            # Initialize Model (Hyperparameters can be tuned)
            model = XGBRegressor(
                n_estimators=1000,
                learning_rate=0.01,
                max_depth=5,
                subsample=0.8,
                colsample_bytree=0.8,
                n_jobs=-1,
                random_state=self.seed,
                early_stopping_rounds=20
            )

            # Fit Model
            model.fit(
                X_train, y_train,
                eval_set=[(X_val, y_val)],
                eval_metric='mae',
                verbose=False
            )

            self.models.append(model)

            # Save individual fold model
            self._save_artifact(f'xgboost_fold_{fold + 1}.pkl', model)

            # Predict validation set for OOF
            fold_preds = model.predict(X_val)
            oof_predictions[val_idx] = fold_preds

            mae = mean_absolute_error(y_val, fold_preds)
            print(f"       Fold {fold + 1} MAE: {mae:.4f}")

        # 5. Train Bias Correction Model
        # Logic: We model the systematic error (BAG_Raw) as a function of Chronological Age
        # Formula: BAG_Raw = Slope * Age + Intercept
        raw_gap = oof_predictions - y
        self.bias_corrector.fit(y.reshape(-1, 1), raw_gap)

        self._save_artifact('bias_correction.pkl', self.bias_corrector)

        print(f"[INFO] Training Complete.")
        print(
            f"[INFO] Bias Params -> Slope: {self.bias_corrector.coef_[0]:.4f}, Intercept: {self.bias_corrector.intercept_:.4f}")

    def predict(self, df, id_col, age_col):
        """
        Predicts Brain Age for a new dataset using the pre-trained ensemble.
        Applies Bias Correction automatically.
        """
        # Load artifacts if not already in memory
        if not self.models:
            if not self._load_artifacts():
                raise RuntimeError("Model artifacts not found. Please train the model first.")

        # Check for missing columns
        missing_feats = [f for f in self.features if f not in df.columns]
        if missing_feats:
            raise ValueError(f"Input dataframe is missing features: {missing_feats}")

        # Prepare Data
        X = df[self.features].values
        # Apply the SAME scaler used during training
        X_scaled = self.scaler.transform(X)

        # Ensemble Prediction (Average of 10 folds)
        print(f"[INFO] Predicting for N={len(df)} samples...")
        preds_matrix = np.zeros((len(df), len(self.models)))

        for i, model in enumerate(self.models):
            preds_matrix[:, i] = model.predict(X_scaled)

        # 1. Predicted Brain Age (Uncorrected)
        predicted_age = np.mean(preds_matrix, axis=1)

        # 2. Raw Brain Age Gap
        chronological_age = df[age_col].values
        raw_bag = predicted_age - chronological_age

        # 3. Bias Correction
        # Calculate expected bias based on chronological age
        expected_bias = self.bias_corrector.predict(chronological_age.reshape(-1, 1))

        # Corrected BAG = Raw BAG - Expected Bias
        corrected_bag = raw_bag - expected_bias

        # Construct Result DataFrame
        results = pd.DataFrame({
            id_col: df[id_col].values,
            'Chronological_Age': chronological_age,
            'Predicted_Brain_Age': predicted_age,
            'BAG_Raw': raw_bag,
            'BAG_Corrected': corrected_bag
        })

        return results

    def _save_artifact(self, filename, obj):
        """Helper to save pickle objects."""
        with open(os.path.join(self.model_dir, filename), 'wb') as f:
            pickle.dump(obj, f)

    def _load_artifacts(self):
        """Helper to load all saved artifacts."""
        try:
            print("[INFO] Loading model artifacts...")
            with open(os.path.join(self.model_dir, 'feature_names.pkl'), 'rb') as f:
                self.features = pickle.load(f)
            with open(os.path.join(self.model_dir, 'scaler.pkl'), 'rb') as f:
                self.scaler = pickle.load(f)
            with open(os.path.join(self.model_dir, 'bias_correction.pkl'), 'rb') as f:
                self.bias_corrector = pickle.load(f)

            self.models = []
            for i in range(1, self.n_folds + 1):
                path = os.path.join(self.model_dir, f'xgboost_fold_{i}.pkl')
                with open(path, 'rb') as f:
                    self.models.append(pickle.load(f))
            return True
        except FileNotFoundError:
            return False


# =============================================================================
# Execution Block: Training Mode
# =============================================================================
if __name__ == "__main__":
    # Configuration for Training
    CONFIG = {
        'TRAIN_FILE': './data/dataset_processed.csv',
        'ID_COL': 'eid',
        'AGE_COL': 'Age',
        'DISEASE_COL': 'Major_disease_status'  # 0=Healthy, 1=Disease
    }

    if os.path.exists(CONFIG['TRAIN_FILE']):
        df = pd.read_csv(CONFIG['TRAIN_FILE'])
        df.dropna(subset=[CONFIG['AGE_COL']], inplace=True)

        # Initialize and Train
        model_system = BrainAgeModel()
        model_system.train(
            df=df,
            id_col=CONFIG['ID_COL'],
            age_col=CONFIG['AGE_COL'],
            disease_status_col=CONFIG['DISEASE_COL']
        )
    else:
        print(f"[WARN] Training file not found at {CONFIG['TRAIN_FILE']}. Please check path.")