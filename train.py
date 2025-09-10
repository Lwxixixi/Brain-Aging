import pandas as pd
import numpy as np
from xgboost import XGBRegressor
from sklearn.metrics import mean_absolute_error, r2_score, mean_squared_error
import os
from sklearn.preprocessing import StandardScaler
from sklearn.model_selection import KFold
import pickle
import warnings
warnings.filterwarnings('ignore')

original_data = pd.read_csv('data/xxxx.csv')
all_data = original_data.dropna(subset=['Age'], inplace=False)

healthy_data = all_data.query('disease == 0')
sample_healthy = len(healthy_data)

result_list = []

continuous_vars_healthy = []

scaler = StandardScaler()
x_healthy[continuous_vars_healthy] = scaler.fit_transform(x_healthy[continuous_vars_healthy])

scaler_save_path = 'scaler'
os.makedirs(scaler_save_path, exist_ok=True)

scaler_save_path = os.path.join(scaler_save_path, 'scaler.pkl')
with open(scaler_save_path, 'wb') as f:
    pickle.dump(scaler, f)

x_healthy = x_healthy.values
y_healthy = y_healthy.values

kf = KFold(n_splits=10, shuffle=True, random_state=27)

model_save_path = 'models'
os.makedirs(model_save_path, exist_ok=True)

for fold, (train_index, test_index) in enumerate(kf.split(x_healthy)):
    x_train_healthy, x_test_healthy = x_healthy[train_index], x_healthy[test_index]
    y_train_healthy, y_test_healthy = y_healthy[train_index], y_healthy[test_index]

    ids_healthy_train, ids_healthy_test = ids_healthy[train_index], ids_healthy[test_index]

    # 训练xgboost模型
    model = XGBRegressor(seed=27,
                         alpha=0.1,
                         max_depth=3,
                         early_stopping_rounds=10,
                         eval_metric='mae')

    model.fit(x_train_healthy, y_train_healthy, eval_set=[(x_test_healthy, y_test_healthy)], verbose=False)

    model_filename = os.path.join(model_save_path, f'model_fold_{fold + 1}.pkl')
    with open(model_filename, 'wb') as f:
        pickle.dump(model, f)

    y_pred_healthy = model.predict(x_test_healthy)

    mse_healthy = mean_squared_error(y_test_healthy, y_pred_healthy)
    mae_healthy = mean_absolute_error(y_test_healthy, y_pred_healthy)
    r2_healthy = r2_score(y_test_healthy, y_pred_healthy)

    mse_healthy_list.append(mse_healthy)
    mae_healthy_list.append(mae_healthy)
    r2_healthy_list.append(r2_healthy)

    print(f'Fold {fold + 1}: MAE (Healthy)={mae_healthy:.4f}')
