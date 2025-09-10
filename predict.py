import os
import pickle
import pandas as pd
from sklearn.metrics import mean_absolute_error, r2_score, mean_squared_error
import numpy as np

model_folder = "models/"

with open('scaler/scaler.pkl', 'rb') as f:
    loaded_scaler = pickle.load(f)

save_folder = 'result'
os.makedirs(save_folder, exist_ok=True)

disease_group = 'XXX'
disease_data = pd.read_csv('xxxx.csv')

x_disease = disease_data.drop(columns=['id','age'])
y_disease = disease_data['Age']

continuous_vars_disease = []
x_disease[continuous_vars_disease] = loaded_scaler.transform(x_disease[continuous_vars_disease])

for model_file in os.listdir(model_folder):

    if model_file.endswith(".pkl"):
        model_path = os.path.join(model_folder, model_file)

        with open(model_path, "rb") as file:

            model = pickle.load(file)
            y_pred = model.predict(x_disease)
            mae = mean_absolute_error(y_disease, y_pred)
            r2 = r2_score(y_disease, y_pred)
            mse = mean_squared_error(y_disease, y_pred)

            mae_list.append(mae)
            mse_list.append(mse)
            r2_list.append(r2)

            predictions.append(y_pred)
            disease_predictions.append(
                pd.DataFrame({'id': ids_disease, 'true_age': y_disease, 'predicted_age': y_pred}))


