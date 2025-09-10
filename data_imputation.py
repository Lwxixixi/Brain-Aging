import pandas as pd
import sklearn.impute
from sklearn.linear_model import LogisticRegression

df = pd.read_csv('XXXX.csv')

missing_values_count = df.isnull().sum()
missing_rate = pd.DataFrame(missing_values_count / len(df), columns=['missing_rate'])

feat_up_5 = missing_rate.query('missing_rate > 0.05').index.tolist()
feat_down_5 = missing_rate.query('missing_rate > 0 & missing_rate <= 0.05').index.tolist()

class_feat = []
cont_feat = []

values = {col: df[col].mode()[0] for col in feat_down_5 if col in class_feat}
df.fillna(value=values, inplace=True)

values = {col: df[col].mean() for col in feat_down_5 if col in cont_feat}
df.fillna(value=values, inplace=True)

class_feat_up_5 = [col for col in feat_up_5 if col in class_feat]
class_imputer = sklearn.impute.IterativeImputer(estimator=LogisticRegression(), max_iter=10, random_state=0)
df[class_feat_up_5] = class_imputer.fit_transform(df[class_feat_up_5])

cont_feat_up_5 = [col for col in feat_up_5 if col in cont_feat]
cont_imputer = sklearn.impute.IterativeImputer(max_iter=10, random_state=0)
df[cont_feat_up_5] = cont_imputer.fit_transform(df[cont_feat_up_5])

full_x = df.copy()
full_x.to_csv('xxx.csv', index=False)
