from pathlib import Path
import re
import unicodedata

import numpy as np
import pandas as pd
import statsmodels.formula.api as smf
import matplotlib.pyplot as plt


BASE = Path.cwd()


def clean_number(value):
    if pd.isna(value):
        return np.nan
    value = str(value).strip().replace(',', '')
    value = re.sub(r'[^0-9.-]', '', value)
    if value in ('', '-', '..'):
        return np.nan
    try:
        return float(value)
    except ValueError:
        return np.nan


def district_key(value):
    value = unicodedata.normalize('NFKD', str(value))
    value = ''.join(char for char in value if not unicodedata.combining(char))
    value = re.sub(r'[^A-Za-z0-9 ]', ' ', value).upper()
    value = re.sub(r'\s+', ' ', value).strip()
    if value == 'NURUM':
        return 'NURUN'
    return value


census_path = BASE / 'Census_2000_2023.csv'
census_raw = pd.read_csv(census_path, header=None, encoding='utf-8-sig')
population_rows = []

for _, row in census_raw.iterrows():
    district = str(row.iloc[1]).strip() if pd.notna(row.iloc[1]) else ''
    population_2023 = clean_number(row.iloc[4]) if len(row) > 4 else np.nan
    if district and np.isfinite(population_2023):
        population_rows.append({'DISTRICT': district, 'DISTRICT_KEY': district_key(district), 'POPULATION_2023': population_2023})

population = pd.DataFrame(population_rows).drop_duplicates('DISTRICT_KEY')

mortality = pd.read_csv('mortality2023_inec.csv', skiprows=1, encoding='utf-8-sig')
mortality.columns = mortality.columns.str.strip()
mortality = mortality.rename(columns={'Provincia y comarca indígena': 'PROVINCE', 'Distrito': 'DISTRICT', 'Total': 'DEATHS_2023'})
mortality = mortality.dropna(subset=['DISTRICT', 'DEATHS_2023']).copy()
mortality['DEATHS_2023'] = pd.to_numeric(mortality['DEATHS_2023'], errors='coerce')
mortality['DISTRICT_KEY'] = mortality['DISTRICT'].map(district_key)

infrastructure = pd.read_csv('Panama_District_Infrastructure_Density.csv', encoding='utf-8-sig')
infrastructure = infrastructure.rename(columns={'DISTRICT_NAME': 'DISTRICT', 'infrastructure_density': 'INFRASTRUCTURE_DENSITY'})
infrastructure['DISTRICT_KEY'] = infrastructure['DISTRICT'].map(district_key)

roads = pd.read_csv('Panama_District_Road_Density.csv', encoding='utf-8-sig')
roads = roads.rename(columns={'Distrito': 'DISTRICT', 'road_density': 'ROAD_DENSITY'})
roads['DISTRICT_KEY'] = roads['DISTRICT'].map(district_key)

population = population[~population['DISTRICT_KEY'].isin(set(population.groupby('DISTRICT_KEY').filter(lambda x: len(x) > 1)['DISTRICT_KEY']))]
mortality = mortality.drop_duplicates('DISTRICT_KEY')
infrastructure = infrastructure.drop_duplicates('DISTRICT_KEY')
roads = roads.drop_duplicates('DISTRICT_KEY')

model_data = (population[['DISTRICT_KEY', 'DISTRICT', 'POPULATION_2023']]
    .merge(mortality[['DISTRICT_KEY', 'DEATHS_2023']], on='DISTRICT_KEY', validate='one_to_one')
    .merge(infrastructure[['DISTRICT_KEY', 'INFRASTRUCTURE_DENSITY']], on='DISTRICT_KEY', validate='one_to_one')
    .merge(roads[['DISTRICT_KEY', 'ROAD_DENSITY']], on='DISTRICT_KEY', validate='one_to_one'))

model_data = model_data.dropna(subset=['POPULATION_2023', 'DEATHS_2023', 'INFRASTRUCTURE_DENSITY', 'ROAD_DENSITY']).copy()
model_data = model_data[model_data['POPULATION_2023'] > 0].copy()
model_data['MORTALITY_PER_100K'] = model_data['DEATHS_2023'] / model_data['POPULATION_2023'] * 100000

model = smf.ols('MORTALITY_PER_100K ~ INFRASTRUCTURE_DENSITY + ROAD_DENSITY', data=model_data).fit()
model_data['FITTED_MORTALITY_PER_100K'] = model.predict(model_data)
model_data.to_csv('Panama_Mortality_2023_Regression_Data.csv', index=False)

fig, ax = plt.subplots(figsize=(8, 6))
ax.scatter(model_data['FITTED_MORTALITY_PER_100K'], model_data['MORTALITY_PER_100K'], color='#2A6FBB', edgecolor='white', s=55, alpha=0.85)
limits = [min(model_data['FITTED_MORTALITY_PER_100K'].min(), model_data['MORTALITY_PER_100K'].min()), max(model_data['FITTED_MORTALITY_PER_100K'].max(), model_data['MORTALITY_PER_100K'].max())]
ax.plot(limits, limits, '--', color='#7A7A7A', label='Perfect agreement')
ax.set_xlabel('Fitted mortality (deaths per 100,000)')
ax.set_ylabel('Observed mortality (deaths per 100,000)')
ax.set_title('2023 Population-Adjusted Mortality Regression')
ax.text(0.02, 0.97, f'n = {len(model_data)}\nR-squared = {model.rsquared:.3f}\nAdjusted R-squared = {model.rsquared_adj:.3f}', transform=ax.transAxes, va='top')
ax.grid(alpha=0.2)
ax.legend()
plt.tight_layout()
plt.savefig('Panama_Mortality_2023_Regression.png', dpi=300, bbox_inches='tight')
print(model.summary())
plt.show()
