"""Create a 2023 population-adjusted Panama mortality regression graph."""

from pathlib import Path
import re
import unicodedata

import numpy as np
import pandas as npd
import pandas as pd
import statsmodels.formula.api as smf
import matplotlib.pyplot as plt


BASE = Path.cwd()


def clean_number(value):
    if pd.isna(value):
        return np.nan
    value = str(value).strip().replace(",", "")
    value = re.sub(r"[^0-9.-]", "", value)
    if value in ("", "-", ".."):
        return np.nan
    try:
        return float(value)
    except ValueError:
        return np.nan


def district_key(value):
    value = unicodedata.normalize("NFKD", str(value))
    value = "".join(char for char in value if not unicodedata.combining(char))
    value = re.sub(r"[^A-Za-z0-9 ]", " ", value).upper()
    value = re.sub(r"\s+", " ", value).strip()
    if value == "NURUM":
        return "NURUN"
    return value


# Read 2023 census population without relying on a province-less district join.
census_path = BASE / "Census_2000_2023.csv"
census_raw = pd.read_csv(census_path, header=None, encoding="utf-8-sig")
population_rows = []
current_province = None

for _, row in census_raw.iterrows():
    province_cell = str(row.iloc[0]).strip() if pd.notna(row.iloc[0]) else ""
    district_cell = str(row.iloc[1]).strip() if pd.notna(row.iloc[1]) else ""
    population_2023 = clean_number(row.iloc[4]) if len(row) > 4 else np.nan

    if province_cell and not district_cell and np.isfinite(population_2023):
        current_province = province_cell
        continue

    if district_cell and np.isfinite(population_2023):
        population_rows.append({
            "DISTRICT": district_cell,
            "DISTRICT_KEY": district_key(district_cell),
            "POPULATION_2023": population_2023,
        })

population = pd.DataFrame(population_rows)

# Read 2023 death counts.
mortality = pd.read_csv(
    "mortality2023_inec.csv",
    skiprows=1,
    encoding="utf-8-sig",
)
mortality.columns = mortality.columns.str.strip()
mortality = mortality.rename(columns={
    "Provincia y comarca indígena": "PROVINCE",
    "Distrito": "DISTRICT",
    "Total": "DEATHS_2023",
})
mortality = mortality.dropna(subset=["DISTRICT", "DEATHS_2023"])
mortality["DEATHS_2023"] = pd.to_numeric(mortality["DEATHS_2023"], errors="coerce")
mortality["DISTRICT_KEY"] = mortality["DISTRICT"].map(district_key)

# Read the two predictor datasets.
infrastructure = pd.read_csv("Panama_District_Infrastructure_Density.csv", encoding="utf-8-sig")
infrastructure = infrastructure.rename(columns={
    "DISTRICT_NAME": "DISTRICT",
    "infrastructure_density": "INFRASTRUCTURE_DENSITY",
})
infrastructure["DISTRICT_KEY"] = infrastructure["DISTRICT"].map(district_key)

roads = pd.read_csv("Panama_District_Road_Density.csv", encoding="utf-8-sig")
roads = roads.rename(columns={"Distrito": "DISTRICT", "road_density": "ROAD_DENSITY"})
roads["DISTRICT_KEY"] = roads["DISTRICT"].map(district_key)

# Exclude names that occur in more than one province (notably Santa Fe), because
# the predictor CSVs do not contain province fields and cannot disambiguate them.
ambiguous = set(population.groupby("DISTRICT_KEY").filter(lambda x: len(x) > 1)["DISTRICT_KEY"])
population = population[~population["DISTRICT_KEY"].isin(ambiguous)].drop_duplicates("DISTRICT_KEY")
mortality = mortality[~mortality["DISTRICT_KEY"].isin(ambiguous)].drop_duplicates("DISTRICT_KEY")
infrastructure = infrastructure[~infrastructure["DISTRICT_KEY"].isin(ambiguous)].drop_duplicates("DISTRICT_KEY")
roads = roads[~roads["DISTRICT_KEY"].isin(ambiguous)].drop_duplicates("DISTRICT_KEY")

model_data = (
    population[["DISTRICT_KEY", "DISTRICT", "POPULATION_2023"]]
    .merge(mortality[["DISTRICT_KEY", "DEATHS_2023"]], on="DISTRICT_KEY", validate="one_to_one")
    .merge(infrastructure[["DISTRICT_KEY", "INFRASTRUCTURE_DENSITY"]], on="DISTRICT_KEY", validate="one_to_one")
    .merge(roads[["DISTRICT_KEY", "ROAD_DENSITY"]], on="DISTRICT_KEY", validate="one_to_one")
)

model_data = model_data.dropna(subset=[
    "POPULATION_2023",
    "DEATHS_2023",
    "INFRASTRUCTURE_DENSITY",
    "ROAD_DENSITY",
]).copy()
model_data = model_data[model_data["POPULATION_2023"] > 0].copy()
model_data["MORTALITY_PER_100K"] = (
    model_data["DEATHS_2023"] / model_data["POPULATION_2023"] * 100000
)

model = smf.ols(
    "MORTALITY_PER_100K ~ INFRASTRUCTURE_DENSITY + ROAD_DENSITY",
    data=model_data,
).fit()
model_data["FITTED_MORTALITY_PER_100K"] = model.predict(model_data)
model_data.to_csv("Panama_Mortality_2023_Regression_Data.csv", index=False)

# One graph: observed versus population-adjusted fitted mortality.
fig, ax = plt.subplots(figsize=(8, 6))
ax.scatter(
    model_data["FITTED_MORTALITY_PER_100K"],
    model_data["MORTALITY_PER_100K"],
    color="#2A6FBB",
    edgecolor="white",
    s=55,
    alpha=0.85,
)
limits = np.array([
    min(model_data["FITTED_MORTALITY_PER_100K"].min(), model_data["MORTALITY_PER_100K"].min()),
    max(model_data["FITTED_MORTALITY_PER_100K"].max(), model_data["MORTALITY_PER_100K"].max()),
])
ax.plot(limits, limits, linestyle="--", color="#7A7A7A", label="Perfect agreement")
ax.set_xlabel("Fitted mortality (deaths per 100,000)")
ax.set_ylabel("Observed mortality (deaths per 100,000)")
ax.set_title("2023 Population-Adjusted Mortality Regression")
ax.grid(alpha=0.2)
ax.legend()
fig.text(
    0.01,
    -0.02,
    f"n = {len(model_data)} | Adjusted R-squared = {model.rsquared_adj:.3f}",
    ha="left",
)
plt.tight_layout()
plt.savefig("Panama_Mortality_2023_Regression.png", dpi=300, bbox_inches="tight")
print(model.summary())
print("Created Panama_Mortality_2023_Regression.png")
plt.show()

model_data.to_csv("Panama_Mortality_2023_Regression_Data.csv", index=False)
print("Created Panama_Mortality_2023_Regression_Data.csv")


# Optional 2-panel predictor graphs.
fig, axes = plt.subplots(1, 2, figsize=(12, 5), sharey=True)
for ax, predictor, label in zip(
    axes,
    ["INFRASTRUCTURE_DENSITY", "ROAD_DENSITY"],
    ["Infrastructure density", "Road density"],
):
    ax.scatter(
        model_data[predictor],
        model_data["MORTALITY_PER_100K"],
        color="#E07A5F",
        edgecolor="white",
        s=45,
        alpha=0.85,
    )
    x = np.linspace(model_data[predictor].min(), model_data[predictor].max(), 200)
    grid = pd.DataFrame({
        "INFRASTRUCTURE_DENSITY": model_data["INFRASTRUCTURE_DENSITY"].mean(),
        "ROAD_DENSITY": model_data["ROAD_DENSITY"].mean(),
    })
    grid[predictor] = x
    ax.plot(x, model.predict(grid), color="#3D405B", linewidth=2)
    ax.set_xlabel(label)
    ax.set_ylabel("Mortality per 100,000" if ax is axes[0] else "")
    ax.grid(alpha=0.2)

fig.suptitle("2023 Mortality by Infrastructure and Road Density")
plt.tight_layout()
plt.savefig("Panama_Mortality_2023_Predictor_Graphs.png", dpi=300, bbox_inches="tight")
print("Created Panama_Mortality_2023_Predictor_Graphs.png")
plt.show()

for ax, predictor, label in zip(
    axes,
    ["INFRASTRUCTURE_DENSITY", "ROAD_DENSITY"],
    ["Infrastructure density", "Road density"],
):
    pass
