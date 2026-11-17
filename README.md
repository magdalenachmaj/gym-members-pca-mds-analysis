# Gym Members – PCA and MDS Analysis

## Project Description

The aim of this project is to perform dimensionality reduction on a dataset describing the physical and training parameters of gym members.

The analysis uses two multivariate statistical methods:
- Principal Component Analysis (PCA)
- Multidimensional Scaling (MDS)

## Dataset

The dataset consists of 973 observations and 15 variables describing gym members, including:
- Age, gender, weight and height
- Maximum, average and resting heart rate
- Workout duration
- Calories burned
- Workout type
- Body fat percentage
- Water intake
- Workout frequency
- Experience level
- BMI

## Analysis

The project includes:

1. Exploratory data analysis and descriptive statistics.
2. Correlation matrix analysis.
3. Bartlett's test of sphericity.
4. Kaiser-Meyer-Olkin (KMO) measure.
5. Principal Component Analysis (PCA).
6. Multidimensional Scaling using Sammon's and Kruskal's methods.
7. Comparison and interpretation of dimensionality reduction results.

## Main Results

- The first two principal components explain approximately 60% of the total variance.
- The first three components explain approximately 72%.
- The first four components explain approximately 83%.
- Sammon's method achieved a stress value of approximately 6.38% for three dimensions.
- Sammon's method provided a better fit than Kruskal's method for three dimensions.

## Tools

- R
- RStudio
- PCA
- MDS
- Statistical analysis and data visualization

## Repository Structure

- `data/` – dataset
- `scripts/` – R source code
- `report/` – PDF report

## How to Run

1. Download or clone the repository.
2. Open the R script from the `scripts/` folder.
3. Install the required R packages.
4. Run the script to reproduce the analysis.

## Author

Statistical Data Analysis Project