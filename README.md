![Space Missions Multivariate Analysis banner](assets/banner.svg)

[![Read the report](assets/btn-report.svg)](https://drive.google.com/file/d/1Q8yuivkqpsztSt2okNevmxe_2Job1L1x/view?usp=drive_link) [![Approach](assets/btn-approach.svg)](#approach) [![Research questions](assets/btn-questions.svg)](#research-questions) [![Run it](assets/btn-run.svg)](#run-it)

**What separates one space mission from another, and can a few underlying factors explain why missions differ in cost, fuel, distance and crew?**

**Skills:** multivariate analysis, clustering, PCA, factor analysis, R

---

## Approach

![Analysis workflow in six steps](assets/workflow.svg)

Two choices follow from the data screening. The variables are not normally distributed (Shapiro-Wilk and Royston tests), so correlations are **Spearman** and group comparisons are **Kruskal-Wallis**. Multivariate outliers are checked with **wBACON**.

## Research questions

![The three research questions](assets/questions.svg)

## Data

Public Kaggle dataset: [Space Missions Dataset](https://www.kaggle.com/datasets/sameerk2004/space-missions-dataset). Eight numeric variables and four categorical ones (target type, target name, mission type, launch vehicle).

<details>
<summary><b>Variables, units and where they are used</b> (click to expand)</summary>

| Variable | Unit | Question 1 | Question 2 |
|---|---|:---:|:---:|
| Distance from Earth | light-years | ✓ | ✓ |
| Mission duration | years | ✓ | ✓ |
| Fuel consumption | tons | ✓ | ✓ |
| Crew size | people | ✓ | ✓ |
| Mission cost | billion USD | | ✓ |
| Payload weight | tons | | ✓ |
| Scientific yield | points | | |
| Mission success | % | | |

Scientific yield and mission success are used in the screening and correlation steps only. Question 3 (factor analysis) runs on a separate prepared file.

</details>

## Findings

| Analysis | Result |
|---|---|
| Factor analysis | 8 variables reduce to **2 factors** (resource intensity and mission efficiency) explaining about 70% of the variance |
| Clustering | **3 mission profiles**: budget explorers, ambitious explorers, efficient travelers |

## Next steps

- Add a supervised step (LDA or Random Forest) to predict mission type from the clusters and factors
- Save the key figures from the script automatically into `assets/`
- Pin package versions with `renv`

## Run it

1. Download the Kaggle CSV and save it as `space_missions_dataset.csv` next to the script.
2. Questions 1 and 2 run on that file. Question 3 reads a prepared file, `df_train_space.csv`.
3. Open `space_missions_analysis.R` in RStudio and run it section by section (Q1, Q2, Q3).

<details>
<summary><b>R packages</b> (click to expand)</summary>

```r
install.packages(c("dplyr","tidyr","reshape2","ggplot2","GGally","ggcorrplot","corrplot",
                   "psych","MVN","wbacon","cluster","factoextra"))
```

</details>

**Author:** Loubna Saad · [GitHub](https://github.com/LoubnaSaad) · [LinkedIn](https://linkedin.com/in/loubna-saad-b9bba4279)
