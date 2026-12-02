<p align="center"><img src="assets/banner.png" alt="Neighborhood Security in Jordan" width="100%"></p>

<p align="center">
  <img src="https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white">
  <img src="https://img.shields.io/badge/chi--square-9a5b13">
  <img src="https://img.shields.io/badge/logistic%20regression-1f7a8c">
  <img src="https://img.shields.io/badge/World%20Values%20Survey-555">
</p>

**Question:** what shapes whether people in Jordan feel safe in their neighborhood: crime they see around them, crime they have suffered, or who they are?

📄 Reports: [Part 1 (PDF)](https://drive.google.com/file/d/1dfdObOb7QlsocVZZGO4TJEtCEqC2SA_2/view?usp=drive_link) · [Part 2 (PDF)](https://drive.google.com/file/d/1RjEyuTeKnwkM_Pb6jxHNYfRD77YtiSxt/view?usp=drive_link)

---

## 🗂️ The data

Jordan's 2018 sample of the [World Values Survey](https://www.worldvaluessurvey.org/), about 1,200 respondents, with 15 questions in four groups.

<img src="assets/variables.png" width="100%">

The outcome has four answer levels in the survey. It was collapsed into **secure vs. not secure**, and sparse answer levels were merged so that every cell has enough observations.

<img src="assets/recode.png" width="100%">

## 🔬 Two parts

### Part 1: categorical analysis
Is feeling secure associated with each factor, and does the association survive once sex is controlled for?

<img src="assets/part1_flow.png" width="100%">

### Part 2: logistic regression
Which factors predict feeling secure, and how well does the model classify new respondents?

<img src="assets/part2_flow.png" width="100%">

## 🔎 Findings

<!-- Add the key results from the reports: significant chi-square associations, the gamma values, the odds ratios of the final model, AUC and the confusion matrix. Save 2-3 plots (mosaic plot, ROC curve) into assets/ and show them here. -->

## 🚀 Next steps
- Report odds ratios with confidence intervals for the final model
- Compare the logistic model with a tree-based classifier
- Use survey weights if the WVS file provides them

## ▶️ Run it

```r
install.packages(c("readxl","epitools","dplyr","DescTools","car","caret","pROC","vcd","pscl","ResourceSelection"))
```
1. Download the Jordan data from the World Values Survey site and prepare `data_used.xlsx` `[explain the columns kept]`
2. Create the train and test files with the commented lines at the top of each script (80/20 for part 1, 90/10 for part 2)
3. Run `exploratory_categorical_analysis.R`, then `logistic_regression_modeling.R`

```
├── exploratory_categorical_analysis.R   part 1: chi-square, 3-way tables, Mantel-Haenszel, gamma
├── logistic_regression_modeling.R       part 2: logistic regression, ROC, cut-offs
├── README.md
└── assets/                              diagrams
```

**Author:** Loubna Saad · [GitHub](https://github.com/LoubnaSaad) · [LinkedIn](https://linkedin.com/in/loubna-saad-b9bba4279)
