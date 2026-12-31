![Neighborhood Security in Jordan banner](assets/banner.svg)

[![Report: part 1](assets/btn-report1.svg)](https://drive.google.com/file/d/1dfdObOb7QlsocVZZGO4TJEtCEqC2SA_2/view?usp=drive_link) [![Report: part 2](assets/btn-report2.svg)](https://drive.google.com/file/d/1RjEyuTeKnwkM_Pb6jxHNYfRD77YtiSxt/view?usp=drive_link) [![The data](assets/btn-data.svg)](#data) [![Run it](assets/btn-run.svg)](#run-it)

**What shapes whether people in Jordan feel safe in their neighborhood: crime they see around them, crime they have suffered, or who they are?**

**Skills:** categorical data analysis, chi-square tests, logistic regression, survey data, R

---

## Data

Jordan's 2018 sample of the [World Values Survey](https://www.worldvaluessurvey.org/), about 1,200 respondents, with 15 questions in four groups.

![Survey variables grouped into four themes](assets/variables.svg)

The outcome has four answer levels in the survey. It was collapsed into **secure vs. not secure**, and sparse answer levels were merged so that every cell has enough observations.

<details>
<summary><b>How the answers were recoded</b> (click to expand)</summary>

| Variable | Original answers | Recoded to |
|---|---|---|
| Feels secure (outcome) | Not at all secure, not very secure, don't know | Not secure |
| Feels secure (outcome) | Quite secure, very secure | Secure |
| Frequency items | Not at all frequently, don't know | not at all frequently |
| Sexual harassment | Very frequently, quite frequently | Rather frequently |
| Age (part 1) | 30 or younger, 31 to 50, over 50 | Young, middle-aged, old |

</details>

## Two parts

### Part 1: categorical analysis

Is feeling secure associated with each factor, and does the association survive once sex is controlled for?

![Steps of the categorical analysis](assets/part1.svg)

### Part 2: logistic regression

Which factors predict feeling secure, and how well does the model classify new respondents?

![Steps of the logistic regression analysis](assets/part2.svg)

## Next steps

- Report odds ratios with confidence intervals for the final model
- Compare the logistic model with a tree-based classifier
- Use survey weights if the WVS file provides them

## Run it

1. Download the Jordan data from the World Values Survey site and prepare `data_used.xlsx` with the 15 survey questions.
2. Create the train and test files with the commented lines at the top of each script (80/20 for part 1, 90/10 for part 2).
3. Run `exploratory_categorical_analysis.R`, then `logistic_regression_modeling.R`.

<details>
<summary><b>R packages</b> (click to expand)</summary>

```r
install.packages(c("readxl","epitools","dplyr","DescTools","car","caret","pROC","vcd","pscl","ResourceSelection"))
```

</details>

**Author:** Loubna Saad · [GitHub](https://github.com/LoubnaSaad) · [LinkedIn](https://linkedin.com/in/loubna-saad-b9bba4279)
