# Does Rapid University Expansion Reduce Youth Inactivity? A Cross-National Causal Evaluation

## Executive Summary & Key Findings
Using official **World Bank / UNESCO / ILOSTAT** panel data (`2010–2023`) across 30 OECD and European economies (including Turkiye), this investigation evaluates whether rapid higher-education expansion reduces the share of youth Not in Education, Employment, or Training (NEET):
- **Within-Country Protective Effect:** A Two-Way Fixed Effects panel regression shows that a 10-percentage-point increase in gross tertiary enrollment is associated with a **-0.60 percentage-point reduction** in youth NEET rates (`p < 0.001`).
- **Diminishing Returns of 'Diploma Inflation':** Using a Difference-in-Differences (DiD) design comparing countries with rapid post-2012 tertiary enrollment surges against moderate-growth peers, high-expansion countries experienced **no extra reduction** in youth inactivity after 2018 (**+0.58 pp, `p = 0.100`**).
- **The Turkish Paradox:** Turkiye recorded one of the steepest surges in gross tertiary enrollment (reaching **127.6%** in 2022) yet maintained the highest youth NEET rate in the sample (**24.2%**), underscoring the structural mismatch between rapid university expansion and labor market absorption.

## Visual Evidence
### 1. Tertiary Enrollment Surge vs. Youth NEET Change
![Scatter Plot](visuals/01_diploma_inflation_scatter.png)
### 2. Rapid-Expansion vs. Moderate-Expansion Trajectories (DiD)
![DiD Trends](visuals/02_diploma_did_trends.png)
### 3. 2022 Cross-National Ranking (NEET vs. Tertiary Enrollment)
![Ranking Chart](visuals/03_oecd_neet_ranking_2022.png)

## Methodology
$$Y_{it} = \alpha_i + \lambda_t + \beta (\text{HighExpansion}_i \times \text{Post2018}_t) + \epsilon_{it}$$