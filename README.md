# Contact or Conflict?
### Ukrainian Refugee Exposure and Age-Differentiated Immigration Attitudes Across EU Member States

Independent research project for IAFF 6501, Quantitative Analysis for International Affairs Professionals, George Washington University Elliott School of International Affairs.

## Research Question
Does higher Ukrainian refugee exposure amplify negative immigration attitudes more strongly among younger cohorts than among older cohorts in the EU?

## Data
- **European Social Survey (ESS), Round 11 (2023/24)** — individual-level attitudes and demographics
- **UNHCR Refugee Data Finder (2023)** — Ukrainian refugee population by host country
- **World Bank World Development Indicators (2023)** — country-level unemployment, population, and GDP per capita

Merged across 27 EU member states.

## Method
Two OLS specifications of the age variable, each interacted with refugee exposure (refugees per 1,000 residents), controlling for unemployment, GDP per capita, left-right political self-placement, education, and gender:

- **Model 1:** binary age cohort (20–40 vs. 40+), used as a robustness check on Model 2
- **Model 2 (primary):** four ordered age groups (20–30, 31–40, 41–55, 55+)

Outputs an interaction plot (predicted attitudes by refugee exposure, by age group) and a coefficient plot with 95% confidence intervals.

## Status
Data pipeline and both model specifications are complete. A country-level random-effects (multilevel) extension is planned but not yet implemented — `lme4`/`lmerTest` are loaded in anticipation of this but not currently used to fit a model.

## Files
- `research_brief.R` — full pipeline: data cleaning, merging, modeling, and visualization

## Author
Dominik S. Mateja — [LinkedIn](https://www.linkedin.com/in/dominikmateja/)
