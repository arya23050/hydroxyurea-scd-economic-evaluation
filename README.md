# Economic Evaluation of Hydroxyurea-Based Treatment Strategies for Sickle Cell Disease in India

## About the Project

This project looks at the affordability of hydroxyurea (HU) treatment for people with sickle cell disease (SCD) in India.

Hydroxyurea is used to reduce the frequency of painful vaso-occlusive crises (VOCs), but the cost of long-term treatment and regular laboratory monitoring can be a concern, particularly for patients with limited household incomes.

I wanted to explore this economic aspect by estimating the costs involved in hydroxyurea treatment and looking at how these costs compare with household income. The project also examines the economic burden associated with different frequencies of VOCs using published data from India.

## What I Worked On

- Estimated annual hydroxyurea costs under different dosing and medicine-price scenarios.
- Included the costs of routine laboratory monitoring, such as CBC, LFT and KFT.
- Compared estimated annual treatment costs with household income to understand affordability.
- Examined published data on healthcare expenditure across different VOC frequency groups.
- Explored the potential clinical impact of hydroxyurea using findings from the Multicenter Study of Hydroxyurea.

## Data and References

The analysis is based on published research and secondary cost inputs.

- **B-VOCAL Study (2025):** Used to understand the socioeconomic burden of sickle cell disease and expenditure associated with VOCs in India.
- **Multicenter Study of Hydroxyurea (1995):** Used as the clinical evidence base for an exploratory scenario involving changes in painful crisis frequency.
- **Cost inputs:** Medicine prices and laboratory monitoring costs used to estimate annual treatment expenditure under different scenarios.

## Tools and Methods

The analysis was carried out using R and RStudio.

Packages used include:
- `dplyr` and `tidyr` for data manipulation.
- `ggplot2` for data visualisation.
- `plotly` for interactive visualisation.

The project uses scenario-based cost modelling and affordability analysis.

## Repository Structure

- `data/raw/` – Original and source-derived input data.
- `data/processed/` – Data prepared for analysis.
- `R/` – R scripts used for the analysis.
- `outputs/figures/` – Figures and visualisations generated.
- `outputs/tables/` – Model outputs and summary tables.
- `report/` – Detailed project report.

## Limitations

This is a scenario-based economic evaluation and not a full cost-effectiveness analysis. The estimates depend on the prices, dosing assumptions and monitoring scenarios used in the model.

The VOC expenditure figures are based on published aggregate data and do not establish that hydroxyurea directly reduces healthcare expenditure. Similarly, the clinical-effectiveness scenario is an exploratory application of published trial findings and should not be treated as a real-world estimate for the Indian population.

## References

1. Jain et al. (2025). *Socioeconomic health and impact of sickle cell disease and vaso-occlusive crises in India: results from B-VOCAL study.* BMJ Global Health. https://doi.org/10.1136/bmjgh-2024-017887

2. Charache et al. (1995). *Effect of Hydroxyurea on the Frequency of Painful Crises in Sickle Cell Anemia.* New England Journal of Medicine. https://doi.org/10.1056/NEJM199505183322001
