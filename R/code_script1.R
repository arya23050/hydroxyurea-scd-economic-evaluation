install.packages("tidyr")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("readr")
install.packages("tibble")
install.packages("plotly")
library(plotly)
library(tidyr)
library(dplyr)
library(ggplot2)
library(readr)
library(tibble)
voc_data <- read_csv("data/bvocal_voc_affordability_aggregate.csv")
glimpse(voc_data)
summary(voc_data)
voc_data %>%
  count(voc_frequency_group)
p <- ggplot(voc_data, aes(
    x = voc_frequency_group,
    y = median_annual_scd_voc_management_cost_inr,
    fill = voc_frequency_group,
    text = paste(
      "VOC frequency:", voc_frequency_group,
      "<br>Median annual cost: ₹",
      median_annual_scd_voc_management_cost_inr
    )
  )
) +
  
  geom_col(width = 0.65) +
  
  scale_fill_manual(values = c(
    "No VOC" = "#00C9A7",
    "1-2 VOCs" = "#00A6FB",
    "3-5 VOCs" = "#845EC2",
    ">5 VOCs" = "#FF6F91"
  )) +
  
  labs(
    title = "Economic Burden of Sickle Cell Disease",
    x = "Annual VOC frequency",
    y = "Median annual expenditure (INR)"
  ) +
  
  theme_minimal(base_size = 14) +
  
  theme(
    plot.title = element_text(face = "bold", size = 18),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

ggplotly(p, tooltip = "text")
hu_costs <- read_csv("data/hu_treatment_monitoring_cost_inputs.csv")
glimpse(hu_costs)
view(hu_costs)
hu_medication <- hu_costs %>%
  filter(cost_item == "Hydroxyurea 500 mg capsules") %>%
  mutate(
    price_per_capsule_low = price_low_inr/10,
    price_per_capsule_high = price_high_inr/10
  )
hu_medication
monitoring_costs <- hu_costs %>%
  filter(cost_item != "Hydroxyurea 500 mg capsules")
dose_scenarios <- tibble(
  scenario = c("Low dose", "B-VOCAL reference", "Higher dose"),
  dose_mg_kg = c(10, 12.34, 15),
  body_weight_kg = 50
)
capsule_prices <- tibble(
  price_per_capsule = c(4.40, 6.60),
  price_scenario = c("Lower price", "Higher price")
)
print(capsule_prices)
hu_cost_combinations <- tidyr::crossing(
  dose_scenarios,
  capsule_prices
)
print(hu_cost_combinations)
names(hu_cost_combinations)
hu_annual_cost <- dose_scenarios %>%
  crossing(capsule_prices) %>%
  mutate(
    daily_dose_mg = dose_mg_kg * body_weight_kg,
    capsule_equivalent_per_day = daily_dose_mg / 500,
    annual_capsule_equivalent = capsule_equivalent_per_day * 365,
    annual_hu_cost = annual_capsule_equivalent * price_per_capsule
  )
print(hu_annual_cost)
plot_ly(
  data=hu_annual_cost,
  x = ~scenario,
  y = ~annual_hu_cost,
  color = ~price_scenario,
  colors = c("#00C9A7", "#845EC2"),
  type = "bar",
  text = ~paste0("₹", round(annual_hu_cost, 2)),
  textposition = "outside",
  hovertemplate = paste(
    "Dose scenario: %{x}",
    "<br>Annual cost: ₹%{y:.2f}",
    "<extra></extra>"
  )
) %>%
  layout(
    title = "Annual Hydroxyurea Acquisition Cost",
    barmode = "group",
    xaxis = list(title = "Daily dose scenario"),
    yaxis = list(
      title = "Annual medication cost (INR)",
      rangemode = "tozero"
    ),
    legend = list(title = list(text = "Capsule price scenario")),
    margin = list(t = 80, b = 80)
  )
mumbai_costs <- read_csv(
  "data/mumbai_apollo_private_monitoring_costs.csv")
glimpse(mumbai_costs)
monitoring_scenarios <- tibble(
  scenario = c("Less frequent CBC", "Monthly CBC"),
  cbc_frequency = c(6, 12)
)
annual_monitoring_cost <- monitoring_scenarios %>%
  crossing(mumbai_costs) %>%
  mutate(
    annual_cost = case_when(
      test == "Complete Blood Count (CBC)" ~ price_inr * cbc_frequency,
      TRUE ~ price_inr
    )
  )
monitoring_summary <- annual_monitoring_cost %>%
  group_by(scenario) %>%
  summarise(
    total_annual_monitoring_cost = sum(annual_cost),
    .groups = "drop"
  )

monitoring_summary
plot_ly(
  monitoring_summary,
  x = ~scenario,
  y = ~total_annual_monitoring_cost,
  type = "bar",
  marker = list(
    color = c("#00D4FF", "#8B5CF6"),
    line = list(
      color = c("#0099CC", "#6D28D9"),
      width = 2
    )
  ),
  text = ~paste0("₹", format(total_annual_monitoring_cost, big.mark = ",")),
  textposition = "outside",
  textfont = list(size = 14, color = "#FFFFFF")
) %>%
  layout(
    title = list(
      text = "Annual Private-Sector Monitoring Cost",
      font = list(size = 21, color = "#FFFFFF")
    ),
    paper_bgcolor = "#111827",
    plot_bgcolor = "#111827",
    font = list(color = "#E5E7EB"),
    xaxis = list(
      title = "Monitoring scenario",
      gridcolor = "#273449"
    ),
    yaxis = list(
      title = "Annual cost (INR)",
      gridcolor = "#273449",
      rangemode = "tozero"
    ),
    margin = list(t = 90, b = 80)
  )
public_costs <- read_csv("data/public_healthcare_monitoring_costs.csv")
glimpse(public_costs)
public_monitoring <- public_costs %>%
  mutate(
    annual_charge_scenario_1 =
      public_patient_charge_inr * frequency_per_year_scenario_1,
    
    annual_charge_scenario_2 =
      public_patient_charge_inr * frequency_per_year_scenario_2,
    
    annual_programme_scenario_1 =
      programme_patient_payment_inr * frequency_per_year_scenario_1,
    
    annual_programme_scenario_2 =
      programme_patient_payment_inr * frequency_per_year_scenario_2
  )

public_monitoring
public_monitoring_summary <- public_monitoring %>%
  summarise(
    hospital_charge_scenario_1 = sum(annual_charge_scenario_1),
    hospital_charge_scenario_2 = sum(annual_charge_scenario_2),
    programme_scenario_1 = sum(annual_programme_scenario_1),
    programme_scenario_2 = sum(annual_programme_scenario_2)
  )

public_monitoring_summary
plot_ly(
  data = private_total_cost,
  x = ~scenario,
  y = ~total_annual_cost,
  color = ~monitoring_scenario,
  type = "bar",
  colors = c("#00E5A0", "#FFB547"),
  text = ~paste0("₹", round(total_annual_cost)),
  textposition = "outside"
) %>%
  plotly::layout(
    title = "Total Annual Private HU Treatment Expenditure",
    barmode = "group",
    paper_bgcolor = "#101A1B",
    plot_bgcolor = "#101A1B",
    font = list(color = "#E2E8F0"),
    xaxis = list(title = "HU dose scenario"),
    yaxis = list(
      title = "Annual expenditure (INR)",
      rangemode = "tozero"
    ),
    legend = list(title = list(text = "Monitoring scenario"))
  )
voc_provider_costs <- read_csv("data/bvocal_voc_provider_costs.csv")
glimpse(voc_provider_costs)
voc_pathways <- voc_provider_costs %>%
  mutate(
    cost_per_voc = case_when(
      care_component == "OPD/daycare" ~ estimated_provider_cost_inr,
      care_component == "Emergency department" ~ estimated_provider_cost_inr,
      care_component == "Inpatient" ~ estimated_provider_cost_inr * 8
    )
  )
voc_pathways
clinical_effect <- tibble(
  treatment = c("Without HU", "With HU"),
  median_annual_voc = c(4.5, 2.5)
)
hu_cost_scenarios <- private_total_cost %>%
  select(
    dose_scenario = scenario,
    monitoring_scenario,
    price_per_capsule,
    annual_hu_cost,
    total_annual_cost
  )
voc_cost_consequence <- voc_pathways %>%
  mutate(
    cost_without_hu = cost_per_voc * 4.5,
    cost_with_hu = cost_per_voc * 2.5,
    illustrative_voc_cost_difference =
      cost_without_hu - cost_with_hu
  )

print(voc_cost_consequence)
names(voc_cost_consequence)
combined_economic_model <- tidyr::crossing(
  hu_cost_scenarios,
  voc_cost_consequence
) %>%
  mutate(
    total_cost_with_hu = total_annual_cost + cost_with_hu,
    total_cost_without_hu = cost_without_hu,
    incremental_cost = total_cost_with_hu - total_cost_without_hu
  )
combined_economic_model %>%
  arrange(incremental_cost) %>%
  select(
    dose_scenario,
    price_per_capsule,
    monitoring_scenario,
    provider_setting,
    care_component,
    incremental_cost
  ) %>%
  slice(c(1, 108))
combined_economic_model %>%
  arrange(incremental_cost) %>%
  select(
    dose_scenario,
    price_per_capsule,
    monitoring_scenario,
    provider_setting,
    care_component,
    incremental_cost
  ) %>%
  print(n = 108)
combined_economic_model %>%
  summarise(
    minimum = min(incremental_cost, na.rm = TRUE),
    maximum = max(incremental_cost, na.rm = TRUE),
    mean = mean(incremental_cost, na.rm = TRUE)
  )
combined_economic_model %>%
  filter(
    incremental_cost == min(incremental_cost, na.rm = TRUE) |
      incremental_cost == max(incremental_cost, na.rm = TRUE)
  ) %>%
  select(
    dose_scenario,
    annual_hu_cost,
    total_annual_cost,
    provider_setting,
    care_component,
    cost_without_hu,
    cost_with_hu,
    incremental_cost
  )
voc_pathways %>%
  select(
    provider_setting,
    care_component,
    estimated_provider_cost_inr,
    cost_per_voc
  ) %>%
  arrange(provider_setting, care_component)
voc_scenario_table <- voc_pathways %>%
  mutate(
    care_pathway = case_when(
      care_component == "OPD/daycare" ~ "Outpatient",
      care_component == "Emergency department" ~ "Emergency",
      care_component == "Inpatient" ~ "Inpatient"
    )
  ) %>%
  select(
    provider_setting,
    care_pathway,
    cost_per_voc
  ) %>%
  arrange(care_pathway, provider_setting)

print(voc_scenario_table)
plot_ly(
  data = voc_scenario_table,
  x = ~provider_setting,
  y = ~cost_per_voc,
  color = ~care_pathway,
  type = "bar"
) %>%
  plotly::layout(
    title = "Estimated Cost per VOC Care Pathway",
    xaxis = list(title = "Provider setting"),
    yaxis = list(title = "Estimated cost per episode (INR)"),
    barmode = "group",
    paper_bgcolor = "#101A1B",
    plot_bgcolor = "#101A1B",
    font = list(color = "white")
  )
los_scenarios <- tibble(
  length_of_stay_days = c(3, 5, 8, 10, 14)
)

inpatient_sensitivity <- tidyr::crossing(
  voc_provider_costs %>%
    filter(care_component == "Inpatient"),
  los_scenarios
) %>%
  mutate(
    estimated_voc_cost = 
      estimated_provider_cost_inr * length_of_stay_days
  )
sensitivity_model <- tidyr::crossing(
  dose_scenarios,
  capsule_prices,
  monitoring_scenarios %>%
    rename(monitoring_scenario = scenario),
  los_scenarios,
  voc_provider_costs %>%
    filter(care_component == "Inpatient")
) %>%
  mutate(
    daily_dose_mg = dose_mg_kg * body_weight_kg,
    
    annual_hu_cost = (daily_dose_mg / 500) *
      365 * price_per_capsule,
    
    annual_monitoring_cost = 395 * cbc_frequency +
      800 + 900,
    
    inpatient_voc_cost = estimated_provider_cost_inr *
      length_of_stay_days,
    
    voc_cost_without_hu = inpatient_voc_cost * 4.5,
    voc_cost_with_hu = inpatient_voc_cost * 2.5,
    
    total_cost_with_hu = annual_hu_cost +
      annual_monitoring_cost + voc_cost_with_hu,
    
    total_cost_without_hu = voc_cost_without_hu,
    
    incremental_cost = total_cost_with_hu -
      total_cost_without_hu
  )
sensitivity_summary <- sensitivity_model %>%
  summarise(
    total_scenarios = n(),
    minimum_incremental_cost = min(incremental_cost),
    maximum_incremental_cost = max(incremental_cost),
    mean_incremental_cost = mean(incremental_cost)
  )

print(sensitivity_summary)
plot_ly(
  sensitivity_model,
  x = ~length_of_stay_days,
  y = ~incremental_cost,
  color = ~provider_setting,
  type = "scatter",
  mode = "markers",
  marker = list(size = 5)
) %>%
  plotly::layout(
    title = "Multi-Parameter Sensitivity Analysis",
    xaxis = list(title = "Inpatient stay (days)"),
    yaxis = list(title = "Incremental cost (INR)"),
    paper_bgcolor = "#101A1B",
    plot_bgcolor = "#101A1B",
    font = list(color = "white")
  )
clinical_inputs <- tibble(
  voc_frequency_group = c(
    "No VOC",
    "1-2 VOC",
    "3-5 VOC",
    ">5 VOC"
  ),
  baseline_voc_reference = c(0, 1.5, 4, 6)
)

# MSH trial median-based treatment-effect proxy
msh_effect_ratio <- 2.5 / 4.5

clinical_effectiveness <- clinical_inputs %>%
  mutate(
    hu_effectiveness_proxy = 1 - msh_effect_ratio,
    
    voc_frequency_with_hu = case_when(
      baseline_voc_reference == 0 ~ 0,
      TRUE ~ baseline_voc_reference * msh_effect_ratio
    ),
    
    vocs_averted = baseline_voc_reference -
      voc_frequency_with_hu,
    
    evidence_note = case_when(
      voc_frequency_group == "No VOC" ~
        "No baseline events; no HU benefit modelled",
      voc_frequency_group == "1-2 VOC" ~
        "Extrapolated; below MSH trial eligibility threshold",
      TRUE ~
        "Extrapolated from MSH median-based effect proxy"
    )
  )

print(clinical_effectiveness)
readr::write_csv(
  clinical_effectiveness,
  "data/processed/clinical_effectiveness_scenarios.csv"
)
hu_cost_final <- hu_annual_cost %>%
  rename(hu_dose_scenario = scenario)

monitoring_final <- monitoring_summary %>%
  rename(monitoring_scenario = scenario)

final_patient_model <- tidyr::crossing(
  clinical_effectiveness,
  hu_cost_final,
  monitoring_final
) %>%
  mutate(
    annual_treatment_cost =
      annual_hu_cost + total_annual_monitoring_cost,
    
    treatment_cost_per_voc_averted = case_when(
      vocs_averted > 0 ~
        annual_treatment_cost / vocs_averted,
      TRUE ~ NA_real_
    )
  )
dim(final_patient_model)
final_patient_summary <- final_patient_model %>%
  group_by(voc_frequency_group) %>%
  summarise(
    mean_annual_treatment_cost =
      mean(annual_treatment_cost),
    
    minimum_annual_treatment_cost =
      min(annual_treatment_cost),
    
    maximum_annual_treatment_cost =
      max(annual_treatment_cost),
    
    mean_vocs_averted =
      mean(vocs_averted),
    
    mean_cost_per_voc_averted =
      mean(treatment_cost_per_voc_averted, na.rm = TRUE),
    
    .groups = "drop"
  )

print(final_patient_summary)
readr::write_csv(
  final_patient_summary,
  "outputs/tables/final_patient_summary.csv"
)
affordability_scenarios <- final_patient_model %>%
  distinct(
    hu_dose_scenario,
    price_per_capsule,
    monitoring_scenario,
    annual_treatment_cost
  ) %>%
  mutate(
    annual_household_income = 150000,
    treatment_income_burden_pct =
      annual_treatment_cost / annual_household_income * 100
  )
affordability_summary <- affordability_scenarios %>%
  summarise(
    minimum_burden = min(treatment_income_burden_pct),
    maximum_burden = max(treatment_income_burden_pct),
    mean_burden = mean(treatment_income_burden_pct)
  )

print(affordability_summary)
plot_ly(
  affordability_scenarios,
  x = ~interaction(
    hu_dose_scenario,
    price_per_capsule,
    monitoring_scenario
  ),
  y = ~treatment_income_burden_pct,
  type = "bar",
  marker = list(color = "#00E5A0"),
  hovertemplate = paste(
    "Scenario: %{x}",
    "<br>Income burden: %{y:.2f}%",
    "<extra></extra>"
  )
) %>%
  plotly::layout(
    title = "Affordability of Annual HU Treatment",
    xaxis = list(title = "Treatment scenario", tickangle = -45),
    yaxis = list(title = "Annual treatment expenditure (% income)"),
    paper_bgcolor = "#101A1B",
    plot_bgcolor = "#101A1B",
    font = list(color = "white"),
    margin = list(b = 150)
  )
readr::write_csv(
  final_affordability,
  "outputs/tables/final_affordability.csv"
)

readr::write_csv(
  final_affordability_summary,
  "outputs/tables/final_affordability_summary.csv"
)
india_population_results <- tibble(
  voc_frequency_group = c(
    "No VOC",
    "1-2 VOCs",
    "3-5 VOCs",
    ">5 VOCs"
  ),
  median_annual_scd_voc_cost = c(
    8400, 15720, 24900, 46980
  ),
  median_income_burden_pct = c(
    6.08, 10.98, 20.00, 37.72
  ),
  population_scope = "Overall B-VOCAL cohort",
  statistic = "Median"
)

print(india_population_results)
india_hu_results <- india_population_results %>%
  left_join(
    clinical_effectiveness,
    by = "voc_frequency_group"
  ) %>%
  mutate(
    clinical_scenario = case_when(
      voc_frequency_group == "No VOC" ~
        "No baseline VOCs",
      voc_frequency_group == "1-2 VOCs" ~
        "Below MSH eligibility threshold",
      TRUE ~
        "MSH-effect extrapolation"
    )
  )

print(india_hu_results)
clinical_effectiveness <- clinical_effectiveness %>%
  mutate(
    voc_frequency_group = recode(
      voc_frequency_group,
      "1-2 VOC" = "1-2 VOCs",
      "3-5 VOC" = "3-5 VOCs",
      ">5 VOC" = ">5 VOCs"
    )
  )
library(plotly)
library(readr)

# Short labels for a cleaner x-axis
india_population_results$group_label <- c(
  "No VOC",
  "1–2 VOCs",
  "3–5 VOCs",
  ">5 VOCs"
)

# Create the plot
india_population_plot <- plot_ly(
  data = india_population_results,
  x = ~group_label,
  y = ~median_annual_scd_voc_cost,
  type = "bar",
  marker = list(color = "#00E5A0"),
  text = ~paste0(
    "Median annual expenditure: ₹",
    format(median_annual_scd_voc_cost, big.mark = ","),
    "<br>Income burden: ",
    median_income_burden_pct,
    "%"
  ),
  hoverinfo = "text"
) %>%
  plotly::layout(
    title = list(
      text = "Annual SCD and VOC Expenditure Across Indian VOC-Burden Groups",
      x = 0.05
    ),
    xaxis = list(
      title = "Baseline VOC frequency",
      tickangle = 0,
      automargin = TRUE
    ),
    yaxis = list(
      title = "Median annual expenditure (INR)",
      tickformat = ",",
      rangemode = "tozero"
    ),
    margin = list(
      b = 80,
      l = 85,
      r = 30,
      t = 90
    ),
    paper_bgcolor = "#101A1B",
    plot_bgcolor = "#101A1B",
    font = list(color = "white"),
    showlegend = FALSE
  )

# Display the plot
india_population_plot

# Save the interactive plot
htmlwidgets::saveWidget(
  india_population_plot,
  "outputs/figures/india_population_voc_expenditure.html",
  selfcontained = TRUE
)

# Save the underlying data
readr::write_csv(
  india_population_results,
  "outputs/tables/india_population_results.csv"
)

folders <- c(
  "data/raw",
  "data/processed",
  "R",
  "outputs/figures",
  "outputs/tables",
  "report"
)

for (folder in folders) {
  dir.create(
    folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}
file.rename(
  "code_script1.R",
  "R/code_script1.R"
)
list.files(pattern = "\\.docx$")
getwd()
list.files(all.files = TRUE)
system("git status --short")
