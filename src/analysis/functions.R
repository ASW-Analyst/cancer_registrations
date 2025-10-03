incidence_imd_comp <- function(geo_name, tumour_site, gender = "Persons", subtype = paste0("All ", tumour_site)) {
  
  reg_clean |>
    filter(`Geography name` == geo_name,
           `NDRS Main Group` == tumour_site,
           `Gender` == gender,
           `IMD quintile` %in% c("1 - most deprived", "5 - least deprived"),
           `NDRS Detailed Group` == subtype
  )
}

incidence_imd_comp_chart <- function(geo_name, tumour_site, gender = "Persons", subtype = paste0("All ", tumour_site)) {
  
  reg_clean |>
    filter(`Geography name` == geo_name,
           `NDRS Main Group` == tumour_site,
           `Gender` == gender,
           `IMD quintile` %in% c("1 - most deprived", "5 - least deprived"),
           `NDRS Detailed Group` == subtype
  ) |>
    ggplot(aes(as.Date(paste0(as.integer(`Diagnosis year`), "-01-01")), y = Rate, group = `IMD quintile`)) +
    geom_line(aes(col = `IMD quintile`)) +
    geom_ribbon(aes(ymin = LCL, ymax = UCL, fill = `IMD quintile`), alpha = 0.3) +
    scale_x_date(date_labels = "%Y") +
    labs(x = "Diagnosis Year",
         y = "Incidence Rate per 100,000",
         title = paste0("Age Standardised Incidence of ", tumour_site, " cancer - ", subtype),
         subtitle = "Comparison of most deprived and least deprived deprivation quintiles")
}

test1_chart <- incidence_imd_comp_chart("England", "Lung")
print(test1_chart)
