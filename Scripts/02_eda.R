#EDA 

library(tidyverse)

#This will load the data from our clean data file
df <- readRDS("data/cleaned_data.rds")

#The first thing we wanted to discover through our EDA is creating a graph 
#that will tell us the distribution of 30-day readmissions to see what the 
#class imbalance is.

#This will calculate the percentages of # of encounters in each readmission
#group. 
readmission <- df %>%
  count(readmitted_30) %>%
  mutate(percent = n / sum(n) * 100)

print(readmission)

#This will create a 100% stacked bar chart and save it as a png.
p1 <- ggplot(readmission, aes(x = "All Encounters", y = percent,
                              fill = readmitted_30)) +
  geom_col(width = 0.4) +
  geom_text(aes(label = paste0(round(percent, 1), "%")),
            position = position_stack(vjust = 0.5),
            color = "white", size = 5) +
  scale_fill_manual(values = c("Yes" = "#D58A55", "No" = "#24476A")) +
  labs(
    title = "30-Day Hospital Readmission",
    x = NULL,
    y = "Percentage of Encounters (%)",
    fill = "Readmitted Within 30 Days"
  ) +
  coord_flip() + 
  theme_minimal()

print(p1)
ggsave("readmission.png", p1)

#The second thing we wanted to discover through our EDA is to compare the 
#readmission rates across age groups to see whether age is associated with
#readmission or not.

#This will calculate the percentages of encounters readmitted within 30 days
#for each age group.

age_summary <- df %>%
  group_by(age) %>%
  summarise(
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )
print(age_summary)

#This will create a bar chart and save it as a png.
p2 <- ggplot(age_summary, aes(x = age, y = readmission_rate)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(round(readmission_rate, 1), "%")),
            vjust = -0.5, size = 3) +
  labs(
    title = "30-Day Readmission Rate by Age Group",
    x = "Age Group",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p2)
ggsave("readmission_by_age.png", p2, width = 8, height = 5)

#The third thing we wanted to explore was whether patients with more previous
#hospitalizations have higher readmission rates.

#This groups the previous inpatient visits into 0, 1, 2, and 3+ visits.
visits <- df %>%
  mutate(
    visit_group = ifelse(number_inpatient >= 3, "3+", as.character(number_inpatient)),
    visit_group = factor(visit_group, levels = c("0", "1", "2", "3+"))
  ) %>%
  group_by(visit_group) %>%
  summarise(
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )

print(visits)

#This will create a dot plot and save it as a png.
p3 <- ggplot(visits, aes(x = visit_group, y = readmission_rate)) +
  geom_point(color = "steelblue", size = 5) +
  geom_text(aes(label = paste0(round(readmission_rate, 1), "%")),
            vjust = -1, size = 4) +
  labs(
    title = "Readmission Rate by Previous Inpatient Visits",
    x = "Number of Previous Inpatient Visits",
    y = "30-Day Readmission Rate (%)"
  ) +
  theme_minimal()


print(p3)
ggsave("readmission_by_visits.png", p3, width = 7, height = 5)




