setwd(r"(C:/Users/Gebruiker/Downloads/Thesis data)")

Data_round1all <- read.table(
  file="Cleaned_data_round1.csv",
  header = TRUE,
  sep = ","
)

Data_round2all <- read.table(
  file="Cleaned_data_round2.csv",
  header = TRUE,
  sep = ","
)

Data_round1 <- read.table(
  file="size_GWAS.csv",
  header = TRUE,
  sep = ","
)

Data_round2 <- read.table(
  file="size_GWAS_round2.csv",
  header = TRUE,
  sep = ","
)

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork) 

Data_round2all <- Data_round2all %>%
  mutate(TREATMENT = case_when(
    TABLE == 1 ~ "Low Pi",
    TABLE %in% c(2, 3) ~ "C",
    TRUE ~ NA_character_  # Optioneel: voor alle andere waarden
  ))

Data_round1all <- Data_round1all %>%
  mutate(TREATMENT = case_when(
    TABLE == 3 ~ "C",
    TABLE %in% c(1, 2) ~ "Low Pi",
    TRUE ~ NA_character_  # Optioneel: voor alle andere waarden
  ))

Data_round1all <- Data_round1all %>%
  mutate(TIME = as.POSIXct(Measuring.Time, format = "%H:%M"))


Data_round2all <- Data_round2all %>%
  mutate(TIME = as.POSIXct(Measuring.Time, format = "%H:%M"))

Data_round1all <- Data_round1all %>%
  filter(!(format(TIME, "%H") %in% sprintf("%02d", 0:6)))

Data_round2all <- Data_round2all %>%
  filter(!(format(TIME, "%H") %in% sprintf("%02d", 0:6)))

Data_round1all$Measuring.Date <- as.Date(as.character(Data_round1all$Measuring.Date), format = "%d-%m-%Y")
Data_round2all$Measuring.Date <- as.Date(as.character(Data_round2all$Measuring.Date), format = "%d-%m-%Y")

size_mean <- Data_round1all %>%
  group_by(TREATMENT, Measuring.Date) %>%
  summarise(Size_mean = mean(Size, na.rm = TRUE)) %>%
  arrange(TREATMENT, Measuring.Date)

size_mean2 <- Data_round2all %>%
  group_by(Round.Order, TREATMENT) %>%
  summarise(
    Measuring.Date = unique(Measuring.Date),
    Size_mean = mean(Size, na.rm = TRUE),
    .groups = "drop"
  )



scale_x_date(date_breaks = "1 week", date_labels = "%d %b")


size_mean2 <- size_mean2 %>%
  filter(Round.Order != 104)


plot1 <- ggplot() +
  # Achtergrond: individuele accessies
  geom_line(data = Data_round1all[!is.na(Data_round1all$Size), ],
            aes(x = Measuring.Date, y = Size, group = Plant.ID, color = TREATMENT),
            alpha = 0.1, linewidth = 0.4) +
  # Voorgrond: gemiddelde lijnen
  geom_line(data = size_mean,
            aes(x = Measuring.Date, y = Size_mean, color = TREATMENT, group = TREATMENT),
            linewidth = 1.4) +
  geom_point(data = size_mean,
             aes(x = Measuring.Date, y = Size_mean, color = TREATMENT),
             size = 2.2) +
  # Mooie labels en asinstellingen
  scale_color_manual(values = c("Low Pi" = "#D95F02", "C" = "#1B9E77")) +
  scale_y_continuous() + 
  labs(title = "PLA over time First Screening",
       x = "Measuring Date",
       y = "PLA",
       color = "Treatment") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 0, hjust = 1))



Data_round2all <- Data_round2all %>%
  mutate(Plant.ID = paste(TABLE, COL, ROW, LK_ID, sep = "_"))

plot2 <- ggplot() +
  # Achtergrond: individuele accessies
  geom_line(data = Data_round2all[!is.na(Data_round2all$Size), ],
            aes(x = Measuring.Date, y = Size, group = Plant.ID, color = TREATMENT),
            alpha = 0.1, linewidth = 0.4) +
  # Voorgrond: gemiddelde lijnen
  geom_line(data = size_mean2,
            aes(x = Measuring.Date, y = Size_mean, color = TREATMENT, group = TREATMENT),
            linewidth = 1.4) +
  geom_point(data = size_mean2,
             aes(x = Measuring.Date, y = Size_mean, color = TREATMENT),
             size = 2.2) +
  # Mooie labels en asinstellingen
  scale_color_manual(values = c("Low Pi" = "#D95F02", "C" = "#1B9E77")) +
  scale_y_continuous() + 
  labs(title = "PLA over time Second Screening",
       x = "Measuring Date",
       y = "PLA",
       color = "Treatment") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(patchwork)  

plot1 + plot2

(
  (plot1 + plot2) + 
    plot_layout(guides = "collect") +
    plot_annotation(
      tag_levels = 'A',
      theme = theme(
        plot.tag = element_text(size = 10)  # Pas dit getal aan voor kleinere/grotere letters
      )
    )
) &
  theme(
    legend.text = element_text(size = 7),
    legend.title = element_text(size = 7),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 9)
  )


size_avg <- Data_round1all %>%
  group_by(TREATMENT, Round.Order) %>%
  summarise(Size_mean = mean(Size, na.rm = TRUE)) %>%
  arrange(TREATMENT, Round.Order)

eind_data <- subset(size_avg, Round.Order == 103)

size_avg2 <- Data_round2all %>%
  group_by(TREATMENT, Round.Order) %>%
  summarise(Size_mean = mean(Size, na.rm = TRUE)) %>%
  arrange(TREATMENT, Round.Order)

eind_data2 <- subset(size_avg2, Round.Order == 103)

