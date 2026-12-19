library(tidyverse)
library(lubridate)

# Set this to your root folder
root_folder <- "D:/R/Box Sync/Box/AutomatedDataProcesses/Test/Test/Clarity"

# Find matching child folders
folders <- list.dirs(root_folder, recursive = FALSE, full.names = TRUE)

sensor_counts <- tibble(folder_path = folders) %>%
  mutate(
    folder_name = basename(folder_path),
    monitor_type = case_when(
      str_detect(folder_name, "^Clarity\\.\\d{4}-\\d{2}-\\d{2}\\.\\d{4}-\\d{2}-\\d{2}$") ~ "Clarity",
      str_detect(folder_name, "^PurpleAir\\.\\d{4}-\\d{2}-\\d{2}\\.\\d{4}-\\d{2}-\\d{2}$") ~ "PurpleAir",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(monitor_type)) %>%
  mutate(
    start_date = ymd(str_extract(folder_name, "\\d{4}-\\d{2}-\\d{2}")),
    end_date = ymd(str_extract(folder_name, "\\d{4}-\\d{2}-\\d{2}$")),
    month = floor_date(start_date, "month"),
    file_count = map_int(folder_path, ~ length(list.files(.x, recursive = FALSE, full.names = TRUE))),
    sensor_count = file_count / 2
  ) %>%
  arrange(monitor_type, month)

# Print summary table
print(sensor_counts)

label_data <- sensor_counts %>%
  group_by(monitor_type) %>%
  slice_max(month, n = 1, with_ties = FALSE) %>%
  ungroup()

p <- ggplot(sensor_counts, aes(x = month, y = sensor_count, color = monitor_type)) +
  geom_line(linewidth = 1.25, lineend = "round") +
  geom_point(size = 3.2, stroke = 0.9, aes(fill = monitor_type), shape = 21, color = "white") +
  geom_text_repel(
    data = label_data,
    aes(label = monitor_type),
    nudge_x = 25,
    direction = "y",
    hjust = 0,
    segment.color = NA,
    size = 4.2,
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_color_manual(
    values = c(
      "Clarity" = "#2563EB",
      "PurpleAir" = "#7C3AED"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Clarity" = "#2563EB",
      "PurpleAir" = "#7C3AED"
    )
  ) +
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b\n%Y",
    expand = expansion(mult = c(0.03, 0.18))
  ) +
  scale_y_continuous(
    breaks = pretty_breaks(n = 6),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Sensor coverage over time",
    subtitle = "Estimated monthly sensor count from archived Clarity and PurpleAir files",
    x = NULL,
    y = "Estimated number of sensors",
    caption = "Sensor count estimated as number of files divided by 2, assuming one daily and one hourly file per sensor per month."
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 20, margin = margin(b = 6)),
    plot.subtitle = element_text(size = 12.5, color = "grey35", margin = margin(b = 18)),
    plot.caption = element_text(size = 9.5, color = "grey45", hjust = 0),
    axis.title.y = element_text(size = 11.5, color = "grey25", margin = margin(r = 10)),
    axis.text.x = element_text(size = 10.5, color = "grey25"),
    axis.text.y = element_text(size = 10.5, color = "grey25"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.35),
    plot.margin = margin(18, 38, 18, 18)
  )

print(p)
