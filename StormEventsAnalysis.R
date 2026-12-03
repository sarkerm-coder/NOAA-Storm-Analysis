## ----setup, include=FALSE-----------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, warning = FALSE)


## ----load-data----------------------------------------------------------------------------
library(dplyr)
library(readr)
folder_path <- "/Users/morzinasarker/Desktop/StormFinalProject"
details_file <- file.path(folder_path, "StormEvents_details-ftp_v1.0_d2026_c20261119.csv")
fatalities_file <- file.path(folder_path, "StormEvents_fatalities-ftp_v1.0_d2026_c20261119.csv")
locations_file <- file.path(folder_path, "StormEvents_locations-ftp_v1.0_d2026_c20261119.csv")
details <- read_csv(details_file, show_col_types = FALSE)
fatalities <- read_csv(fatalities_file, show_col_types = FALSE)
locations <- read_csv(locations_file, show_col_types = FALSE)

joined_data <- details %>%
  left_join(locations, by = "EVENT_ID") %>%
  left_join(fatalities, by = "EVENT_ID")

output_file <- file.path(folder_path, "StormEvents_joined_data.csv")
write_csv(joined_data, output_file)
message("Joined data saved to: ", output_file)
print(head(joined_data))

## ----packages-----------------------------------------------------------------------------
library(tidyr)
library(ggplot2)
library(scales)
library(knitr)


## ----one-row-per-event--------------------------------------------------------------------
events <- joined_data %>%
  distinct(EVENT_ID, .keep_all = TRUE) %>%
  rename_with(~ sub("\\.x$", "", .x), ends_with(".x")) %>%
  select(all_of(names(details)))

c(rows_in_joined_data = nrow(joined_data),
  unique_events       = nrow(events),
  events_in_details   = nrow(details))
  
c(wrong = sum(joined_data$DEATHS_DIRECT + joined_data$DEATHS_INDIRECT),
  correct = sum(events$DEATHS_DIRECT + events$DEATHS_INDIRECT))


## ----clean-variables----------------------------------------------------------------------
parse_damage <- function(x) {
  x <- toupper(trimws(as.character(x)))
  multiplier <- case_when(grepl("K$", x) ~ 1e3, grepl("M$", x) ~ 1e6,
                          grepl("B$", x) ~ 1e9, TRUE ~ 1)
  value <- suppressWarnings(as.numeric(sub("[KMB]$", "", x)))
  ifelse(is.na(value), 0, value * multiplier)
}

events <- events %>% 
  mutate(fatalities_total = DEATHS_DIRECT + DEATHS_INDIRECT,
         injuries_total = INJURIES_DIRECT + INJURIES_INDIRECT,
         prop_dmg = parse_damage(DAMAGE_PROPERTY),
         crop_dmg = parse_damage(DAMAGE_CROPS),
         total_dmg = prop_dmg + crop_dmg, 
         month = factor(MONTH_NAME, levels = month.name))
us_states <- c(toupper(state.name), "DISTRICT OF COLUMBIA")
events_states <- events %>% filter(STATE %in% us_states)


## ----health-table-------------------------------------------------------------------------
health_by_type <- events %>%
  group_by(EVENT_TYPE) %>%
  summarise(events = n (),
            fatalities = sum(fatalities_total, na.rm = TRUE),
            injuries = sum(injuries_total, na.rm = TRUE),
            total_harm = fatalities + injuries, .groups = "drop") %>%
  arrange(desc(total_harm))
kable(head(health_by_type, 10), caption = "Table 1. Top 10 event types by deaths and injuries, JAN-AUG 2026 ")

## ----fig1, fig.cap= "FIGURE 1. Deaths(left) and Injuries(right)for the 10 most harmful event types, JAN-AUG 2026"----
top10_health <- head(health_by_type, 10)
top10_health %>%
  select(EVENT_TYPE, Deaths = fatalities, Injuries = injuries) %>%
  pivot_longer(c(Deaths, Injuries), names_to = "measure", values_to = "people") %>%
  mutate(EVENT_TYPE = factor(EVENT_TYPE, levels = rev(top10_health$EVENT_TYPE))) %>%
  ggplot(aes(x = people, y = EVENT_TYPE, fill = measure)) + geom_col(show.legend = FALSE) + 
  facet_wrap(~ measure, scales = "free_x") + 
  labs(title = "Most harmful weather events, U.S. 2026", x = "Number of people", y = NULL) + theme_minimal()


## ----table2-------------------------------------------------------------------------------
type_counts <- events_states %>% count(EVENT_TYPE, sort = TRUE)
state_top <- events_states %>%
  count(STATE, EVENT_TYPE) %>%
  group_by(STATE) %>%
  mutate(state_total = sum(n)) %>%
  slice_max(n, n=1, with_ties = FALSE) %>%
  ungroup() %>% arrange(desc(state_total))
kable(state_top, caption = "Table 2. Most common event type in each state ( n = events of that type)")


## ----fig.height=10, fig.cap="Figure 2. Number of events for the 10 most common event types in each state, JAN-AUG 2026. Darker colors = more events"----
top10_types <- type_counts$EVENT_TYPE[1:10]
events_states %>%
  filter(EVENT_TYPE %in% top10_types) %>%
  count(STATE, EVENT_TYPE) %>%
  ggplot(aes(x = EVENT_TYPE, y = STATE, fill = n)) + geom_tile(color = "white") + 
  scale_fill_gradient(low = "#FFF5EB", high = "#7F2704", trans = "sqrt", name = "Events") + labs(title= "Most common weather events by state, 2026", x = NULL, y = NULL) + theme_minimal() + theme(axis.text.x = element_text(angle = 40, hjust = 1))


## ----fig3, fig.height=8, fig.cap="Figure 3. Percent of each event type's events that happened in each month, JAN-AUG 2026. Each row adds up to 100%"----
top15_types <- type_counts$EVENT_TYPE[1:15]
month_profile <- events %>%
  filter(EVENT_TYPE %in% top15_types, !is.na(month)) %>%
  mutate(month = droplevels(month)) %>%
  count(EVENT_TYPE, month) %>%
  complete(EVENT_TYPE, month, fill = list(n = 0)) %>%
  group_by(EVENT_TYPE) %>% mutate(share = n / sum(n)) %>% ungroup()
ggplot(month_profile, aes(x = month, y = EVENT_TYPE, fill = share )) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#FFF5EB", high = "#D94801", labels = percent, name = "Share") + scale_x_discrete(labels = function(x) substr(x,1,3)) +
  labs(title = "When each weather event happens, JAN-AUG 2026", x = NULL, y = NULL) + theme_minimal()

## ----table3-------------------------------------------------------------------------------
peak_months <- events %>%
  filter(!is.na(month)) %>%
  count(EVENT_TYPE, month) %>%
  group_by(EVENT_TYPE) %>%
  mutate(total = sum(n), share = round(100 * n / total)) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>% arrange(desc(total))
kable(head(peak_months, 20), caption = "Table 3. Peak month for the 20 most common event types (share in %)")


## ----table4-------------------------------------------------------------------------------
damage_by_type <- events %>%
  group_by(EVENT_TYPE) %>%
  summarise(property_M = round(sum(prop_dmg) / 1e6, 1),
            crops_M = round(sum(crop_dmg) / 1e6, 1),
            total_M = round(sum(total_dmg) / 1e6, 1), .groups = "drop") %>%
  arrange(desc(total_M))
kable(head(damage_by_type, 10), caption = "Table 4. Top 10 event types by damage (millions of $), JAN-AUG 2026 ")


## ----fig4, fig.cap="Figure 4. Total Property and Crop damage for the 10 most expensive event types, JAN-AUG 2026."----
top10_dmg <- head(damage_by_type, 10)
ggplot(top10_dmg, aes(x = total_M, y = reorder(EVENT_TYPE, total_M))) + geom_col(fill = "#35978F") +
  labs(title = "Most Expensive weather events, U.S. 2026", x = "Damage (millions of $)", y = NULL) + theme_minimal()
intersect(top10_dmg$EVENT_TYPE, top10_health$EVENT_TYPE)

