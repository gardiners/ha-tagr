library(dplyr)
library(ggplot2)
library(ggqr)
library(httr2)
library(jsonlite)
library(purrr)
library(stringr)
library(readr)
library(tidyr)

# Home Assistant REST API config
ha_url <- Sys.getenv("HA_URL", NA)
ha_token <- Sys.getenv("HA_TOKEN", NA)

if (any(is.na(c(ha_url, ha_token)))) {
  stop("Environment variables HA_URL and HA_TOKEN must be set")
}

# Globals
tags_per_page <- 12
qr_inches <- 2

# Get a data frame of entity data for all entities tagged with "Shopping tag"
entities_template <- r"(
"entity_id","tag_id","friendly_name","labels"
{%- for t in label_entities("Shopping tag") %}
"{{ t }}","{{ state_attr(t, "tag_id") }}","{{ state_attr(t, 'friendly_name') }}","{{ labels(t) | tojson | string | replace("\"", "\"\"")}}"
{%- endfor -%}
)"

entities_req <- request(ha_url) |>
  req_auth_bearer_token(ha_token) |>
  req_url_path_append("template") |>
  req_body_json(list("template" = entities_template))

entities_resp <- entities_req |>
  req_perform()

entities <- entities_resp |>
  resp_body_raw() |>
  I() |>
  read_csv(col_types = "cccc") |>
  mutate(
    friendly_name = str_remove(friendly_name, "^Shopping: "),
    labels = map(labels, fromJSON),
    tag_url = paste0("https://www.home-assistant.io/tag/", tag_id)
  ) |>
  arrange(friendly_name)

# Get distinct locations, identified by tags starting with "location_"
locations <- list_c(entities$labels) |>
  keep(\(x) str_detect(x, "^location_")) |>
  unique()

# Build location-tag dataset, duplicating tags if they have multiple location tags
location_tags <- locations |>
  set_names() |>
  map(
    function(location, all_entities){
      location_entities <- all_entities |>
        filter(map_lgl(labels, \(x) location %in% x))
    },
    all_entities = entities) |>
  list_rbind(names_to = "location") |>
  mutate(
    .by = location,
    page = row_number(friendly_name) %/% (tags_per_page + 1),
    filename = paste0(location, "_", page, ".pdf")
  )

# Build a plot for each location and page
location_plots <- location_tags |>
  nest(.by = filename, .key = "tags") |>
  mutate(
    tag_plot = map(tags, function(tag_data) {
      ggplot(tag_data, aes(x = 0, y = 0)) +
        geom_qr(aes(label = tag_url),
                size = qr_inches) +
        scale_y_continuous(expand = expansion(0)) +
        facet_wrap("friendly_name", nrow = 4, ncol = 3) +
        theme_void() +
        theme(panel.spacing.y = unit(2, "cm"),
              strip.text = element_text(size = 16))
    })
  )

# Write plots to PDF
walk2(location_plots$filename, location_plots$tag_plot,
      function(filename, tag_plot) {
        ggsave(filename = filename,
               plot = tag_plot,
               path = "output",
               width = 210,
               height = 297,
               units = "mm",
               create.dir = TRUE)
      })
