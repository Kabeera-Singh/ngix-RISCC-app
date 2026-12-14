# ==============================================================================
# Climate-Smart Plant Selection Application - State Filter Version
# ==============================================================================

# Load Required Libraries =====================================================
# These libraries are essential for the application's functionality:
# - dplyr, stringr: Data manipulation (lighter than full tidyverse)
# - shiny: Web application framework
# - shinyWidgets: Enhanced UI widgets (e.g., treeInput, noUiSliderInput)
# - DT: Interactive data tables
# - shinyjs: JavaScript operations in Shiny
# - data.table: Efficient data handling
library(dplyr)
library(stringr)
library(shiny)
library(shinyWidgets)
library(DT)
library(shinyjs)
library(data.table)

# Global Configuration ========================================================

# Constants
REQUIRED_FILTER_CATEGORIES <- c("Growth Habit", "Climate Status", "Sun Level", "Moisture Level")
DEFAULT_PAGE_SIZE <- 20
DEFAULT_COLUMNS <- c("Sun Level", "Moisture Level")

# Column Tooltips and Descriptions
COLUMN_TOOLTIPS <- list(
  "Match Score" = "The match score represents the percentage of your sorting criteria a given species meets out of 100%. A higher match score is a better match to your preferences.",
  "Scientific Name" = "The official binomial nomenclature (genus and species) of the plant.",
  "Common Name" = "The widely recognized common or vernacular name of the plant species.",
  "Min Zone" = "The lowest USDA hardiness zone where this plant can survive winter.",
  "Max Zone" = "The highest USDA hardiness zone where this plant typically thrives.",
  "Growth Habit" = "The plant's growth form, such as annual, perennial, shrub, tree, vine, or grass.",
  "Climate Status" = "Classification indicating how well the plant adapts to climate change scenarios.",
  "Sun Level" = "Light requirements: Full Sun (6+ hours), Part Shade (3-6 hours), or Full Shade (less than 3 hours).",
  "Moisture Level" = "Water preference: Dry, Medium, Moist, or Wet soil conditions.",
  "Soil Type" = "Preferred soil characteristics: Sandy, Loam, Clay, Well-drained, or Moist.",
  "Bloom Period" = "The month or season when the plant produces flowers.",
  "Max Height" = "The maximum expected height the plant will reach at maturity.",
  "Color" = "The predominant color of the plant's flowers or foliage.",
  "Interesting Foliage" = "Indicates whether the plant has notable foliage characteristics or texture.",
  "Showy" = "Indicates whether the plant has visually striking or prominent flowers.",
  "Garden Aggressive" = "Indicates if the plant tends to self-seed or spread aggressively in gardens.",
  "Wildlife Services" = "Types of wildlife that benefit from this plant (e.g., birds, pollinators, mammals).",
  "Pollinators" = "Types of pollinators attracted to this plant (e.g., bees, butterflies, hummingbirds).",
  "Propagation Methods" = "Ways to reproduce the plant: from seed, cuttings, division, or other methods.",
  "Propagation Description" = "Ways to reproduce the plant: from seed, cuttings, division, or other methods."
)

# State abbreviations mapping for data filtering
STATE_ABBREVIATIONS <- c(
  "New York" = "NY", "Connecticut" = "CT", "Rhode Island" = "RI",
  "Massachusetts" = "MA", "New Hampshire" = "NH", "Vermont" = "VT",
  "Maine" = "ME", "Ohio" = "OH", "West Virginia" = "WV",
  "Virginia" = "VA", "Maryland" = "MD", "New Jersey" = "NJ",
  "Delaware" = "DE", "Pennsylvania" = "PA", "Kentucky" = "KY"
)

AVAILABLE_STATES <- names(STATE_ABBREVIATIONS)

# Data Loading and Preprocessing ==============================================
# Map CSV column names (spaces) to internal names (dots) for filter_config compatibility
CSV_TO_INTERNAL_NAMES <- c(
  "Scientific Name" = "Scientific.Name", "Common Name" = "Common.Name",
  "Growth Habit" = "Growth.Habit", "Hardiness Zone Low" = "Hardiness.Zone.Low",
  "Hardiness Zone High" = "Hardiness.Zone.High", "Climate Status" = "Climate.Status",
  "Sun Level" = "Sun.Level", "Moisture Level" = "Moisture.Level",
  "Soil Type" = "Soil.Type", "Bloom Period" = "Bloom.Period",
  "Interesting Foliage" = "Interesting.Foliage", "Garden Aggressive" = "Garden.Aggressive",
  "Wildlife Services" = "Wildlife.Services", "Propagation Methods" = "Propagation.Methods",
  "Propagation Keywords" = "Propagation.Keywords"
)

load_application_data <- function() {
  tryCatch({
    plants <- data.table::fread("data/ClimateSmart_Data_Cleaned.csv")
    # Normalize column names for compatibility with filter_config
    for (old_name in names(CSV_TO_INTERNAL_NAMES)) {
      if (old_name %in% names(plants)) {
        data.table::setnames(plants, old_name, CSV_TO_INTERNAL_NAMES[old_name])
      }
    }
    list(plants = plants)
  }, error = function(e) stop(paste("Failed to load data files:", e$message)))
}

create_filter_configuration <- function() {
  data.frame(
    column_name = c("Growth.Habit", "Sun.Level", "Moisture.Level", "Soil.Type", 
                   "Bloom.Period","max_height", "Color", "Interesting.Foliage", "Showy", 
                   "Garden.Aggressive",  "Wildlife.Services", "Pollinators", 
                   "Climate.Status"),
    display_name = c("Growth Habit", "Sun Level", "Moisture Level", "Soil Type", 
                    "Bloom Period", "Max Height", "Color", "Interesting Foliage", "Showy", 
                    "Garden Aggressive", "Wildlife Services", "Pollinators", 
                    "Climate Status"),
    stringsAsFactors = FALSE
  )
}

# Clean and preprocess the raw plant database
# Parameters:
#   raw_plant_data: Raw data frame from CSV
#   filter_config: Filter configuration data frame
# Returns: Cleaned data frame with standardized column names
clean_plant_database <- function(raw_plant_data, filter_config) {
  raw_plant_data %>%
    select(State, Scientific.Name, Common.Name, Hardiness.Zone.Low, Hardiness.Zone.High,
           all_of(intersect(filter_config$column_name, names(.))), Propagation.Methods, 
           Propagation.Keywords, Climate.Status) %>%
    filter(!is.na(Hardiness.Zone.Low) & !is.na(Hardiness.Zone.High)) %>%
    rename(
      state = State,
      scientific_name = Scientific.Name,
      common_name = Common.Name,
      min_hardiness_zone = Hardiness.Zone.Low,
      max_hardiness_zone = Hardiness.Zone.High,
      propagation_methods = Propagation.Methods,
      propagation_keywords = Propagation.Keywords
    ) %>%
    mutate(
      match_score = 0,
      hardiness_zone_numeric = min_hardiness_zone
    )
}

# Unified ordering function with switch statement
# Orders values based on preferred order, placing unmatched values at the end
# Parameters:
#   values: Vector of values to order
#   preferred_order: Vector of preferred order
# Returns: Ordered vector
order_by_preference <- function(values, preferred_order) {
  matched_values <- preferred_order[preferred_order %in% values]
  unmatched_values <- sort(values[!values %in% preferred_order])
  c(matched_values, unmatched_values)
}

# Apply custom ordering based on category
# Uses predefined preferred orders for different plant characteristics
# Parameters:
#   values: Vector of values to order
#   category: Category name (e.g., "Growth Habit")
# Returns: Ordered vector of unique values
apply_custom_ordering <- function(values, category) {
  if (length(values) == 0) return(values)
  
  clean_values <- unique(values[!is.na(values) & values != "" & values != "NA"])
  if (length(clean_values) == 0) return(character(0))
  
  # Special handling for Hardiness Zone - numeric ordering
  if (category == "Hardiness Zone") {
    numeric_values <- as.numeric(clean_values)
    return(as.character(sort(numeric_values)))
  }
  
  preferred_order <- switch(category,
    "Growth Habit" = c("Annual", "Perennial Herb", "Grass", "Fern", "Vine", "Shrub", "Tree", "Other"),
    "Sun Level" = c("Full Sun", "Part Shade", "Full Shade", "Not Specified"),
    "Moisture Level" = c("Dry", "Medium", "Moist", "Wet", "Not Specified"),
    "Soil Type" = c("Sandy", "Loam", "Clay", "Well-drained", "Moist", "Other", "Not Specified"),
    "Bloom Period" = c("January", "February", "March", "April", "May", "June",
                      "July", "August", "September", "October", "November", "December",
                      "Indeterminate", "Non-flowering", "Rarely Flowers", "Not Specified"),
    "Max Height" = c("Very Small (0-2 ft)", "Small (2-5 ft)", "Medium (5-10 ft)", "Large (10-20 ft)", "Very Large (20-50 ft)", "Huge (50+ ft)"),
    "Color" = c("Red", "Orange", "Yellow", "Green", "Blue", "Purple", "Violet", 
               "Pink", "Brown", "White", "Not Applicable"),
    "Wildlife Services" = c("Birds", "Mammals", "Reptiles", "Amphibians", "Insects", "Not Specified"),
    # Default ordering for unspecified categories
    {
      special_endings <- c("Other", "None", "Not Specified", "Not Applicable", "Indeterminate")
      regular_values <- sort(clean_values[!clean_values %in% special_endings])
      special_values <- clean_values[clean_values %in% special_endings]
      special_sorted <- special_values[order(match(special_values, special_endings))]
      return(c(regular_values, special_sorted))
    }
  )
  
  # For Bloom Period and Wildlife Services, only return values that are in the preferred order list
  if (category == "Bloom Period" || category == "Wildlife Services") {
    clean_values <- clean_values[clean_values %in% preferred_order]
  }
  
  order_by_preference(clean_values, preferred_order)
}

# Extract categorical values from a data column
# Splits comma-separated values and applies custom ordering
# Parameters:
#   data: Data frame
#   column_name: Name of the column to extract values from
# Returns: Ordered vector of unique values
extract_categorical_values <- function(data, column_name) {
  if (!column_name %in% names(data)) return(character(0))
  
  all_values <- unlist(strsplit(paste(data[[column_name]], collapse = ","), "[,;/]"))
  cleaned_values <- all_values %>%
    str_trim() %>%
    .[. != "" & !is.na(.)] %>%
    unique()
  
  category <- get_display_name_for_column(column_name)
  apply_custom_ordering(cleaned_values, category)
}

# Get display name for a column name
# Maps internal column names to user-friendly display names
# Parameters:
#   column_name: Internal column name
# Returns: Display name string
get_display_name_for_column <- function(column_name) {
  display_mapping <- c(
    "Growth.Habit" = "Growth Habit", "Sun.Level" = "Sun Level",
    "Moisture.Level" = "Moisture Level", "Soil.Type" = "Soil Type",
    "Bloom.Period" = "Bloom Period", "max_height" = "Max Height", "Color" = "Color",
    "Interesting.Foliage" = "Interesting Foliage", "Showy" = "Showy",
    "Garden.Aggressive" = "Garden Aggressive", "Wildlife.Services" = "Wildlife Services",
    "Pollinators" = "Pollinators", "Climate.Status" = "Climate Status",
    "propagation_keywords" = "Propagation Keywords",
    "hardiness_zone_numeric" = "Hardiness Zone"
  )
  
  ifelse(column_name %in% names(display_mapping), display_mapping[column_name], column_name)
}

# Get tooltip for a column name
get_column_tooltip <- function(column_name) {
  tooltip <- COLUMN_TOOLTIPS[[column_name]]
  if (is.null(tooltip)) return("")
  tooltip
}

# Pre-compute tooltip JS map at startup (avoids rebuilding on every table render)
COLUMN_TOOLTIPS_JS <- paste(
  sprintf('"%s": "%s"', names(COLUMN_TOOLTIPS),
    vapply(COLUMN_TOOLTIPS, function(t) gsub('"', '\\\\"', gsub('\n', ' ', t)), character(1))),
  collapse = ", "
)

create_filter_options <- function(plant_data, filter_config) {
  filter_options <- data.frame(
    column_name = character(0),
    display_name = character(0),
    available_values = character(0),
    is_filter = logical(0),
    stringsAsFactors = FALSE
  )
  
  # Process all columns including hardiness zone
  all_columns <- c(filter_config$column_name, "propagation_keywords", "hardiness_zone_numeric")
  all_display_names <- c(filter_config$display_name, "Propagation Keywords", "Hardiness Zone")
  
  for (i in seq_along(all_columns)) {
    # Special handling for hardiness zone
    if (all_columns[i] == "hardiness_zone_numeric") {
      values <- as.character(1:12)
    } else {
      values <- extract_categorical_values(plant_data, all_columns[i])
    }
    
    if (length(values) > 0) {
      is_filter_column <- all_display_names[i] %in% REQUIRED_FILTER_CATEGORIES
      filter_options <- rbind(filter_options, data.frame(
        column_name = all_columns[i],
        display_name = all_display_names[i],
        available_values = paste(values, collapse = ","),
        is_filter = is_filter_column,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # Separate filter and sorting columns
  filter_columns <- filter_options[filter_options$is_filter, ]
  sorting_columns <- filter_options[!filter_options$is_filter, ]
  
  # Order filter columns by priority
  filter_priority_order <- c("Growth Habit", "Climate Status", "Sun Level", "Moisture Level")
  filter_columns <- filter_columns[match(filter_priority_order, filter_columns$display_name), ]
  filter_columns <- filter_columns[!is.na(filter_columns$column_name), ]
  
  # Order sorting columns by priority, then alphabetically
  sorting_priority_order <- c("Hardiness Zone")
  sorting_columns_priority <- sorting_columns[sorting_columns$display_name %in% sorting_priority_order, ]
  sorting_columns_priority <- sorting_columns_priority[match(sorting_priority_order, sorting_columns_priority$display_name), ]
  sorting_columns_priority <- sorting_columns_priority[!is.na(sorting_columns_priority$column_name), ]
  
  sorting_columns_remaining <- sorting_columns[!sorting_columns$display_name %in% sorting_priority_order, ]
  sorting_columns_remaining <- sorting_columns_remaining[order(sorting_columns_remaining$display_name), ]
  
  sorting_columns <- rbind(sorting_columns_priority, sorting_columns_remaining)
  
  # Combine back together
  rbind(filter_columns, sorting_columns)
}
# Create filter tree structure for UI
# Builds hierarchical tree structure for filter categories
# Parameters:
#   filter_options: Filter options data frame
# Returns: List representing tree structure
create_filter_tree <- function(filter_options) {
  tree_structure <- list()
  node_id_counter <- 1
  
  # Get only filter columns for the filter tree
  filter_columns <- filter_options[filter_options$is_filter, ]
  
  # Add filter columns as categories with their values as children
  for (i in seq_len(nrow(filter_columns))) {
    category <- filter_columns$display_name[i]
    values <- str_trim(strsplit(filter_columns$available_values[i], ",")[[1]])
    values <- values[values != "" & !is.na(values)]
    
    if (length(values) == 0) next
    
    category_node <- list(
      text = category,
      id = paste0("filter_category_", node_id_counter),
      children = lapply(values, function(value) {
        node_id_counter <<- node_id_counter + 1
        list(text = value, id = paste0("filter_item_", node_id_counter))
      })
    )
    node_id_counter <- node_id_counter + 1
    tree_structure <- append(tree_structure, list(category_node))
  }
  
  tree_structure
}

# Create sorting tree structure for UI
# Builds hierarchical tree structure for sorting categories
# Parameters:
#   filter_options: Filter options data frame
# Returns: List representing tree structure
create_sorting_tree <- function(filter_options) {
  tree_structure <- list()
  node_id_counter <- 1000  # Start with higher numbers to avoid conflicts
  
  # Get only sorting columns for the sorting tree
  sorting_columns <- filter_options[!filter_options$is_filter, ]
  
  # Add sorting columns as categories with their values as children
  for (i in seq_len(nrow(sorting_columns))) {
    category <- sorting_columns$display_name[i]
    values <- str_trim(strsplit(sorting_columns$available_values[i], ",")[[1]])
    values <- values[values != "" & !is.na(values)]
    
    if (length(values) == 0) next
    
    category_node <- list(
      text = category,
      id = paste0("sorting_category_", node_id_counter),
      children = lapply(values, function(value) {
        node_id_counter <<- node_id_counter + 1
        list(text = value, id = paste0("sorting_item_", node_id_counter))
      })
    )
    node_id_counter <- node_id_counter + 1
    tree_structure <- append(tree_structure, list(category_node))
  }
  
  tree_structure
}

# Create tree node mapping for selected criteria parsing
# Maps tree node IDs to their corresponding categories and values
# Parameters:
#   filter_tree: Filter tree structure
#   sorting_tree: Sorting tree structure
#   filter_options: Filter options data frame
# Returns: Data frame mapping node IDs to categories and values
create_tree_mapping <- function(filter_tree, sorting_tree, filter_options) {
  mapping <- data.frame(
    node_id = character(0),
    category = character(0),
    value = character(0),
    is_filter = logical(0),
    stringsAsFactors = FALSE
  )
  
  # Process filter tree
  for (category_node in filter_tree) {
    if (!is.null(category_node$children)) {
      category <- category_node$text
      is_filter_category <- any(filter_options$display_name == category & filter_options$is_filter)
      
      for (child_node in category_node$children) {
        mapping <- rbind(mapping, data.frame(
          node_id = child_node$id,
          category = category,
          value = child_node$text,
          is_filter = is_filter_category,
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  # Process sorting tree
  for (category_node in sorting_tree) {
    if (!is.null(category_node$children)) {
      category <- category_node$text
      is_filter_category <- any(filter_options$display_name == category & filter_options$is_filter)
      
      for (child_node in category_node$children) {
        mapping <- rbind(mapping, data.frame(
          node_id = child_node$id,
          category = category,
          value = child_node$text,
          is_filter = is_filter_category,
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  
  mapping
}

# Initialize Application Data =================================================
# Use pre-computed RDS if available (run scripts/prepare_plant_data.R to generate)
FILTER_OPTIONS_PATH <- "data/filter_options.rds"
PLANTS_BY_STATE_DIR <- "data/plants_by_state"
USE_PRECOMPUTED <- file.exists(FILTER_OPTIONS_PATH) && dir.exists(PLANTS_BY_STATE_DIR)

if (USE_PRECOMPUTED) {
  filter_options_bundle <- readRDS(FILTER_OPTIONS_PATH)
  complete_filter_options <- filter_options_bundle$complete_filter_options
  filter_tree_structure <- filter_options_bundle$filter_tree_structure
  sorting_tree_structure <- filter_options_bundle$sorting_tree_structure
  tree_node_mapping <- filter_options_bundle$tree_node_mapping
  cleaned_plant_data <- NULL  # Not needed; we load by state
  filter_configuration <- create_filter_configuration()
} else {
  app_data <- load_application_data()
  plant_data_raw <- app_data$plants
  filter_configuration <- create_filter_configuration()
  cleaned_plant_data <- clean_plant_database(plant_data_raw, filter_configuration)
  complete_filter_options <- create_filter_options(cleaned_plant_data, filter_configuration)
  filter_tree_structure <- create_filter_tree(complete_filter_options)
  sorting_tree_structure <- create_sorting_tree(complete_filter_options)
  tree_node_mapping <- create_tree_mapping(filter_tree_structure, sorting_tree_structure, complete_filter_options)
}

# Shared caches (one copy for all users) ======================================
# Every user shares a single R process, so repeated work queues everyone up.
# Load each state's plant list once at startup instead of re-reading its file
# on every change (12 small files, about 1 MB in memory).
STATE_PLANTS <- if (USE_PRECOMPUTED) {
  state_files <- list.files(PLANTS_BY_STATE_DIR, pattern = "\\.rds$", full.names = TRUE)
  setNames(lapply(state_files, function(f) as.data.frame(readRDS(f))),
           sub("\\.rds$", "", basename(state_files)))
} else {
  NULL
}

# Results and finished tables, keyed by state + selected filters/sorts. In a
# room of people picking the same state and filters, each combination is
# computed once and then served from memory.
RESULTS_CACHE <- cachem::cache_mem(max_size = 300 * 1024^2)

cache_key <- function(prefix, selection) {
  paste0(prefix, rlang::hash(selection))
}

# User Interface Definition ===================================================
ui <- fluidPage(
  # Include CSS and JavaScript dependencies
  tags$head(
    tags$script(async = NA, src = "https://www.googletagmanager.com/gtag/js?id=G-1R3RGCQW0P"),
    tags$script(HTML("
      window.dataLayer = window.dataLayer || [];
      function gtag(){dataLayer.push(arguments);}
      gtag('js', new Date());
      gtag('config', 'G-1R3RGCQW0P');
    ")),
    tags$link(rel = "stylesheet", type = "text/css", href = "shared-colors.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
    # Font Awesome served from this server (bundled with Shiny's fontawesome package),
    # not cdnjs, so network filters that block third-party CDNs can't stall the page
    fontawesome::fa_html_dependency(),
    tags$script(HTML("
      $(document).on('shiny:disconnected', function(event) {
        if (!$('#proxy-error-banner').length) {
          $('body').prepend(
            '<div id=\"proxy-error-banner\" style=\"background:#fff3cd;border:1px solid #ffc107;padding:15px;margin:10px;border-radius:8px;text-align:center;\">' +
            '<strong>Connection Issue Detected</strong><br>' +
            'If you are on a government or corporate network (VPN, Zscaler, etc.), its security software may be blocking this tool.<br>' +
            '<strong>Solutions:</strong> Reload the page, try a personal network or mobile hotspot, or ask your IT department to allow ' +
            '<strong>www.climatesmartnativeplants.org</strong>.' +
            '</div>'
          );
        }
      });

      // GA4 custom event handler for Shiny server messages
      Shiny.addCustomMessageHandler('ga_event', function(data) {
        if (typeof gtag !== 'undefined') {
          gtag('event', data.event_name, data.params || {});
        }
      });

      // Track DT export button clicks (CSV, Excel, PDF)
      $(document).on('click', '.dt-button', function() {
        var btnText = $(this).text().trim().toLowerCase();
        if (typeof gtag !== 'undefined') {
          gtag('event', 'export_data', {
            export_format: btnText,
            tool: 'plant_selection'
          });
        }
      });
    "))
  ),
  
  # Enable shinyjs for dynamic UI interactions
  useShinyjs(),
  
  div(class = "app-header",
    div(class = "header-container",
      h1("Climate-Smart Plant Selection"),
      a(href = "/", class = "home-btn",
        tags$i(class = "fas fa-home"), " Back to Home"
      )
    )
  ),
  
  div(class = "main-container",
    div(class = "info-card",
      h5(tags$i(class = "fas fa-info-circle"), " How to Use This Tool"),
      p("Select your state and desired site and plant characteristics below. Filter preferences will subset the returned species list to match the filters. Sorting preferences will re-order the list based on a match score."),
      div(class = "match-score-explanation",
        p(tags$strong("Match Score:"), " The match score represents the percentage of your sorting criteria a given species meets out of 100%. A higher match score is a better match to your preferences.")
      ),
      p("This tool is intended to help home gardeners and landscape professionals make climate-smart plant choices that support resilient ecosystems. Looking for sources of native plants? Try searching for vendors aggregated by ",
        tags$a(href = "https://nativegardendesigns.wildones.org/nursery-list/", "Wild Ones"), ", ",
        tags$a(href = "https://www.audubon.org/native-plants", "the Audubon Society"), ", ",
        tags$a(href = "https://homegrownnationalpark.org/directory/", "Homegrown National Park"), ", or ",
        tags$a(href = "https://xerces.org/pollinator-conservation/native-plant-nursery-and-seed-directory", "the Xerces Society"), ". ",
        "Or if you're looking specifically for nurseries that sell ", tags$em("only"),
        " native plants sourced from local/regional genotypes, find those aggregated by ",
        tags$a(href = "https://beechhollowfarms.com/native-plant-nurseries/", "Beech Hollow Farms"), "."
      )
    ),
    
    div(class = "main-layout",
      div(class = "sidebar",
        div(class = "filter-card",
          div(class = "filter-header",
            h5(tags$i(class = "fas fa-filter"), " Filter Options")
          ),
          div(class = "filter-body",
            div(class = "form-group",
              tags$label(`for` = "selected_state",
                tags$i(class = "fas fa-map-marker-alt"), " Choose your state"
              ),
              selectInput("selected_state", label = NULL,
                choices = c(selected = NULL, AVAILABLE_STATES), width = "100%")
            ),
            

            div(class = "characteristics-section",
              div(class = "characteristics-header",
                h6(class = "characteristics-title",
                  tags$i(class = "fas fa-seedling"), " Plant Characteristics"
                ),
                actionButton("clear_all_filters", "Clear All", 
                           class = "btn-clear", style = "margin-left: auto;")
              ),
              
              # Split into two separate sections for filters and sorting
              div(class = "filter-subsection",
                div(class = "subsection-title", "Filter Preferences (Filters dataset)"),
                treeInput("filter_tree", label = NULL,
                  choices = filter_tree_structure, returnValue = "id", closeDepth = 0)
              ),
              
              div(class = "sorting-subsection",
                div(class = "subsection-title", "Sorting Preferences (sorts by best match)"),
                treeInput("sorting_tree", label = NULL,
                  choices = sorting_tree_structure, returnValue = "id", closeDepth = 0)
              )
            )
          )
        )
      ),
      
      div(class = "main-panel",
        div(class = "results-card",
          div(class = "results-header",
            h5(tags$i(class = "fas fa-list"), " Species List"),
            div(class = "results-count",
              textOutput("plant_results_count", inline = TRUE)
            )
          ),
          
          div(class = "table-container",
            DT::dataTableOutput("plant_results_table")
          )
        )
      )
    )
  ),
  
  tags$footer(class = "app-footer",
    div(class = "footer-container",
      p(
        tags$strong("Recommended Citation:"),
        " Singh, K., M.E. Fertakos, T.W.M. Nuhfer, J.M. Allen, E.M. Beaury, B.A. Bradley. C-SNaP Tools: Climate-smart native plant selection. URL: https://www.climatesmartnativeplants.org/plant-selection/, access date."
      ),
      p(
        tags$strong("Publication:"),
        " This tool is based on: Fertakos, M.E., T.W.M. Nuhfer, E.M. Beaury, S. Birch, K. Singh, B.A. Bradley, C. Marshner, and J.M. Allen. 2026. The climate smart gardening database: Native and near-native garden plants for the northeastern United States. In review."
      ),
      p(
        tags$strong("Funding Acknowledgement:"),
        " This tool was partially supported by the U.S. Geological Survey's Northeast Climate Adaptation Science Center through grants G23AC00614-00, G22AC00084-02, and G19AC00091 and NSF GRFP No. 1938059."
      )
    )
  )
)

# Server Logic =================================================================
server <- function(input, output, session) {
  
  observeEvent(input$clear_all_filters, {
    tryCatch({
      updateTreeInput(session = session, inputId = "filter_tree",
                     selected = character(0))
      updateTreeInput(session = session, inputId = "sorting_tree",
                     selected = character(0))
    }, error = function(e) message("Error clearing filters: ", e$message))
  })

  # GA4 Analytics Event Tracking ================================================
  ga_event <- function(event_name, params = list()) {
    params$tool <- "plant_selection"
    session$sendCustomMessage("ga_event", list(event_name = event_name, params = params))
  }

  observeEvent(input$selected_state, {
    req(input$selected_state)
    ga_event("select_state", list(state = input$selected_state))
  }, ignoreInit = TRUE)

  observeEvent(input$filter_tree, {
    ga_event("apply_filter", list(filter_count = length(input$filter_tree)))
  }, ignoreInit = TRUE)

  observeEvent(input$sorting_tree, {
    ga_event("apply_sort", list(sort_count = length(input$sorting_tree)))
  }, ignoreInit = TRUE)

  observeEvent(input$clear_all_filters, {
    ga_event("clear_filters")
  }, ignoreInit = TRUE)

  # Helper Functions for Data Processing ======================================
  
  # Helper function to expand bloom period ranges
  # Converts month ranges (e.g., "January, March") to full month lists
  # Parameters:
  #   bloom_str: Bloom period string (comma-separated months)
  # Returns: Vector of individual months or ranges expanded
  expand_bloom_period <- function(bloom_str) {
    months <- c("January", "February", "March", "April", "May", "June", 
                "July", "August", "September", "October", "November", "December")
    parts <- str_trim(strsplit(as.character(bloom_str), "-")[[1]])
    expanded <- c()
    
    if (length(parts) == 2) {
      # Assume two parts indicate a range (e.g., "January, March" = Jan, Feb, Mar)
      start <- match(parts[1], months)
      end <- match(parts[2], months)
      if (!is.na(start) && !is.na(end) && start <= end) {
        expanded <- months[start:end]
      } else {
        expanded <- parts  # Fallback if not a valid range
      }
    } else {
      # Single month or multiple non-range months
      expanded <- parts
    }
    
    unique(expanded)
  }
  
  # Parse selected criteria from tree inputs
  # Converts selected node IDs to filter and sorting criteria
  # Parameters:
  #   filter_ids: Selected filter tree node IDs
  #   sorting_ids: Selected sorting tree node IDs
  # Returns: List with filter_criteria, sorting_criteria, and propagation_selected
  parse_selected_criteria <- function(filter_ids, sorting_ids) {
    filter_criteria <- list()
    sorting_criteria <- list()
    propagation_selected <- FALSE
    
    all_selected_ids <- c(filter_ids, sorting_ids)
    
    if (length(all_selected_ids) > 0 && nrow(tree_node_mapping) > 0) {
      for (node_id in all_selected_ids) {
        matching_nodes <- tree_node_mapping[tree_node_mapping$node_id == node_id, ]
        
        if (nrow(matching_nodes) > 0) {
          node_info <- matching_nodes[1, ]
          category <- as.character(node_info$category)
          value <- as.character(node_info$value)
          is_filter <- node_info$is_filter
          
          if (category == "Propagation Keywords") {
            propagation_selected <- TRUE
          } else if (is_filter) {
            filter_criteria[[category]] <- c(filter_criteria[[category]], value)
          } else {
            sorting_criteria[[category]] <- c(sorting_criteria[[category]], value)
          }
        }
      }
    }
    
    list(
      filter_criteria = filter_criteria, 
      sorting_criteria = sorting_criteria, 
      propagation_selected = propagation_selected
    )
  }
  
  # Get column name for a given category
  # Maps display category names back to internal column names
  # Parameters:
  #   category: Display category name
  # Returns: Internal column name or NULL if not found
  get_column_name_for_category <- function(category) {
    column_mapping <- c("Growth Habit" = "Growth.Habit", "Climate Status" = "Climate.Status", "Max Height" = "max_height", "Hardiness Zone" = "hardiness_zone_numeric")
    if (category %in% names(column_mapping)) return(column_mapping[category])
    
    matching_config <- filter_configuration[filter_configuration$display_name == category, ]
    if (nrow(matching_config) > 0) return(matching_config$column_name[1])
    NULL
  }
  
  # Internal: compute match counts per plant (shared logic for check and count)
  compute_category_match_counts <- function(plant_data, column_name, target_values) {
    if (!column_name %in% names(plant_data)) return(rep(0L, nrow(plant_data)))
    target_values <- target_values[!is.na(target_values) & target_values != ""]
    if (length(target_values) == 0) return(rep(0L, nrow(plant_data)))
    n <- nrow(plant_data)
    if (column_name == "hardiness_zone_numeric") {
      target_zones <- as.numeric(target_values)
      target_zones <- target_zones[!is.na(target_zones)]
      if (length(target_zones) == 0) return(rep(0L, n))
      plant_min <- plant_data$min_hardiness_zone
      plant_max <- plant_data$max_hardiness_zone
      counts <- rep(0L, n)
      for (tz in target_zones) {
        counts <- counts + as.integer(tz >= plant_min & tz <= plant_max & !is.na(plant_min) & !is.na(plant_max))
      }
      return(counts)
    }
    if (column_name == "Bloom.Period") {
      # Use pre-expanded bloom months if available (from prepare_plant_data.R)
      if ("bloom_months_expanded" %in% names(plant_data)) {
        plant_values_list <- plant_data$bloom_months_expanded
      } else {
        plant_values_list <- lapply(seq_len(n), function(i) expand_bloom_period(plant_data[[column_name]][i]))
      }
      return(count_list_matches(plant_values_list, target_values))
    }
    # Vectorized: one trimws()/tolower() over all values instead of str_trim()
    # per plant. The per-plant version was the largest single CPU cost under
    # load (~30% of R's time), mostly stringr's argument checking.
    plant_values_list <- strsplit(as.character(plant_data[[column_name]]), "[,;/]")
    count_list_matches(plant_values_list, target_values)
  }

  # For each element of a list of character vectors, count how many of its
  # values are in target_values (trimmed, case-insensitive).
  count_list_matches <- function(values_list, target_values) {
    flat <- tolower(trimws(unlist(values_list, use.names = FALSE)))
    owner <- rep.int(seq_along(values_list), lengths(values_list))
    hits <- flat %in% tolower(target_values)
    tabulate(owner[hits], nbins = length(values_list))
  }
  
  check_category_matches <- function(plant_data, column_name, target_values) {
    compute_category_match_counts(plant_data, column_name, target_values) > 0
  }
  
  count_category_matches <- function(plant_data, column_name, target_values) {
    compute_category_match_counts(plant_data, column_name, target_values)
  }
  
  # Filter plants by category values
  # Applies filtering logic for a single category
  # Parameters:
  #   plant_data: Plant data frame
  #   column_name: Column to filter on
  #   target_values: Values to filter by
  # Returns: Filtered data frame
  filter_by_category_values <- function(plant_data, column_name, target_values) {
    if (length(target_values) == 0 || !column_name %in% names(plant_data)) {
      return(plant_data)
    }
    category_matches <- check_category_matches(plant_data, column_name, target_values)
    plant_data[category_matches, ]
  }
  
  # The user's current choices, settled for 300 ms so quick taps don't each
  # trigger a recalculation. IDs are sorted so the same choices made in a
  # different order hit the same cache entry.
  current_selection <- reactive({
    req(input$selected_state)
    list(
      state = input$selected_state,
      filter_ids = sort(as.character(unlist(input$filter_tree))),
      sorting_ids = sort(as.character(unlist(input$sorting_tree)))
    )
  }) %>% debounce(300)

  filtered_plant_list <- reactive({
    selection <- current_selection()
    key <- cache_key("results", selection)
    cached <- RESULTS_CACHE$get(key)
    if (!cachem::is.key_missing(cached)) return(cached)

    results <- compute_plant_list(selection)
    if (is.null(results)) return(data.frame())  # error: don't cache it
    RESULTS_CACHE$set(key, results)
    results
  })

  compute_plant_list <- function(selection) {
    tryCatch({
      state_abbreviation <- STATE_ABBREVIATIONS[selection$state]

      # State-specific data (pre-loaded at startup, or filter the full dataset)
      if (USE_PRECOMPUTED) {
        state_plants <- STATE_PLANTS[[state_abbreviation]]
        if (is.null(state_plants)) state_plants <- data.frame()
      } else {
        state_plants <- as.data.frame(as.data.table(cleaned_plant_data)[state == state_abbreviation])
      }

      if (nrow(state_plants) == 0) return(data.frame())

      criteria <- parse_selected_criteria(selection$filter_ids, selection$sorting_ids)
      
      # Apply ALL filter criteria (must match all selected filter categories)
      filtered_plants <- state_plants
      for (filter_category in names(criteria$filter_criteria)) {
        category_values <- criteria$filter_criteria[[filter_category]]
        column_name <- get_column_name_for_category(filter_category)
        
        if (!is.null(column_name) && column_name %in% names(filtered_plants)) {
          filtered_plants <- filter_by_category_values(filtered_plants, column_name, category_values)
        }
      }
      
      if (nrow(filtered_plants) == 0) return(data.frame())
      
      # Calculate match scores from sorting criteria
      filtered_plants$match_score <- 0
      total_possible_points <- 0
      
      # Count total possible points from sorting criteria
      for (sorting_category in names(criteria$sorting_criteria)) {
        total_possible_points <- total_possible_points + 1
      }
      
      # Add possible points for propagation
      if (criteria$propagation_selected) {
        total_possible_points <- total_possible_points + 1
      }
      
      # Set minimum of 1 to avoid division by zero
      if (total_possible_points == 0) {
        total_possible_points <- 1
      }
      
      # Calculate match score - each category that matches contributes 1 point
      for (sorting_category in names(criteria$sorting_criteria)) {
        category_values <- criteria$sorting_criteria[[sorting_category]]
        column_name <- get_column_name_for_category(sorting_category)
        
        if (!is.null(column_name) && column_name %in% names(filtered_plants)) {
          # Check if each plant matches ANY value in this category (0 or 1 point per category)
          matches <- check_category_matches(filtered_plants, column_name, category_values)
          filtered_plants$match_score <- filtered_plants$match_score + as.numeric(matches)
        }
      }
      
      if (criteria$propagation_selected) {
        filtered_plants$match_score <- filtered_plants$match_score + 1
      }
      
      # Convert raw score to percentage out of 100, capped at 100%
      filtered_plants$match_score <- pmin(round((filtered_plants$match_score / total_possible_points) * 100), 100)
      
      # Prepare results table with metadata for tooltips
      results <- data.frame(
        "Match Score" = filtered_plants$match_score,
        "Scientific Name" = filtered_plants$scientific_name,
        "Common Name" = filtered_plants$common_name,
        "Min Zone" = filtered_plants$min_hardiness_zone,
        "Max Zone" = filtered_plants$max_hardiness_zone,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      
      # Store column order for reference
      attr(results, 'column_order') <- names(results)
      
      # Add selected characteristic columns
      all_selected_categories <- c(names(criteria$filter_criteria), names(criteria$sorting_criteria))
      priority_categories <- c("Growth Habit", "Climate Status", "Sun Level", "Moisture Level")
      
      for (category in c(priority_categories, 
                        all_selected_categories[!all_selected_categories %in% priority_categories],
                        DEFAULT_COLUMNS[!DEFAULT_COLUMNS %in% all_selected_categories])) {
        column_name <- get_column_name_for_category(category)
        if (!is.null(column_name) && column_name %in% names(filtered_plants) && 
            !category %in% names(results)) {
          results[[category]] <- filtered_plants[[column_name]]
        }
      }
      
      # Add propagation if selected
      if (criteria$propagation_selected && "propagation_methods" %in% names(filtered_plants)) {
        results[["Propagation Description"]] <- filtered_plants$propagation_methods
      }
      
      # Sort results
      sorted_results <- results[order(-results$`Match Score`, results$`Scientific Name`), ]
      attr(sorted_results, 'column_order') <- attr(results, 'column_order')
      sorted_results
      
    }, error = function(e) {
      message("Error in compute_plant_list: ", e$message)
      NULL
    })
  }
  
  output$plant_results_count <- renderText({
    results <- filtered_plant_list()
    count <- if (is.null(results)) 0L else nrow(results)
    ga_event("results_updated", list(count = count, state = input$selected_state))
    if (count == 0) {
      return("0 plants found")
    }
    paste(count, "plants found")
  })
  
  # Keep DT's server-side mode. Client-side mode (server = FALSE) was tested and
  # was slower under load: it pushes ~100 KB of rows through Shiny's polling
  # channel on every change instead of one plain HTTP request.
  output$plant_results_table <- DT::renderDataTable({
    selection <- current_selection()
    # The date is in the key because the download filename includes it
    key <- cache_key("table", c(selection, list(date = format(Sys.Date(), "%Y%m%d"))))
    cached <- RESULTS_CACHE$get(key)
    if (!cachem::is.key_missing(cached)) return(cached)

    table_widget <- build_results_table(filtered_plant_list(), selection$state)
    if (!isTRUE(attr(table_widget, "no_cache"))) RESULTS_CACHE$set(key, table_widget)
    table_widget
  })

  build_results_table <- function(results, selected_state) {
    tryCatch({
      if (is.null(results) || nrow(results) == 0) {
        return(datatable(
          data.frame("Message" = "No plants match your criteria. Try adjusting your filters."), 
          options = list(dom = 't', searching = FALSE),
          rownames = FALSE, colnames = ""
        ))
      }

      # Build a safe base filename for downloads: include state abbreviation (if set) and date
      state_abbr <- if (!is.null(selected_state) && selected_state %in% names(STATE_ABBREVIATIONS)) {
        STATE_ABBREVIATIONS[selected_state]
      } else {
        "ALL"
      }
      filename_base <- paste0("ClimateSmart_Plants_", state_abbr, "_", format(Sys.Date(), "%Y%m%d"))

      # Create column definitions with proper widths and alignment
      column_defs <- list(
        list(targets = 0, width = "90px", className = "dt-center dt-match-score"),
        list(targets = 1, width = "180px", className = "dt-left"),
        list(targets = 2, width = "180px", className = "dt-left"),
        list(targets = 3, width = "75px", className = "dt-center"),
        list(targets = 4, width = "75px", className = "dt-center"),
        list(targets = "_all", width = "140px")
      )
      
      dt_table <- datatable(
        results,
        extensions = 'Buttons',
        options = list(
          dom = '<"dt-top-controls"Bfr>t<"dt-bottom-controls"ip>',
          pageLength = DEFAULT_PAGE_SIZE,
          scrollX = TRUE,
          columnDefs = column_defs,
          buttons = list(
            list(extend = 'csv', text = '<i class="fas fa-download"></i> CSV', 
                 filename = filename_base, className = 'btn-csv'),
            list(extend = 'excel', text = '<i class="fas fa-download"></i> Excel', 
                 filename = filename_base, className = 'btn-excel'),
            list(extend = 'pdf', text = '<i class="fas fa-download"></i> PDF', 
                 filename = filename_base,
                 className = 'btn-pdf',
                 orientation = 'landscape',
                 pageSize = 'A3',
                 exportOptions = list(columns = ':visible'),
                 customize = JS(
                   "function(doc) {",
                   "  doc.pageMargins = [16, 16, 16, 16];",
                   "  doc.defaultStyle.fontSize = 7;",
                   "  doc.styles.tableHeader.fontSize = 8;",
                   "  doc.styles.tableHeader.alignment = 'left';",
                   "  var tableNode = null;",
                   "  for (var i = 0; i < doc.content.length; i++) {",
                   "    if (doc.content[i].table) {",
                   "      tableNode = doc.content[i];",
                   "      break;",
                   "    }",
                   "  }",
                   "  if (!tableNode) return;",
                   "  var colCount = tableNode.table.body[0].length;",
                   "  tableNode.layout = 'lightHorizontalLines';",
                   "  tableNode.table.headerRows = 1;",
                   "  tableNode.table.widths = Array(colCount).fill('*');",
                   "  tableNode.table.body.forEach(function(row, idx) {",
                   "    row.forEach(function(cell) {",
                   "      if (cell && typeof cell === 'object') {",
                   "        cell.noWrap = false;",
                   "        cell.margin = [2, 2, 2, 2];",
                   "        cell.fontSize = idx === 0 ? 8 : 7;",
                   "      }",
                   "    });",
                   "  });",
                   "}"
                 ))
          ),
          responsive = FALSE,
          autoWidth = FALSE,
          searching = TRUE,
          lengthChange = TRUE,
          info = FALSE,
          paging = FALSE,
          order = list(list(0, 'desc'), list(1, 'asc')),
          deferRender = TRUE,
          processing = TRUE,
          initComplete = DT::JS(
            "function(settings, json) {",
            "  var api = this.api();",
            "  var headers = api.columns().header();",
            "  var tooltips = {", COLUMN_TOOLTIPS_JS, "};",
            "  $(headers).each(function(i) {",
            "    var headerText = $(this).text().trim();",
            "    var tooltip = tooltips[headerText];",
            "    if (tooltip && tooltip.length > 0) {",
            "      $(this).attr('title', tooltip).addClass('header-with-tooltip');",
            "      $(this).css({'cursor': 'help', 'border-bottom': '2px dotted rgba(76, 175, 80, 0.5)'});",
            "      $(this).on('mouseenter', function() {",
            "        var $tooltip = $('<div class=\"header-tooltip-popup\"></div>');",
            "        $tooltip.text(tooltip);",
            "        $('body').append($tooltip);",
            "        $tooltip.css({",
            "          'position': 'fixed',",
            "          'z-index': '9999',",
            "          'pointer-events': 'none'",
            "        });",
            "        var rect = this.getBoundingClientRect();",
            "        var tooltipWidth = $tooltip.outerWidth();",
            "        var tooltipHeight = $tooltip.outerHeight();",
            "        var left = rect.left + (rect.width / 2) - (tooltipWidth / 2);",
            "        var top = rect.top - tooltipHeight - 8;",
            "        var viewportWidth = window.innerWidth;",
            "        if (left < 8) left = 8;",
            "        if ((left + tooltipWidth) > (viewportWidth - 8)) left = viewportWidth - tooltipWidth - 8;",
            "        if (top < 8) top = rect.bottom + 8;",
            "        $tooltip.css({",
            "          'left': left + 'px',",
            "          'top': top + 'px'",
            "        });",
            "      });",
            "      $(this).on('mouseleave', function() {",
            "        $('.header-tooltip-popup').remove();",
            "      });",
            "    }",
            "  });",
            "  $('.dataTables_filter input').attr('title', 'Searches only within the currently filtered results and visible columns.');",
            "}"
          )
        ),
        rownames = FALSE,
        class = 'table-modern stripe hover compact',
        style = 'bootstrap4'
      ) %>%
        formatStyle(
          'Match Score',
          backgroundColor = styleInterval(
            cuts = c(20, 40, 60, 80),
            values = c('#f5f5f5', '#e8f5e9', '#c8e6c9', '#a5d6a7', '#81c784')
          ),
          fontWeight = 'bold',
          textAlign = 'center',
          color = styleInterval(
            cuts = c(50),
            values = c('#555555', '#1b5e20')
          )
        ) %>%
        formatStyle(
          c('Min Zone', 'Max Zone'),
          textAlign = 'center',
          fontWeight = '500',
          backgroundColor = '#f8f9fa',
          borderRight = '1px solid #dee2e6'
        ) %>%
        formatStyle(
          'Scientific Name',
          fontStyle = 'italic',
          color = '#2c3e50'
        )
      
      dt_table
        
    }, error = function(e) {
      error_table <- datatable(
        data.frame("Error" = paste("Error loading data:", e$message)),
        options = list(dom = 't', searching = FALSE),
        rownames = FALSE, colnames = ""
      )
      attr(error_table, "no_cache") <- TRUE  # show it, but don't keep it
      error_table
    })
  }
}

# Application Execution ========================================================
shinyApp(ui = ui, server = server)