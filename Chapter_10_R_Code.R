# ============================================================================
# Chapter 10: R Code
# Source: 2730_10_accepted_SS_AU_Updated.pdf
# ============================================================================

# Required Libraries
library(officer)
library(ggplot2)
library(officer); library(ggplot2)
library(flextable); library(broom)
library(officer); library(httr); library(jsonlite)
library(httr); library(jsonlite)
library(officer); library(ggplot2); library(flextable)

# Code Block 1
library(officer)
library(ggplot2)
# Initialize presentation
pres <- read_pptx() %>%
add_slide(layout = "Title Slide") %>%

# Code Block 2
# Add content slide
data <- data.frame(Group = c("A", "B", "C"), Score = c(23, 45, 32))
plot <- ggplot(data, aes(x = Group, y = Score)) +

# Code Block 3
pres <- pres %>%
add_slide(layout = "Title and Content") %>%
ph_with("Results Overview", ph_location_type(type = "title")) %>%

# Code Block 4
print(pres, target = "my_presentation.pptx")

# Code Block 5
library(officer)
# Load corporate template if available

# Code Block 6
template <- "company_template.pptx"
pres <- ifelse(file.exists(template),

# Code Block 7
# Explore available layouts
layouts <- layout_summary(pres)
# Use specific layout

# Code Block 8
# Custom positioning (inches from top-left)

# Code Block 9

# Code Block 10

# Code Block 11
# Perform analysis

# Code Block 12

# Code Block 13
# Create presentation

# Code Block 14
# Add ANOVA table

# Code Block 15
# Add visualization

# Code Block 16

# Code Block 17

# Code Block 18

# Code Block 19
)
response <- POST(

# Code Block 20
add_headers(Authorization = paste("Bearer", api_key)),

# Code Block 21
body = toJSON(list(

# Code Block 22
),

# Code Block 23
), auto_unbox = TRUE)
content(response)$choices[[1]]$message$content
# Generate AI content

# Code Block 24

# Code Block 25
# Add to presentation
pres <- read_pptx() %>%

# Code Block 26

# Code Block 27
library(officer)
# Define format standards
heading_fmt <- fp_text(

# Code Block 28
body_fmt <- fp_text(

# Code Block 29
# Build formatted presentation
pres <- read_pptx() %>%

# Code Block 30
ph_location(left = 1, top = 2, width = 8, height = 1)) %>%

# Code Block 31

# Code Block 32

# Code Block 33
# Create presentation-ready plot

# Code Block 34
sales_data <- data.frame(

# Code Block 35
)
# Define presentation theme

# Code Block 36
)
plot <- ggplot(sales_data, aes(x = Quarter, y = Revenue,

# Code Block 37

# Code Block 38
# Add to presentation

# Code Block 39
pres <- read_pptx() %>%

# Code Block 40

# Code Block 41
generate_narrative <- function(results, section, audience) {
system_msg <- sprintf(

# Code Block 42
)
user_msg <- switch(section,

# Code Block 43
)
resp <- POST(

# Code Block 44

# Code Block 45
body = toJSON(list(

# Code Block 46
),

# Code Block 47
), auto_unbox = TRUE)
content(resp)$choices[[1]]$message$content
}
# Example usage

# Code Block 48

# Code Block 49

# Code Block 50

# Code Block 51
)
# Add summary statistics

# Code Block 52
)
pres <- pres %>%
ph_with(flextable(stats) %>% colformat_double(digits = 2) %>% autofit(),

# Code Block 53
# Add distribution plot if numeric data exists
if (any(num_cols)) {
var <- names(data)[num_cols][1]
plot <- ggplot(data, aes(x = .data[[var]])) +

# Code Block 54
pres <- pres %>%

# Code Block 55
print(pres, target = output)

# Code Block 56
}
# Use template

# Code Block 57

# Code Block 58

# Code Block 59

# Code Block 60

# Code Block 61

# Code Block 62

# Code Block 63

# Code Block 64
# Execute batch

# Code Block 65
)

# Code Block 66
library(officer)
pres <- read_pptx() %>%

# Code Block 67

# Code Block 68
# Add hyperlinked table of contents
links <- block_list(

# Code Block 69
)
pres <- pres %>%

# Code Block 70
# Add speaker notes

# Code Block 71
pres <- pres %>%

# Code Block 72

# Code Block 73
library(officer); library(ggplot2)
# Define accessible color scheme
colors <- list(

# Code Block 74
)
# The R-code below will help to create professionally formatted presentation
pres <- read_pptx() %>%

# Code Block 75

# Code Block 76

# Code Block 77

# Code Block 78
data <- data.frame(

# Code Block 79
)

# Code Block 80
plot <- ggplot(data, aes(x = timepoint, y = score)) +
geom_col(fill = colors$primary, width = 0.6) +

# Code Block 81
pres <- pres %>%

# Code Block 82

# Code Block 83
library(officer); library(ggplot2); library(flextable)
full_workflow <- function(data_file, output_file) {
# Import data
data <- tryCatch(read.csv(data_file), error = function(e) {

# Code Block 84
})
# Analyze
nums <- sapply(data, is.numeric)
summary <- data.frame(

# Code Block 85
)
# Visualize
plot <- ggplot(data, aes(x = measure)) +

# Code Block 86
plot <- NULL
}
# In R-code below shows the integrated workflows to generate the pilot project

# Code Block 87
pres <- read_pptx() %>%

# Code Block 88
if (!is.null(plot)) {
pres <- pres %>%

# Code Block 89
print(pres, target = output_file)

# Code Block 90
}
# Execute

# End of Chapter 10