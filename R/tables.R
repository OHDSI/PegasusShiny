# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of Pegasus
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and

# Text columns with only a few distinct values become factors, which DT filters with a searchable multi-select
# dropdown (several values can be chosen) instead of a text box. Columns with many distinct values (names,
# dates) keep the text box, as do columns holding HTML, whose markup would show up in the dropdown.
dropdownFilterMaxValues <- 25

useDropdownFilters <- function(data, maxValues = dropdownFilterMaxValues) {
  for (column in names(data)) {
    values <- data[[column]]
    if (!is.character(values)) {
      next
    }
    distinct <- unique(values[!is.na(values)])
    if (length(distinct) > 0 && length(distinct) <= maxValues && !any(grepl("[<&]", distinct))) {
      data[[column]] <- factor(values, levels = sort(distinct))
    }
  }
  data
}

# Every table in the app is built through this wrapper so that each column has its own filter: a dropdown
# for text columns with few values, a text box for other text columns and a range slider for numbers.
# Rows with nothing in them are left out.
filterableTable <- function(data, ...) {
  DT::datatable(useDropdownFilters(dropEmptyRows(data)), filter = "top", ...)
}

# Rows in which every cell is missing (NA, or an empty string once formatted) carry nothing and are dropped. They come
# from subsetting with NA conditions, and from outer joins that found nothing.
dropEmptyRows <- function(data) {
  if (!is.data.frame(data) || nrow(data) == 0 || ncol(data) == 0) {
    return(data)
  }
  empty <- Reduce(`&`, lapply(data, function(column) {
    is.na(column) | (is.character(column) & !nzchar(trimws(ifelse(is.na(column), "", column))))
  }))
  data[!empty, , drop = FALSE]
}

# The F1 score: the harmonic mean of PPV (precision) and sensitivity (recall). NA when either is missing, 0 when both are 0.
f1Score <- function(ppv, sensitivity) {
  total <- ppv + sensitivity
  ifelse(is.na(total), NA_real_, ifelse(total == 0, 0, 2 * ppv * sensitivity / total))
}

# A DataTables order option that sorts on the named column, highest first; NULL when the column is not in the table.
orderByColumn <- function(data, column, direction = "desc") {
  index <- match(column, names(data))
  if (is.na(index)) NULL else list(list(index - 1L, direction))
}
