################################################################################
# Excel to CSV Converter
#
# This utility script converts Excel files (.xlsx) to CSV format
# Useful for exporting analysis results tables to plain text format
#
# Features:
# - Converts all Excel files in a specified directory
# - Handles multi-sheet workbooks (creates separate CSV for each sheet)
# - Creates a csv_exports subdirectory for organized output
# - Includes verification function to check conversions
################################################################################

# Load required libraries
library(readxl)     # For reading Excel files
library(dplyr)      # For data manipulation
library(tidyr)      # For data tidying
library(stringr)    # For string operations

################################################################################
# MAIN CONVERSION FUNCTION
################################################################################

#' Convert Excel files to CSV format
#'
#' @param input_dir Directory containing Excel files (default: current directory)
#' @param output_dir Directory for CSV output (default: creates 'csv_exports' subdirectory)
#' @param recursive Logical; search subdirectories? (default: FALSE)
#' @return NULL (invisibly); prints progress messages
#'
convert_excel_to_csv <- function(input_dir = ".", output_dir = NULL, recursive = FALSE) {

  # Create output directory if not specified
  if (is.null(output_dir)) {
    output_dir <- file.path(input_dir, "csv_exports")
  }

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    cat("Created output directory:", output_dir, "\n")
  }

  # Find all Excel files in the input directory
  excel_files <- list.files(
    path = input_dir,
    pattern = "\\.xlsx$",
    full.names = TRUE,
    recursive = recursive
  )

  if (length(excel_files) == 0) {
    cat("No Excel files found in the specified directory.\n")
    return(invisible(NULL))
  }

  cat("Found", length(excel_files), "Excel files to convert.\n\n")

  # Process each Excel file
  for (excel_file in excel_files) {
    tryCatch({
      file_name <- basename(excel_file)
      base_name <- tools::file_path_sans_ext(file_name)

      cat("Processing:", file_name, "\n")

      # Get all sheet names from the Excel file
      sheet_names <- excel_sheets(excel_file)

      if (length(sheet_names) == 0) {
        cat("  No sheets found in", file_name, "\n")
        next
      }

      # Process each sheet in the Excel file
      for (sheet in sheet_names) {
        # Read the data from the sheet
        df <- read_excel(excel_file, sheet = sheet)

        # Create a clean sheet name for the filename
        # Replace special characters with underscores
        clean_sheet_name <- str_replace_all(sheet, "[^a-zA-Z0-9_]", "_")

        # Generate output filename
        # For single-sheet files: use original filename
        # For multi-sheet files: append sheet name
        if (length(sheet_names) == 1) {
          csv_filename <- file.path(output_dir, paste0(base_name, ".csv"))
        } else {
          csv_filename <- file.path(output_dir, paste0(base_name, "_", clean_sheet_name, ".csv"))
        }

        # Write the data frame to CSV
        write.csv(df, file = csv_filename, row.names = FALSE)

        cat("  Exported:", basename(csv_filename), "\n")
      }

    }, error = function(e) {
      cat("  Error processing", file_name, ":", e$message, "\n")
    })
  }

  cat("\nConversion completed. All files exported to:", output_dir, "\n")
}

################################################################################
# VERIFICATION FUNCTION
################################################################################

#' Verify CSV exports
#'
#' Checks that CSV files were created correctly and displays sample information
#'
#' @param input_dir Directory where Excel files are located (default: current directory)
#' @param csv_dir Directory containing CSV exports (default: 'csv_exports' subdirectory)
#' @return NULL (invisibly); prints verification results
#'
verify_csv_exports <- function(input_dir = ".", csv_dir = NULL) {

  # Set default CSV directory if not specified
  if (is.null(csv_dir)) {
    csv_dir <- file.path(input_dir, "csv_exports")
  }

  # Check if the CSV directory exists
  if (!dir.exists(csv_dir)) {
    cat("CSV export directory not found:", csv_dir, "\n")
    return(invisible(NULL))
  }

  # Get list of all CSV files
  csv_files <- list.files(
    path = csv_dir,
    pattern = "\\.csv$",
    full.names = TRUE
  )

  cat("Found", length(csv_files), "CSV files.\n")

  # Sample and display contents of a few CSV files
  if (length(csv_files) > 0) {
    sample_size <- min(3, length(csv_files))
    sample_files <- sample(csv_files, sample_size)

    cat("\nVerifying sample of", sample_size, "CSV files:\n")

    for (file in sample_files) {
      cat("\nSample from:", basename(file), "\n")

      # Read the first few rows
      df <- read.csv(file, nrows = 5)

      # Display dimensions and column names
      cat("  Dimensions:", nrow(df), "rows x", ncol(df), "columns\n")
      cat("  Columns:", paste(colnames(df), collapse = ", "), "\n")

      # Display first row preview
      if (nrow(df) > 0) {
        cat("  First row preview:", paste(head(df[1, ], 3), collapse = ", "), "...\n")
      }
    }
  }
}

################################################################################
# INTERACTIVE RUNNER
################################################################################

#' Interactive function to run the conversion with user prompts
#'
#' Prompts user for input directory, recursion option, and verification
#'
run_conversion <- function() {
  cat("Excel to CSV Converter\n")
  cat("=====================\n\n")

  # Ask for input directory
  input_dir <- readline(prompt = "Enter the directory containing Excel files (press Enter for current directory): ")

  # Default to current directory if no input
  if (input_dir == "") {
    input_dir <- "."
  }

  # Validate input directory
  if (!dir.exists(input_dir)) {
    cat("Directory not found:", input_dir, "\n")
    return(invisible(NULL))
  }

  # Ask about subdirectories
  recursive_input <- readline(prompt = "Include Excel files in subdirectories? (y/n): ")
  recursive <- tolower(recursive_input) %in% c("y", "yes")

  # Ask for output directory
  output_dir <- readline(prompt = "Enter output directory for CSV files (press Enter for default 'csv_exports' subdirectory): ")

  # Default to csv_exports subdirectory if no input
  if (output_dir == "") {
    output_dir <- file.path(input_dir, "csv_exports")
  }

  # Run the conversion
  convert_excel_to_csv(input_dir, output_dir, recursive)

  # Ask about verification
  verify_input <- readline(prompt = "\nDo you want to verify the CSV exports? (y/n): ")
  if (tolower(verify_input) %in% c("y", "yes")) {
    verify_csv_exports(input_dir, output_dir)
  }

  cat("\nConversion process completed.\n")
}

################################################################################
# EXAMPLE USAGE (COMMENTED OUT)
################################################################################

# Example 1: Convert all Excel files in current directory
# convert_excel_to_csv()

# Example 2: Convert files from a specific directory
# convert_excel_to_csv(input_dir = "/path/to/excel/files")

# Example 3: Convert files and include subdirectories
# convert_excel_to_csv(input_dir = "/path/to/excel/files", recursive = TRUE)

# Example 4: Run interactive conversion
# run_conversion()

# Example 5: Verify existing CSV exports
# verify_csv_exports()
