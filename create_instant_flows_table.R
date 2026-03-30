library(RPostgres)
library(dplyr)

# =============================================================================
# Create instant_flows Table from instantaneous_values
# =============================================================================
# This script creates a new table 'instant_flows' based on 'instantaneous_values'
# with the following transformations:
#   - 'value' renamed to 'flow_cfs' and cast to DOUBLE PRECISION
#   - 'flow_cms' calculated (flow_cfs * 0.0283168)
#   - 'unit_of_measure' renamed to 'units'
#   - 'approval_status' renamed to 'status'
# =============================================================================

# Database connection parameters
drv <- RPostgres::Postgres()
con <- dbConnect(
  drv,
  dbname = "usgs_data",
  user = "postgres",
  password = "postgres",
  host = "localhost",
  port = 5431
)

cat("Connected to database\n")

# Check if table already exists
table_exists <- dbExistsTable(con, "instant_flows")
if (table_exists) {
  cat("WARNING: Table 'instant_flows' already exists.\n")
  cat("Do you want to drop it and recreate? (yes/no): ")
  response <- readline()
  if (tolower(trimws(response)) == "yes") {
    dbExecute(con, "DROP TABLE instant_flows")
    cat("Dropped existing table\n")
  } else {
    cat("Aborting. Table not modified.\n")
    dbDisconnect(con)
    stop("Operation cancelled by user")
  }
}

# Create the instant_flows table
cat("Creating instant_flows table...\n")
start_time <- Sys.time()

dbExecute(con, "
  CREATE TABLE instant_flows AS
  SELECT 
    id,
    time_series_id,
    datetime,
    last_modified,
    inserted_at,
    updated_at,
    monitoring_location_id,
    parameter_code,
    CAST(value AS DOUBLE PRECISION) AS flow_cfs,
    CAST(value AS DOUBLE PRECISION) * 0.0283168 AS flow_cms,
    unit_of_measure AS units,
    approval_status AS status,
    qualifier
  FROM instantaneous_values
  WHERE value IS NOT NULL 
    AND value ~ '^-?[0-9]+\\.?[0-9]*([eE][+-]?[0-9]+)?$'
")

end_time <- Sys.time()
duration <- end_time - start_time
cat(sprintf("Table created in %.2f seconds\n", as.numeric(duration, units = "secs")))

# Add indexes for better query performance
cat("Creating indexes...\n")

dbExecute(con, "CREATE INDEX idx_instant_flows_time_series_id 
                ON instant_flows(time_series_id)")
cat("  - Index on time_series_id created\n")

dbExecute(con, "CREATE INDEX idx_instant_flows_datetime 
                ON instant_flows(datetime)")
cat("  - Index on datetime created\n")

dbExecute(con, "CREATE INDEX idx_instant_flows_monitoring_loc 
                ON instant_flows(monitoring_location_id)")
cat("  - Index on monitoring_location_id created\n")

# Get table statistics
cat("\n=============================================================================\n")
cat("TABLE STATISTICS\n")
cat("=============================================================================\n")

row_count <- dbGetQuery(con, "SELECT COUNT(*) as count FROM instant_flows")
cat(sprintf("Total rows: %s\n", format(row_count$count, big.mark = ",")))

null_check <- dbGetQuery(con, "
  SELECT 
    SUM(CASE WHEN flow_cfs IS NULL THEN 1 ELSE 0 END) as null_cfs,
    SUM(CASE WHEN flow_cms IS NULL THEN 1 ELSE 0 END) as null_cms
  FROM instant_flows
")
cat(sprintf("Null values - flow_cfs: %s, flow_cms: %s\n", 
            null_check$null_cfs, null_check$null_cms))

sample_data <- dbGetQuery(con, "
  SELECT 
    datetime,
    flow_cfs,
    flow_cms,
    units,
    status,
    monitoring_location_id
  FROM instant_flows
  ORDER BY datetime DESC
  LIMIT 5
")
cat("\nSample records (most recent):\n")
print(sample_data)

date_range <- dbGetQuery(con, "
  SELECT 
    MIN(datetime) as earliest,
    MAX(datetime) as latest
  FROM instant_flows
")
cat(sprintf("\nDate range: %s to %s\n", date_range$earliest, date_range$latest))

# Compare original and new table
original_count <- dbGetQuery(con, "SELECT COUNT(*) as count FROM instantaneous_values")
cat(sprintf("\nOriginal table rows: %s\n", format(original_count$count, big.mark = ",")))
cat(sprintf("New table rows: %s\n", format(row_count$count, big.mark = ",")))
cat(sprintf("Filtered out: %s rows (non-numeric values)\n", 
            format(original_count$count - row_count$count, big.mark = ",")))

cat("\n=============================================================================\n")
cat("VERIFICATION QUERY\n")
cat("=============================================================================\n")

verification <- dbGetQuery(con, "
  SELECT 
    COUNT(*) as total_records,
    COUNT(DISTINCT time_series_id) as unique_time_series,
    COUNT(DISTINCT monitoring_location_id) as unique_locations,
    MIN(flow_cfs) as min_flow_cfs,
    MAX(flow_cfs) as max_flow_cfs,
    AVG(flow_cfs) as avg_flow_cfs
  FROM instant_flows
")

cat(sprintf("Total records: %s\n", format(verification$total_records, big.mark = ",")))
cat(sprintf("Unique time series: %s\n", format(verification$unique_time_series, big.mark = ",")))
cat(sprintf("Unique monitoring locations: %s\n", format(verification$unique_locations, big.mark = ",")))
cat(sprintf("Flow range (CFS): %.2f to %.2f\n", verification$min_flow_cfs, verification$max_flow_cfs))
cat(sprintf("Average flow (CFS): %.2f\n", verification$avg_flow_cfs))

cat("\n✓ instant_flows table created successfully!\n")

# Close database connection
dbDisconnect(con)
cat("Database connection closed\n")
