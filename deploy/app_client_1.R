source("global.R")
#connection = dbConnect(RPostgres::Postgres(), 
                       #dbname = 'financial', 
                       #host = 'postgres', 
                       #port = 5432, 
                       #user = 'postgres', 
                       #password = '8273')

#client_data = dbGetQuery(connection, "SELECT * FROM public.data1")

# Create an in-memory SQLite database for testing

library(DBI)
library(RSQLite)
connection <- dbConnect(RSQLite::SQLite(), ":memory:")

# Read and execute the SQL file to populate the in-memory database
sql_lines <- readLines("../data/sql_files/random_data_1.sql", warn = FALSE)
sql_queries <- strsplit(paste(sql_lines, collapse = "\n"), ";")[[1]]

for (query in sql_queries) {
  if (trimws(query) != "") {
    dbExecute(connection, query)
  }
}

# Fetch the data into the dataframe
client_data <- dbGetQuery(connection, "SELECT * FROM data1")

source("ui.R")
source("server.R")
shinyApp(ui, server)