# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 00_setup.R
# Purpose: Initialise the R and Apache Spark environment
# ============================================================


# 1. Load required packages ----------------------------------

# sparklyr connects R to Apache Spark.
# DBI allows SQL queries to be executed through R.

library(sparklyr)
library(DBI)


# 2. Set project directories ---------------------------------

# Define directory paths relative to the RStudio project.
# This avoids hard-coding personal paths for project files.

project_root <- getwd()

data_dir <- file.path(project_root, "01_data")
code_dir <- file.path(project_root, "02_code")
output_dir <- file.path(project_root, "03_outputs")
documentation_dir <- file.path(project_root, "04_documentation")

# Ensure that the correct project directory is being used.

stopifnot(
  dir.exists(data_dir),
  dir.exists(code_dir),
  dir.exists(output_dir),
  dir.exists(documentation_dir)
)


# 3. Configure Java 17 ---------------------------------------

# Locate Java 17, which is compatible with Spark 3.5.
# BDA_JAVA_HOME allows group members to specify their own
# Java 17 installation directory if necessary.

java_home <- Sys.getenv(
  "BDA_JAVA_HOME",
  unset = file.path(
    Sys.getenv("LOCALAPPDATA"),
    "Programs",
    "Eclipse Adoptium",
    "jdk-17.0.21.10002-hotspot"
  )
)

# Ensure that the Java executable exists.

stopifnot(file.exists(file.path(java_home, "bin", "java.exe")))

# Configure Java 17 for the current R session without
# permanently changing the computer's Java settings.

Sys.setenv(JAVA_HOME = java_home)

Sys.setenv(
  PATH = paste(
    file.path(java_home, "bin"),
    Sys.getenv("PATH"),
    sep = .Platform$path.sep
  )
)

# Display the Java version for verification.

system("java -version")


# 4. Configure temporary storage -----------------------------

# Store Spark temporary processing files outside OneDrive
# to avoid unnecessary cloud synchronisation.

spark_temp <- file.path(
  Sys.getenv("LOCALAPPDATA"),
  "BDA",
  "spark_temp"
)

dir.create(
  spark_temp,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(dir.exists(spark_temp))


# 5. Configure Spark resources -------------------------------

config <- spark_config()

# Limit Spark to four logical CPU cores.

config$sparklyr.cores.local <- 4L

# Allocate 2 GB of driver heap memory to Spark.

config$`sparklyr.shell.driver-memory` <- "2G"

# Limit the size of query results returned to the driver.

config$spark.driver.maxResultSize <- "512M"

# Specify the temporary storage directory.

config$spark.local.dir <- normalizePath(
  spark_temp,
  winslash = "/"
)


# 6. Connect to Apache Spark ---------------------------------

# Start Spark 3.5.9 in local mode using the configuration above.

sc <- spark_connect(
  master = "local",
  version = "3.5.9",
  config = config,
  app_name = "BDA_RapidRail"
)

# Verify that the connection is active.

stopifnot(spark_connection_is_open(sc))


# 7. Verify Spark SQL ----------------------------------------

# Execute a simple SQL query to confirm that Spark SQL works.

sql_test <- dbGetQuery(sc, "SELECT 1 + 1 AS result")

stopifnot(sql_test$result == 2)

print(sql_test)

message("BDA project environment is ready.")