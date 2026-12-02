# Download the data from Epoch AI into the data/raw folder to use it in the analysis.
# Source: Epoch AI (https://epoch.ai/data), licence CC-BY 4.0.
# Both files are saved with today's date in the file name. The rest of the analysis always reads that same copy.

# Save today's date to use it in the file names
download_date <- Sys.Date()

# Paths where each dataset will be saved 
zip_path <- paste0("data/raw/epoch_benchmark_data_", download_date, ".zip")
csv_path <- paste0("data/raw/epoch_all_ai_models_", download_date, ".csv")

# Download both datasets on the same day so the two copies match.
download.file("https://epoch.ai/data/benchmark_data.zip", zip_path, mode = "wb")
download.file("https://epoch.ai/data/all_ai_models.csv", csv_path, mode = "wb")

# Unzip into its own folder (one CSV per benchmark, plus the benchmark and model metadata).
unzip_dir <- paste0("data/raw/epoch_benchmark_data_", download_date)
unzip(zip_path, exdir = unzip_dir)

# List the files to check what came out of the ZIP
list.files(unzip_dir)
