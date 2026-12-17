devtools::load_all()

files_table <- as.data.frame(tibble::tribble(
                                    ~path, ~locality_id, ~data_format, ~serial_number,        ~date_format,
"examples/data/TOMST/data_94184102_0.csv",      "A6W79",      "TOMST",             NA,                  NA,
"examples/data/TOMST/data_94184103_0.csv",      "A2E32",      "TOMST",             NA,                  NA,
        "examples/data/HOBO/20024338.txt",      "A2E32",       "HOBO",             NA, "%d.%m.%Y %H:%M:%S",
"examples/data/TOMST/data_91184101_0.csv",      "A1E05",      "TOMST",             NA,                  NA,
"examples/data/TOMST/data_92201058_0.csv",      "A1E05",      "TOMST",             NA,                  NA,
))


mc_data_example_raw <- mc_read_data(files_table, "examples/data/TOMST/localities_table.csv", clean = FALSE)
states_table <- mc_info_states(mc_data_example_raw)
paths <- as.data.frame(stringr::str_match(states_table$value, ".+(\\/myClim\\/examples\\/data\\/.+)"))$V2
states_table$value <- paste0(".", paths)
mc_data_example_raw <- .states_run(mc_data_example_raw, states_table, .states_update, FALSE)
mc_data_example_raw <- mc_prep_crop(mc_data_example_raw, end = lubridate::ymd("2021-02-01"))

mc_data_example_clean <- mc_prep_clean(mc_data_example_raw, silent = TRUE)

mc_data_example_agg <- mc_agg(mc_data_example_clean)

# Save the dataset only if its content differs from the saved one. The difference
# in metadata@version (myClim version) is ignored, so the files aren't changed
# by each version bump.
.save_if_changed <- function(name) {
    new_data <- get(name, envir = globalenv())
    path <- file.path("data", paste0(name, ".rda"))
    if (file.exists(path)) {
        old_env <- new.env()
        load(path, envir = old_env)
        old_data <- old_env[[name]]
        compare_data <- new_data
        compare_data$metadata@version <- old_data$metadata@version
        if (isTRUE(all.equal(old_data, compare_data))) {
            message(name, ": unchanged, not saved")
            return(invisible(FALSE))
        }
    }
    # the same settings as usethis::use_data
    save(list = name, file = path, envir = globalenv(), compress = "bzip2", version = 2)
    message(name, ": saved")
    invisible(TRUE)
}

.save_if_changed("mc_data_example_raw")
.save_if_changed("mc_data_example_clean")
.save_if_changed("mc_data_example_agg")
