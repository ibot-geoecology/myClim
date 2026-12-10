source("libtest.R")

test_that("mc_calc_custom", {
    diff_func <- function(data_table) {
        data_table$TMS_T1 - data_table$TMS_T3
    }

    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = diff_func,
                               logger_type = "TMS",
                               output_sensor = "DIFF_T1_T3")
    test_raw_data_format(raw_data)
    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    thermo_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "Thermo")
    expect_true("DIFF_T1_T3" %in% names(tms_logger$sensors))
    expect_false("DIFF_T1_T3" %in% names(thermo_logger$sensors))
    expect_equal(tms_logger$sensors$DIFF_T1_T3$values,
                 tms_logger$sensors$TMS_T1$values - tms_logger$sensors$TMS_T3$values)

    agg_data <- mc_agg(mc_data_example_clean)
    diff_func <- function(data_table) {
        if(!all(c("TMS_T1", "TMS_T3") %in% names(data_table))) {
            return(NULL)
        }
        return(data_table$TMS_T1 - data_table$TMS_T3)
    }
    expect_warning(
        agg_data <- mc_calc_custom(agg_data,
                                   custom_function = diff_func,
                                   logger_type = "TMS",
                                   output_sensor = "DIFF_T1_T3"),
        regexp = "logger_type is ignored"
    )
    test_agg_data_format(agg_data)
    expect_true("DIFF_T1_T3" %in% names(agg_data$localities$A2E32$sensors))
    expect_equal(agg_data$localities$A2E32$sensors$DIFF_T1_T3$values,
                 agg_data$localities$A2E32$sensors$TMS_T1$values - agg_data$localities$A2E32$sensors$TMS_T3$values)
    unchanged_data <- mc_calc_custom(mc_data_example_clean,
                                     custom_function = function(data_table) data_table$TMS_T1,
                                     logger_type = "UNKNOWN",
                                     output_sensor = "CUSTOM_WRONG")
    info_orig <- mc_info(mc_data_example_clean)
    info <- mc_info(unchanged_data)
    expect_equal(nrow(info_orig), nrow(info))
})

test_that("mc_calc_custom respects sensors", {
    diff_func <- function(data_table) {
        data_table$TMS_T1 - data_table$TMS_T3
    }

    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = diff_func,
                               output_sensor = "DIFF_T1_T3",
                               logger_type = "TMS",
                               sensors = c("TMS_T1", "TMS_T3"))
    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    thermo_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "Thermo")
    expect_true("DIFF_T1_T3" %in% names(tms_logger$sensors))
    expect_false("DIFF_T1_T3" %in% names(thermo_logger$sensors))
})

test_that("mc_calc_custom errors", {
    wrong_length <- function(data_table) {
        rep(1, 10)
    }
    expect_error(
        mc_calc_custom(mc_data_example_clean,
                       custom_function = wrong_length,
                       logger_type = "TMS",
                       output_sensor = "CUSTOM_WRONG"),
        regexp = "output length"
    )

    expect_error(
        mc_calc_custom(mc_data_example_clean,
                       custom_function = function(data_table) data_table$TMS_T1,
                       logger_type = "TMS",
                       output_sensor = "CUSTOM_WRONG",
                       output_sensor_id = "NOT_A_SENSOR"),
        regexp = "output_sensor_id .* is unknown"
    )
})

test_that("mc_calc_custom respects output_sensor_id", {
    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = function(data_table) data_table$TMS_T1 - data_table$TMS_T3,
                               logger_type = "TMS",
                               output_sensor = "DIFF_T1_T3",
                               output_sensor_id = mc_const_SENSOR_T_C)

    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    expect_equal(tms_logger$sensors$DIFF_T1_T3$metadata@sensor_id, mc_const_SENSOR_T_C)
})

test_that("mc_calc_custom expression", {
    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = TMS_T1 - TMS_T3,
                               logger_type = "TMS",
                               output_sensor = "DIFF_T1_T3")
    test_raw_data_format(raw_data)
    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    expect_equal(tms_logger$sensors$DIFF_T1_T3$values,
                 tms_logger$sensors$TMS_T1$values - tms_logger$sensors$TMS_T3$values)

    offset <- 2
    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = .data$TMS_T1 - offset,
                               logger_type = "TMS",
                               output_sensor = "T1_OFFSET")
    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    expect_equal(tms_logger$sensors$T1_OFFSET$values, tms_logger$sensors$TMS_T1$values - offset)

    agg_data <- mc_calc_custom(mc_agg(mc_data_example_clean),
                               custom_function = TMS_T1 - TMS_T3,
                               output_sensor = "DIFF_T1_T3",
                               sensors = c("TMS_T1", "TMS_T3"))
    test_agg_data_format(agg_data)
    expect_equal(agg_data$localities$A2E32$sensors$DIFF_T1_T3$values,
                 agg_data$localities$A2E32$sensors$TMS_T1$values - agg_data$localities$A2E32$sensors$TMS_T3$values)
})

test_that("mc_calc_custom function types", {
    raw_data <- mc_calc_custom(mc_data_example_clean,
                               custom_function = \(data_table) data_table$TMS_T1 * 2,
                               logger_type = "TMS",
                               output_sensor = "T1_DOUBLE")
    tms_logger <- purrr::detect(raw_data$localities$A2E32$loggers, ~ .x$metadata@type == "TMS")
    expect_equal(tms_logger$sensors$T1_DOUBLE$values, tms_logger$sensors$TMS_T1$values * 2)

    # pkg::function is detected as function, so it is called with data_table
    expect_error(mc_calc_custom(mc_data_example_clean,
                                custom_function = base::nrow,
                                logger_type = "TMS",
                                localities = "A2E32",
                                output_sensor = "N_ROWS"),
                 regexp = "output length")
})

test_that("mc_calc_custom calculation errors", {
    expect_error(
        mc_calc_custom(mc_data_example_clean,
                       custom_function = TMS_T1 - TMS_T3,
                       logger_type = "Thermo",
                       localities = "A1E05",
                       output_sensor = "DIFF_T1_T3"),
        regexp = "failed in locality A1E05, logger Thermo.*TMS_T1"
    )

    expect_error(
        mc_calc_custom(mc_data_example_clean,
                       custom_function = function(data_table) stop("boom"),
                       logger_type = "TMS",
                       localities = "A2E32",
                       output_sensor = "CUSTOM_WRONG"),
        regexp = "failed in locality A2E32, logger TMS.*boom"
    )

    agg_data <- mc_agg(mc_data_example_clean)
    expect_error(
        mc_calc_custom(agg_data,
                       custom_function = NOT_EXISTS * 2,
                       localities = "A2E32",
                       output_sensor = "CUSTOM_WRONG"),
        regexp = "failed in locality A2E32: .*NOT_EXISTS"
    )
})

test_that("mc_calc_snow", {
    cleaned_data <- mc_read_files("../data/eco-snow", "TOMST", silent=T)
    snow_raw_data <- mc_calc_snow(cleaned_data, "TMS_T3", output_sensor="T3_snow", range=1.5, tmax=0.5)
    test_raw_data_format(snow_raw_data)
    expect_true("T3_snow" %in% names(snow_raw_data$localities$`94184102`$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_snow(agg_data, "TMS_T3", output_sensor="T3_snow", range=1.5, tmax=0.5)
    expect_false(is.na(agg_data$localities[["94184102"]]$sensors$T3_snow$values[[4 * 24 + 1]]))
    expect_equal(class(agg_data$localities[["94184102"]]$sensors$T3_snow$values), "logical")
})

test_that("mc_calc_snow long period", {
    cleaned_data <- mc_read_files("../data/eco-snow", "TOMST", silent=T)
    agg_data <- mc_agg(cleaned_data, "mean", "week")
    expect_error(agg_data <- mc_calc_snow(agg_data, "TMS_T3_mean", output_sensor="T3_snow", range=1.5, tmax=0.5))
})

test_that("mc_calc_snow_logger_without_sensor", {
    not_applicable_format_warning(cleaned_data <- mc_read_files("../data/TOMST", "TOMST", silent = T)) %>%
        not_applicable_format_warning() %>%
        not_applicable_format_warning()
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_snow(agg_data, "TMS_T3", output_sensor="T3_snow", range=1.5, tmax=0.5)
    expect_equal(length(agg_data$localities[["91184101"]]$sensors), 1)
})

test_that("mc_calc_snow_agg", {
    cleaned_data <- mc_read_files("../data/eco-snow", "TOMST", silent = T)
    cleaned_data <- mc_prep_meta_locality(cleaned_data, list(`94184102`=60, `94184103`=60), "tz_offset")
    raw_data <- mc_calc_snow(cleaned_data, "TMS_T3", range=1.5, tmax=0.5)
    snow_agg <- mc_calc_snow_agg(raw_data, "snow")
    expect_equal(colnames(snow_agg), c("locality_id", "snow_days", "first_day", "last_day", "first_day_period", "last_day_period"))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_snow(agg_data, "TMS_T3", range=1.5, tmax=0.5)
    snow_agg <- mc_calc_snow_agg(agg_data, "snow")
    expect_equal(colnames(snow_agg), c("locality_id", "snow_days", "first_day", "last_day", "first_day_period", "last_day_period"))
    expect_equal(nrow(snow_agg), 2)
    expect_equal(snow_agg[1, 1], "94184103")
    expect_true(is.na(snow_agg[1, 3]))
    expect_true(is.na(snow_agg[1, 4]))
    expect_true(is.na(snow_agg[1, 5]))
    expect_true(is.na(snow_agg[1, 6]))
    expect_equal(snow_agg[2, 1], "94184102")
    expect_equal(snow_agg[2, 3], as.Date("2021-01-06"))
    expect_equal(snow_agg[2, 4], as.Date("2021-01-15"))
    expect_equal(snow_agg[2, 5], as.Date("2021-01-06"))
    expect_equal(snow_agg[2, 6], as.Date("2021-01-15"))
})

test_that("mc_calc_snow_agg no sensor", {
    cleaned_data <- mc_read_files("../data/eco-snow", "TOMST", silent = T)
    agg_data <- mc_agg(cleaned_data)
    expect_error(snow_agg <- mc_calc_snow_agg(agg_data, "snow"), "Sensor doesn't exist in any locality")
    expect_error(snow_agg <- mc_calc_snow_agg(cleaned_data, "snow"), "Sensor doesn't exist in any locality")
})

test_that("mc_calc_snow_agg snow sensor only in one locality", {
    cleaned_data <- mc_read_files("../data/eco-snow", "TOMST", silent = T)
    cleaned_data <- mc_prep_meta_locality(cleaned_data, list(`94184102`=60, `94184103`=60), "tz_offset")
    raw_data <- mc_calc_snow(cleaned_data, "TMS_T3", localities="94184102", range=1.5, tmax=0.5)
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_snow(agg_data, "TMS_T3", localities="94184102", range=1.5, tmax=0.5)
    for(data in list(raw_data, agg_data)) {
        snow_agg <- mc_calc_snow_agg(data, "snow", localities="94184102")
        expect_equal(nrow(snow_agg), 1)
        expect_equal(snow_agg[1, 1], "94184102")
        expect_error(mc_calc_snow_agg(data, "snow", localities="94184103"), "Sensor doesn't exist in any locality")
    }
})

test_that("mc_calc_vwc", {
    cleaned_data <- mc_read_data("../data/TOMST/files_table.csv", silent = T)
    calib_table <- as.data.frame(tibble::tribble(
        ~serial_number,  ~sensor_id,                         ~datetime, ~cor_factor, ~cor_slope,
            "94184103", "TMS_moist",          lubridate::ymd(20201016),        0.02,        1.1,
            "94184103", "TMS_moist", lubridate::ymd_h("2020-10-16 14"),      -0.015,          1,
    ))
    cleaned_data <- mc_prep_calib_load(cleaned_data, calib_table)
    cleaned_data$localities$A2E32$loggers[[1]]$sensors$TMS_T1$values[[1]] <- NA_real_
    raw_data <- mc_calc_vwc(cleaned_data, localities=c("A1E05", "A2E32"))
    test_raw_data_format(raw_data)
    expect_true("VWC_moisture" %in% names(raw_data$localities$A2E32$loggers[[1]]$sensors))
    expect_false(is.na(raw_data$localities$A2E32$loggers[[1]]$sensors$VWC_moisture$values[[1]]))
    sand_data1 <- mc_calc_vwc(cleaned_data, localities="A2E32", soiltype="sand")
    test_raw_data_format(sand_data1)
    expect_true("VWC_moisture" %in% names(sand_data1$localities$A2E32$loggers[[1]]$sensors))
    sand_data2 <- mc_calc_vwc(cleaned_data, localities="A2E32", soiltype=list(a=-3.00e-09, b=0.000161192, c=-0.109956505))
    test_raw_data_format(sand_data2)
    expect_equal(sand_data1$localities$A2E32$loggers[[1]]$sensors$VWC_moisture$values,
                 sand_data2$localities$A2E32$loggers[[1]]$sensors$VWC_moisture$values)
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_vwc(agg_data, localities=c("A1E05", "A2E32"))
    test_agg_data_format(agg_data)
    expect_false(agg_data$localities$A2E32$sensors$TMS_moist$metadata@calibrated)
    expect_true(agg_data$localities$A2E32$sensors$VWC_moisture$metadata@calibrated)
    expect_equal(agg_data$localities$A2E32$sensors$TMS_moist$calibration,
                 agg_data$localities$A2E32$sensors$VWC_moisture$calibration)
})

test_that("mc_calc_vwc frozen2NA", {
    cleaned_data <- mc_read_files("../data/eco-snow/data_94184103_0.csv", "TOMST", silent = T)
    agg_data <- mc_agg(cleaned_data)
    vwc_data <- mc_calc_vwc(agg_data, temp_sensor = "TMS_T3")
    expect_true(is.na(vwc_data$localities$`94184103`$sensors$VWC_moisture$values[[8]]))
    vwc_data <- mc_calc_vwc(agg_data, temp_sensor = "TMS_T3", frozen2NA = FALSE)
    expect_false(is.na(vwc_data$localities$`94184103`$sensors$VWC_moisture$values[[8]]))
})

test_that("mc_calc_vwc wrong", {
    cleaned_data <- mc_read_data("../data/TOMST/files_table.csv", silent = T)
    agg_data <- mc_agg(cleaned_data)
    expect_warning(agg_data1 <- mc_calc_vwc(agg_data, temp_sensor="TMS_moist", localities="A2E32"))
    expect_warning(agg_data1 <- mc_calc_vwc(agg_data, moist_sensor="TMS_T1", localities="A2E32"))
    expect_error(agg_data1 <- mc_calc_vwc(agg_data, soiltype="none"))
    expect_error(agg_data1 <- mc_calc_vwc(agg_data, soiltype=list(aa=1, bb=2, c=3)))
})

test_that("mc_calc_gdd", {
    cleaned_data <- mc_read_files("../data/calc-gdd", "TOMST", silent = T)
    raw_data <- mc_calc_gdd(cleaned_data, "Thermo_T")
    test_raw_data_format(raw_data)
    expect_true("GDD5" %in% names(raw_data$localities$`91184101`$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_gdd(agg_data, "Thermo_T")
    expect_equal(agg_data$localities$`91184101`$sensors$GDD5$values[1], (12.4375 - 5) * 15/(60*24))
    expect_equal(agg_data$localities$`91184101`$sensors$GDD5$values[176], 0)
})

test_that("mc_calc_fdd", {
    cleaned_data <- mc_read_files("../data/calc-gdd", "TOMST", silent=T)
    raw_data <- mc_calc_fdd(cleaned_data, "Thermo_T")
    test_raw_data_format(raw_data)
    expect_true("FDD0" %in% names(raw_data$localities$`91184101`$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    fdd_data <- mc_calc_fdd(agg_data, "Thermo_T", t_base = 0)
    expect_equal(fdd_data$localities$`91184101`$sensors$FDD0$values[1], 0)
    expect_equal(fdd_data$localities$`91184101`$sensors$FDD0$values[288], (0.5) * 15/(60*24))
    fdd_data <- mc_calc_fdd(agg_data, "Thermo_T", t_base = -3)
    expect_true("FDDminus3" %in% names(fdd_data$localities$`91184101`$sensors))
})

test_that("mc_calc_cumsum", {
    cleaned_data <- mc_read_data("../data/TOMST/files_table.csv", silent=T)
    raw_data <- mc_calc_cumsum(cleaned_data, c("TMS_T1", "TMS_T2"))
    test_raw_data_format(raw_data)
    expect_true("TMS_T1_cumsum" %in% names(raw_data$localities$A2E32$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_snow(agg_data, "TMS_T3", range=1.5, tmax=0.5)
    cumsum_data <- mc_calc_cumsum(agg_data, c("TMS_T1", "TMS_T2", "snow"))
    test_agg_data_format(agg_data)
    expect_equal(cumsum(cumsum_data$localities$A2E32$sensors$TMS_T1$values), cumsum_data$localities$A2E32$sensors$TMS_T1_cumsum$values)
    expect_equal(cumsum_data$localities$A2E32$sensors$snow_cumsum$metadata@sensor_id, mc_const_SENSOR_integer)
})

test_that("mc_calc_tomst_dendro", {
    not_applicable_format_warning(cleaned_data <- mc_read_files("../data/TOMST", "TOMST", silent = T)) %>%
        not_applicable_format_warning() %>%
        not_applicable_format_warning()
    raw_data <- mc_calc_tomst_dendro(cleaned_data)
    test_raw_data_format(raw_data)
    expect_true("dendro_l_um" %in% names(raw_data$localities$`92192250`$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_tomst_dendro(agg_data)
    test_agg_data_format(agg_data)
    expect_equal(agg_data$localities$`92192250`$sensors$dendro_l_um$values[[1]],
                 (agg_data$localities$`92192250`$sensors$Dendro_raw$values[[1]] - 1279) * (8890 / (34000 - 1279)))
})

test_that("mc_calc_vpd mc_calc_psat mc_calc_pact", {
    data <- mc_read_files("../data/HOBO/20024354.txt", "HOBO", date_format = "%d.%m.%Y %H:%M:%S", clean=FALSE, silent=TRUE)
    data <- mc_prep_meta_locality(data, list(`20024354`="LOC"), param_name = "locality_id")
    cleaned_data <- mc_prep_clean(data, silent=T)
    raw_data <- mc_calc_vpd(cleaned_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH)
    raw_data <- mc_calc_psat(raw_data, mc_const_SENSOR_HOBO_T)
    raw_data <- mc_calc_pact(raw_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH)
    test_raw_data_format(raw_data)
    expect_true("VPD" %in% names(raw_data$localities$LOC$loggers[[1]]$sensors))
    expect_true("p_sat" %in% names(raw_data$localities$LOC$loggers[[1]]$sensors))
    expect_true("p_act" %in% names(raw_data$localities$LOC$loggers[[1]]$sensors))
    agg_data <- mc_agg(cleaned_data)
    agg_data <- mc_calc_vpd(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH)
    agg_data <- mc_calc_psat(agg_data, mc_const_SENSOR_HOBO_T)
    agg_data <- mc_calc_pact(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH)
    test_agg_data_format(agg_data)
    vp_martin <- function(t,rh,elev = 0) {
        a <- 0.61121
        b <- 18.678 - (t/234.5)
        c <- 257.14
        P <- 101300*exp(-elev/8200)
        f <- 1.00072 + (10e-7*P*(0.032+5.9*10e-6*t^2)) #enhancement factor
        vpd <- f*a*exp(b*t/(c+t))*(1-rh/100)
        p_sat <- f*a*exp(b*t/(c+t))
        p_act <- f*a*exp(b*t/(c+t))*(rh/100)
        return(list(vpd=vpd, p_sat=p_sat, p_act=p_act))
    }
    vp_values <- vp_martin(agg_data$localities$LOC$sensors$HOBO_T$values[[1]],
                            agg_data$localities$LOC$sensors$HOBO_RH$values[[1]])
    expect_equal(vp_values$vpd, agg_data$localities$LOC$sensors$VPD$values[[1]])
    expect_equal(vp_values$p_sat, agg_data$localities$LOC$sensors$p_sat$values[[1]])
    expect_equal(vp_values$p_act, agg_data$localities$LOC$sensors$p_act$values[[1]])
    agg_data <- mc_prep_meta_locality(agg_data, list(LOC = 500), "elevation")
    agg_data <- mc_calc_vpd(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH,
                             output_sensor = "VPD500")
    agg_data <- mc_calc_psat(agg_data, mc_const_SENSOR_HOBO_T,
                             output_sensor = "p_sat500", elevation = 500)
    agg_data <- mc_calc_pact(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH,
                             output_sensor = "p_act500", elevation = 500)
    vp_values <- vp_martin(agg_data$localities$LOC$sensors$HOBO_T$values[[1]],
                            agg_data$localities$LOC$sensors$HOBO_RH$values[[1]], elev = 500)
    expect_equal(vp_values$vpd, agg_data$localities$LOC$sensors$VPD500$values[[1]])
    expect_equal(vp_values$p_sat, agg_data$localities$LOC$sensors$p_sat500$values[[1]])
    expect_equal(vp_values$p_act, agg_data$localities$LOC$sensors$p_act500$values[[1]])
    sensors_count <- length(agg_data$localities$LOC$sensors)
    agg_data <- mc_calc_vpd(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH,
                            output_sensor = "VPD2")
    expect_equal(length(agg_data$localities$LOC$sensors), sensors_count + 1)
    agg_data <- mc_calc_vpd(agg_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH,
                            output_sensor = "VPD3", output_sensor_pact = "p_act3",
                            output_sensor_psat = "p_sat3")
    test_agg_data_format(agg_data)
    expect_equal(vp_values$vpd, agg_data$localities$LOC$sensors$VPD3$values[[1]])
    expect_equal(vp_values$p_sat, agg_data$localities$LOC$sensors$p_sat3$values[[1]])
    expect_equal(vp_values$p_act, agg_data$localities$LOC$sensors$p_act3$values[[1]])
    raw_data <- mc_calc_vpd(cleaned_data, mc_const_SENSOR_HOBO_T, mc_const_SENSOR_HOBO_RH,
                            output_sensor_pact = "p_act", output_sensor_psat = "p_sat")
    test_raw_data_format(raw_data)
    expect_true(all(c("VPD", "p_act", "p_sat") %in% names(raw_data$localities$LOC$loggers[[1]]$sensors)))
})
