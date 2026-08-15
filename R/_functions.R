############################################################################
# Shared helper functions
############################################################################

# ==================== 1. 文件和列检查 ====================
check_required_files = function(files, description = "required input files") {
  missing_files = files[!file.exists(files)]

  if (length(missing_files) > 0) {
    stop(
      "Missing ", description, ":\n",
      paste(missing_files, collapse = "\n")
    )
  }

  invisible(TRUE)
}

check_required_columns = function(data, columns, object_name = "data") {
  missing_columns = setdiff(columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      object_name, " is missing the following columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  invisible(TRUE)
}

find_first_existing = function(files, description = "input file") {
  existing_files = files[file.exists(files)]

  if (length(existing_files) == 0) {
    stop(
      "Could not find ", description, ". Checked:\n",
      paste(files, collapse = "\n")
    )
  }

  existing_files[1]
}

# ==================== 2. 年份和CSV读取 ====================
extract_year = function(x) {
  suppressWarnings(
    as.numeric(gsub("[^0-9]", "", as.character(x)))
  )
}

read_csv_flexible = function(file, check.names = FALSE) {
  encodings = c("UTF-8-BOM", "UTF-8", "GB18030")

  for (encoding in encodings) {
    output = try(
      read.csv(
        file,
        header = TRUE,
        check.names = check.names,
        fileEncoding = encoding,
        stringsAsFactors = FALSE
      ),
      silent = TRUE
    )

    if (!inherits(output, "try-error")) {
      return(output)
    }
  }

  stop("Unable to read CSV file with UTF-8 or GB18030 encoding: ", file)
}

write_csv_utf8 = function(data, file) {
  write.csv(
    data,
    file,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

get_year_columns = function(data, start_year = NULL, end_year = NULL) {
  columns = names(data)[grepl("^(X|y)?(19|20)[0-9]{2}$", names(data))]
  years = extract_year(columns)

  keep = !is.na(years)

  if (!is.null(start_year)) {
    keep = keep & years >= start_year
  }

  if (!is.null(end_year)) {
    keep = keep & years <= end_year
  }

  columns[keep]
}

wide_years_to_long = function(
  data,
  id_columns,
  value_name,
  start_year = NULL,
  end_year = NULL
) {
  year_columns = get_year_columns(data, start_year, end_year)

  if (length(year_columns) == 0) {
    stop("No year columns were found.")
  }

  data %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(year_columns),
      names_to = "Year",
      values_to = value_name
    ) %>%
    dplyr::mutate(Year = extract_year(Year))
}

# ==================== 3. 名称和坐标统一 ====================
clean_province_name = function(x) {
  x = trimws(as.character(x))

  x = gsub("省$", "", x)
  x = gsub("市$", "", x)
  x = gsub("壮族自治区$", "", x)
  x = gsub("回族自治区$", "", x)
  x = gsub("维吾尔自治区$", "", x)
  x = gsub("自治区$", "", x)

  translation = c(
    "Beijing" = "北京",
    "Tianjin" = "天津",
    "Hebei" = "河北",
    "Shanxi" = "山西",
    "Inner Mongolia" = "内蒙古",
    "Liaoning" = "辽宁",
    "Jilin" = "吉林",
    "Heilongjiang" = "黑龙江",
    "Shanghai" = "上海",
    "Jiangsu" = "江苏",
    "Zhejiang" = "浙江",
    "Anhui" = "安徽",
    "Fujian" = "福建",
    "Jiangxi" = "江西",
    "Shandong" = "山东",
    "Henan" = "河南",
    "Hubei" = "湖北",
    "Hunan" = "湖南",
    "Guangdong" = "广东",
    "Guangxi" = "广西",
    "Hainan" = "海南",
    "Chongqing" = "重庆",
    "Sichuan" = "四川",
    "Guizhou" = "贵州",
    "Yunnan" = "云南",
    "Xizang" = "西藏",
    "Tibet" = "西藏",
    "Shaanxi" = "陕西",
    "Gansu" = "甘肃",
    "Qinghai" = "青海",
    "Ningxia" = "宁夏",
    "Xinjiang" = "新疆"
  )

  translated = unname(translation[x])
  x[!is.na(translated)] = translated[!is.na(translated)]

  x
}

round_coordinates = function(data, digits = 4) {
  if ("lon" %in% names(data)) {
    data$lon = round(as.numeric(data$lon), digits)
  }

  if ("lat" %in% names(data)) {
    data$lat = round(as.numeric(data$lat), digits)
  }

  data
}

# ==================== 4. 图件保存 ====================
save_figure = function(plot_object, filename_stem, width, height) {
  if (save_pdf) {
    ggplot2::ggsave(
      filename = file.path(figure_dir, paste0(filename_stem, ".pdf")),
      plot = plot_object,
      width = width,
      height = height
    )
  }

  if (save_png) {
    ggplot2::ggsave(
      filename = file.path(figure_dir, paste0(filename_stem, ".png")),
      plot = plot_object,
      width = width,
      height = height,
      dpi = figure_dpi
    )
  }

  if (save_tiff) {
    ggplot2::ggsave(
      filename = file.path(figure_dir, paste0(filename_stem, ".tiff")),
      plot = plot_object,
      width = width,
      height = height,
      dpi = 600,
      compression = "lzw"
    )
  }

  invisible(TRUE)
}

# ==================== 5. NetCDF读取 ====================
read_nc_grid = function(nc_file, variable_name = NULL) {
  nc = ncdf4::nc_open(nc_file)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  lon_name = c("lon", "longitude", "x")[
    c("lon", "longitude", "x") %in% names(nc$dim)
  ][1]
  lat_name = c("lat", "latitude", "y")[
    c("lat", "latitude", "y") %in% names(nc$dim)
  ][1]

  if (any(is.na(c(lon_name, lat_name)))) {
    stop("Could not identify lon and lat dimensions in: ", nc_file)
  }

  lon = ncdf4::ncvar_get(nc, lon_name)
  lat = ncdf4::ncvar_get(nc, lat_name)

  if (is.null(variable_name)) {
    variable_names = names(nc$var)

    if (length(variable_names) != 1) {
      stop(
        "variable_name must be supplied because the file contains ",
        length(variable_names), " data variables: ",
        paste(variable_names, collapse = ", ")
      )
    }

    variable_name = variable_names[1]
  }

  value = ncdf4::ncvar_get(nc, variable_name)

  fill_value = ncdf4::ncatt_get(nc, variable_name, "_FillValue")
  missing_value = ncdf4::ncatt_get(nc, variable_name, "missing_value")

  if (isTRUE(fill_value$hasatt)) {
    value[value == fill_value$value] = NA
  }

  if (isTRUE(missing_value$hasatt)) {
    value[value == missing_value$value] = NA
  }

  if (length(dim(value)) != 2) {
    stop("Expected a two-dimensional grid in: ", nc_file)
  }

  output = expand.grid(lon = lon, lat = lat)

  if (all(dim(value) == c(length(lon), length(lat)))) {
    output$value = as.vector(value)
  } else if (all(dim(value) == c(length(lat), length(lon)))) {
    output$value = as.vector(t(value))
  } else {
    stop("NetCDF dimensions do not match lon and lat in: ", nc_file)
  }

  output
}

decode_nc_dates = function(time_values, time_units) {
  if (is.null(time_units) || is.na(time_units) || time_units == "") {
    if (all(time_values >= 1800 & time_values <= 2200)) {
      return(as.Date(paste0(time_values, "-07-01")))
    }

    stop("The NetCDF time units are missing or unsupported.")
  }

  parts = strsplit(time_units, " since ")[[1]]

  if (length(parts) != 2) {
    stop("Could not parse the NetCDF time units: ", time_units)
  }

  unit_name = tolower(parts[1])
  origin_text = sub(" UTC$", "", parts[2])
  origin_date = as.Date(substr(origin_text, 1, 10))

  if (is.na(origin_date)) {
    stop("Could not parse the NetCDF time origin: ", time_units)
  }

  if (grepl("^day", unit_name)) {
    return(origin_date + time_values)
  }

  if (grepl("^hour", unit_name)) {
    return(as.Date(origin_date + time_values / 24))
  }

  if (grepl("^month", unit_name)) {
    if (any(abs(time_values - round(time_values)) > 1e-8)) {
      stop("Non-integer month offsets are not supported: ", time_units)
    }

    origin_year = as.numeric(format(origin_date, "%Y"))
    origin_month = as.numeric(format(origin_date, "%m"))
    month_index = origin_month - 1 + as.integer(round(time_values))
    output_year = origin_year + month_index %/% 12
    output_month = month_index %% 12 + 1

    return(
      as.Date(
        sprintf("%04d-%02d-01", output_year, output_month)
      )
    )
  }

  if (grepl("^year", unit_name)) {
    if (any(abs(time_values - round(time_values)) > 1e-8)) {
      stop("Non-integer year offsets are not supported: ", time_units)
    }

    return(
      as.Date(
        paste0(
          as.numeric(format(origin_date, "%Y")) +
            as.integer(round(time_values)),
          "-01-01"
        )
      )
    )
  }

  stop("Unsupported NetCDF time units: ", time_units)
}

read_nc_lon_lat_time = function(nc_file, variable_candidates) {
  nc = ncdf4::nc_open(nc_file)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  variable_name = variable_candidates[
    variable_candidates %in% names(nc$var)
  ][1]

  if (is.na(variable_name)) {
    stop(
      "None of the candidate variables were found in ", nc_file, ": ",
      paste(variable_candidates, collapse = ", ")
    )
  }

  variable_object = nc$var[[variable_name]]
  dimension_names = vapply(
    variable_object$dim,
    function(x) x$name,
    character(1)
  )

  lon_name = c("lon", "longitude", "x")[
    c("lon", "longitude", "x") %in% dimension_names
  ][1]
  lat_name = c("lat", "latitude", "y")[
    c("lat", "latitude", "y") %in% dimension_names
  ][1]
  time_name = c("time", "year")[
    c("time", "year") %in% dimension_names
  ][1]

  if (any(is.na(c(lon_name, lat_name, time_name)))) {
    stop(
      "Could not identify lon, lat and time dimensions in ", nc_file,
      ". Dimension names are: ", paste(dimension_names, collapse = ", ")
    )
  }

  lon = ncdf4::ncvar_get(nc, lon_name)
  lat = ncdf4::ncvar_get(nc, lat_name)
  time_values = ncdf4::ncvar_get(nc, time_name)
  values = ncdf4::ncvar_get(nc, variable_name)

  desired_order = match(
    c(lon_name, lat_name, time_name),
    dimension_names
  )

  if (!identical(desired_order, 1:3)) {
    values = aperm(values, desired_order)
  }

  fill_value = ncdf4::ncatt_get(nc, variable_name, "_FillValue")
  missing_value = ncdf4::ncatt_get(nc, variable_name, "missing_value")

  if (isTRUE(fill_value$hasatt)) {
    values[values == fill_value$value] = NA
  }

  if (isTRUE(missing_value$hasatt)) {
    values[values == missing_value$value] = NA
  }

  time_units = ncdf4::ncatt_get(nc, time_name, "units")
  units_text = ifelse(
    isTRUE(time_units$hasatt),
    as.character(time_units$value),
    ""
  )

  list(
    lon = lon,
    lat = lat,
    time = time_values,
    time_units = units_text,
    values = values,
    variable_name = variable_name
  )
}

# ==================== 6. 热浪识别 ====================
detect_heatwave_vector = function(temperature, threshold, minimum_duration = 3) {
  valid = !is.na(temperature)
  hot = valid & temperature >= threshold

  runs = rle(hot)
  keep_run = runs$values & runs$lengths >= minimum_duration
  heatwave = inverse.rle(
    list(values = keep_run, lengths = runs$lengths)
  )

  heatwave[!valid] = NA
  as.integer(heatwave)
}

# ==================== 7. 统计量 ====================
rmse = function(observed, estimated) {
  sqrt(mean((estimated - observed)^2, na.rm = TRUE))
}

mean_bias = function(observed, estimated) {
  mean(estimated - observed, na.rm = TRUE)
}

format_lm_equation = function(model, digits = 2) {
  intercept = coef(model)[1]
  slope = coef(model)[2]
  sign_text = ifelse(intercept >= 0, "+", "-")

  paste0(
    "Y = ", round(slope, digits),
    " X ", sign_text, " ", round(abs(intercept), digits)
  )
}

safe_cor_test = function(x, y, method = "pearson") {
  keep = complete.cases(x, y)

  if (sum(keep) < 3) {
    stop("At least three complete observations are required for correlation.")
  }

  stats::cor.test(x[keep], y[keep], method = method)
}

# ==================== 8. 独立运行子脚本 ====================
run_r_script = function(script) {
  script_path = file.path(project_root, script)

  if (!file.exists(script_path)) {
    stop("Script not found: ", script_path)
  }

  message("\n============================================================")
  message("Running: ", script)
  message("============================================================")

  log_file = file.path(
    check_dir,
    paste0(gsub("[^A-Za-z0-9]+", "_", basename(script)), ".log")
  )

  rscript_command = Sys.which("Rscript")

  if (rscript_command == "") {
    executable_name = ifelse(
      .Platform$OS.type == "windows",
      "Rscript.exe",
      "Rscript"
    )

    rscript_command = file.path(R.home("bin"), executable_name)
  }

  if (!file.exists(rscript_command) && Sys.which(rscript_command) == "") {
    stop("Could not locate the Rscript executable.")
  }

  command_output = system2(
    command = rscript_command,
    args = shQuote(script_path),
    stdout = TRUE,
    stderr = TRUE
  )

  writeLines(command_output, log_file)
  message(paste(command_output, collapse = "\n"))

  status = attr(command_output, "status")

  if (!is.null(status) && status != 0) {
    stop("Script failed with exit status ", status, ": ", script)
  }

  invisible(TRUE)
}
