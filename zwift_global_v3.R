
#setwd("~/Desktop/R Projects/Zwift Data/Zwift App")
#rm(list = ls())

library(shiny)
library(bslib)
library(tidyverse)

# Load pre-bundled Zwift data locally
zwift_db   <- readRDS("zwift_data.rds")
courses    <- zwift_db$courses
frames     <- zwift_db$frames
wheels_all <- zwift_db$wheels_all
crr_table  <- zwift_db$crr_table

# Head-to-head physics evaluation helper
evaluate_single_setup <- function(course_row, frame_sel, stage_sel, wheel_sel, weight_kg, ftp_watts, is_race) {
    f_row <- frames %>% filter(frame_name == frame_sel)
    w_row <- wheels_all %>% filter(wheel_name == wheel_sel)
    
    idx <- stage_sel + 1L
    f_curve_vec <- unlist(f_row$flat_curve)
    c_curve_vec <- unlist(f_row$climb_curve)
    
    f_flat  <- if (!all(is.na(f_curve_vec))) f_curve_vec[idx] else f_row$flat_0 + (f_row$flat_5 - f_row$flat_0) * (stage_sel / 5)
    f_climb <- if (!all(is.na(c_curve_vec))) c_curve_vec[idx] else f_row$climb_0 + (f_row$climb_5 - f_row$climb_0) * (stage_sel / 5)
    
    w_class_lookup <- if_else(w_row$wheel_class == "halo", "road", w_row$wheel_class)
    
    route_crr <- crr_table %>%
        mutate(pct = c(course_row$tarmac_pct, course_row$brick_pct, course_row$wood_pct, course_row$cobbles_pct,
                       course_row$snow_pct, course_row$dirt_pct, course_row$grass_pct, course_row$sand_pct, course_row$gravel_pct)) %>%
        summarise(road = sum(road * pct), gravel = sum(gravel * pct), mountain = sum(mountain * pct))
    
    crr_loss <- ((route_crr[[w_class_lookup]] - 0.0040) * 1100) * course_row$distance_km
    
    w_kg <- ftp_watts / weight_kg
    draft_factor <- if_else(is_race, 0.70, 1.00)
    climb_factor <- 4.0 / w_kg
    
    flat_saved  <- (f_flat + w_row$wheel_flat_sec) * (course_row$distance_km / 42.0) * draft_factor
    climb_saved <- (f_climb + w_row$wheel_climb_sec) * (course_row$elevation_m / 1035.0) * climb_factor
    
    tibble(
        flat_saved_sec  = round(flat_saved, 2),
        climb_saved_sec = round(climb_saved, 2),
        crr_loss_sec    = round(-crr_loss, 2),
        net_saved_sec   = round(flat_saved + climb_saved - crr_loss, 2)
    )
}

# Top 10 setups leaderboard helper
get_course_top10_setups <- function(course_row, weight_kg, ftp_watts, is_race, 
                                    stage_sel = 5, include_halo = FALSE) {
    route_crr <- crr_table %>%
        mutate(pct = c(course_row$tarmac_pct, course_row$brick_pct, course_row$wood_pct, course_row$cobbles_pct,
                       course_row$snow_pct, course_row$dirt_pct, course_row$grass_pct, course_row$sand_pct, course_row$gravel_pct)) %>%
        summarise(road = sum(road * pct), gravel = sum(gravel * pct), mountain = sum(mountain * pct))
    
    crr_sec_per_km <- c(
        road     = (route_crr$road - 0.0040) * 1100,
        gravel   = (route_crr$gravel - 0.0040) * 1100,
        mountain = (route_crr$mountain - 0.0040) * 1100
    )
    
    idx <- stage_sel + 1L
    frames_staged <- frames %>%
        filter(include_halo | !is_halo) %>%
        mutate(
            f_flat = pmap_dbl(list(flat_curve, flat_0, flat_5), function(curve, f0, f5) {
                c_vec <- unlist(curve)
                if (!all(is.na(c_vec))) c_vec[idx] else f0 + (f5 - f0) * (stage_sel / 5)
            }),
            f_climb = pmap_dbl(list(climb_curve, climb_0, climb_5), function(curve, c0, c5) {
                c_vec <- unlist(curve)
                if (!all(is.na(c_vec))) c_vec[idx] else c0 + (c5 - c0) * (stage_sel / 5)
            })
        )
    
    w_kg <- ftp_watts / weight_kg
    draft_factor <- if_else(is_race, 0.70, 1.00)
    climb_factor <- 4.0 / w_kg
    
    crossing(frames_staged, wheels_all) %>%
        filter(
            (is_halo & wheel_name == "Integrated Halo Wheelset") |
                (!is_halo & wheel_name != "Integrated Halo Wheelset" & frame_type == wheel_class)
        ) %>%
        mutate(
            w_class_lookup = if_else(wheel_class == "halo", "road", wheel_class),
            flat_saved     = (f_flat + wheel_flat_sec) * (course_row$distance_km / 42.0) * draft_factor,
            climb_saved    = (f_climb + wheel_climb_sec) * (course_row$elevation_m / 1035.0) * climb_factor,
            crr_loss       = crr_sec_per_km[w_class_lookup] * course_row$distance_km,
            net_saved      = round(flat_saved + climb_saved - crr_loss, 2)
        ) %>%
        filter(!is.na(net_saved)) %>%
        arrange(desc(net_saved)) %>%
        mutate(
            Rank              = row_number(),
            `Sec Behind #1`   = sprintf("%.2fs", max(net_saved, na.rm = TRUE) - net_saved),
            `Net Saved (sec)` = sprintf("%+.2f", net_saved)
        ) %>%
        select(
            Rank,
            Frame = frame_name,
            Wheelset = wheel_name,
            Type = frame_type,
            `Net Saved (sec)`,
            `Sec Behind #1`,
            net_saved
        ) %>%
        slice_head(n = 10)
}
