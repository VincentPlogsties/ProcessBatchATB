# Column names used in dplyr/ggplot2 code (tidy evaluation), declared so
# R CMD check does not report them as undefined globals.
utils::globalVariables(c(
  ".A_zyl", ".h_1", ".h_2", ".p_norm", ".p_vapour", ".t_norm",
  "analytik_nr", "biogas_diff", "biogas_mean", "biogas_yield_fm",
  "blind_mean", "ch4_diff", "ch4_mean", "ch4_perc", "co2_perc",
  "condition_probe", "condition_variant", "continue_test", "d_gasmaus_cm",
  "datum", "day", "druck", "einwaage_in_g_fm", "gaertest", "gasmaus",
  "hoehe_mm", "keep_values", "messplatz", "methane_perc", "normfaktor",
  "nullpunkt_cm", "num", "platz", "probe", "projekt", "pruefglied",
  "run_time", "sheet_name", "temp", "vol_norm", "vol_norm_net",
  "vol_norm_net_cum", "vol_norm_net_methan", "vol_norm_net_methan_cum",
  "vol_perc", "wanne", "zeit"
))


# R CMD check will no longer catch a typo in one of these column names.
# The cleaner alternative is writing .data$wanne in each function, as LabExport does with .data[[x]].
# That's a lot of edits, so globalVariables() is used for now.
