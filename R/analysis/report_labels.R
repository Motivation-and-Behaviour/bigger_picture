#' Plain names for screen measures, for report tables and figures
#'
#' @param exposure Exposure names from the exposure registry.
#' @return A character vector: the plain name, or the input where none is
#'   recorded.
label_report_exposure <- function(exposure) {
  names <- c(
    total = "Total screen time",
    watch = "Watching (television and video)",
    game = "Gaming",
    socmedia = "Social media",
    educational = "Educational use",
    comp = "Computer",
    tablet = "Tablet",
    phone = "Phone",
    educontent_watch = "Educational programmes",
    internet = "Internet",
    leisure = "Leisure screen use",
    messaging = "Messaging",
    videochat = "Video chat",
    creating = "Creating content",
    email = "Email",
    shopping = "Shopping",
    work = "Paid work on a screen",
    comp_nongaming = "Computer, other than gaming",
    game_comp = "Gaming on a computer",
    game_console = "Gaming on a console",
    game_handheldconsole = "Gaming on a handheld console",
    game_active = "Active video games",
    game_phone = "Gaming on a phone",
    game_tablet = "Gaming on a tablet",
    violent_watch = "Violent programmes",
    violent_game = "Violent games",
    violent_watch_index = "Violent programmes (index)",
    violent_game_index = "Violent games (index)"
  )
  out <- unname(names[exposure])
  ifelse(is.na(out), exposure, out)
}

#' Plain names for screen-time variables
#'
#' The exposure's name, without its day: tables that mix days carry the day
#' in a column of their own.
#'
#' @param variable Screen-time variable names (`st_*`, or `total_screen`).
#' @param exposure_registry The exposure registry.
#' @return A character vector.
label_report_measure <- function(variable, exposure_registry) {
  row <- match(variable, exposure_registry$variable_name)
  ifelse(
    variable == "total_screen",
    "Total screen time",
    label_report_exposure(exposure_registry$exposure[row])
  )
}

#' Plain names for the binary outcomes whose prevalence is reported
#'
#' @param variable Outcome variable names.
#' @param dataschema The dataschema, for the label of a variable with no
#'   plain name recorded here.
#' @return A character vector.
label_report_outcome <- function(variable, dataschema) {
  names <- c(
    acc_graderepeated = "Ever repeated a school year",
    beh_bullied = "Bullied other students",
    beh_beenbullied = "Was bullied by other students",
    beh_beenbullied_online = "Was bullied online",
    beh_bullied_online = "Bullied others online",
    beh_fight = "Was in a physical fight",
    beh_truancy = "Missed school without permission",
    beh_suspended = "Was suspended or excluded from school",
    beh_stealing = "Took money or property without permission",
    beh_vandalism = "Deliberately damaged property",
    beh_alcohol_self = "Drank alcohol",
    beh_tobacco_self = "Used tobacco",
    beh_vaping_self = "Used e-cigarettes",
    beh_cannabis_self = "Used cannabis",
    beh_drugs_self = "Used other illicit drugs",
    mh_dep_binary_self = "Met the study's threshold for depression",
    mh_suicide_ideation_self = "Thought about suicide",
    mh_suicide_attempt_self = "Attempted suicide",
    mh_selfharm_self = "Self-harmed",
    mh_unhealthywtctrl_self = "Used an unhealthy way to control weight"
  )
  out <- unname(names[variable])
  schema <- dataschema$label[match(variable, dataschema$variable_name)]
  ifelse(is.na(out), ifelse(is.na(schema), variable, schema), out)
}

#' Plain names for the outcome families
#'
#' @param family `prereg_family` values.
#' @return A character vector.
label_report_family <- function(family) {
  names <- c(
    behaviour = "Behaviour",
    cognition = "Cognition",
    learning = "Learning",
    mental_health = "Mental health",
    wellbeing = "Wellbeing"
  )
  out <- unname(names[family])
  ifelse(is.na(out), family, out)
}

#' School stages as an ordered factor, with an en dash in the ranges
#'
#' @param stage School stage labels as the settings write them.
#' @param settings Settings with `school_stage_labels`.
#' @return A factor in school order.
order_report_stage <- function(stage, settings) {
  levels <- settings$school_stage_labels
  factor(
    gsub("-", "–", stage, fixed = TRUE),
    levels = gsub("-", "–", levels, fixed = TRUE)
  )
}
