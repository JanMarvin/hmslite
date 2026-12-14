pillar_shaft_hms <- function(x, ...) {
  style_num <- getExportedValue("pillar", "style_num")
  style_subtle <- getExportedValue("pillar", "style_subtle")

  p <- decompose_hms(x)
  na <- is.na(x)

  has_hours <- p$hours > 0
  has_minutes <- p$minute_of_hour > 0
  has_seconds <- p$second_of_minute > 0
  has_tics <- p$tics > 0

  lead_hours <- has_hours
  lead_minutes <- !lead_hours & has_minutes
  lead_seconds <- !(lead_hours | lead_minutes) & has_seconds
  lead_tics <- !(lead_hours | lead_minutes | lead_seconds) & has_tics

  need_hours <- any(has_hours, na.rm = TRUE)
  need_tics <- any(has_tics, na.rm = TRUE)
  need_seconds <- need_tics || any(has_seconds, na.rm = TRUE)

  sign <- if (any(p$sign)) ifelse(p$sign, "-", " ") else ""
  minutes <- two_digits(p$minute_of_hour)
  seconds <- two_digits(p$second_of_minute)
  tics <- tic_strings(p$tics)
  negative <- p$sign

  if (need_hours) {
    hours <- format(two_digits(p$hours), justify = "right")
    lead <- paste0(
      sign,
      style_num(hours, negative, lead_hours),
      style_subtle(":"),
      style_num(minutes, negative, lead_minutes)
    )
    if (need_seconds) {
      lead <- paste0(
        lead,
        style_subtle(":"),
        style_num(seconds, negative, lead_seconds)
      )
    }
    data <- lead
    if (need_seconds) {
      data <- paste0(lead, style_num(tics, negative, lead_tics))
    }
  } else {
    lead <- paste0(
      sign,
      style_num(minutes, negative, lead_minutes),
      style_subtle("'"),
      style_num(seconds, negative, lead_seconds)
    )
    data <- paste0(
      lead,
      style_num(tics, negative, lead_tics),
      style_subtle("\"")
    )
  }

  na_indent <- getExportedValue("pillar", "get_extent")(lead[1]) - 2L
  data[na] <- NA_character_

  getExportedValue("pillar", "new_pillar_shaft_simple")(
    data,
    na_indent = na_indent
  )
}

pillar_methods <- function() {
  list(
    list("pillar_shaft", "hms", pillar_shaft_hms)
  )
}
