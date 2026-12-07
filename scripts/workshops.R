####### Workshops given by Palaeoverse members, with how many people attended.

### Update

.workshops <- function() {
  read.csv(
    "https://docs.google.com/spreadsheets/d/1GhbBUIfDkZLbAyIfwD9TJGbaiqxZ-ldHJGUcy0LoAqA/export?format=csv"
  )
}

update_workshops <- function() {
  .write(.try(.workshops(), "workshops sheet"), "workshops.rds")
}

####### Read

# One row per workshop, as written in the sheet.
workshops <- function() {
  .read("workshops.rds")
}
