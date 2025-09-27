# An example of how you might automate extraction from the Mammal Database
# NOTE: This is quite a complex script with lots of different parts
# 
## ---------- 0) Setup ----------
infile <- "./MDD/MDD_v2.3_6836species.csv"

## ---------- 1) Read and filter ----------
# read csv
dat  <- read.csv(infile, stringsAsFactors = FALSE, check.names = FALSE)
# filter for Moschidae
mono <- dat[dat$family == "Moschidae", , drop = FALSE]
# stop if we don't find anything (we do find something)
if (nrow(mono) == 0L) stop("No rows where family == 'Moschidae'.")

## ---------- 2) Simple parser for countryDistribution ----------
# Splits on "|" and drops trailing "(...)" subnational notes.
parse_countries <- function(x) {
  if (is.na(x) || !nzchar(x)) return(character(0))
  # split on the pipe
  parts <- strsplit(x, "\\|")[[1]]
  # trim white space
  parts <- trimws(parts)
  parts <- sub("\\s*\\(.*\\)$", "", parts)      # drop "(...)" state notes
  parts <- sub("\\s*[,;:.!?]+\\s*$", "", parts) # drop trailing punctuation e.g. "China?"
  parts <- gsub("\\s+", " ", parts)             # collapse weird spacing
  parts <- parts[nzchar(parts)]
  parts
}

## ---------- 3) Define regions ----------
# for your assignment, you will need to come up with your own regions that make
# sense for your species
regions <- list(
  Neotropical = c(
    "Argentina","Belize","Bolivia","Brazil","Chile","Colombia","Costa Rica","Cuba",
    "Dominican Republic","Ecuador","El Salvador","French Guiana","Guatemala","Guyana",
    "Haiti","Honduras","Jamaica","Mexico","Nicaragua","Panama","Paraguay","Peru",
    "Puerto Rico","Suriname","Trinidad and Tobago","Uruguay","Venezuela"
  ),
  Nearctic = c("United States","USA","United States of America","Canada","Greenland"),
  Russia = c("Russia","Russian Federation"),
  "Far East" = c("China","Japan","Korea, North","North Korea","Korea, South","South Korea",
                 "Mongolia","Taiwan"),
  "SE Asia" = c("Brunei","Cambodia","Indonesia","Laos","Lao PDR","Malaysia","Myanmar",
                "Philippines","Singapore","Thailand","Timor-Leste","Viet Nam","Vietnam"),
  "Middle East" = c("Bahrain","Cyprus","Egypt","Iran","Iraq","Israel","Jordan","Kuwait",
                    "Lebanon","Oman","Palestine","Qatar","Saudi Arabia","Syria",
                    "Turkey","United Arab Emirates","Yemen"),
  "South Asia" = c(
    "India","Nepal","Bhutan","Sri Lanka","Maldives","Bangladesh","Pakistan","Afghanistan"
  ),
  Africa = c(
    "Algeria","Angola","Benin","Botswana","Burkina Faso","Burundi","Cabo Verde","Cameroon",
    "Central African Republic","Chad","Comoros","Congo","Democratic Republic of the Congo",
    "Cote d'Ivoire","Ivory Coast","Djibouti","Egypt","Equatorial Guinea","Eritrea","Eswatini",
    "Ethiopia","Gabon","Gambia","Ghana","Guinea","Guinea-Bissau","Kenya","Lesotho","Liberia",
    "Libya","Madagascar","Malawi","Mali","Mauritania","Mauritius","Morocco","Mozambique",
    "Namibia","Niger","Nigeria","Rwanda","Sao Tome and Principe","Senegal","Seychelles",
    "Sierra Leone","Somalia","South Africa","South Sudan","Sudan","Tanzania","Togo","Tunisia",
    "Uganda","Zambia","Zimbabwe","Western Sahara"
  ),
  Europe = c(
    "Albania","Andorra","Armenia","Austria","Azerbaijan","Belarus","Belgium","Bosnia and Herzegovina",
    "Bulgaria","Croatia","Czech Republic","Denmark","Estonia","Finland","France","Georgia","Germany",
    "Greece","Hungary","Iceland","Ireland","Italy","Kazakhstan","Kosovo","Latvia","Liechtenstein",
    "Lithuania","Luxembourg","Malta","Moldova","Monaco","Montenegro","Netherlands",
    "North Macedonia","Norway","Poland","Portugal","Romania","San Marino","Serbia","Slovakia",
    "Slovenia","Spain","Sweden","Switzerland","Ukraine","United Kingdom","UK","Vatican City"
  ),
  Oceania = c(
    "Australia","New Zealand","Papua New Guinea","Fiji","Solomon Islands","Vanuatu","Samoa","Tonga",
    "Micronesia","Federated States of Micronesia","Palau","Nauru","Kiribati","Tuvalu","Marshall Islands",
    "New Caledonia","French Polynesia","Cook Islands","Niue","Wallis and Futuna","Tokelau",
    "Guam","Northern Mariana Islands","American Samoa","Pitcairn Islands","Norfolk Island"
  )
)
region_names <- names(regions)

## ---------- 4) Build presence/absence ----------
res <- matrix(0L, nrow = nrow(mono), ncol = length(region_names))
colnames(res) <- region_names

# Lowercased lookup to be forgiving about case/spacing
regions_lc <- lapply(regions, function(v) tolower(trimws(v)))

for (i in seq_len(nrow(mono))) {
  countries    <- parse_countries(mono$countryDistribution[i])
  countries_lc <- tolower(trimws(countries))
  for (j in seq_along(region_names)) {
    # fill out the res matrix and put a 1/0 if there's presence of that region
    res[i, j] <- as.integer(any(countries_lc %in% regions_lc[[j]]))
  }
}

## ---------- 5) Add species column ----------
out <- data.frame(species = mono$sciName, res, check.names = FALSE)

## ---------- 6) Inspect / save ----------
print(out, row.names = FALSE)
# write.csv(out, "moschidae_presence_absence.csv", row.names = FALSE)

