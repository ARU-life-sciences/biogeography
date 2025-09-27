# This script fetches data from the World Spider Catalogue
# and formats it. Specifically:
#
# 1. Fetch the page through an HTTP request (you do this every time you load a website on a browser,
# it's just that here we are saving the raw HTML; i.e. what the web page is made of).
# 2. Using 'CSS selector' type language, we extract the elements we want (speciesTitle)
# 3. Iterate over the species, and do some formatting
# 4. Print the text to the terminal
#
# NOTE: this is a complex script, and will need to be modified to work with your data
# 
# Packages you’ll need:
# uncomment to install
# install.packages(c("httr2", "rvest", "stringi", "stringr"))

library(httr2)
library(rvest)
library(stringi)
library(stringr)

URL <- "https://wsc.nmbe.ch/family/1/Actinopodidae"

# Clean up funky unicode
clean_unicode <- function(s) {
  if (is.na(s) || length(s) == 0) return("")
  s <- stri_trans_nfkc(s) # normalize to NFKC
  # Replace various no-break/zero-width spaces with regular space
  s <- str_replace_all(s, "\u00A0|\u2009|\u200A|\u200B", " ")
  # Whitespace odd separators/box drawing characters
  s <- str_replace_all(s, "[│┃┤├─▕•·]+", " ")
  # Collapse whitespace
  s <- str_squish(s)
  s
}

# Remove LSID, keep part after last '|', and split on commas/semicolons
split_locs <- function(text) {
  if (is.na(text) || text == "") return(character())
  # Remove [ ... ]
  text <- str_replace_all(text, "\\[[^\\]]*\\]", "")
  # Keep only the part after the last '|' if present
  parts <- str_trim(str_split(text, "\\|", simplify = FALSE)[[1]])
  parts <- parts[parts != ""]
  if (length(parts) > 0) {
    text <- parts[length(parts)]
  }
  # Split on commas/semicolons
  locs <- str_trim(unlist(str_split(text, "[;,]\\s*")))
  locs[nzchar(locs)]
}

# Fetch page
resp <- request(URL) |>
  req_headers(`User-Agent` = "Mozilla/5.0") |>
  req_timeout(30) |>
  req_perform()

doc <- resp_body_html(resp)

# Find each species block
rows <- html_elements(doc, "div.speciesTitle")

out <- list()

for (row in rows) {
  i_tag <- html_element(row, "a > strong > i")
  if (is.na(i_tag)) next
  species <- clean_unicode(html_text2(i_tag))
  if (species == "") next
  
  span <- html_element(row, "span.specInfo")
  if (is.na(span)) next
  
  # Join all text nodes inside the span (html_text2 flattens with sensible spacing)
  raw <- clean_unicode(html_text2(span))
  locs <- split_locs(raw)
  
  if (length(locs)) {
    out[[length(out) + 1]] <- data.frame(
      species = species,
      location = locs,
      stringsAsFactors = FALSE
    )
  }
}

res <- if (length(out)) do.call(rbind, out) else data.frame(species=character(), location=character())

# Print tab-separated
apply(res, 1, function(x) cat(sprintf("%s\t%s\n", x[["species"]], x[["location"]])))

# optionally, view res (uncomment below)
# res
