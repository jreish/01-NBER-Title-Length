# =============================================================================
# Parse arXiv bulk metadata dump → CSV
# =============================================================================
# Input:  data/raw/arxiv-metadata-oai-snapshot.json  (newline-delimited JSON)
# Output: data/raw/arxiv_all_papers.csv
#
# Schema matches scraping_arxiv.R:
#   paper_id, title, date, authors, abstract, url, category,
#   discipline, sub_discipline
#
# Required packages: jsonlite, stringr, readr
# =============================================================================

library(jsonlite)
library(stringr)
library(readr)

`%||%` <- function(lhs, rhs) if (!is.null(lhs) && length(lhs) > 0) lhs else rhs

INPUT  <- "~/Desktop/projects/01_NBER_Title_Length/data/raw/arxiv-metadata-oai-snapshot.json"
OUTPUT <- "~/Desktop/projects/01_NBER_Title_Length/data/raw/arxiv_all_papers.csv"

# Split primary category "cs.AI" → discipline="cs", sub_discipline="AI"
parse_category <- function(cat) {
    if (is.null(cat) || is.na(cat) || nchar(cat) == 0)
        return(list(discipline = NA_character_, sub_discipline = NA_character_))
    dot <- regexpr("\\.", cat)
    if (dot == -1)
        list(discipline = cat, sub_discipline = NA_character_)
    else
        list(discipline     = substr(cat, 1, dot - 1),
             sub_discipline = substr(cat, dot + 1, nchar(cat)))
}

# Parse submission date from versions list: "Mon, 1 Apr 2019 ..." → "2019-04-01"
parse_date <- function(versions) {
    if (is.null(versions) || length(versions) == 0) return(NA_character_)
    created <- tryCatch(versions[[1]]$created, error = function(e) NULL)
    if (is.null(created)) return(NA_character_)
    m <- regmatches(created, regexpr("\\d{1,2} \\w{3} \\d{4}", created))
    if (length(m) == 0) return(NA_character_)
    tryCatch(
        format(as.Date(m, format = "%d %b %Y"), "%Y-%m-%d"),
        error = function(e) NA_character_
    )
}

# Collapse authors_parsed list → "First Last, First Last, ..."
parse_authors <- function(ap) {
    if (is.null(ap) || length(ap) == 0) return(NA_character_)
    names <- vapply(ap, function(a) {
        parts <- trimws(unlist(a, use.names = FALSE))
        parts <- parts[nchar(parts) > 0]
        if (length(parts) >= 2) paste(parts[2], parts[1])
        else if (length(parts) == 1) parts[1]
        else ""
    }, character(1))
    paste(names[nchar(names) > 0], collapse = ", ")
}

# -----------------------------------------------------------------------------
# Stream through the file line by line and write CSV incrementally
# -----------------------------------------------------------------------------

con     <- file(path.expand(INPUT), open = "r")
out_con <- file(path.expand(OUTPUT), open = "w")

header <- paste(
    c("paper_id","title","date","authors","abstract",
      "url","category","discipline","sub_discipline"),
    collapse = ","
)
writeLines(header, out_con)

total     <- 0L
BATCH     <- 100000L

message("Parsing ", basename(INPUT), " ...")

repeat {
    line <- readLines(con, n = 1L, warn = FALSE)
    if (length(line) == 0) break
    line <- trimws(line)
    if (nchar(line) == 0) next

    p <- tryCatch(fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(p)) next

    cats    <- str_split(p$categories %||% "", "\\s+")[[1]]
    primary <- if (length(cats) > 0 && nchar(cats[1]) > 0) cats[1] else NA_character_
    parsed  <- parse_category(primary)

    row <- data.frame(
        paper_id       = p$id %||% NA_character_,
        title          = str_squish(p$title %||% ""),
        date           = parse_date(p$versions),
        authors        = parse_authors(p$authors_parsed),
        abstract       = str_squish(p$abstract %||% ""),
        url            = paste0("https://arxiv.org/abs/", p$id %||% ""),
        category       = primary,
        discipline     = parsed$discipline,
        sub_discipline = parsed$sub_discipline,
        stringsAsFactors = FALSE
    )

    write.table(row, out_con, sep = ",", col.names = FALSE,
                row.names = FALSE, quote = TRUE, fileEncoding = "UTF-8")

    total <- total + 1L
    if (total %% BATCH == 0L)
        message("  ", formatC(total, format = "d", big.mark = ","), " papers processed...")
}

close(con)
close(out_con)

message("\nDone. ", formatC(total, format = "d", big.mark = ","),
        " papers written to ", basename(OUTPUT))
