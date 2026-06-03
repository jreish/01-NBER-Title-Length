# =============================================================================
# NBER Working Papers Scraper
# =============================================================================
# Scrapes title, date, working paper number, authors, and blurb from:
# https://www.nber.org/papers?page=1&perPage=50&sortBy=public_date
#
# The listing page is JavaScript-rendered, so this script queries the
# underlying JSON API that powers the page directly.
#
# Required packages: httr, jsonlite, dplyr, stringr
# Install if needed:
#   install.packages(c("httr", "jsonlite", "dplyr", "stringr"))
# =============================================================================

library(httr)
library(jsonlite)
library(dplyr)
library(stringr)

# Null-coalescing operator: return lhs if not NULL, else rhs
`%||%` <- function(lhs, rhs) if (!is.null(lhs)) lhs else rhs

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

PAGE        <- 1
PER_PAGE    <- 50
SORT_BY     <- "public_date"   # Options: "public_date", "cycle"
OUTPUT_CSV  <- "nber_working_papers.csv"

# NBER internal JSON API endpoint (powers the working papers listing page)
API_URL <- sprintf(
    "https://www.nber.org/api/v1/working_page_listing/contentType/working_paper/_/_/search?page=%d&perPage=%d&sortBy=%s",
    PAGE, PER_PAGE, SORT_BY
)

# -----------------------------------------------------------------------------
# Fetch data
# -----------------------------------------------------------------------------

message("Fetching NBER working papers from API...")
message("URL: ", API_URL)

response <- GET(
    url     = API_URL,
    add_headers(
        `Accept`          = "application/json",
        `User-Agent`      = "Mozilla/5.0 (compatible; R scraper; research use)",
        `Referer`         = "https://www.nber.org/papers"
    ),
    timeout(30)
)

# Check for HTTP errors
if (http_error(response)) {
    stop("HTTP request failed with status: ", status_code(response))
}

# Parse JSON response
content_text <- content(response, as = "text", encoding = "UTF-8")
data         <- fromJSON(content_text, simplifyVector = FALSE)

message("Successfully fetched ", length(data$results), " papers.")

# -----------------------------------------------------------------------------
# Helper functions
# -----------------------------------------------------------------------------

# Collapse a list of author objects into a single comma-separated string.
# jsonlite may return authors as a data frame (simplified) or a list of lists,
# so we handle both shapes explicitly.
parse_authors <- function(authors_obj) {
    if (is.null(authors_obj) || length(authors_obj) == 0) return(NA_character_)
    
    # --- Case 1: jsonlite simplified to a data frame ---
    if (is.data.frame(authors_obj)) {
        if ("name" %in% names(authors_obj)) {
            return(paste(trimws(na.omit(authors_obj$name)), collapse = ", "))
        }
        if ("user" %in% names(authors_obj) && is.data.frame(authors_obj$user) &&
            "name" %in% names(authors_obj$user)) {
            return(paste(trimws(na.omit(authors_obj$user$name)), collapse = ", "))
        }
        return(NA_character_)
    }
    
    # --- Case 2: list of individual author objects ---
    names_vec <- sapply(authors_obj, function(a) {
        if (is.character(a))        return(trimws(a))          # plain string
        if (is.list(a)) {
            if (!is.null(a[["name"]]))            return(trimws(a[["name"]]))
            if (!is.null(a[["user"]][["name"]])) return(trimws(a[["user"]][["name"]]))
        }
        NA_character_
    })
    
    paste(na.omit(names_vec), collapse = ", ")
}

# Strip HTML tags and normalise whitespace from blurb/abstract text
clean_html <- function(text) {
    if (is.null(text) || is.na(text)) return(NA_character_)
    text <- gsub("<[^>]+>", " ", text)          # remove tags
    text <- str_squish(text)                    # collapse whitespace
    text
}

# -----------------------------------------------------------------------------
# Parse results
# -----------------------------------------------------------------------------

papers_list <- lapply(data$results, function(paper) {
    
    # Working paper number — strip leading "w" if present (e.g. "w33514" -> "33514")
    wp_number_raw <- paper$number %||% NA_character_
    wp_number     <- sub("^w", "", as.character(wp_number_raw))
    
    data.frame(
        wp_number  = wp_number,
        title      = trimws(paper$title      %||% NA_character_),
        date       = trimws(paper$displaydate %||% paper$public_date %||% NA_character_),
        authors    = parse_authors(paper$authors),
        blurb      = clean_html(paper$blurb  %||% paper$abstract %||% NA_character_),
        url        = paste0("https://www.nber.org/papers/w", wp_number),
        stringsAsFactors = FALSE
    )
})

# Bind into a single data frame
papers_df <- bind_rows(papers_list)

# -----------------------------------------------------------------------------
# Preview
# -----------------------------------------------------------------------------

message("\n--- Preview (first 5 papers) ---\n")
for (i in seq_len(min(5, nrow(papers_df)))) {
    cat(sprintf(
        "[%s] %s\n  Authors : %s\n  Date    : %s\n  Blurb   : %s\n\n",
        papers_df$wp_number[i],
        papers_df$title[i],
        papers_df$authors[i],
        papers_df$date[i],
        substr(papers_df$blurb[i], 1, 120)
    ))
}

message("Total papers scraped: ", nrow(papers_df))

# -----------------------------------------------------------------------------
# Save to CSV
# -----------------------------------------------------------------------------

write.csv(papers_df, OUTPUT_CSV, row.names = FALSE, fileEncoding = "UTF-8")
message("Results saved to: ", OUTPUT_CSV)

# -----------------------------------------------------------------------------
# Scrape multiple pages
# -----------------------------------------------------------------------------
# scrape_page() fetches and parses one page of results, returning a data frame.
# lapply() calls it once per page number and collects the results into a list.
# bind_rows() stacks that list of data frames into one big data frame.
#
# Usage: set PAGES_TO_SCRAPE to however many pages you want, then run this
# block. Each page returns up to 50 papers, so 10 pages = up to 500 papers.
# -----------------------------------------------------------------------------

scrape_page <- function(page, per_page = 50, sort_by = "public_date") {
    
    url <- sprintf(
        "https://www.nber.org/api/v1/working_page_listing/contentType/working_paper/_/_/search?page=%d&perPage=%d&sortBy=%s",
        page, per_page, sort_by
    )
    
    message(sprintf("  Fetching page %d ...", page))
    
    resp <- GET(
        url     = url,
        add_headers(
            `Accept`     = "application/json",
            `User-Agent` = "Mozilla/5.0 (compatible; R scraper; research use)",
            `Referer`    = "https://www.nber.org/papers"
        ),
        timeout(30)
    )
    
    if (http_error(resp)) {
        warning(sprintf("Page %d failed with status %d — skipping.", page, status_code(resp)))
        return(NULL)   # NULL rows are silently dropped by bind_rows()
    }
    
    data <- fromJSON(content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
    
    # Stop early if the API returns an empty page (we've gone past the last page)
    if (length(data$results) == 0) {
        message(sprintf("  Page %d is empty — stopping early.", page))
        return(NULL)
    }
    
    rows <- lapply(data$results, function(paper) {
        wp_number <- sub("^w", "", as.character(paper$number %||% NA_character_))
        data.frame(
            page      = page,
            wp_number = wp_number,
            title     = trimws(paper$title      %||% NA_character_),
            date      = trimws(paper$displaydate %||% paper$public_date %||% NA_character_),
            authors   = parse_authors(paper$authors),
            blurb     = clean_html(paper$blurb  %||% paper$abstract %||% NA_character_),
            url       = paste0("https://www.nber.org/papers/w", wp_number),
            stringsAsFactors = FALSE
        )
    })
    
    bind_rows(rows)
}

# --- Run it -----------------------------------------------------------------
# Change PAGES_TO_SCRAPE to however many pages you need.
# Each page returns up to 50 papers, so 3 pages = up to 150 papers.

PAGES_TO_SCRAPE <- 800

pages_collected <- vector("list", PAGES_TO_SCRAPE)

for (p in seq_len(PAGES_TO_SCRAPE)) {
    pages_collected[[p]] <- scrape_page(p)
    Sys.sleep(1)   # 1-second pause between requests — be a polite scraper
}

all_papers <- bind_rows(pages_collected)

glimpse(all_papers)

message(sprintf("\nDone. Scraped %d papers across %d pages.", nrow(all_papers), PAGES_TO_SCRAPE))

write.csv(all_papers, "14 NBER Title/nber_all_papers.csv", row.names = FALSE, fileEncoding = "UTF-8")
message("Saved to nber_all_pages.csv")