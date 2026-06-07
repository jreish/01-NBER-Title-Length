# =============================================================================
# arXiv Scraper — All Disciplines
# =============================================================================
# Scrapes title, date, paper ID, authors, abstract, discipline, and
# sub-discipline from arXiv across every known category.
#
# The arXiv API does not support wildcard category queries, so we iterate
# through each leaf-level category individually and deduplicate at the end.
# Discipline and sub-discipline are derived from the paper's own
# primary_category tag (e.g. "cs.AI" → discipline="cs", sub_discipline="AI").
# Leaf categories (e.g. "gr-qc") have no sub_discipline.
#
# API docs: https://info.arxiv.org/help/api/user-manual.html
#
# Required packages: httr, xml2, dplyr, stringr
# Install if needed:
#   install.packages(c("httr", "xml2", "dplyr", "stringr"))
# =============================================================================

library(httr)
library(xml2)
library(dplyr)
library(stringr)

`%||%` <- function(lhs, rhs) if (!is.null(lhs) && length(lhs) > 0) lhs else rhs

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

# Papers to collect per category before moving on.
# Set to Inf to scrape every paper in each category (slow — millions of papers).
PAPERS_PER_CATEGORY <- 500

PER_PAGE       <- 100          # requests per API call; max 2000
SLEEP_SECONDS  <- 3            # pause between requests — be a polite scraper
SORT_BY        <- "submittedDate"
SORT_ORDER     <- "descending"
OUTPUT_CSV     <- "~/Desktop/projects/01_NBER_Title_Length/data/raw/arxiv_all_disciplines.csv"

API_BASE <- "http://export.arxiv.org/api/query"
NS       <- c(
    atom  = "http://www.w3.org/2005/Atom",
    arxiv = "http://arxiv.org/schemas/atom"
)

# -----------------------------------------------------------------------------
# All arXiv leaf-level categories
# Papers cross-listed in multiple categories will be deduplicated at the end
# using their primary_category, so each paper appears once.
# -----------------------------------------------------------------------------

CATEGORIES <- c(
    # Computer Science
    "cs.AI", "cs.AR", "cs.CC", "cs.CE", "cs.CG", "cs.CL", "cs.CR", "cs.CV",
    "cs.CY", "cs.DB", "cs.DC", "cs.DL", "cs.DM", "cs.DS", "cs.ET", "cs.FL",
    "cs.GL", "cs.GR", "cs.GT", "cs.HC", "cs.IR", "cs.IT", "cs.LG", "cs.LO",
    "cs.MA", "cs.MM", "cs.MS", "cs.NA", "cs.NE", "cs.NI", "cs.OH", "cs.OS",
    "cs.PF", "cs.PL", "cs.RO", "cs.SC", "cs.SD", "cs.SE", "cs.SI", "cs.SY",
    # Economics
    "econ.EM", "econ.GN", "econ.TH",
    # Electrical Engineering and Systems Science
    "eess.AS", "eess.IV", "eess.SP", "eess.SY",
    # Mathematics
    "math.AC", "math.AG", "math.AP", "math.AT", "math.CA", "math.CO",
    "math.CT", "math.CV", "math.DG", "math.DS", "math.FA", "math.GM",
    "math.GN", "math.GR", "math.GT", "math.HO", "math.IT", "math.KT",
    "math.LO", "math.MG", "math.MP", "math.NA", "math.NT", "math.OA",
    "math.OC", "math.PR", "math.QA", "math.RA", "math.RT", "math.SG",
    "math.SP", "math.ST",
    # Astrophysics
    "astro-ph.CO", "astro-ph.EP", "astro-ph.GA",
    "astro-ph.HE", "astro-ph.IM", "astro-ph.SR",
    # Condensed Matter Physics
    "cond-mat.dis-nn", "cond-mat.mes-hall", "cond-mat.mtrl-sci",
    "cond-mat.other",  "cond-mat.quant-gas", "cond-mat.soft",
    "cond-mat.stat-mech", "cond-mat.str-el",  "cond-mat.supr-con",
    # General Relativity & Quantum Cosmology (leaf — no sub-discipline)
    "gr-qc",
    # High Energy Physics (leaves)
    "hep-ex", "hep-lat", "hep-ph", "hep-th",
    # Mathematical Physics (leaf)
    "math-ph",
    # Nonlinear Sciences
    "nlin.AO", "nlin.CD", "nlin.CG", "nlin.PS", "nlin.SI",
    # Nuclear Physics (leaves)
    "nucl-ex", "nucl-th",
    # Physics
    "physics.acc-ph", "physics.ao-ph",   "physics.app-ph",  "physics.atm-clus",
    "physics.atom-ph", "physics.bio-ph",  "physics.chem-ph", "physics.class-ph",
    "physics.comp-ph", "physics.data-an", "physics.ed-ph",   "physics.flu-dyn",
    "physics.gen-ph",  "physics.geo-ph",  "physics.hist-ph", "physics.ins-det",
    "physics.med-ph",  "physics.optics",  "physics.plasm-ph","physics.pop-ph",
    "physics.soc-ph",  "physics.space-ph",
    # Quantitative Biology
    "q-bio.BM", "q-bio.CB", "q-bio.GN", "q-bio.MN", "q-bio.NC",
    "q-bio.OT", "q-bio.PE", "q-bio.QM", "q-bio.SC", "q-bio.TO",
    # Quantitative Finance
    "q-fin.CP", "q-fin.EC", "q-fin.GN", "q-fin.MF", "q-fin.PM",
    "q-fin.PR", "q-fin.RM", "q-fin.ST", "q-fin.TR",
    # Quantum Physics (leaf)
    "quant-ph",
    # Statistics
    "stat.AP", "stat.CO", "stat.ME", "stat.ML", "stat.OT", "stat.TH"
)

# -----------------------------------------------------------------------------
# Helper functions
# -----------------------------------------------------------------------------

# Split a category tag into discipline and sub_discipline.
# "cs.AI"           → discipline = "cs",       sub_discipline = "AI"
# "cond-mat.str-el" → discipline = "cond-mat", sub_discipline = "str-el"
# "gr-qc"           → discipline = "gr-qc",    sub_discipline = NA
parse_category <- function(cat) {
    if (is.null(cat) || is.na(cat) || nchar(cat) == 0) {
        return(list(discipline = NA_character_, sub_discipline = NA_character_))
    }
    dot <- regexpr("\\.", cat)
    if (dot == -1) {
        list(discipline = cat, sub_discipline = NA_character_)
    } else {
        list(
            discipline     = substr(cat, 1, dot - 1),
            sub_discipline = substr(cat, dot + 1, nchar(cat))
        )
    }
}

# Parse one <entry> XML node into a one-row data frame
parse_entry <- function(entry) {

    get_text <- function(xpath) {
        node <- xml_find_first(entry, xpath, NS)
        if (is.na(node)) return(NA_character_)
        trimws(xml_text(node))
    }

    # Bare paper ID (strip URL prefix and version suffix)
    raw_id   <- get_text("atom:id")
    paper_id <- sub(".*abs/", "", raw_id)
    paper_id <- sub("v\\d+$", "", paper_id)

    title    <- str_squish(get_text("atom:title"))
    date     <- substr(get_text("atom:published"), 1, 10)
    abstract <- str_squish(get_text("atom:summary"))

    # Authors
    author_nodes <- xml_find_all(entry, "atom:author/atom:name", NS)
    authors      <- paste(trimws(xml_text(author_nodes)), collapse = ", ")
    if (nchar(authors) == 0) authors <- NA_character_

    # Primary category (e.g. "cs.AI")
    prim_node <- xml_find_first(entry, "arxiv:primary_category", NS)
    prim_cat  <- if (!is.na(prim_node)) xml_attr(prim_node, "term") else NA_character_

    parsed <- parse_category(prim_cat)

    data.frame(
        paper_id       = paper_id,
        title          = title,
        date           = date,
        authors        = authors,
        abstract       = abstract,
        url            = paste0("https://arxiv.org/abs/", paper_id),
        category       = prim_cat %||% NA_character_,
        discipline     = parsed$discipline,
        sub_discipline = parsed$sub_discipline,
        stringsAsFactors = FALSE
    )
}

# Fetch and parse one page for a given category and start offset.
# Returns a data frame, or NULL on failure/empty page.
scrape_page <- function(cat, start) {

    url <- sprintf(
        "%s?search_query=cat:%s&start=%d&max_results=%d&sortBy=%s&sortOrder=%s",
        API_BASE, utils::URLencode(cat, reserved = TRUE),
        start, PER_PAGE, SORT_BY, SORT_ORDER
    )

    resp <- tryCatch(
        GET(
            url     = url,
            add_headers(`User-Agent` = "Mozilla/5.0 (compatible; R scraper; research use)"),
            timeout(60)
        ),
        error = function(e) {
            warning(sprintf("[%s] page start=%d connection error — skipping. (%s)", cat, start, conditionMessage(e)))
            NULL
        }
    )

    if (is.null(resp)) return(NULL)

    if (http_error(resp)) {
        warning(sprintf("[%s] page start=%d failed (HTTP %d) — skipping.", cat, start, status_code(resp)))
        return(NULL)
    }

    doc     <- read_xml(content(resp, as = "text", encoding = "UTF-8"))
    entries <- xml_find_all(doc, "//atom:entry", NS)

    if (length(entries) == 0) return(NULL)

    bind_rows(lapply(entries, parse_entry))
}

# Scrape up to PAPERS_PER_CATEGORY papers from one category.
scrape_category <- function(cat) {

    max_papers <- if (is.infinite(PAPERS_PER_CATEGORY)) 1e9 else PAPERS_PER_CATEGORY
    pages      <- list()
    collected  <- 0L
    start      <- 0L

    repeat {
        remaining  <- max_papers - collected
        fetch_n    <- min(PER_PAGE, remaining)

        message(sprintf("  [%s] fetching records %d-%d ...", cat, start + 1, start + fetch_n))

        page <- scrape_page(cat, start)

        if (is.null(page) || nrow(page) == 0) break

        pages     <- c(pages, list(page))
        collected <- collected + nrow(page)
        start     <- start + nrow(page)

        if (collected >= max_papers || nrow(page) < PER_PAGE) break

        Sys.sleep(SLEEP_SECONDS)
    }

    if (length(pages) == 0) return(NULL)
    bind_rows(pages)
}

# -----------------------------------------------------------------------------
# Main loop
# -----------------------------------------------------------------------------

message(sprintf("Scraping %d arXiv categories (%d papers per category max)...\n",
                length(CATEGORIES), PAPERS_PER_CATEGORY))

all_results <- vector("list", length(CATEGORIES))

for (i in seq_along(CATEGORIES)) {
    cat_name <- CATEGORIES[i]
    message(sprintf("[%d/%d] Category: %s", i, length(CATEGORIES), cat_name))

    all_results[[i]] <- scrape_category(cat_name)

    Sys.sleep(SLEEP_SECONDS)
}

# Combine and deduplicate: keep each paper once, using whichever row has the
# non-NA primary_category (cross-listed papers appear under multiple queries)
all_papers <- bind_rows(all_results) %>%
    filter(!is.na(paper_id), !is.na(title)) %>%
    group_by(paper_id) %>%
    slice(which.min(is.na(category))) %>%   # prefer rows with a category tag
    ungroup()

message(sprintf("\nDone. %d unique papers scraped across %d categories.",
                nrow(all_papers), length(CATEGORIES)))

# -----------------------------------------------------------------------------
# Preview
# -----------------------------------------------------------------------------

message("\n--- Preview (first 5 papers) ---\n")
for (i in seq_len(min(5, nrow(all_papers)))) {
    cat(sprintf(
        "[%s] %s\n  Discipline : %s / %s\n  Authors    : %s\n  Date       : %s\n\n",
        all_papers$paper_id[i],
        all_papers$title[i],
        all_papers$discipline[i],
        all_papers$sub_discipline[i] %||% "—",
        all_papers$authors[i],
        all_papers$date[i]
    ))
}

# -----------------------------------------------------------------------------
# Save
# -----------------------------------------------------------------------------

write.csv(all_papers, OUTPUT_CSV, row.names = FALSE, fileEncoding = "UTF-8")
message("Saved to: ", OUTPUT_CSV)
