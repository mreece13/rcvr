# text of the first node matching `xpath` under `node`, NA when absent
xml_chr <- function(node, xpath) {
  hit <- xml2::xml_find_first(node, xpath)
  if (inherits(hit, "xml_missing")) NA_character_ else xml2::xml_text(hit)
}

# the file's bytes with every default namespace declaration (xmlns="...")
# removed, so the paths below need no prefix. Same tree as
# xml2::xml_ns_strip() after parsing, which walks every node from R and was a
# quarter of a sheet's read time. Prefixed declarations (xmlns:xsi) stay.
# Bytes, not text, so read_xml() still honours the declared encoding.
xml_read_stripped <- function(path) {
  b <- readBin(path, "raw", file.size(path))
  # a UTF-16 file has NUL bytes, which rawToChar() cannot hold: parse and
  # strip the slow way
  if (any(b == as.raw(0))) {
    x <- xml2::read_xml(path)
    xml2::xml_ns_strip(x)
    return(x)
  }
  s <- rawToChar(b)
  if (grepl("xmlns", s, fixed = TRUE, useBytes = TRUE)) {
    b <- charToRaw(gsub("\\s+xmlns\\s*=\\s*(\"[^\"]*\"|'[^']*')", "", s, perl = TRUE, useBytes = TRUE))
  }
  xml2::read_xml(b)
}

# one row per marked option of each contest, in document order.
#
# Every XPath runs once over the whole nodeset instead of once per option or
# contest: per-node calls from
# R were ~95% of read time on large Hart exports (Tarrant TX 2020: 15.8 ms per
# sheet, of which 0.7 ms is parsing).
#
#   - an option is marked when its first <Value> is "1"; a marked option with
#     <WriteInData> is "WRITEIN" whether or not the write-in text was
#     transcribed (Hart exports an empty <Text/> for an unresolved write-in),
#     otherwise its first <Name> (NA if none, which read_xml_cvr() aborts on
#     -- never confused with "no marks")
#   - a contest with <Overvoted> is one "overvote" row, as in read_json_cvr()
#   - a contest with no marked option is one "undervote" row
xml_contest_rows <- function(contests) {
  n_con <- length(contests)
  if (n_con == 0) {
    return(list(contest = character(0), raw_candidate = character(0),
                contest_id = character(0)))
  }
  opt_xpath <- "./Options/Option | ./Options[not(Option)][Value]"
  name <- xml2::xml_text(xml2::xml_find_first(contests, "./Name"))
  id <- xml2::xml_text(xml2::xml_find_first(contests, "./Id"))
  over <- xml2::xml_find_lgl(contests, "boolean(./Overvoted)")
  n_opt <- as.integer(xml2::xml_find_num(contests, paste0("count(", opt_xpath, ")")))

  # each option sits under exactly one contest and both come back in
  # document order, so the flattened options line up with rep(contest, n_opt)
  opts <- xml2::xml_find_all(contests, opt_xpath)
  stopifnot(length(opts) == sum(n_opt))
  con_of <- rep.int(seq_len(n_con), n_opt)
  value <- xml2::xml_text(xml2::xml_find_first(opts, "./Value"))
  marked <- !is.na(value) & value == "1"
  writein <- xml2::xml_find_lgl(opts, "boolean(./WriteInData)")
  cand <- ifelse(writein, "WRITEIN", xml2::xml_text(xml2::xml_find_first(opts, "./Name")))

  m_con <- con_of[marked]
  m_cand <- cand[marked]
  keep <- !over[m_con]
  under <- !over & !(seq_len(n_con) %in% m_con)
  idx <- c(m_con[keep], which(over), which(under))
  rc <- c(m_cand[keep], rep("overvote", sum(over)), rep("undervote", sum(under)))
  o <- order(idx, method = "radix")
  idx <- idx[o]
  list(contest = name[idx], raw_candidate = as.character(rc[o]), contest_id = id[idx])
}

# parse one ballot XML file into long rows
#
# Two layouts occur. The older one has one sibling <Contests> element per
# contest directly under the root, each holding its <Name> and one sibling
# <Options> element per option:
#
#   <Cvr><Contests><Name/><Options><Name/><Value/></Options>...</Contests>...
#
# Hart's CVRDesign.xsd export (Tarrant TX, Nevada County CA, San Joaquin CA,
# Hawaii) wraps them one level deeper:
#
#   <Cvr><Contests><Contest><Name/><Options><Option><Name/><Value/></Option>
#     </Options><Undervotes/><Overvoted/></Contest>...</Contests>...
#
# Both are read with the same XPath union. The default namespace is
# stripped first so the paths need no prefix.
xml_ballot <- function(path, i) {
  x <- xml_read_stripped(path)

  # PrecinctSplit is optional; a ballot without one gets an NA precinct,
  # matching the pairs contract, rather than crashing the whole directory
  precinct <- xml_chr(x, "/*/PrecinctSplit/Name")

  contests <- xml2::xml_find_all(x, "/*/Contests/Contest | /*/Contests[Name]")
  rows <- xml_contest_rows(contests)
  contest <- rows$contest
  raw_candidate <- rows$raw_candidate
  contest_id <- rows$contest_id

  # new_tibble() skips tibble()'s per-call checks, ~17% of a sheet's time
  n <- length(contest)
  out <- tibble::new_tibble(list(
    cvr_id = rep(as.integer(i), n),
    precinct = rep(precinct, n),
    contest = stringr::str_replace_all(contest, stringr::fixed("\n"), " "),
    raw_candidate = stringr::str_replace_all(raw_candidate, stringr::fixed("\n"), " "),
    raw_party = rep(NA_character_, n),
    rank = rep(NA_integer_, n),
    contest_id = contest_id
  ), nrow = n)
  # where the sheet sits in the scan, for hart_ballot_ids()
  attr(out, "rcvr_sheet") <- c(
    batch = xml_chr(x, "/*/BatchNumber"),
    seq = xml_chr(x, "/*/BatchSequence"),
    sheet = xml_chr(x, "/*/SheetNumber")
  )
  out
}

#' Link the sheets of a multi-sheet Hart ballot by scan order
#'
#' Hart writes one file per sheet, with no key shared by the sheets of one
#' ballot, but each file records its `BatchNumber`, `BatchSequence` (position
#' in the batch) and `SheetNumber`. The sheets of a ballot are scanned
#' together, so sheet 2 sits at the sequence right after sheet 1 of the same
#' batch (Nevada CA 2020: 60,338 of 60,363 sheet 2s; Humboldt CA: 64,226 of
#' 64,438). A sheet joins the ballot of the sheet before it when it is in the
#' same batch, at the next sequence and has the next sheet number; any other
#' sheet starts a new ballot. A single-sheet export is unchanged. A sheet
#' that lacks any of the three fields is left as its own ballot.
#'
#' @param sheets A data frame with one row per sheet: `i` (the sheet's
#'   cvr_id), and character `batch`, `seq`, `sheet`.
#'
#' @return An integer ballot id per row of `sheets`, in the input order.
#' @noRd
hart_ballot_ids <- function(sheets) {
  num <- function(x) suppressWarnings(as.integer(x))
  out <- sheets$i
  b <- num(sheets$batch); s <- num(sheets$seq); k <- num(sheets$sheet)
  # a sheet without all three fields stays its own ballot
  ok <- !is.na(b) & !is.na(s) & !is.na(k)
  if (sum(ok) < 2) return(out)
  idx <- which(ok)
  o <- idx[order(b[idx], s[idx])]
  b <- b[o]; s <- s[o]; k <- k[o]
  n <- length(o)
  joins <- c(FALSE, b[-1] == b[-n] & s[-1] == s[-n] + 1L & k[-1] == k[-n] + 1L & k[-1] > 1L)
  ballot <- cumsum(!joins)
  # a ballot keeps the cvr_id of its first sheet
  out[o] <- sheets$i[o][!joins][ballot]
  out
}

#' Read a directory of per-ballot XML CVRs
#'
#' One file per ballot sheet; the ballot's identity is the position in the
#' sorted file listing of its first sheet. Hart exports write one file per
#' *sheet* and carry no key linking the sheets of one voter's ballot; they
#' are linked by scan order (see `hart_ballot_ids()`), so a multi-sheet
#' ballot has one `cvr_id`.
#'
#' @param path Path to the directory of `.xml` files.
#'
#' Progress is signalled through \pkg{progressr} about every 1% of files,
#' and nothing is shown unless a handler is enabled. Interactively, wrap the
#' call in `progressr::with_progress()`. progressr is off in non-interactive
#' sessions, so in an `Rscript` (output to a log) run
#' `options(progressr.enable = TRUE)`, `progressr::handlers(global = TRUE)` and
#' `progressr::handlers("cli")` first. The cli handler writes a line with
#' percent, sheet count and ETA every few seconds at most.
#'
#' @return A pairs frame. `raw_party` and `rank` are always `NA` — this
#'   vendor's format carries neither.
#' @export
read_xml_cvr <- function(path) {
  path <- fs::path_real(path)

  files <- list.files(
    path = path,
    pattern = "\\.xml$",
    recursive = TRUE,
    full.names = TRUE
  ) |> sort()

  if (length(files) == 0) {
    cli::cli_abort(
      "No XML files found in {.file {path}}",
      class = "rcvr_no_files"
    )
  }

  # Large Hart exports run for hours (Tarrant TX 2024: 838K sheets, 4.4 h).
  # Report progress about every 1% of sheets through progressr, which shows
  # nothing unless the caller enables a handler (see the docs above).
  n <- length(files)
  step <- max(1L, n %/% 100L)
  p <- progressr::progressor(steps = ceiling(n / step))
  ballots <- purrr::imap(files, function(f, i) {
    out <- xml_ballot(f, i)
    if (i %% step == 0L || i == n) {
      p(message = sprintf("XML sheet %s of %s",
                          format(i, big.mark = ","), format(n, big.mark = ",")))
    }
    out
  })
  sheet_pos <- lapply(ballots, function(b) {
    a <- attr(b, "rcvr_sheet")
    if (is.null(a)) c(batch = NA_character_, seq = NA_character_, sheet = NA_character_) else a
  })
  sheets <- tibble::tibble(
    i = seq_along(ballots),
    batch = vapply(sheet_pos, `[[`, character(1), "batch"),
    seq = vapply(sheet_pos, `[[`, character(1), "seq"),
    sheet = vapply(sheet_pos, `[[`, character(1), "sheet")
  )
  raw <- purrr::list_rbind(ballots)
  # the sheets of a multi-sheet ballot share one cvr_id (see hart_ballot_ids())
  ballot_of <- hart_ballot_ids(sheets)
  raw$cvr_id <- ballot_of[raw$cvr_id]

  # Hart names contests without their jurisdiction ("Mayor", "Trustee,
  # Place 1"), so different cities' contests share a <Name> and differ only
  # in <Id>. A name carried by more than one Id gets the Id's first 8
  # characters appended, "Mayor [46075cc4]"; unique names are unchanged.
  shared <- raw |>
    dplyr::filter(!is.na(.data$contest_id)) |>
    dplyr::distinct(.data$contest, .data$contest_id) |>
    dplyr::count(.data$contest) |>
    dplyr::filter(.data$n > 1)
  raw <- raw |>
    dplyr::mutate(contest = dplyr::if_else(
      .data$contest %in% shared$contest & !is.na(.data$contest_id),
      paste0(.data$contest, " [", substr(.data$contest_id, 1, 8), "]"),
      .data$contest
    )) |>
    dplyr::select(-"contest_id")

  # a marked option with neither a Name nor write-in markup is not the same
  # thing as an undervote -- a vote was cast, we just can't identify it -- so
  # it must abort rather than disappear
  unnamed <- dplyr::filter(raw, is.na(raw_candidate))
  if (nrow(unnamed) > 0) {
    cli::cli_abort(
      "{nrow(unnamed)} marked option{?s} in {.file {path}} {?has/have} no {.field Name} and no write-in text.",
      class = "rcvr_unnamed_option"
    )
  }

  assert_pairs(raw)
}
