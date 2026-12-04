# Copyright (c) 2023 Merck & Co., Inc., Rahway, NJ, USA and its affiliates.
# All rights reserved.
#
# This file is part of the forestly program.
#
# forestly is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

#' Display interactive forest plot
#'
#' @param outdata An `outdata` object created by [format_ae_forestly()].
#' @param display_soc_toggle Whether to include the SOC column in the table. If
#'   `TRUE`, it is offered in the "Show/Hide columns" menu (hidden by default); if
#'   `FALSE`, it is left out of the table entirely. Including it makes the saved
#'   HTML file slightly larger, which only matters for very large data sets.
#' @param display_diff_toggle Deprecated and ignored. The numeric risk-difference
#'   columns are always in the table and, unless `"diff"` is in the `display`
#'   argument of [format_ae_forestly()], offered in the "Show/Hide columns" menu
#'   (hidden by default).
#' @param filter The variable the incidence slider (the "Incidence (%) in One or
#'   More Treatment Groups" chip in the control bar) filters on: `"prop"` for
#'   incidence (%) or `"n"` for the number of AEs. Use `NULL` to hide the slider.
#' @param filter_label A character value of the label for the slider chip.
#' @param filter_range A numeric vector of length 2 for the range of the slider.
#' @param ae_label A character value of the label for criteria.
#'   If NULL (default), the range is automatically calculated from the data.
#'   If only one value is provided, it will be used as the maximum and minimum will be 0.
#' @param max_page A numeric value of max page number shown in the table.
#' @param download_button A logical value to display download button.
#' @param width Table container width, a number (interpreted as pixels) or any
#'   CSS width value. If `NULL` (default), the container fills its parent; a
#'   value fixes the container width. A wider table scrolls inside rather than
#'   widening the page, and the container can be resized by dragging its corner.
#'
#' @section Sorting:
#' Rows initially sort by descending, unrounded risk difference for the first
#' treatment comparison, even when its numeric column is hidden. Sorting is
#' performed by `lt` in the browser: ties retain their input order, and missing
#' estimates appear last. Without a risk-difference comparison, the input order
#' is retained. Click column headers to change the sort order.
#'
#' @section Searching and filtering:
#' The interactive table has a search box for each column (and, in the
#' expandable detail listing, a table-wide search box). In addition to a
#' plain substring match, the search terms understand two extra styles.
#'
#' **Negation with `!`.** Prefix a term with an exclamation mark to *exclude*
#' matching rows instead of keeping them:
#'
#' \itemize{
#'   \item `Rash` --- keep rows whose value contains "Rash".
#'   \item `!Rash` --- keep rows whose value does *not* contain "Rash".
#' }
#'
#' **Expressions.** If the term mentions the letter `x` (which stands for the
#' value of the cell being searched), it is evaluated as a small expression and
#' the row is kept when the expression is true. `x` behaves like the value in
#' that column, so numeric columns can be compared with numbers and text
#' columns with quoted text. Common patterns:
#'
#' \tabular{ll}{
#'   \strong{Type this in the search box} \tab \strong{Keeps rows where} \cr
#'   `x > 5`                       \tab the value is greater than 5 \cr
#'   `x >= 5`                      \tab the value is 5 or more \cr
#'   `x < 65`                      \tab the value is less than 65 \cr
#'   `x >= 18 && x <= 65`          \tab the value is between 18 and 65 (inclusive) \cr
#'   `x == 0`                      \tab the value equals 0 \cr
#'   `x === "Rash"`                \tab the value is exactly "Rash" \cr
#'   `x !== "Rash"`                \tab the value is anything except exactly "Rash" \cr
#'   `x.includes("itch")`          \tab the text contains "itch" \cr
#'   `!x.includes("itch")`         \tab the text does not contain "itch" \cr
#'   `x.startsWith("Application")` \tab the text starts with "Application" \cr
#'   `x.endsWith("itis")`          \tab the text ends with "itis" \cr
#'   `x === "M" || x === "F"`      \tab the value is either "M" or "F" \cr
#' }
#'
#' Notes for the expression style:
#' \itemize{
#'   \item Wrap text values in quotes (`"Rash"`); numbers need no quotes (`5`).
#'   \item Use `&&` for "and", `||` for "or", and `!` in front of a condition
#'     for "not".
#'   \item Comparisons use doubled symbols: `===` (equal), `!==` (not equal),
#'     together with `>`, `>=`, `<`, `<=`.
#'   \item Matching is case-sensitive in the expression style, so `x === "m"`
#'     will not match "M". Use the plain substring style (which ignores case)
#'     when case does not matter.
#'   \item A term that mentions `x` but is not a valid expression is treated as
#'     an ordinary substring search, so everyday searches keep working.
#' }
#'
#' @return An AE forest plot saved as a `shiny.tag.list` object.
#'
#' @export
#'
#' @examples
#' adsl <- forestly_adsl
#' adae <- forestly_adae
#' adsl$TRTA <- factor(
#'   adsl$TRT01A,
#'   levels = c("Xanomeline Low Dose", "Placebo"),
#'   labels = c("Low Dose", "Placebo")
#' )
#' adae$TRTA <- factor(
#'   adae$TRTA,
#'   levels = c("Xanomeline Low Dose", "Placebo"),
#'   labels = c("Low Dose", "Placebo")
#' )
#'
#' analysis_plan <- metalite::plan(
#'   analysis = "ae_forestly",
#'   population = "apat",
#'   observation = "wk12",
#'   parameter = "any"
#' )
#' meta <- metalite::meta_adam(population = adsl, observation = adae) |>
#'   metalite::define_plan(plan = analysis_plan) |>
#'   metalite::define_population(
#'     name = "apat",
#'     var = c("USUBJID", "SAFFL", "TRTA", "SITEID", "SEX", "RACE", "AGE"),
#'     group = "TRTA",
#'     subset = SAFFL == "Y",
#'     label = "All Participants as Treated"
#'   ) |>
#'   metalite::define_observation(
#'     name = "wk12",
#'     var = c(
#'       "USUBJID", "SAFFL", "TRTA", "SITEID", "SEX", "RACE", "AGE",
#'       "ASTDY", "AEDECOD", "AEBODSYS", "AESER", "AEREL", "AEACN",
#'       "AEOUT", "ADURN", "ADURU"
#'     ),
#'     group = "TRTA",
#'     subset = SAFFL == "Y",
#'     label = "Weeks 0 to 12"
#'   ) |>
#'   metalite::define_parameter(
#'     name = "any",
#'     term1 = "",
#'     term2 = "",
#'     var = "AEDECOD",
#'     soc = "AEBODSYS",
#'     label = "All AEs"
#'   ) |>
#'   metalite::define_analysis(
#'     name = "ae_forestly",
#'     label = "Interactive forest plot"
#'   ) |>
#'   metalite::meta_build()
#'
#' if (interactive()) {
#'   meta |>
#'     prepare_ae_forestly(parameter = "any") |>
#'     format_ae_forestly() |>
#'     ae_forestly()
#' }
ae_forestly <- function(outdata,
                        display_soc_toggle = TRUE,
                        display_diff_toggle = NULL,
                        filter = c("prop", "n"),
                        filter_label = NULL,
                        filter_range = NULL,
                        ae_label = NULL,
                        max_page = NULL,
                        download_button = FALSE,
                        width = NULL) {
  if (!is.null(display_diff_toggle)) warning(
    "`display_diff_toggle` is deprecated and will be removed in future; ",
    "the risk-difference columns are always offered in the Show/Hide columns menu."
  )

  # Set filter parameter
  if (!is.null(filter)) {
    display_filter = TRUE
    filter <- match.arg(filter, c("prop", "n"))
  } else {
    display_filter = FALSE
  }

  # Handle filter_range parameter. The slider's bounds and step are left to lt,
  # which derives nice, data-bracketing values from the bound column itself (see
  # the `filter` argument below). A user-supplied filter_range overrides min/max.
  if (display_filter && !is.null(filter_range)) {
    if (length(filter_range) == 1) {
      # a single value is the max, with min = 0
      filter_range <- c(0, filter_range[1])
    } else if (length(filter_range) != 2) {
      stop("filter_range must be NULL, a single numeric value, or a numeric vector of length 2")
    }
  }

  if (is.null(filter_label)) {
    filter_label <- ifelse(filter == "prop",
                           "Incidence (%) in One or More Treatment Groups",
                           "Number of AE in One or More Treatment Groups"
    )
  }

  # `max_page` controls the maximum page number displayed in the interactive forest table.
  # By default (`NULL`), it will display the counts that round up to the nearest hundred.
  if (is.null(max_page)) {
    max_page <- if (max(attr(outdata$tbl$name, "n")) <= 100) c(10, 25, 50, 100) else c(10, 25, 50, 100, ceiling(max(attr(outdata$tbl$name, "n")) / 100) * 100)
  } else {
    max_page <- if (max_page <= 100) c(10, 25, 50, 100) else c(10, 25, 50, 100, max_page)
  }

  parameters <- unlist(strsplit(outdata$parameter, ";"))
  par_label <- vapply(parameters,
                      function(x) metalite::collect_adam_mapping(outdata$meta, x)$label,
                      FUN.VALUE = character(1)
  )

  for (par in parameters[(!(parameters %in% unique(outdata$parameter_order)))]) {
    outdata$tbl <-
      rbind(outdata$tbl, NA)
    outdata$tbl$name <- ifelse(is.na(outdata$tbl$name), "No data to display", outdata$tbl$name)
    outdata$tbl$parameter <-
      factor(
        ifelse(is.na(outdata$tbl$parameter), par, as.character(outdata$tbl$parameter)),
        levels(outdata$parameter_order)
      )
  }

  outdata$tbl$parameter <- factor(
    outdata$tbl$parameter,
    levels = parameters,
    labels = par_label
  )

  outdata$ae_listing$param <- factor(
    outdata$ae_listing$param,
    levels = parameters,
    labels = par_label
  )

  if (is.null(ae_label)) {
    ae_label <- "AE Criteria"
  }

  # Shrink every embedded JSON payload (the listing store below and the main
  # table serialized by lt's `format()`): all go through xfun::tojson(), which
  # reads these options -- dictionary-encode repetitive columns, drop whitespace,
  # and pack long integer columns as base64. `mode = "js"` emits a self-contained
  # expression (lt evaluates the spec, so it decodes with no extra code); the
  # listing store below opts back out, packing its own and parsing with JSON.parse.
  # `pack` is the length threshold (Inf, the default, disables packing).
  # Scoped so the user's session options are left untouched.
  old_opt <- options(
    xfun.tojson.dict = 0.5, xfun.tojson.pretty = FALSE,
    xfun.tojson.pack = 100, xfun.tojson.mode = "js"
  )
  on.exit(options(old_opt), add = TRUE)

  # ---- Drill-down detail (native lt row detail) ----
  # The listing is embedded once and shared by every row; lt's detail callback
  # assembles a row's listing on expand by looking it up in a client-side map
  # (see below), so records need no particular order and carry no per-row index
  # (see #147/#158). The listing is therefore used as-is -- no sort.
  ae_listing <- outdata$ae_listing
  ae_listing_param <- ae_listing$param
  listing_label <- get_label(ae_listing)

  detail_cols <- names(ae_listing)[!(names(ae_listing) %in% c("param", "SOC_Name"))]
  detail_labels <- unname(listing_label[match(detail_cols, names(listing_label))])
  detail_labels <- ifelse(is.na(detail_labels), detail_cols, detail_labels)
  # Numeric columns ship rounded (see `detail_records`), so lt needs no lt_format().
  detail_decimals <- 1L

  # Spec skeleton, built once from a zero-row slice: columns, labels and
  # interactive options shared by every row. Only `spec$data` differs per row.
  skeleton_df <- ae_listing[0, detail_cols, drop = FALSE]
  row.names(skeleton_df) <- NULL
  skeleton <- lt::lt(skeleton_df, auto_format = FALSE, auto_label = FALSE)
  skeleton <- lt::lt_label(skeleton, list(detail_cols, detail_labels))
  detail_tpl <- lt::lt_spec(lt::lt_interactive(
    skeleton, sort = TRUE, search = FALSE, filter = TRUE, resize = TRUE
  ))

  # The stacked per-parameter listings overlap heavily: an AE meeting several
  # criteria (e.g. "any", "serious", "drug-related") is one physical record the
  # listing repeats once per matching parameter (~3x its distinct rows). So store
  # each distinct record once (`records`) and, per record, a bitmask of the
  # parameters it belongs to (`pmask`, see below); the client keys each by its
  # event (the AE term) to resolve the expanded term row. Columns repeat values,
  # so they are dictionary-encoded (uniques once + a code per row); rounding
  # numerics boosts repeats. Deduping shrinks the store ~55%.
  # Row `name` is an AE term, or a SOC in SOC-display mode (components="soc").
  # Only then can a SOC row expand, so only then ship the per-record SOC and key
  # by it; the term-only table omits it to keep the payload small.
  has_soc <- "soc" %in% outdata$components

  rec_key <- do.call(paste, c(ae_listing[c(detail_cols, "SOC_Name")], sep = "\r"))
  u_first <- !duplicated(rec_key)
  u_row <- which(u_first)
  # 0-based index of each listing row's distinct record (first-appearance order).
  ref <- match(rec_key, rec_key[u_first]) - 1L

  # One row per distinct record (u_row). Round numerics (lt needs no lt_format);
  # encoding (below) handles factors.
  detail_records <- lapply(ae_listing[detail_cols], function(x) {
    x <- x[u_row]
    if (is.numeric(x)) round(x, detail_decimals) else x
  })
  names(detail_records) <- detail_cols

  # Which parameters each distinct record belongs to, as one bitmask per record
  # (bit i = parameter i). A record meeting several criteria is one small int here
  # instead of its index repeated once per criterion's member list -- much smaller
  # when indices are large (a wide typed int) and records match several criteria.
  # The client scans the masks for a given parameter's bit (see lookup).
  params <- levels(ae_listing_param)
  pnum <- as.integer(ae_listing_param)
  rec_mask <- integer(length(u_row))
  for (p in seq_along(params)) {
    recs <- unique(ref[pnum == p]) + 1L
    rec_mask[recs] <- bitwOr(rec_mask[recs], bitwShiftL(1L, p - 1L))
  }
  # Base64-pack an integer vector (little-endian typed array) via xfun; nested in
  # the store, tojson() emits it raw. pack = 0 forces packing; mode = "json" emits
  # the valid-JSON packed object (not a JS .map()); dict = 0 keeps it a bare packed
  # object (not a dict), so the client's unpack() always sees a single
  # width-tagged value.
  pack_vec <- function(x) xfun::tojson(x, pack = 0, dict = 0, mode = "json")
  # Dictionary-encode a column as {u: uniques, c: packed 0-based codes} when values
  # repeat enough to pay off, else ship it plain. forestly owns this {u, c} shape
  # (see colGet); its only tie to xfun is unpack(), which decodes `c` client-side.
  enc_col <- function(x) {
    u <- unique(x)
    if (length(u) > 0.5 * length(x)) return(x)   # too few repeats: plain array
    list(u = u, c = pack_vec(match(x, u) - 1L))
  }
  store_list <- list(
    tpl = detail_tpl,
    records = lapply(detail_records, enc_col),
    params = params,
    pmask = pack_vec(rec_mask)
  )
  # Per-record SOC, only in SOC-display mode (see `has_soc`).
  if (has_soc) store_list$soc <- enc_col(ae_listing$SOC_Name[u_row])
  # Columns are already encoded, so serialize structurally (no dict/pack here).
  # Parsed with JSON.parse on the client (faster than evaluating an object
  # literal) and decoded lazily, column by column, as details open.
  store_json <- xfun::tojson(store_list, dict = 0, pack = Inf, mode = "json")
  # the JSON text as a JS string literal for JSON.parse (as.character() drops the
  # "json" class so tojson quotes/escapes it rather than passing it through)
  specs_json <- xfun::tojson(as.character(store_json))

  # Treatment groups the control-bar picker (below) offers, in display order:
  # the arms that actually appear in the listing, so aggregate forest columns
  # (e.g. "Total") that are never a per-subject `Treatment_Group` are left out.
  listing_groups <- intersect(outdata$group, ae_listing$Treatment_Group)
  group_json <- xfun::tojson(listing_groups)
  group_label_json <- '"Arms in drill-down tables"'

  # lt calls the detail callback as (rawRow, index1Based, displayRow) and renders
  # the returned spec via LT.render (so the listing can itself be interactive).
  # The IIFE captures the store in a closure (one copy, no global). The first time
  # a row of a given parameter expands, it builds a memoized `upper(term[/SOC]) ->
  # record indices` map for that parameter alone (not the whole listing), then
  # looks the row up by its `name`. Returning null leaves a row un-expandable.
  #
  # On mount it also drops a treatment-group picker into the table's control bar
  # (lt's reusable LT.ui popover + checklist, attached via el._lt.bar): checking
  # groups drives the `selected` set the callback filters each listing by, and
  # el._lt.resetDetail re-renders any open details through it. The onMount guard
  # keys off the callback's identity, so it wires only this table — not a detail
  # sub-table (no `detail`), nor another forestly table on the same page.
  detail_cb <- xfun::js(sprintf(
    "(() => {
  // The listing payload is JSON, parsed on first expand (getStore): V8 only
  // pre-parses this closure body at load, so the parse happens off the initial-
  // paint path. Columns stay encoded as data, with codes/record-indices as base64
  // typed arrays decoded on demand (see colGet), so nothing is rebuilt until a
  // detail needs it.
  let store = null;
  const getStore = () => store || (store = JSON.parse(%s));
  // xfun's unpack(): decode one base64-packed integer object to a typed array
%s
  // A short vector ships as a plain array (packing wouldn't shrink it). Older
  // xfun's unpack() returns undefined for anything but a packed object, so pass
  // arrays and decoded typed arrays through here (newer xfun does it itself).
  // TODO: drop dec() and call unpack() directly once xfun >= 0.63 is on CRAN.
  const dec = (o) => Array.isArray(o) || ArrayBuffer.isView(o) ? o : unpack(o);
  // Decode a cell by record index. A column is a plain array, a dict
  // {u: uniques, c: packed codes}, or bare packed ints (pmask); decode once,
  // memoizing the typed array in place.
  const colGet = (col) => {
    if (Array.isArray(col)) return (i) => col[i];
    if (col.u) { const c = col._c || (col._c = dec(col.c)); return (i) => col.u[c[i]]; }
    const a = col._a || (col._a = dec(col));
    return (i) => a[i];
  };
  const groups = %s, selected = new Set(groups);
  const maps = Object.create(null);     // param -> Map(UPPER term/soc -> [record idx])
  // Build the key map for one parameter only, on its first expand: scan the
  // per-record bitmasks for that parameter's bit. `records`/`soc` hold one entry
  // per distinct record; key each by its AE term, and by SOC when `soc` ships.
  const lookup = (param) => {
    if (maps[param]) return maps[param];
    const s = getStore();
    const m = maps[param] = new Map();
    const pIdx = s.params.indexOf(param);
    if (pIdx < 0) return m;
    const bit = 1 << pIdx;
    s.pmask = dec(s.pmask);   // decode once, memoize
    const mask = s.pmask;
    const evAt = colGet(s.records.Adverse_Event), soAt = s.soc && colGet(s.soc);
    const add = (k, r) => { const a = m.get(k); a ? a.push(r) : m.set(k, [r]); };
    for (let r = 0; r < mask.length; r++) {
      if (!(mask[r] & bit)) continue;
      add(evAt(r).toUpperCase(), r);
      if (soAt) add(soAt(r).toUpperCase(), r);
    }
    return m;
  };
  const build = (row) => {
    const key = String(row.name == null ? '' : row.name).toUpperCase();
    let abs = lookup(row.parameter).get(key);
    if (!abs || !abs.length) return null;
    const s = getStore();
    abs = [...new Set(abs)].sort((a, b) => a - b);   // dedupe: a term may equal its SOC
    const grp = s.records.Treatment_Group;
    if (grp) { const g = colGet(grp); abs = abs.filter((i) => selected.has(g(i))); }
    return {
      ...s.tpl,
      data: Object.fromEntries(
        Object.entries(s.records).map(([k, col]) => [k, abs.map(colGet(col))])
      )
    };
  };
  LT.onMount.push((tbl, spec) => {
    if (spec.interactive?.detail !== build || !tbl._lt || !tbl._lt.chips) return;
    const doc = tbl.ownerDocument, label = %s;
    // Build the chip first so the popover can host its click on the whole chip
    // (clicking the label text opens it, like lt's own typed-filter chips), then
    // drop the returned funnel wrap into the chip and add it to the bar's chips.
    const chip = LT.ui.chip(doc, label);
    const pop = LT.ui.popover(doc, label, (panel) => {
      const cl = LT.ui.checklist(doc, groups.map((g) => ({ value: g, label: g })),
        (vals) => {
          selected.clear();
          vals.forEach((v) => selected.add(v));
          tbl._lt.resetDetail();
        });
      panel.append(...cl.el);
    }, null, chip.el);
    chip.el.append(pop);
    tbl._lt.chips.append(chip.el);
  });
  return build;
})()", specs_json, xfun::json_unpack, group_json, group_label_json))

  # ---- Build the interactive lt table ----
  built <- format_lt_forestly(
    outdata,
    display_soc_toggle = display_soc_toggle
  )
  # forestly-ae on lt's container scopes cell styles and sizes the table (see
  # inst/css/forestly-widgets.css); per-column widths from format_lt_forestly() kept.
  built$x <- lt::lt_wrap(built$x, class = "forestly-ae")
  # A user-specified width fixes the container; a wider table scrolls inside
  # rather than widening the page. A number is pixels.
  if (!is.null(width)) {
    width <- if (is.numeric(width)) paste0(width, "px") else width
    built$x <- lt::lt_wrap(built$x, style = paste0("width:", width))
  }

  # The AE-criteria dropdown and the incidence slider are lt typed filters. They
  # bind to the hidden `parameter` and `hide_prop`/`hide_n` columns, so lt renders
  # each as a chip in the table's control bar; the visible term column keeps a
  # plain filter box. All read columns that travel with the table, so no external
  # bridge is needed. See the `filter` argument of lt::lt_interactive().
  param_levels <- levels(outdata$tbl$parameter)
  # Unnamed TRUE = plain box on every column; the named entries specialize it.
  filter_cfg <- list(
    TRUE,
    parameter = list(
      type = "select", choices = param_levels, selected = param_levels[1],
      label = ae_label, box = FALSE  # single-choice only; no custom AE-criteria set
    )
  )
  if (display_soc_toggle) filter_cfg$soc_name <- "select"
  for (nm in built$range_cols) filter_cfg[[nm]] <- "range"
  if (display_filter) {
    slider_col <- if (filter == "prop") "hide_prop" else "hide_n"
    range_cfg <- list(type = "range", label = filter_label)
    if (!is.null(filter_range)) {
      range_cfg$min <- filter_range[1]
      range_cfg$max <- filter_range[2]
    }
    filter_cfg[[slider_col]] <- range_cfg
  }

  x <- lt::lt_interactive(
    built$x,
    sort = if (length(outdata$diff_name)) paste0("-", outdata$diff_name[1]) else TRUE,
    search = FALSE,
    filter = filter_cfg,
    pager = max_page,
    resize = TRUE,
    hide = if (!is.null(built$hide_menu)) {
      list(label = "Show/Hide columns", columns = built$hide_menu)
    },
    detail = detail_cb,
    # lt's own CSV download (current view, displayed text) in its control bar;
    # forestly no longer carries a bespoke download button.
    download = if (download_button) "ae-forest.csv" else FALSE
  )

  # ---- Assemble: lt runtime (interactive + plot) + forestly styles ----
  htmltools::browsable(
    htmltools::tagList(
      lt::lt_dependency(interactive = TRUE, plot = TRUE),
      html_dependency_forestly_widgets(),
      htmltools::HTML(format(x, assets = FALSE))
    )
  )
}

# Styles for the AE forest table and its drill-down listings.
html_dependency_forestly_widgets <- function() {
  htmltools::htmlDependency(
    name = "forestly-widgets",
    version = "0.1.0",
    src = system.file("css", package = "forestly"),
    stylesheet = c("forestly-widgets.css"),
    all_files = FALSE
  )
}
