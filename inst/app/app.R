options(shiny.launch.browser = TRUE)
options(rsession.timeout = 0, shiny.idle.timeout = 0)
while (dev.cur() > 1) dev.off()
packages <- c("shiny", "shinyFeedback", "shinyjs", "dplyr",
"readr", "officer", "flextable")
for (pkg in packages) {if (!(pkg %in% rownames(installed.packages()))) {
message("Installing package: ", pkg)
install.packages(pkg, dependencies = c("Depends", "Imports"))} else {
message("Package already installed: ", pkg)}
library(pkg, character.only = TRUE)}

`%||%` <- function(a, b) if (!is.null(a)) a else b
wh_num_order <- function(ids) order(suppressWarnings(as.integer(sub("^\\D*", "", ids))), ids)
by_wh_num <- function(assigns) if (length(assigns) < 2L) assigns else
  assigns[wh_num_order(vapply(assigns, function(a) a$wh_id %||% "", ""))]
he <- function(x) {
  x <- gsub("&","&amp;",x,fixed=T); x <- gsub("<","&lt;",x,fixed=T)
  x <- gsub(">","&gt;",x,fixed=T);  x <- gsub('"',"&quot;",x,fixed=T); x }

snip_ctx <- function(raw, start, end, n=15) {
  win <- n * 40L
  b0 <- max(1L, start - win)
  before <- trimws(substr(raw, b0, max(1L, start - 1L)))
  coded  <- substr(raw, start, end)
  a1 <- end + win
  after  <- trimws(substr(raw, end + 1L, a1))
  wb <- strsplit(before, "\\s+")[[1]]
  if (b0 > 1L) {
    wb <- wb[-1L]
    if (length(wb) < n) wb <- strsplit(trimws(substr(raw, 1, start - 1L)), "\\s+")[[1]]
  }
  wa <- strsplit(after, "\\s+")[[1]]
  if (a1 < nchar(raw)) {
    wa <- wa[-length(wa)]
    if (length(wa) < n) wa <- strsplit(trimws(substr(raw, end + 1L, nchar(raw))), "\\s+")[[1]]
  }
  wb <- rev(head(rev(wb), n))
  wa <- head(wa, n)
  list(
    before = if (length(wb) && any(nchar(wb)>0)) paste(wb, collapse=" ") else "",
    coded  = coded,
    after  = if (length(wa) && any(nchar(wa)>0)) paste(wa, collapse=" ") else ""
  )
}

day_text <- function(t) {
  t <- as.POSIXct(t)
  paste0(format(t, "%b "), as.integer(format(t, "%d")), format(t, ", %Y"))
}

save_wh_summary <- function(d) {
  whs <- d$working_hypotheses %||% list()
  if (!length(whs)) return("")
  decided <- sum(vapply(whs, function(w) nzchar(d$wh_verdicts[[w$key %||% ""]]$verdict %||% ""), TRUE))
  paste0(length(whs), if (length(whs) == 1) " WH" else " WHs",
    if (decided) paste0(" · ", decided, if (decided == 1) " with a verdict" else " with verdicts"))
}

AUDIT_PATTERNS <- list(
  evidence = "^(Linked|Unlinked) |^Changed “|WH memo on |as a negative case for ",
  data = "^(Marked excerpt note|Added [0-9]+ uploaded|Added pasted data|Moved data|Reordered (data|folder)|Renamed folder|Deleted data item|Edited text of data item|Attributes of|(Added|Changed|Removed) the data attribute|name: |folder: )",
  codes = "^(Compared coding with|Coder agreement|Changed coding levels|Changed the method|Named the two levels|Open code created|Removed open code|Axial code created|Added (open|axial) code|Reassigned (excerpt|segment)|Moved (open|axial) code|Moved the axial code|Merged (open|axial) codes|Renamed (open|axial) code|Deleted (open|axial) code|Unassigned all|(Pinned|Unpinned) an example)",
  model = "^(Verdict for|Added WH|Changed WH|Changed the direction of|Removed a working hypothesis|Kept WH|WH[0-9]+ expanded|WH[0-9]+ rival of|Analysis approach|Recorded the provisional|Marked the variable|Renamed the variable|Added the emergent variable|Conceptual model saved|Variable setup saved)"
)
audit_category <- function(e) {
  if (identical(e$kind, "decision")) return("decision")
  hit <- vapply(AUDIT_PATTERNS, function(p) grepl(p, e$action %||% ""), TRUE)
  if (any(hit)) names(AUDIT_PATTERNS)[hit][1] else "other"
}

span_union <- function(start, end) {
  if (!length(start)) return(list(start = integer(0), end = integer(0)))
  o <- order(start)
  start <- as.integer(start[o]); end <- as.integer(end[o])
  out_s <- integer(0); out_e <- integer(0)
  s <- start[1]; e <- end[1]
  for (i in seq_along(start)[-1]) {
    if (start[i] <= e + 1L) e <- max(e, end[i])
    else { out_s <- c(out_s, s); out_e <- c(out_e, e); s <- start[i]; e <- end[i] }
  }
  list(start = c(out_s, s), end = c(out_e, e))
}
span_len <- function(u) as.integer(sum(u$end - u$start + 1L))
span_overlap_len <- function(a, b) {
  tot <- 0L
  for (i in seq_along(a$start)) {
    lo <- pmax(a$start[i], b$start); hi <- pmin(a$end[i], b$end)
    tot <- tot + sum(pmax(0L, hi - lo + 1L))
  }
  as.integer(tot)
}

agreement_po <- function(x) if (x$N > 0) (x$N - x$a - x$b + 2 * x$both) / x$N else NA_real_
agreement_pe <- function(x) if (x$N > 0) (x$a / x$N) * (x$b / x$N) + (1 - x$a / x$N) * (1 - x$b / x$N) else NA_real_
agreement_kappa <- function(x) {
  po <- agreement_po(x); pe <- agreement_pe(x)
  if (!is.finite(pe) || pe >= 1) return(NA_real_)
  (po - pe) / (1 - pe)
}
cohen_kappa_cat <- function(x, y) {
  if (!length(x)) return(NA_real_)
  po <- mean(x == y)
  pe <- sum(vapply(union(x, y), function(k) mean(x == k) * mean(y == k), 0))
  if (pe >= 1) return(NA_real_)
  (po - pe) / (1 - pe)
}

trim_span <- function(txt, st, en) {
  st <- as.integer(st); en <- as.integer(en)
  s <- substr(txt %||% "", st, en)
  a <- regexpr("[^\\s\\p{P}]", s, perl = TRUE)[1]
  if (a < 0) return(c(st, st - 1L))
  b <- regexpr("[^\\s\\p{P}][\\s\\p{P}]*$", s, perl = TRUE)[1]
  c(st + as.integer(a) - 1L, st + as.integer(b) - 1L)
}

coder_chains <- function(d) {
  segs <- d$segs %||% list()
  ic2ax <- list(); ax2fc <- list()
  for (a in names(d$ac %||% list())) for (i in d$ac[[a]]$initials %||% character(0))
    if (nzchar(i) && is.null(ic2ax[[i]])) ic2ax[[i]] <- a
  for (f in names(d$fc %||% list())) for (a in d$fc[[f]]$axials %||% character(0))
    if (nzchar(a) && is.null(ax2fc[[a]])) ax2fc[[a]] <- f
  ic <- vapply(segs, function(s) s$initial_code %||% "", "")
  ax <- vapply(ic, function(i) if (nzchar(i)) ic2ax[[i]] %||% "" else "", "", USE.NAMES = FALSE)
  fc <- vapply(ax, function(a) if (nzchar(a)) ax2fc[[a]] %||% "" else "", "", USE.NAMES = FALSE)
  trimmed <- lapply(segs, function(s) {
    st <- as.integer(s$start %||% NA); en <- as.integer(s$end %||% NA)
    if (is.na(st) || is.na(en)) return(c(NA_integer_, NA_integer_))
    trim_span(d$intv[[s$intv_id %||% ""]] %||% "", st, en)
  })
  out <- data.frame(id = vapply(segs, function(s) s$id %||% "", ""),
    item = vapply(segs, function(s) s$intv_id %||% "", ""),
    start = vapply(trimmed, function(x) x[1], 0L),
    end = vapply(trimmed, function(x) x[2], 0L),
    ic = ic, ax = ax, fc = fc, stringsAsFactors = FALSE)
  out[!is.na(out$start) & !is.na(out$end) & out$start <= out$end, , drop = FALSE]
}

two_level_file <- function(d) identical(as.integer(d$coding_levels %||% 3L), 2L)

wh_status_table <- function(d) {
  whs <- d$working_hypotheses %||% list()
  key_of <- setNames(vapply(whs, function(w) w$key %||% "", ""), vapply(whs, function(w) w$id %||% "", ""))
  rows <- lapply(d$wh_assignments %||% list(), function(a) {
    k <- a$wh_key %||% unname(key_of[a$wh_id %||% ""]) %||% ""
    if (is.na(k) || !nzchar(k)) return(NULL)
    data.frame(seg_id = a$seg_id %||% "", key = k, status = a$status %||% "supports", stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows)) do.call(rbind, rows) else
    data.frame(seg_id = character(0), key = character(0), status = character(0), stringsAsFactors = FALSE)
}

pair_excerpts <- function(ca, cb, items) {
  out <- list()
  for (nm in items) {
    ia <- which(ca$item == nm); jb <- which(cb$item == nm)
    if (!length(ia) || !length(jb)) next
    cand <- list()
    for (i in ia) {
      ov <- pmax(0L, pmin(ca$end[i], cb$end[jb]) - pmax(ca$start[i], cb$start[jb]) + 1L)
      longer <- pmax(ca$end[i] - ca$start[i] + 1L, cb$end[jb] - cb$start[jb] + 1L)
      ok <- ov > 0 & ov >= 0.5 * longer
      if (any(ok)) cand[[length(cand) + 1]] <- data.frame(i = i, j = jb[ok], ov = ov[ok])
    }
    if (!length(cand)) next
    cand <- do.call(rbind, cand)
    cand <- cand[order(-cand$ov, cand$i, cand$j), ]
    used_i <- integer(0); used_j <- integer(0)
    for (r in seq_len(nrow(cand))) {
      if (cand$i[r] %in% used_i || cand$j[r] %in% used_j) next
      used_i <- c(used_i, cand$i[r]); used_j <- c(used_j, cand$j[r])
      out[[length(out) + 1]] <- data.frame(i = cand$i[r], j = cand$j[r])
    }
  }
  if (length(out)) do.call(rbind, out) else data.frame(i = integer(0), j = integer(0))
}

compare_coders <- function(a, b, items = NULL) {
  ib <- names(b$intv %||% list())
  order_a <- unlist(group_data_for_all(a$intv %||% list(), a$intv_folder %||% list()), use.names = FALSE)
  comparable <- character(0)
  skipped <- data.frame(item = character(0), reason = character(0), stringsAsFactors = FALSE)
  skip <- function(nm, why) skipped <<- rbind(skipped, data.frame(item = nm, reason = why, stringsAsFactors = FALSE))
  for (nm in order_a) {
    if (!(nm %in% ib)) skip(nm, "only in your project")
    else if (!identical(a$intv[[nm]], b$intv[[nm]])) skip(nm, "its text differs")
    else comparable <- c(comparable, nm)
  }
  for (nm in setdiff(ib, order_a)) skip(nm, "only in the other file")
  items <- if (is.null(items)) comparable else intersect(comparable, items)

  ca <- coder_chains(a); ca <- ca[ca$item %in% items, , drop = FALSE]
  cb <- coder_chains(b); cb <- cb[cb$item %in% items, , drop = FALSE]
  levels <- c("fc", if (!two_level_file(a) && !two_level_file(b)) "ax", "ic")
  norm <- function(x) tolower(trimws(x))
  pairs <- pair_excerpts(ca, cb, items)

  score_level <- function(lvl) {
    ka <- norm(ca[[lvl]]); kb <- norm(cb[[lvl]])
    pa <- ka[pairs$i]; pb <- kb[pairs$j]
    codes_a <- unique(ka[nzchar(ka)]); codes_b <- unique(kb[nzchar(kb)])
    shared <- intersect(codes_a, codes_b)
    rows <- lapply(shared, function(k) {
      cnt <- list(N = 0, a = 0, b = 0, both = 0)
      for (nm in items) {
        ua <- span_union(ca$start[ka == k & ca$item == nm], ca$end[ka == k & ca$item == nm])
        ub <- span_union(cb$start[kb == k & cb$item == nm], cb$end[kb == k & cb$item == nm])
        cnt$N <- cnt$N + nchar(a$intv[[nm]])
        cnt$a <- cnt$a + span_len(ua); cnt$b <- cnt$b + span_len(ub)
        cnt$both <- cnt$both + span_overlap_len(ua, ub)
      }
      n_a <- sum(ka == k); n_b <- sum(kb == k); both <- sum(pa == k & pb == k)
      data.frame(code = ca[[lvl]][match(k, ka)], n_mine = n_a, n_other = n_b, kappa = agreement_kappa(cnt),
        both = both, only_mine = n_a - both, only_other = n_b - both, ex_agree = both / (n_a + n_b - both),
        stringsAsFactors = FALSE)
    })
    tbl <- if (length(rows)) do.call(rbind, rows) else
      data.frame(code = character(0), n_mine = integer(0), n_other = integer(0), kappa = numeric(0),
        both = integer(0), only_mine = integer(0), only_other = integer(0), ex_agree = numeric(0))
    tbl <- tbl[order(tolower(tbl$code)), , drop = FALSE]
    list(table = tbl,
      only_mine = sort(unique(ca[[lvl]][ka %in% setdiff(codes_a, codes_b)])),
      only_other = sort(unique(cb[[lvl]][kb %in% setdiff(codes_b, codes_a)])))
  }
  scores <- setNames(lapply(levels, score_level), levels)

  sa <- wh_status_table(a); sb <- wh_status_table(b)
  keys_of <- function(d, s) unique(c(vapply(d$working_hypotheses %||% list(), function(w) w$key %||% "", ""), s$key))
  shared_keys <- intersect(keys_of(a, sa), keys_of(b, sb))
  shared_keys <- shared_keys[nzchar(shared_keys)]
  wh_id <- function(k) {
    for (d in list(a, b)) for (w in d$working_hypotheses %||% list()) if (identical(w$key, k)) return(w$id %||% k)
    k
  }
  status_at <- function(s, sid, k) { x <- s$status[s$seg_id == sid & s$key == k]; if (length(x)) x[1] else "not linked" }
  units <- list()
  for (r in seq_len(nrow(pairs))) for (k in shared_keys) {
    x <- status_at(sa, ca$id[pairs$i[r]], k); y <- status_at(sb, cb$id[pairs$j[r]], k)
    if (x != "not linked" || y != "not linked")
      units[[length(units) + 1]] <- data.frame(pair = r, key = k, mine = x, other = y, stringsAsFactors = FALSE)
  }
  units <- if (length(units)) do.call(rbind, units) else
    data.frame(pair = integer(0), key = character(0), mine = character(0), other = character(0))
  by_wh <- do.call(rbind, c(list(data.frame(wh = character(0), n = integer(0), kappa = numeric(0), agree = numeric(0))),
    lapply(shared_keys, function(k) {
      u <- units[units$key == k, , drop = FALSE]
      if (!nrow(u)) return(NULL)
      data.frame(wh = wh_id(k), n = nrow(u), kappa = cohen_kappa_cat(u$mine, u$other), agree = mean(u$mine == u$other),
        stringsAsFactors = FALSE)
    })))
  wh <- list(n = nrow(units), kappa = cohen_kappa_cat(units$mine, units$other),
    agree = if (nrow(units)) mean(units$mine == units$other) else NA_real_, by_wh = by_wh)

  text_of <- function(item, st, en) substr(a$intv[[item]], st, en)
  rank <- function(item, st) match(item, items) * 1e9 + st
  row_df <- function(idx, chains, seg_id, key, mine, other, detail = "") {
    if (!length(idx)) return(data.frame(item = character(0), start = integer(0), seg_id = character(0), key = character(0),
      text = character(0), mine_fc = character(0), mine_ax = character(0), mine_ic = character(0),
      other_fc = character(0), other_ax = character(0), other_ic = character(0), detail = character(0)))
    df <- data.frame(item = chains$item[idx], start = chains$start[idx], seg_id = seg_id, key = key,
      text = mapply(text_of, chains$item[idx], chains$start[idx], chains$end[idx], USE.NAMES = FALSE),
      mine_fc = mine$fc, mine_ax = mine$ax, mine_ic = mine$ic,
      other_fc = other$fc, other_ax = other$ax, other_ic = other$ic, detail = detail, stringsAsFactors = FALSE)
    df[order(rank(df$item, df$start)), , drop = FALSE]
  }
  blank <- function(n) list(fc = rep("", n), ax = rep("", n), ic = rep("", n))
  chain_cols <- function(ch, idx) list(fc = ch$fc[idx], ax = ch$ax[idx], ic = ch$ic[idx])
  pair_key <- function(kind, r) if (length(r)) paste(kind, ca$item[pairs$i[r]], ca$id[pairs$i[r]], cb$id[pairs$j[r]], sep = "|") else character(0)

  lone_a <- setdiff(seq_len(nrow(ca)), pairs$i)
  lone_b <- setdiff(seq_len(nrow(cb)), pairs$j)
  near_seg <- vapply(lone_b, function(j) {
    k <- which(ca$item == cb$item[j] & ca$start <= cb$end[j] & ca$end >= cb$start[j])
    if (!length(k)) return("")
    ov <- pmin(ca$end[k], cb$end[j]) - pmax(ca$start[k], cb$start[j])
    ca$id[k[which.max(ov)]]
  }, "")
  same_codes <- vapply(seq_len(nrow(pairs)), function(r)
    all(vapply(levels, function(l) norm(ca[[l]][pairs$i[r]]) == norm(cb[[l]][pairs$j[r]]), TRUE)), TRUE)
  diff_rows <- which(!same_codes)
  wh_pairs <- sort(unique(units$pair[units$mine != units$other]))
  wh_text <- function(r, col) paste(vapply(which(units$pair == r & units$mine != units$other), function(u)
    paste0(wh_id(units$key[u]), ": ", units[[col]][u]), ""), collapse = " · ")

  only_mine <- row_df(lone_a, ca, ca$id[lone_a], paste("mine", ca$item[lone_a], ca$id[lone_a], sep = "|"),
    chain_cols(ca, lone_a), blank(length(lone_a)))
  only_other <- row_df(lone_b, cb, near_seg, paste("other", cb$item[lone_b], cb$id[lone_b], sep = "|"),
    blank(length(lone_b)), chain_cols(cb, lone_b))
  different <- row_df(pairs$i[diff_rows], ca, ca$id[pairs$i[diff_rows]], pair_key("diff", diff_rows),
    chain_cols(ca, pairs$i[diff_rows]), chain_cols(cb, pairs$j[diff_rows]))
  whd <- row_df(pairs$i[wh_pairs], ca, ca$id[pairs$i[wh_pairs]], pair_key("wh", wh_pairs),
    blank(length(wh_pairs)), blank(length(wh_pairs)))
  if (length(wh_pairs)) {
    det <- data.frame(seg_id = ca$id[pairs$i[wh_pairs]],
      mine = vapply(wh_pairs, wh_text, "", col = "mine"), other = vapply(wh_pairs, wh_text, "", col = "other"),
      stringsAsFactors = FALSE)
    whd$mine_wh <- det$mine[match(whd$seg_id, det$seg_id)]
    whd$other_wh <- det$other[match(whd$seg_id, det$seg_id)]
  } else { whd$mine_wh <- character(0); whd$other_wh <- character(0) }

  list(items = items, comparable = comparable, skipped = skipped, levels = scores, wh = wh,
    disagreements = list(only_mine = only_mine, only_other = only_other, different = different, wh = whd))
}

excerpt_log_label <- function(seg, intv) {
  if (is.null(seg)) return("an excerpt")
  txt <- trimws(gsub("\\s+", " ", seg_coded_text(seg, intv) %||% ""))
  if (nchar(txt) > 60) txt <- paste0(trimws(substr(txt, 1, 60)), "…")
  paste0("“", txt, "” (", seg$intv_id %||% "", ")")
}

seg_coded_text <- function(seg, intv) {
  raw <- intv[[seg$intv_id %||% ""]] %||% ""
  if (nchar(raw) && !is.null(seg$start) && !is.null(seg$end)) {
    st <- as.integer(seg$start)
    en <- as.integer(seg$end)
    n <- nchar(raw)
    if (st >= 1L && en >= st && st <= n) {
      en <- min(en, n)
      txt <- substr(raw, st, en)
      if (nchar(txt)) return(txt)
    }
  }
  seg$snippet %||% ""
}

TEXT_ALIGN_PATTERNS <- c("[^\n]*\n|[^\n]+$", "[^.!?]*[.!?]+\\s*|[^.!?]+$", "\\s+|\\S+")
TEXT_ALIGN_MAX_CELLS <- 1e7

text_tokens <- function(x, pattern) {
  if (!nchar(x)) return(character(0))
  regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
}

common_head <- function(a, b) {
  k <- min(length(a), length(b))
  same <- a[seq_len(k)] == b[seq_len(k)]
  if (all(same)) k else which(!same)[1] - 1L
}

align_tokens <- function(a, b) {
  u <- unique(c(a, b))
  if (length(u) > 20000L || (length(a) + 1) * (length(b) + 1) > TEXT_ALIGN_MAX_CELLS) return(NULL)
  enc <- function(t) intToUtf8(0x4E00L + match(t, u) - 1L)
  strsplit(attr(adist(enc(a), enc(b), counts = TRUE), "trafos")[[1]], "")[[1]]
}

text_char_map <- function(old, new) {
  from_o <- integer(0); from_n <- integer(0); lens <- integer(0)
  keep <- function(o0, n0, len) if (len > 0L) {
    from_o <<- c(from_o, o0 + 1L); from_n <<- c(from_n, n0 + 1L); lens <<- c(lens, len)
  }
  by_chars <- function(o0, n0, os, ns) {
    oc <- strsplit(os, "")[[1]]; nc <- strsplit(ns, "")[[1]]
    p <- common_head(oc, nc)
    s <- common_head(rev(oc[seq.int(p + 1L, length.out = length(oc) - p)]),
                     rev(nc[seq.int(p + 1L, length.out = length(nc) - p)]))
    keep(o0, n0, p)
    keep(o0 + length(oc) - s, n0 + length(nc) - s, s)
  }
  fill <- function(o0, n0, os, ns, level) {
    if (identical(os, ns)) return(keep(o0, n0, nchar(os)))
    if (!nchar(os) || !nchar(ns)) return(invisible())
    if (level > length(TEXT_ALIGN_PATTERNS)) return(by_chars(o0, n0, os, ns))
    a <- text_tokens(os, TEXT_ALIGN_PATTERNS[[level]])
    b <- text_tokens(ns, TEXT_ALIGN_PATTERNS[[level]])
    if (!identical(paste(a, collapse = ""), os) || !identical(paste(b, collapse = ""), ns))
      return(by_chars(o0, n0, os, ns))
    p <- common_head(a, b)
    s <- common_head(rev(a[seq.int(p + 1L, length.out = length(a) - p)]),
                     rev(b[seq.int(p + 1L, length.out = length(b) - p)]))
    pre <- sum(nchar(a[seq_len(p)]))
    suf <- sum(nchar(a[seq.int(length(a) - s + 1L, length.out = s)]))
    keep(o0, n0, pre)
    keep(o0 + nchar(os) - suf, n0 + nchar(ns) - suf, suf)
    a <- a[seq.int(p + 1L, length.out = length(a) - p - s)]
    b <- b[seq.int(p + 1L, length.out = length(b) - p - s)]
    o0 <- o0 + pre; n0 <- n0 + pre
    if (!length(a) || !length(b)) return(invisible())
    ops <- align_tokens(a, b)
    if (is.null(ops)) return(by_chars(o0, n0, paste(a, collapse = ""), paste(b, collapse = "")))
    i <- 1L; j <- 1L; r <- 1L
    while (r <= length(ops)) {
      if (ops[r] == "M") {
        len <- nchar(a[i]); keep(o0, n0, len)
        o0 <- o0 + len; n0 <- n0 + len; i <- i + 1L; j <- j + 1L; r <- r + 1L
        next
      }
      i0 <- i; j0 <- j
      while (r <= length(ops) && ops[r] != "M") {
        if (ops[r] != "I") i <- i + 1L
        if (ops[r] != "D") j <- j + 1L
        r <- r + 1L
      }
      os2 <- paste(a[seq.int(i0, length.out = i - i0)], collapse = "")
      ns2 <- paste(b[seq.int(j0, length.out = j - j0)], collapse = "")
      fill(o0, n0, os2, ns2, level + 1L)
      o0 <- o0 + nchar(os2); n0 <- n0 + nchar(ns2)
    }
  }
  fill(0L, 0L, old, new, 1L)
  map <- rep(NA_integer_, nchar(old))
  if (length(lens)) map[sequence(lens, from = from_o)] <- sequence(lens, from = from_n)
  map
}

remap_spans <- function(old, new, starts, ends) {
  starts <- as.integer(starts); ends <- as.integer(ends)
  if (identical(old, new) || !length(starts)) return(list(start = starts, end = ends))
  map <- text_char_map(old, new)
  n_old <- length(map); n_new <- nchar(new)
  kept <- !is.na(map)
  runs <- rle(kept)
  run_end <- cumsum(runs$lengths)
  run_start <- run_end - runs$lengths + 1L
  run_id <- rep(seq_along(runs$lengths), runs$lengths)
  new_before <- function(pos) if (pos <= 1L) 0L else map[pos - 1L]
  new_after <- function(pos) if (pos >= n_old) n_new + 1L else map[pos + 1L]
  out_s <- starts; out_e <- ends
  for (k in seq_along(starts)) {
    s <- starts[k]; e <- ends[k]
    if (is.na(s) || is.na(e) || s < 1L || e < s || e > n_old) next
    span <- s:e
    in_span <- span[kept[span]]
    if (!kept[s] && !kept[e] && run_id[s] == run_id[e] &&
        run_start[run_id[s]] == s && run_end[run_id[e]] == e) {
      ns <- new_before(s) + 1L; ne <- new_after(e) - 1L
    } else if (length(in_span) * 4L < length(span)) {
      ns <- NA_integer_; ne <- NA_integer_
    } else {
      ns <- if (kept[s]) map[s] else if (run_start[run_id[s]] == s) new_before(s) + 1L else map[in_span[1]]
      ne <- if (kept[e]) map[e] else if (run_end[run_id[e]] == e) new_after(e) - 1L else map[in_span[length(in_span)]]
    }
    if (is.na(ns) || ne < ns) { out_s[k] <- NA_integer_; out_e[k] <- NA_integer_ }
    else { out_s[k] <- ns; out_e[k] <- ne }
  }
  list(start = out_s, end = out_e)
}

code_seg_count <- function(type, name, segs_all, ac_all, fc_all) {
  if (!nchar(name %||% "")) return(0L)
  if (type == "ic") {
    length(Filter(function(s) identical(s$initial_code %||% "", name), segs_all))
  } else if (type == "ax") {
    ic_nms <- ac_all[[name]]$initials %||% character(0)
    if (!length(ic_nms)) return(0L)
    length(Filter(function(s) (s$initial_code %||% "") %in% ic_nms, segs_all))
  } else if (type == "fc") {
    ax_nms <- fc_all[[name]]$axials %||% character(0)
    ic_nms <- unique(unlist(lapply(ax_nms, function(an) ac_all[[an]]$initials %||% character(0))))
    if (!length(ic_nms)) return(0L)
    length(Filter(function(s) (s$initial_code %||% "") %in% ic_nms, segs_all))
  } else 0L
}


js_quote <- function(x) shQuote(x %||% "", type = "sh")

seg_codes_for <- function(seg, ac_all, fc_all) {
  ic <- seg$initial_code %||% ""
  ax <- ""
  if (nchar(ic) && length(ac_all)) {
    hit <- Find(function(n) ic %in% (ac_all[[n]]$initials %||% character(0)), names(ac_all))
    if (!is.null(hit)) ax <- hit
  }
  fc <- ""
  if (nchar(ax) && length(fc_all)) {
    hit <- Find(function(n) ax %in% (fc_all[[n]]$axials %||% character(0)), names(fc_all))
    if (!is.null(hit)) fc <- hit
  }
  list(ax = ax, fc = fc)
}

mirror_axial_codes <- function(ic, ac, fc) {
  ac <- ac %||% list(); fc <- fc %||% list()
  parent <- list()
  for (f in names(fc)) for (a in fc[[f]]$axials %||% character(0)) parent[[a]] <- f
  claims <- list()
  for (a in names(ac)) for (x in ac[[a]]$initials %||% character(0)) claims[[x]] <- c(claims[[x]], a)
  new_ac <- list(); home <- list()
  for (x in names(ic)) {
    cl <- claims[[x]]
    placed <- intersect(cl, names(parent))
    pool <- if (length(placed)) placed else cl
    src <- if (x %in% pool) x else if (length(pool)) pool[length(pool)] else ""
    if (nchar(src) && !is.null(parent[[src]])) home[[x]] <- parent[[src]]
    color <- ac[[x]]$color %||% (if (nchar(src)) ac[[src]]$color) %||% ic[[x]]$color %||% "#8B5E3C"
    new_ac[[x]] <- list(initials = x, color = color, memo = "")
  }
  for (f in names(fc)) {
    own <- unlist(lapply(fc[[f]]$axials %||% character(0), function(a) ac[[a]]$initials %||% character(0)), use.names = FALSE)
    fc[[f]]$axials <- as.character(unique(Filter(function(x) identical(home[[x]], f), own)))
  }
  list(ac = new_ac, fc = fc)
}
make_axial_archive <- function(ac, fc)
  list(time = Sys.time(), ac = ac, fc_axials = lapply(fc, function(f) f$axials))
archive_rename_open <- function(archive, old, new) {
  if (is.null(archive)) return(NULL)
  archive$ac <- lapply(archive$ac, function(a) {
    if (old %in% (a$initials %||% character(0))) a$initials <- unique(replace(a$initials, a$initials == old, new))
    a
  })
  archive
}
archive_rename_selective <- function(archive, old, new) {
  if (is.null(archive)) return(NULL)
  names(archive$fc_axials)[names(archive$fc_axials) == old] <- new
  archive
}
restore_axial_archive <- function(ic, ac, fc, archive) {
  now_fc <- function(x) {
    hit <- Filter(function(f) x %in% (fc[[f]]$axials %||% character(0)), names(fc))
    if (length(hit)) hit[[length(hit)]] else ""
  }
  old_fc <- function(a) {
    hit <- Filter(function(f) a %in% archive$fc_axials[[f]], names(archive$fc_axials))
    f <- if (length(hit)) hit[[length(hit)]] else ""
    if (nchar(f) && is.null(fc[[f]])) "" else f
  }
  out_ac <- list(); taken <- character(0)
  for (a in names(archive$ac)) {
    rec <- archive$ac[[a]]; home <- old_fc(a)
    keep <- Filter(function(x) x %in% names(ic) && !x %in% taken && identical(now_fc(x), home),
      rec$initials %||% character(0))
    rec$initials <- as.character(keep)
    out_ac[[a]] <- rec
    taken <- c(taken, keep)
  }
  out_fc <- lapply(fc, function(f) { f$axials <- character(0); f })
  for (f in intersect(names(archive$fc_axials), names(fc)))
    out_fc[[f]]$axials <- intersect(archive$fc_axials[[f]], names(out_ac))
  own <- setdiff(names(ic), taken)
  for (x in own) {
    nm <- x; i <- 1L
    while (!is.null(out_ac[[nm]])) { i <- i + 1L; nm <- paste0(x, " (", i, ")") }
    out_ac[[nm]] <- list(initials = x, color = ac[[x]]$color %||% ic[[x]]$color %||% "#8B5E3C", memo = "")
    home <- now_fc(x)
    if (nchar(home)) out_fc[[home]]$axials <- c(out_fc[[home]]$axials, nm)
  }
  list(ac = out_ac, fc = out_fc, n_axial = length(archive$ac), n_back = length(taken), n_own = length(own))
}
build_code_index <- function(segs, ac_all, fc_all) {
  segs <- segs %||% list()
  ac_all <- ac_all %||% list()
  fc_all <- fc_all %||% list()

  seg_ids <- vapply(segs, function(s) s$id %||% "", character(1))
  valid <- nchar(seg_ids) > 0
  segs_valid <- segs[valid]
  seg_ids <- seg_ids[valid]

  seg_by_id <- if (length(seg_ids)) setNames(segs_valid, seg_ids) else list()
  seg_intv <- if (length(seg_ids))
    setNames(vapply(segs_valid, function(s) s$intv_id %||% "", character(1)), seg_ids)
  else character(0)
  seg_ic <- if (length(seg_ids))
    setNames(vapply(segs_valid, function(s) s$initial_code %||% "", character(1)), seg_ids)
  else character(0)

  split_named <- function(x, f) {
    keep <- nchar(f) > 0
    if (!any(keep)) return(list())
    split(x[keep], f[keep])
  }

  segs_by_intv <- split_named(segs_valid, unname(seg_intv))
  seg_ids_by_intv <- split_named(seg_ids, unname(seg_intv))
  seg_ids_by_ic <- split_named(seg_ids, unname(seg_ic))

  ic_to_ax <- list()
  for (an in names(ac_all))
    for (ic in ac_all[[an]]$initials %||% character(0))
      ic_to_ax[[ic]] <- an

  ax_to_fc <- list()
  for (fn in names(fc_all))
    for (an in fc_all[[fn]]$axials %||% character(0))
      ax_to_fc[[an]] <- fn

  seg_ids_by_ax <- list()
  for (an in names(ac_all)) {
    ids <- unlist(seg_ids_by_ic[ac_all[[an]]$initials %||% character(0)],
                  use.names = FALSE)
    seg_ids_by_ax[[an]] <- unique(ids[nchar(ids) > 0])
  }

  seg_ids_by_fc <- list()
  for (fn in names(fc_all)) {
    ids <- unlist(seg_ids_by_ax[fc_all[[fn]]$axials %||% character(0)],
                  use.names = FALSE)
    seg_ids_by_fc[[fn]] <- unique(ids[nchar(ids) > 0])
  }

  list(
    seg_by_id=seg_by_id,
    seg_intv=seg_intv,
    segs_by_intv=segs_by_intv,
    seg_ids_by_intv=seg_ids_by_intv,
    seg_ids_by_ic=seg_ids_by_ic,
    seg_ids_by_ax=seg_ids_by_ax,
    seg_ids_by_fc=seg_ids_by_fc,
    ic_to_ax=ic_to_ax,
    ax_to_fc=ax_to_fc
  )
}

next_segment_id <- function(segs) {
  ids <- vapply(segs %||% list(), function(s) s$id %||% "", character(1))
  nums <- suppressWarnings(as.integer(sub("^seg", "", ids[grepl("^seg[0-9]+$", ids)])))
  max(c(0L, nums), na.rm=TRUE) + 1L
}

dedupe_segment_ids <- function(segs) {
  segs <- segs %||% list()
  if (!length(segs)) return(segs)
  seen <- character(0)
  next_id <- next_segment_id(segs)
  for (i in seq_along(segs)) {
    sid <- segs[[i]]$id %||% ""
    if (!nchar(sid) || sid %in% seen) {
      repeat {
        candidate <- paste0("seg", next_id)
        next_id <- next_id + 1L
        if (!candidate %in% seen) break
      }
      segs[[i]]$id <- candidate
      sid <- candidate
    }
    seen <- c(seen, sid)
  }
  segs
}

sync_ic_segment_refs <- function(ic_all, segs) {
  ic_all <- ic_all %||% list()
  for (nm in names(ic_all)) ic_all[[nm]]$segs <- character(0)
  for (seg in segs %||% list()) {
    ic <- seg$initial_code %||% ""
    sid <- seg$id %||% ""
    if (!nchar(ic) || !nchar(sid)) next
    if (is.null(ic_all[[ic]])) next
    ic_all[[ic]]$segs <- unique(c(ic_all[[ic]]$segs %||% character(0), sid))
  }
  ic_all
}

WH_STATUS_LETTERS <- c(supports = "S", contradicts = "C", refines = "R", expands = "E")
WH_STATUS_WORDS <- c(supports = "supports", contradicts = "contradicts", refines = "refines", expands = "expands")
WH_STATUS_COLORS <- c(supports = "#007a5a", contradicts = "#c25400", refines = "#0072b2", expands = "#8a3f74")
APPROACH_WORDS <- c(deductive = "theory-first", inductive = "data-first")
WH_LEGEND_TEXT <- paste(WH_STATUS_LETTERS, WH_STATUS_WORDS, collapse = " · ")
CODEBOOK_FIELDS <- c("example")
code_examples <- function(rec) {
  ids <- as.character(unlist(rec$example %||% character(0)))
  unique(ids[nchar(ids) > 0])
}
WH_VERDICTS <- c(supported = "Supported", contradicted = "Contradicted", refined = "Refined", expanded = "Expanded")
CONDITION_CONNECTORS <- c("when", "only when", "if", "unless")
CONDITION_CHOICES <- c(CONDITION_CONNECTORS, own = "write your own")
WH_VERDICT_COLORS <- c(supported = "#007a5a", contradicted = "#c25400", refined = "#0072b2", expanded = "#8a3f74")
WH_VERDICT_CHIP_COLORS <- list(
  supported = c(fill = "#e3f4ee", text = "#05563f"), contradicted = c(fill = "#fbebe1", text = "#8a3a07"),
  refined = c(fill = "#e5f0f8", text = "#0b4a78"), expanded = c(fill = "#f6eaf2", text = "#8a3f74"))

wh_zero_counts <- function() setNames(integer(length(WH_STATUS_LETTERS)), names(WH_STATUS_LETTERS))

wh_counts_for_assigns <- function(assigns) {
  statuses <- vapply(assigns, function(a) a$status %||% "supports", character(1))
  vapply(names(WH_STATUS_LETTERS), function(s) sum(statuses == s), integer(1))
}

migrate_wh_relations <- function(verdicts) {
  for (key in names(verdicts)) {
    v <- verdicts[[key]]
    if (identical(v$relation %||% "", "replaces") && nchar(v$from %||% "")) {
      old <- verdicts[[v$from]] %||% list()
      old$verdict <- "contradicted"
      verdicts[[v$from]] <- old
    }
  }
  lapply(verdicts, function(v) {
    v$relation <- NULL; v$by_replace <- NULL; v$by_replace_was <- NULL
    if (identical(v$verdict %||% "", "not_supported")) v$verdict <- "contradicted"
    v
  })
}

migrate_wh_expanded <- function(verdicts, whs, origin) {
  emergent <- names(Filter(function(o) identical(o, "emergent"), origin))
  for (w in whs) {
    key <- w$key %||% ""
    v <- verdicts[[key]] %||% list()
    if (!nchar(v$verdict %||% "") && (nchar(v$from %||% "") > 0 || (w$from_id %||% "") %in% emergent)) {
      v$verdict <- "expanded"
      verdicts[[key]] <- v
    }
  }
  verdicts
}

migrate_wh_adds_in_why <- function(verdicts) {
  lapply(verdicts, function(v) {
    adds <- trimws(v$adds %||% "")
    why <- trimws(v$why %||% "")
    if (nchar(adds)) v$why <- if (nchar(why)) paste(adds, why, sep = "\n\n") else adds
    v$adds <- NULL
    v
  })
}

migrate_wh_refined <- function(verdicts) {
  lapply(verdicts, function(v) {
    r <- trimws(as.character(unlist(v$refined %||% character(0))))
    r <- paste(r[nchar(r) > 0], collapse = "\n\n")
    if (nchar(r) && (v$verdict %||% "") %in% c("refined", "expanded"))
      v$why <- trimws(paste(trimws(v$why %||% ""), r, sep = "\n\n"))
    v$refined <- NULL
    v
  })
}

migrate_wh_adds <- function(verdicts, whs, origin) {
  emergent <- names(Filter(function(o) identical(o, "emergent"), origin))
  for (w in whs) {
    key <- w$key %||% ""
    why <- verdicts[[key]]$why %||% ""
    if (nchar(why) && any(c(w$from_id %||% "", w$to_id %||% "") %in% emergent)) {
      verdicts[[key]]$adds <- why
      verdicts[[key]]$why <- NULL
    }
  }
  verdicts
}

wh_counts_text <- function(counts) {
  keep <- counts[names(WH_STATUS_LETTERS)] > 0
  paste(paste0(WH_STATUS_LETTERS[keep], counts[names(WH_STATUS_LETTERS)][keep]), collapse = " ")
}

wh_counts_tooltip <- function(counts) {
  keep <- counts[names(WH_STATUS_WORDS)] > 0
  paste(paste(WH_STATUS_WORDS[keep], counts[names(WH_STATUS_WORDS)][keep]), collapse = ", ")
}

wh_status_label <- function(status) {
  status <- status %||% ""
  out <- unname(WH_STATUS_WORDS[status])
  out[!status %in% names(WH_STATUS_LETTERS)] <- ""
  out
}

wh_counts_tspans <- function(counts) {
  keep <- names(WH_STATUS_LETTERS)[counts[names(WH_STATUS_LETTERS)] > 0]
  lapply(keep, function(s) tags$tspan(class = paste0("diagram-count-", s),
    paste0(" ", WH_STATUS_LETTERS[[s]], counts[[s]])))
}

wh_counts_spans <- function(counts) {
  keep <- names(WH_STATUS_LETTERS)[counts[names(WH_STATUS_LETTERS)] > 0]
  tags$span(class = "wh-counts", title = wh_counts_tooltip(counts),
    lapply(keep, function(s) tags$span(class = paste0("wh-count-", s),
      paste0(WH_STATUS_LETTERS[[s]], counts[[s]]))))
}

tbl_nc_html <- function(key) paste0("<span class=\"tbl-nc\" data-nc-key=\"", htmltools::htmlEscape(key, TRUE),
  "\" tabindex=\"0\" role=\"button\" title=\"Show this negative case in the Memobook\">Negative case</span>")

wh_status_cell <- function(assigns, link = FALSE, memos = FALSE, nc = character(0), ids = NULL) {
  if (!length(assigns)) return("")
  has_memo <- memos && any(vapply(assigns, function(a) nchar(trimws(a$memo %||% "")) > 0, TRUE))
  wrap <- function(a, txt) if (!link) txt else
    paste0("<span class=\"tbl-wh\" data-seg-id=\"", htmltools::htmlEscape(a$seg_id %||% "", TRUE),
      "\" data-wh-id=\"", htmltools::htmlEscape(a$wh_id %||% "", TRUE),
      "\" tabindex=\"0\" role=\"button\" title=\"Show this WH memo in the Memobook\">", txt, "</span>")
  parts <- vapply(assigns, function(a) {
    st <- a$status %||% ""
    memo <- trimws(a$memo %||% "")
    ncm <- nc[(a$wh_id %||% "") == names(nc)]
    id <- a$wh_id %||% ""
    if (id %in% names(ids)) id <- ids[[id]]
    paste0(wrap(a, paste0(htmltools::htmlEscape(id),
      if (st %in% names(WH_STATUS_WORDS))
        paste0(": <span class=\"wh-count-", st, "\">", WH_STATUS_WORDS[[st]], "</span>") else "",
      if (memos && nchar(memo)) paste0("<br><span class=\"cell-memo\">(", htmltools::htmlEscape(memo), ")</span>") else "")),
      if (length(ncm)) paste0("<br>", if (link) tbl_nc_html(ncm[[1]]) else "<span class=\"nc-mark\">Negative case</span>") else "")
  }, "")
  HTML(paste(parts, collapse = if (has_memo || length(nc)) "<br>" else ", "))
}

verdict_label_tspan <- function(direction, verdict, color, ...) {
  if (!nchar(verdict %||% "")) return(tags$tspan(..., direction))
  tags$tspan(..., paste(direction, "\u00B7"), tags$tspan(fill = color, verdict))
}

spread_boxes_y <- function(ys, hs, gap = 10) {
  n <- length(ys)
  if (n < 2L) return(ys)
  ord <- order(ys)
  y <- ys[ord]; h <- hs[ord]
  need <- (h[-1L] + h[-n]) / 2 + gap
  down <- y
  for (i in 2:n) down[i] <- max(y[i], down[i - 1L] + need[i - 1L])
  up <- y
  for (i in (n - 1L):1L) up[i] <- min(y[i], up[i + 1L] - need[i])
  out <- ys
  out[ord] <- (down + up) / 2
  out
}

LEGEND_CHAR_W <- 7.6
legend_text_w <- local({
  cache <- list()
  function(x) vapply(x, function(t) {
    if (is.null(cache[[t]])) cache[[t]] <<- tryCatch(
      if (requireNamespace("systemfonts", quietly = TRUE))
        as.numeric(suppressWarnings(systemfonts::string_width(t, family = "sans", bold = TRUE, size = 11, res = 72))) * 1.05
      else LEGEND_CHAR_W * nchar(t),
      error = function(e) LEGEND_CHAR_W * nchar(t))
    cache[[t]]
  }, numeric(1), USE.NAMES = FALSE)
})
wh_legend_svg <- function(y, x = 12, keys = list()) {
  scr <- tags$text(class = "diagram-legend", x = x, y = y,
    lapply(names(WH_STATUS_LETTERS), function(s) tagList(
      tags$tspan(class = paste0("diagram-count-", s), dx = if (s == "supports") NULL else "14",
        WH_STATUS_LETTERS[[s]]),
      tags$tspan(dx = "4", WH_STATUS_WORDS[[s]]))))
  if (!length(keys)) return(scr)
  kx <- x + sum(legend_text_w(c(unname(WH_STATUS_LETTERS), unname(WH_STATUS_WORDS)))) + 4 * length(WH_STATUS_LETTERS) + 14 * (length(WH_STATUS_LETTERS) - 1) + 22
  marks <- lapply(keys, function(k) {
    mark <- if (identical(k$kind, "border"))
      tags$rect(x = kx, y = y - 10, width = 20, height = 12, rx = 2, fill = "#eef7ff",
        stroke = "#7db7e8", `stroke-width` = 1.3, `stroke-dasharray` = "3,2")
    else
      tags$line(x1 = kx, y1 = y - 4, x2 = kx + 22, y2 = y - 4, stroke = k$stroke,
        `stroke-width` = 1.3, `stroke-dasharray` = k$dash)
    lbl <- tags$text(class = "diagram-legend diagram-legend-key", x = kx + 28, y = y, k$label)
    kx <<- kx + 28 + legend_text_w(k$label) + 22
    tagList(mark, lbl)
  })
  tagList(scr, marks)
}

wh_total_counts <- function(wh_id, wh_assignments) {
  if (!nchar(wh_id %||% "")) return(wh_zero_counts())
  assigns <- Filter(function(a) identical(a$wh_id %||% "", wh_id), wh_assignments)
  wh_counts_for_assigns(assigns)
}

wh_axial_counts <- function(wh_id, axial, fc, segs, ac_all, fc_all, wh_assignments) {
  if (!nchar(wh_id %||% "") || !nchar(axial %||% "") || !nchar(fc %||% ""))
    return(wh_zero_counts())
  seg_by_id <- setNames(segs, vapply(segs, function(s) s$id %||% "", character(1)))
  assigns <- Filter(function(a) identical(a$wh_id %||% "", wh_id), wh_assignments)
  filtered <- Filter(function(a) {
    seg <- seg_by_id[[a$seg_id %||% ""]]
    if (is.null(seg)) return(FALSE)
    codes <- seg_codes_for(seg, ac_all, fc_all)
    identical(codes$ax, axial) && identical(codes$fc, fc)
  }, assigns)
  wh_counts_for_assigns(filtered)
}

wh_diagram_evidence_pairs <- function(wh_id, segs, ac_all, fc_all, wh_assignments) {
  assigns <- Filter(function(a) identical(a$wh_id %||% "", wh_id), wh_assignments)
  if (!length(assigns)) return(list(pairs = list(), fcs = character(0)))
  seg_by_id <- setNames(segs, vapply(segs, function(s) s$id %||% "", character(1)))
  pairs <- list()
  seen <- character(0)
  fcs <- character(0)
  for (a in assigns) {
    seg <- seg_by_id[[a$seg_id %||% ""]]
    if (is.null(seg)) next
    codes <- seg_codes_for(seg, ac_all, fc_all)
    ax <- codes$ax %||% ""
    fc <- codes$fc %||% ""
    if (!nchar(ax) || !nchar(fc)) next
    pair_key <- paste0(ax, "\035", fc)
    if (pair_key %in% seen) next
    seen <- c(seen, pair_key)
    pairs[[length(pairs) + 1L]] <- list(ax = ax, fc = fc)
    if (!fc %in% fcs) fcs <- c(fcs, fc)
  }
  list(pairs = pairs, fcs = fcs)
}


wh_diagram_edges <- function(wh, wh_id, segs, ac_all, fc_all, wh_assignments) {
  ev <- wh_diagram_evidence_pairs(wh_id, segs, ac_all, fc_all, wh_assignments)
  outcome <- wh$to %||% ""
  edges <- list()
  for (p in ev$pairs) {
    edges[[length(edges) + 1L]] <- list(
      key = paste0("ax_fc:", p$ax, "|", p$fc), type = "ax_fc", from = p$ax, to = p$fc)
    if (nchar(outcome)) {
      edges[[length(edges) + 1L]] <- list(
        key = paste0("ax_out:", p$ax, "|", p$fc, "|", outcome),
        type = "ax_out", from = p$ax, to = outcome, fc = p$fc)
    }
  }
  fc_order <- wh_diagram_fc_order(wh, ev$fcs)
  if (nchar(outcome)) {
    for (fc in fc_order) {
      edges[[length(edges) + 1L]] <- list(
        key = paste0("fc_out:", fc, "|", outcome), type = "fc_out", from = fc, to = outcome)
    }
  }
  edges
}

wh_diag_dir_input_id <- function(wh_id, edge_key) {
  slug <- gsub("[^A-Za-z0-9]+", "_", paste0(wh_id, "_", edge_key))
  slug <- sub("_+", "_", sub("^_|_$", "", slug))
  paste0("wh_diag_dir_", slug)
}

wh_diagram_edge_dir <- function(edge_dirs, edge_key, default_dir = "") {
  stored <- edge_dirs[[edge_key]] %||% ""
  if (nchar(stored)) return(stored)
  trimws(default_dir %||% "")
}

wh_diagram_fc_order <- function(wh, fcs) {
  wh_from <- wh$from %||% ""
  out <- unique(c(wh_from, setdiff(fcs, wh_from)))
  out[nchar(out) > 0]
}

wh_target_is_factor <- function(wh, outcomes, fac_names) {
  to_nm <- wh$to %||% ""
  nchar(to_nm) > 0 && to_nm %in% fac_names && !(to_nm %in% outcomes)
}

dedupe_ax_fc_by_from <- function(edges) {
  seen <- character(0)
  out <- list()
  for (e in edges) {
    ax <- e$from %||% ""
    if (!nchar(ax) || ax %in% seen) next
    seen <- c(seen, ax)
    out[[length(out) + 1L]] <- e
  }
  out
}

wh_fc_key_for <- function(nm, fc_all) {
  if (!nchar(nm %||% "") || !length(fc_all)) return(nm %||% "")
  if (nm %in% names(fc_all)) return(nm)
  hits <- names(fc_all)[tolower(trimws(names(fc_all))) == tolower(trimws(nm))]
  if (length(hits)) return(hits[[1L]])
  nm
}

wh_evidence_axials_for_fc <- function(wh_id, fc_nm, segs, ac_all, fc_all, wh_assignments) {
  if (!nchar(wh_id %||% "") || !nchar(fc_nm %||% "")) return(character(0))
  book_axials <- fc_all[[fc_nm]]$axials %||% character(0)
  if (!length(book_axials)) return(character(0))
  assigns <- Filter(function(a) identical(a$wh_id %||% "", wh_id), wh_assignments)
  if (!length(assigns)) return(character(0))
  wh_seg_ids <- unique(vapply(assigns, function(a) a$seg_id %||% "", character(1)))
  wh_seg_ids <- wh_seg_ids[nchar(wh_seg_ids) > 0]
  if (!length(wh_seg_ids)) return(character(0))
  found <- character(0)
  for (ax in book_axials) {
    ac_entry <- ac_all[[ax]]
    if (is.null(ac_entry)) next
    ic_nms <- ac_entry$initials %||% character(0)
    if (!length(ic_nms)) next
    for (s in segs) {
      if ((s$id %||% "") %in% wh_seg_ids && (s$initial_code %||% "") %in% ic_nms) {
        found <- c(found, ax)
        break
      }
    }
  }
  unique(found[nchar(found) > 0])
}

wh_diagram_secondary_ax_edges <- function(all_ax, primary_ax, fc_key, fc_all) {
  primary_from <- vapply(primary_ax, function(e) e$from %||% "", character(1))
  dedupe_ax_fc_by_from(Filter(function(e) {
    e_fc <- wh_fc_key_for(e$to %||% "", fc_all)
    !identical(e_fc, fc_key) && !(e$from %||% "" %in% primary_from)
  }, all_ax))
}

wh_diagram_primary_ax_edges <- function(all_ax, wh_from, fc_all, is_ff,
                                        wh_id = NULL, segs = NULL, ac_all = NULL,
                                        wh_assignments = NULL) {
  fc_key <- wh_fc_key_for(wh_from, fc_all)
  if (!is_ff) {
    return(dedupe_ax_fc_by_from(Filter(function(e) {
      identical(wh_fc_key_for(e$to %||% "", fc_all), fc_key)
    }, all_ax)))
  }
  book_axials <- fc_all[[fc_key]]$axials %||% character(0)
  evidence_axials <- if (!is.null(wh_id) && !is.null(segs))
    wh_evidence_axials_for_fc(wh_id, fc_key, segs, ac_all, fc_all, wh_assignments)
  else character(0)
  use_axials <- if (length(evidence_axials)) {
    evidence_axials
  } else if (length(book_axials)) {
    unique(vapply(
      Filter(function(e) (e$from %||% "") %in% book_axials, all_ax),
      function(e) e$from %||% "", character(1)))
  } else character(0)
  use_axials <- use_axials[nchar(use_axials) > 0]
  if (!length(use_axials)) return(list())
  lapply(use_axials, function(ax) {
    list(key = paste0("ax_fc:", ax, "|", fc_key), type = "ax_fc", from = ax, to = fc_key)
  })
}

wh_diagram_connected_fcs <- function(ax_edges, fc_out_edges) {
  fcs <- c(
    if (length(ax_edges)) vapply(ax_edges, function(e) e$to %||% "", character(1)) else character(0),
    if (length(fc_out_edges)) vapply(fc_out_edges, function(e) e$from %||% "", character(1)) else character(0)
  )
  unique(fcs[nchar(fcs) > 0])
}

wh_seg_under_axial <- function(seg, axial, ac_all) {
  ic <- seg$initial_code %||% ""
  nchar(ic) > 0 && ic %in% (ac_all[[axial]]$initials %||% character(0))
}

wh_seg_under_fc <- function(seg, fc_nm, ac_all, fc_all) {
  ic <- seg$initial_code %||% ""
  if (!nchar(ic)) return(FALSE)
  fc_key <- wh_fc_key_for(fc_nm, fc_all)
  book_ax <- fc_all[[fc_key]]$axials %||% character(0)
  if (!length(book_ax)) return(FALSE)
  any(vapply(book_ax, function(ax) ic %in% (ac_all[[ax]]$initials %||% character(0)), logical(1)))
}

read_upload_text <- function(path, filename) {
  ext <- tolower(tools::file_ext(filename))
  if (identical(ext, "docx")) {
    sm <- suppressWarnings(officer::docx_summary(officer::read_docx(path)))
    txt <- sm$text[nchar(sm$text) > 0]
    if (!length(txt)) return("")
    return(paste(txt, collapse = "\n\n"))
  }
  readr::read_file(path)
}

UNGROUPED_FOLDER <- ""

sync_intv_folders <- function(intv, intv_folder) {
  nms <- names(intv)
  out <- intv_folder %||% list()
  for (nm in nms) if (is.null(out[[nm]])) out[[nm]] <- UNGROUPED_FOLDER
  out[intersect(names(out), nms)]
}

data_item_folder <- function(nm, intv_folder) {
  trimws(intv_folder[[nm]] %||% "")
}

folder_names_from_intv <- function(intv, intv_folder) {
  nms <- names(intv)
  out <- character(0)
  for (nm in nms) {
    f <- data_item_folder(nm, intv_folder)
    if (nchar(f) && !f %in% out) out <- c(out, f)
  }
  out
}


DATA_PAGE_CHARS <- 60000
paginate_data_items <- function(nms, sizes, budget = DATA_PAGE_CHARS) {
  if (!length(nms)) return(list())
  page <- integer(length(nms))
  p <- 1L
  used <- 0
  for (i in seq_along(nms)) {
    if (used > 0 && used + sizes[i] > budget) { p <- p + 1L; used <- 0 }
    page[i] <- p
    used <- used + sizes[i]
  }
  unname(split(nms, page))
}

group_data_for_all <- function(intv, intv_folder) {
  nms <- names(intv)
  if (!length(nms)) return(list())
  folders_seen <- folder_names_from_intv(intv, intv_folder)
  groups <- list()
  ungrouped <- nms[vapply(nms, function(nm) !nchar(data_item_folder(nm, intv_folder)), logical(1))]
  if (length(ungrouped)) groups[["__ungrouped__"]] <- ungrouped
  for (f in folders_seen) {
    groups[[f]] <- nms[vapply(nms, function(nm) identical(data_item_folder(nm, intv_folder), f), logical(1))]
  }
  groups
}

complete_attr_defs <- function(defs, intv_attrs) {
  defs <- Filter(function(d) nchar(d$name %||% "") > 0, defs)
  used <- unlist(lapply(unname(intv_attrs), function(a) as.list(a)), recursive = FALSE)
  for (nm in unique(names(used))) {
    vals <- unique(unlist(used[names(used) == nm]))
    i <- Position(function(d) identical(d$name, nm), defs)
    if (is.na(i)) defs[[length(defs) + 1]] <- list(name = nm, values = sort(vals))
    else defs[[i]]$values <- c(defs[[i]]$values, setdiff(vals, defs[[i]]$values))
  }
  defs
}

DIAGRAM_EXPORT_CSS <- paste(
  ".diagram-node.factor rect { fill: #eef7ff; stroke: #7db7e8; }",
  ".diagram-node.axial rect { fill: #e8f4fc; stroke: #90caf9; }",
  ".diagram-node.outcome rect { fill: #eeeeee; stroke: #bdbdbd; }",
  ".diagram-arrow-label rect { fill: #fff; stroke: #b9c3d1; stroke-width: 1; }",
  ".diagram-node-text { font-family: sans-serif; font-size: 13px; font-weight: 700; text-anchor: middle; dominant-baseline: middle; }",
  ".diagram-node.factor .diagram-node-text { fill: #174b74; }",
  ".diagram-node.axial .diagram-node-text { fill: #1565c0; }",
  ".diagram-node.outcome .diagram-node-text { fill: #444; }",
  ".diagram-arrow-label text { font-family: sans-serif; font-size: 9.5px; font-weight: 600; fill: #2f3e52; dominant-baseline: middle; text-anchor: middle; }",
  ".diagram-count-supports { fill: #007a5a; }",
  ".diagram-count-contradicts { fill: #c25400; }",
  ".diagram-count-refines { fill: #0072b2; }",
  ".diagram-count-expands { fill: #8a3f74; }",
  ".diagram-legend { font-family: sans-serif; font-size: 11px; font-weight: 600; fill: #555; }")

make_unique_data_name <- function(base, existing_names) {
  base <- trimws(base %||% "")
  if (!nchar(base)) base <- "Data"
  if (!base %in% existing_names) return(base)
  i <- 2L
  repeat {
    cand <- paste0(base, "-", i)
    if (!cand %in% existing_names) return(cand)
    i <- i + 1L
  }
}

SAVE_FOLDER <- "qualia-saves"
LEGACY_SAVE_FOLDER <- "qualia_saves"

QUALIA_HOME <- function() getOption("qualia.home") %||% getwd()
DEFAULT_SAVE_DIR <- function() file.path(QUALIA_HOME(), SAVE_FOLDER)
LEGACY_SAVE_DIR <- function() file.path(QUALIA_HOME(), LEGACY_SAVE_FOLDER)

is_posit_cloud <- function() {
  identical(Sys.getenv("RSTUDIO_CLOUD"), "1") ||
    grepl("^/cloud/project", normalizePath(QUALIA_HOME(), winslash = "/", mustWork = FALSE))
}

resolve_save_dir <- function(path) {
  path <- trimws(path %||% "")
  if (!nchar(path)) return(DEFAULT_SAVE_DIR())
  path <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
  base <- basename(path)
  if (identical(base, LEGACY_SAVE_FOLDER)) path <- dirname(path)
  if (!identical(basename(path), SAVE_FOLDER))
    path <- file.path(path, SAVE_FOLDER)
  path
}

safe_project_slug <- function(x) {
  x <- tolower(trimws(x %||% ""))
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("-+", "-", x)
  x <- gsub("(^-+|-+$)", "", x)
  if (!nchar(x)) "project" else x
}

qualia_rds_filename <- function(project_name, when=Sys.time(), autosaved=FALSE, copy_index=1L) {
  stem <- paste0("qualia-", safe_project_slug(project_name), "-", format(when, "%Y%m%d-%H%M"))
  if (autosaved) {
    paste0(stem, if (copy_index > 1L) paste0("-", copy_index) else "", "-autosaved.rds")
  } else {
    paste0(stem, if (copy_index > 1L) paste0("-", copy_index) else "", ".rds")
  }
}

unique_qualia_rds_path <- function(save_dir, project_name, autosaved=FALSE, when=Sys.time()) {
  i <- 1L
  repeat {
    fname <- qualia_rds_filename(project_name, when=when, autosaved=autosaved, copy_index=i)
    fpath <- file.path(save_dir, fname)
    if (!file.exists(fpath)) return(fpath)
    i <- i + 1L
  }
}

label_slug <- function(x) {
  x <- chartr("çğıöşüÇĞİÖŞÜâîûÂÎÛ", "cgiosuCGIOSUaiuAIU", trimws(x %||% ""))
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  if (is.na(x)) return("")
  x <- gsub("(^-+|-+$)", "", gsub("[^a-z0-9]+", "-", tolower(x)))
  if (nchar(x) > 40) x <- sub("-[^-]*$", "", substr(x, 1, 41))
  gsub("(^-+|-+$)", "", substr(x, 1, 40))
}

labelled_rds_path <- function(path, project_name, when, label) {
  dir <- dirname(path)
  stem <- regmatches(basename(path), regexpr("^qualia-.*?-[0-9]{8}-[0-9]{4}", basename(path)))
  if (!length(stem)) stem <- sub("\\.rds$", "", qualia_rds_filename(project_name, when = when))
  lbl <- label_slug(label)
  i <- 1L
  repeat {
    nm <- paste0(stem, if (i > 1L) paste0("-", i), if (nchar(lbl)) paste0("-", lbl), ".rds")
    out <- file.path(dir, nm)
    if (!file.exists(out) || identical(normalizePath(out), normalizePath(path))) return(out)
    i <- i + 1L
  }
}

project_autosave_files <- function(dirs, project_name) {
  pat <- paste0("^qualia-", safe_project_slug(project_name), "-[0-9]{8}-[0-9]{4}(-[0-9]+)?-autosaved\\.rds$")
  unique(unlist(lapply(dirs, function(d) list.files(d, pattern = pat, full.names = TRUE)), use.names = FALSE))
}

is_autosave_filename <- function(fname) {
  grepl("^autosave_", fname) | grepl("-autosaved\\.rds$", fname)
}

ensure_save_dir <- function(path) {
  dir <- resolve_save_dir(path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  test <- file.path(dir, ".qualia_write_test")
  ok <- tryCatch({ writeLines("test", test); file.remove(test); TRUE }, error = function(e) FALSE)
  if (!ok) return(list(ok = FALSE, dir = dir, msg = "Cannot write to save directory."))
  list(ok = TRUE, dir = dir, msg = "")
}

POSIT_CLOUD      <- is_posit_cloud()
DEFAULT_SAVE_ROOT <- DEFAULT_SAVE_DIR()
VAR_SLOTS <- 15L
LINK_SLOTS <- 20L
pad_slots <- function(v, n) c(as.character(v), rep("", max(0L, n - length(v))))
fresh_slot_ids <- function(prefix, taken, k) {
  out <- character(0)
  base <- paste0(prefix, "_new_", as.integer(Sys.time()), "_")
  i <- 0L
  while (length(out) < k) {
    i <- i + 1L
    id <- paste0(base, i)
    if (!id %in% taken) out <- c(out, id)
  }
  out
}
fill_slot_ids <- function(ids, n, prefix) {
  ids <- pad_slots(ids, n)
  for (i in which(!nchar(ids) | duplicated(ids))) {
    cand <- paste0(prefix, "_", i)
    ids[i] <- if (cand %in% ids) fresh_slot_ids(prefix, ids, 1L) else cand
  }
  ids
}
if (!dir.exists(DEFAULT_SAVE_ROOT)) dir.create(DEFAULT_SAVE_ROOT, recursive = TRUE)

IC_COLORS <- c(
  "#FFD700","#FF8C94","#A8E6CF","#88D8C0","#FFD3B6","#DDA0DD",
  "#9AC8CD","#F7DC6F","#BB8FCE","#85C1E9","#F8C471","#82E0AA",
  "#F1948A","#AED6F1","#A9DFBF","#FAD7A0","#D2B4DE","#A3E4D7",
  "#F9E79F","#C8E6C9","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4",
  "#FFEAA7","#98D8C8","#FF9F43","#54A0FF","#5F27CD","#01CBC6",
  "#10AC84","#EE5A24","#C4E538","#FDA7DF","#D980FA","#9980FA",
  "#0652DD","#1289A7","#006266","#1B1464","#6F1E51","#833471",
  "#F79F1F","#A3CB38","#ED4C67","#B53471","#009432","#EA2027"
)
AC_COLORS <- c(
  "#E57373","#F06292","#BA68C8","#7986CB","#64B5F6",
  "#4DD0E1","#4DB6AC","#FFD54F","#FFB74D","#FF8A65",
  "#A1887F","#90A4AE","#AED581","#F48FB1","#9575CD",
  "#4FC3F7","#26C6DA","#26A69A","#FFA726","#EF5350"
)
LINK_DIRS <- c("increases","decreases","positively affects","negatively affects")
MEMO_TYPES <- c("General memo", "Conjecture", "Excerpt comparison", "Next data", "Reflexivity", "Big picture")
NOTEBOOK <- list(types = MEMO_TYPES, view = "wh", first = character(0),
  kinds = c("justification", "wh_memo", "nc", "verdict", "code", "note", "free"))
REASON_HEADING <- "Verdict reason"
MEMO_KINDS <- c(free = "Analytic memos", code = "Code memos", wh_memo = "WH memos", nc = "Negative cases", verdict = "Verdict reasons",
  justification = "Justifications", note = "Excerpt notes")
MEMO_VIEWS <- c(wh = "WH", code = "Code", kind = "Kind")
WH_SECTION_KINDS <- c("justification", "verdict", "nc", "free", "wh_memo")
MEMO_CHIPS <- c(free = "Analytic memos", code = "Code memos", wh_memo = "WH memos", nc = "Negative cases", verdict = "Verdicts", justification = "Justifications", note = "Excerpt notes")
MEMO_TYPE_MAP <- c("Core category candidate" = "Big picture", "Core selective code" = "Big picture", "Core variable" = "Big picture",
  Storyline = "Big picture", "Main concern" = "Big picture", Saturation = "Next data", "Analytical gap" = "Next data",
  Process = "General memo", "Next comparison" = "Next data", Comparison = "Excerpt comparison")
memo_migrate <- function(memos) {
  lapply(memos, function(m) {
    if (isTRUE(m$type %in% names(MEMO_TYPE_MAP))) m$type <- MEMO_TYPE_MAP[[m$type]]
    if (!isTRUE(m$type %in% MEMO_TYPES)) m$type <- "General memo"
    m
  })
}

note_numbers <- function(annots) {
  if (!length(annots)) return(integer(0))
  ids <- vapply(annots, function(a) as.character(a$id %||% ""), "")
  idn <- suppressWarnings(as.numeric(ids))
  o <- order(is.na(idn), idn, seq_along(annots))
  stats::setNames(seq_along(o), ids[o])
}

build_html <- function(raw, segs, icodes, acodes, fcodes, annots, show_lbl,
                       wh_assignments=list(), letters=c(ic="O", ax="A", fc="S")) {
  if (!nchar(raw)) return("")
  wh_label_html <- function(seg_id) {
    if (!show_lbl || !length(wh_assignments)) return("")
    assigned <- by_wh_num(Filter(function(x) identical(x$seg_id %||% "", seg_id), wh_assignments))
    if (!length(assigned)) return("")
    parts <- vapply(assigned, function(x) {
      wid <- x$wh_id %||% ""
      status <- x$status %||% "supports"
      if (!nchar(wid)) return("")
      status_html <- if (status %in% names(WH_STATUS_WORDS))
        paste0('<span class="', status, '">', he(status), '</span>')
      else he(status)
      paste0('<span class="code-token code-token--wh" data-role="wh" data-wh-id="', he(wid), '" tabindex="0" role="button"><span class="code-token__name">',
        he(wid), ': ', status_html, '</span></span>')
    }, character(1))
    parts <- parts[nchar(parts) > 0]
    if (!length(parts)) return("")
    paste0('<span class="wh-inline-label" data-code-type="wh" data-seg-id="',
      he(seg_id), '">', paste(parts, collapse=" "), '</span>')
  }
  ic_to_ax <- list()
  for (.an in names(acodes))
    for (.ic in acodes[[.an]]$initials) ic_to_ax[[.ic]] <- .an
  ax_to_fc <- list()
  for (.fn in names(fcodes))
    for (.an in fcodes[[.fn]]$axials) ax_to_fc[[.an]] <- .fn
  role_letters <- c(letters, note="N")
  role_names <- c(O = "Open code", I = "Initial code", A = "Axial code", S = "Selective code", F = "Focused code", N = "Excerpt note")
  code_token_html <- function(role, name, count) {
    glyph <- if (!is.na(role_letters[role]))
      paste0('<span class="code-token__role" aria-hidden="true">', role_letters[role], '</span><span class="sr-only">',
        role_names[[role_letters[[role]]]], ': </span>') else ""
    paste0('<span data-role="', role, '" class="code-token code-token--', role,
      '" title="', he(name), '" tabindex="0" role="button">',
      glyph,
      '<span class="code-token__name">', he(name), '</span>',
      '<span class="code-count">', count, '</span>',
      '</span>')
  }
  wh_attr <- function(seg_id) {
    if (!length(wh_assignments)) return("")
    assigned <- by_wh_num(Filter(function(x) identical(x$seg_id %||% "", seg_id), wh_assignments))
    if (!length(assigned)) return("")
    paste(vapply(assigned, function(x)
      paste0(x$wh_id %||% "", ":", x$status %||% "supports"), character(1)), collapse="|")
  }
  wh_memo_attr <- function(seg_id) {
    with_memo <- Filter(function(x) identical(x$seg_id %||% "", seg_id) && nchar(trimws(x$memo %||% "")), wh_assignments)
    paste(vapply(with_memo, function(x) x$wh_id %||% "", character(1)), collapse="|")
  }
  spans <- list()
  for (seg in segs) {
    ic <- seg$initial_code
    if (is.null(ic) || is.null(icodes[[ic]])) next
    col    <- icodes[[ic]]$color
    ic_cnt <- length(icodes[[ic]]$segs)
    ax     <- ic_to_ax[[ic]]
    fc     <- if (!is.null(ax)) ax_to_fc[[ax]] else NULL
    ax_cnt <- if (!is.null(ax)) length(acodes[[ax]]$initials) else NULL
    fc_cnt <- if (!is.null(fc)) length(fcodes[[fc]]$axials)   else NULL
    ct <- "initial"; cn <- ic
    an <- ax %||% ""; fn <- fc %||% ""
    if (!is.null(ax)) { ct <- "axial";   cn <- ax }
    if (!is.null(fc)) { ct <- "focused"; cn <- fc }
    lbl_html <- if (show_lbl) {
      sep     <- '<span class="code-chain-sep">&#8250;</span>'
      parts   <- c()
      if (!is.null(fc)) parts <- c(parts, code_token_html("fc", fc, fc_cnt))
      if (!is.null(ax)) parts <- c(parts, code_token_html("ax", ax, ax_cnt))
      parts <- c(parts, code_token_html("ic", ic, ic_cnt))
      paste0('<span class="code-label" data-code-type="',ct,'" data-code-name="',he(cn),
        '" data-initial-code="',he(ic),'" data-axial-code="',he(an),
        '" data-focused-code="',he(fn),
        '" data-seg-id="',seg$id,'">',
        if (!is.null(fc)) wh_label_html(seg$id) else "",
        '<span class="code-chain">', paste(parts, collapse=sep), '</span></span>')
    } else ""
    ax_col_val <- if (!is.null(ax) && !is.null(acodes[[ax]])) (acodes[[ax]]$color %||% "#aaa") else "#aaa"
    spans[[length(spans)+1]] <- list(s=seg$start,e=seg$end,ic_col=col,ax_col=ax_col_val,
                                     lbl=lbl_html,seg_id=seg$id,ic=ic,ax=ax %||% "",fc=fc %||% "")
  }
  note_n <- note_numbers(annots)
  for (ann in annots) {
    ann_lbl <- paste0('<span class="code-label" data-code-type="annotation"',
      ' data-code-name="',he(ann$note),'" data-seg-id="ann-',ann$id,
      '" data-note-excerpt="',he(substr(raw, ann$start, ann$end)),'">',
      '<span class="code-token code-token--note', if (isTRUE(ann$used)) ' used', '" tabindex="0" role="button"><span class="sr-only">Excerpt note </span>',
      '<span class="code-token__name">n', note_n[[as.character(ann$id)]],
      '</span></span></span>')
    ov_idx <- NULL
    for (i in seq_along(spans)) {
      sp <- spans[[i]]
      if (nchar(sp$ic) > 0 && sp$s <= ann$end && sp$e >= ann$start) { ov_idx <- i; break }
    }
    if (!is.null(ov_idx)) {
      spans[[ov_idx]]$lbl <- paste0(ann_lbl, spans[[ov_idx]]$lbl)
    } else {
      spans[[length(spans)+1]] <- list(s=ann$start,e=ann$end,ic_col="#f9a825",ax_col="",
                                       lbl=ann_lbl,seg_id=paste0("ann-",ann$id),ic="",ax="",fc="",
                                       note=TRUE)
    }
  }
  a_st <- if (length(annots)) vapply(annots, function(a) as.integer(a$start), 0L) else integer(0)
  a_en <- if (length(a_st)) vapply(annots, function(a) as.integer(a$end), 0L) else integer(0)
  a_id <- if (length(a_st)) vapply(annots, function(a) as.character(a$id), "") else character(0)
  emit <- function(s, e) {
    if (s > e) return("")
    if (!length(a_st) || !any(a_st <= e & a_en >= s)) return(he(substr(raw, s, e)))
    cuts <- sort(unique(c(s, e + 1L, a_st, a_en + 1L)))
    cuts <- cuts[cuts >= s & cuts <= e + 1L]
    paste(vapply(seq_len(length(cuts) - 1L), function(k) {
      a <- cuts[k]; b <- cuts[k + 1L] - 1L
      ids <- a_id[a_st <= a & a_en >= b]
      txt <- he(substr(raw, a, b))
      if (length(ids)) paste0('<span class="note-range" data-ann-ids="', paste(ids, collapse = " "), '">', txt, '</span>') else txt
    }, ""), collapse = "")
  }
  if (!length(spans)) return(emit(1L, nchar(raw)))
  spans <- spans[order(sapply(spans,"[[","s"))]
  out <- ""; pos <- 1L; n <- nchar(raw)
  for (sp in spans) {
    s <- max(sp$s,pos); e <- min(sp$e,n)
    if (s>e || s<pos) next
    if (pos<s) out <- paste0(out,emit(pos,s-1L))
    txt_class <- if (nchar(sp$fc %||% "") > 0)     "coded-text coded-text--fc"
      else if (nchar(sp$ax %||% "") > 0)           "coded-text coded-text--ax"
      else if (nchar(sp$ic %||% "") > 0)           "coded-text coded-text--ic"
      else "coded-text"
    if (isTRUE(sp$note)) txt_class <- paste(txt_class, "coded-text--note")
    out <- paste0(out,'<span class="coded-span" style="background:transparent;" data-seg-id="',
      sp$seg_id,'" data-initial-code="',he(sp$ic %||% ""),'" data-axial-code="',he(sp$ax %||% ""),
      '" data-focused-code="',he(sp$fc %||% ""),
      '" data-wh="',he(if (nchar(sp$ic %||% "")) wh_attr(sp$seg_id) else ""),
      '" data-wh-memo="',he(if (nchar(sp$ic %||% "")) wh_memo_attr(sp$seg_id) else ""),'">',sp$lbl,
      '<span class="',txt_class,'">',emit(s,e),'</span></span>')
    pos <- e+1L
  }
  if (pos<=n) out <- paste0(out,emit(pos,n))
  out
}

push_state <- function(session, rv, idx=NULL) {
  idx <- idx %||% build_code_index(rv$segs, rv$ac, rv$fc)
  session$sendCustomMessage("update_state", list(
    initial_codes = lapply(names(rv$ic), function(n) list(name=n, color=rv$ic[[n]]$color, memo=rv$ic[[n]]$memo %||% "",
      n=length(rv$ic[[n]]$segs))),
    axial_codes   = lapply(names(rv$ac), function(n) list(name=n, color=rv$ac[[n]]$color %||% "#8B5E3C", memo=rv$ac[[n]]$memo %||% "",
      n=length(idx$seg_ids_by_ax[[n]] %||% character(0)))),
    focused_codes = as.list(names(rv$fc)),
    focused_memos = lapply(names(rv$fc), function(n) list(name=n, memo=rv$fc[[n]]$memo %||% "")),
    ic_axial = unlist(lapply(rev(names(rv$ac)), function(a)
      setNames(as.list(rep(a, length(rv$ac[[a]]$initials))), rv$ac[[a]]$initials)), recursive = FALSE),
    ax_selective = unlist(lapply(rev(names(rv$fc)), function(f)
      setNames(as.list(rep(f, length(rv$fc[[f]]$axials))), rv$fc[[f]]$axials)), recursive = FALSE),
    ic_selective = if (identical(rv$coding_levels, 2L)) unlist(lapply(names(rv$fc), function(f)
      setNames(as.list(rep(f, length(rv$fc[[f]]$axials))), rv$fc[[f]]$axials)), recursive = FALSE),
    working_hypotheses = lapply(rv$working_hypotheses %||% list(), function(x)
      list(id=x$id %||% "", text=x$text %||% "")),
    nc_keys = as.list(unlist(lapply(rv$working_hypotheses %||% list(), function(x)
      if (length(rv$negative_cases[[x$key %||% ""]])) paste0(x$id, "|", names(rv$negative_cases[[x$key]]))))),
    codebook = unlist(lapply(c(ic="ic", ax="ac", fc="fc"), function(slot) {
      role <- c(ic="ic", ac="ax", fc="fc")[[slot]]
      lapply(names(rv[[slot]]), function(n) {
        rec <- rv[[slot]][[n]]
        exs <- Filter(Negate(is.null), lapply(code_examples(rec), function(id)
          Find(function(s) identical(s$id %||% "", id), rv$segs)))
        list(key=paste0(role, ":", n), examples=as.list(vapply(exs, function(s) s$id, "")),
          example_texts=as.list(vapply(exs, function(ex)
            paste0(ex$intv_id, ": \u201C", seg_coded_text(ex, rv$intv), "\u201D"), "")))
      })
    }), recursive = FALSE, use.names = FALSE)
  ))
}


fold_btn <- function(...) tags$span(class="fold-btn", role="button", tabindex="0", `aria-expanded`="true", ...)
# Tab icons from Lucide. The table-2 icon carries the Feather MIT license.
# ISC License
#
# Copyright (c) 2026 Lucide Icons and Contributors
#
# Permission to use, copy, modify, and/or distribute this software for any
# purpose with or without fee is hereby granted, provided that the above
# copyright notice and this permission notice appear in all copies.
#
# THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
# WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
# MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
# ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
# WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
# ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
# OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
#
# MIT License (table-2)
#
# Copyright (c) 2013-present Cole Bemis
#
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to deal
# in the Software without restriction, including without limitation the rights
# to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
# copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included in all
# copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.
tab_icon <- function(shapes) HTML(paste0(
  '<svg class="qualia-tab-icon" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" ',
  'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" ',
  'aria-hidden="true" focusable="false">', shapes, '</svg>'
))

ui <- fluidPage(lang = "en", title = "Qualia",
  tags$a(class="skip-link", href="#main-content", "Skip to the current tab"),
  useShinyFeedback(), useShinyjs(),
  tags$head(
    tags$style(HTML(r"---(.nav-tabs li.disabled > a { color:#6b6b6b !important; cursor:not-allowed !important; }
#app-header {
  position: sticky; top: 0; z-index: 1100;
  background: #fff; border-bottom: 1px solid #ddd;
  display: flex; align-items: center; gap: 10px;
  padding: 6px 14px; flex-wrap: nowrap; overflow-x: hidden;
}
#save-panel {
  display: flex; align-items: center; gap: 6px; flex-wrap: nowrap; flex-shrink: 0;
}
#save-panel .form-group { margin: 0; }
#save-panel .btn { white-space: nowrap; }
#save-panel .shiny-input-container > label { display:none !important; }
#save-panel .shiny-input-container input[type="text"] { display:none !important; }
#save-panel .progress { display:none !important; }
#save-panel .input-group { width:auto !important; }
#save-panel .shiny-input-container {
  pointer-events: none;
  display: inline-flex !important; align-items: center;
  margin: 0 !important; padding: 0 !important;
}
#save-panel .shiny-input-container .btn-file,
#save-panel .shiny-input-container .btn-file * { pointer-events: auto; }
#save-panel .shiny-input-container .btn-file {
  padding: 5px 10px; font-size: 12px; line-height: 1.5;
  margin: 0; white-space: nowrap;
}
.import-card-wrap { flex: 1; }
.import-card-wrap .shiny-input-container { width: 100% !important; margin: 0; }
.import-card-wrap .input-group { display: block; }
.import-card-wrap .input-group-btn { display: block; width: 100%; }
.import-card-wrap .btn-file {
  display: flex !important; flex-direction: column;
  align-items: center; justify-content: center;
  width: 100%; height: 80px; font-size: 15px;
  white-space: normal; border-radius: 4px;
  background: #fff; border: 1px solid #ccc; color: #333;
  cursor: pointer;
}
.import-card-wrap .btn-file:hover { background: #e8e8e8; }
.import-card-wrap .form-control { display: none !important; }
.btn-sample { background:#27ae60 !important; color:#fff !important; border-color:#219a52 !important; }
.btn-sample:hover, .btn-sample:focus { background:#219a52 !important; color:#fff !important; }
.btn-sample-simple { background:#dff3e6 !important; color:#1a6b3c !important; border-color:#7fc89a !important; }
.btn-sample-simple:hover, .btn-sample-simple:focus { background:#cbeccf !important; color:#14552f !important; }
:root { --header-h: 52px; --tabs-h: 42px; --tab-head-h: 42px; }
ul#tabs.nav-tabs {
  position: sticky; top: var(--header-h); z-index: 1050;
  background: #fff; margin-bottom: 0;
  border-bottom: 1px solid #ddd;
  flex-wrap: wrap; overflow-x: visible; white-space: normal;
}
#tabs > li > a > .qualia-tab-icon {
  width: 1em; height: 1em; margin-right: 4px;
  vertical-align: -0.125em; pointer-events: none;
}
.tab-head {
  position: sticky; top: calc(var(--header-h) + var(--tabs-h, 42px)); z-index: 90;
  background: #fff; border-bottom: 1px solid #e8e8e8;
  padding: 7px 0 7px; margin-bottom: 14px;
  display: flex; align-items: center; justify-content: space-between;
}
.tab-head .form-group, .tab-head .checkbox { margin: 0; }
.interview-text {
  font-family: Georgia, serif;
  font-size: 15px;
  line-height: 2;
  white-space: pre-wrap;
  padding: 14px;
  border: 2px solid #ddd;
  border-radius: 4px;
  background: #fff;
  max-height: none;
  overflow-y: visible;
  overflow-x: hidden;
  overflow-wrap: anywhere;
  box-sizing: border-box;
  user-select: text;
  -webkit-user-select: text;
}
.coded-text--note { border-bottom: 2px dotted oklch(62% 0.1 80); }
.code-token.code-token--note { padding: 0 4px; font-size: 10.5px; border-radius: 3px; cursor: pointer; }
.notes-side-panel .code-panel-body { max-height: 30vh; overflow-y: auto; }
.panel-add-btn { display: inline-flex; align-items: center; gap: 3px; padding: 0 7px 0 6px; font-size: 11px; line-height: 1.45; font-weight: 400; color: #333; background: #fff; border: 1.5px solid #8a949e; border-radius: 999px; cursor: pointer; white-space: nowrap; }
.panel-add-btn:hover { background: #f1f4f7; border-color: #6b7580; }
.panel-add-btn:focus-visible { outline: 2px solid #245f96; outline-offset: 1px; }
.note-side-row { display: flex; gap: 6px; align-items: flex-start; padding: 3px 2px; border-radius: 3px; cursor: pointer; font-size: 12px; }
.note-side-row:hover, .note-side-row:focus-visible { background: oklch(96.5% 0.004 70); }
.note-side-row:focus-visible { outline: 2px solid #245f96; }
.note-side-body { flex: 1 1 auto; line-height: 1.45; }
.note-side-body .code-token--note { margin-right: 2px; vertical-align: 1px; }
.note-side-text { min-width: 0; color: #333; }
.note-side-empty { font-size: 12px; color: #6b6b6b; }
.note-side-item { margin: 5px 0 1px; font-size: 11.5px; font-weight: 600; color: #555; }
.note-used-btn { flex: none; margin-left: auto; padding: 0 6px; border: 1px solid #d6dde5; border-radius: 999px;
  background: #f8fafc; color: #6b6b6b; font-size: 11px; line-height: 1.5; cursor: pointer; }
.note-used-btn:hover { background: #eef3f8; }
.note-used-btn.on { background: #dfeeff; border-color: #9fb9d4; color: #174b74; }
.note-side-row.used .note-side-text, .note-side-row.used .code-token--note { opacity: .5; }
.code-token--note.used { opacity: .5; }
.memo-card-bank.note-used .memo-text, .memo-card-bank.note-used .memo-quote { opacity: .55; }
#memo-panel.memo-pending .memo-panel-body { visibility: hidden; }
.memo-card-head .note-used-btn { margin-left: auto; }
.memo-card-head .note-used-btn + .memo-delete { margin-left: 4px; }
.notes-hide-used-label { margin: 0; }
.code-panel-headrow { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; margin: 0 0 4px; }
.code-panel-headrow .code-panel-head { margin: 0; }
.code-panel-headrow .form-group, .code-panel-headrow .checkbox { margin: 0; }
.code-panel.collapsed .code-panel-headrow { margin-bottom: 0; }
.code-panel-headrow .checkbox > label > input[type="checkbox"] + span, .code-panel-headrow .data-view-cb + span { gap: 4px; padding: 0 7px 0 5px; font-size: 11px; line-height: 1.45; }
.code-panel-headrow .checkbox > label > input[type="checkbox"] + span::before, .code-panel-headrow .data-view-cb + span::before { width: 10px; height: 10px; }
.notes-side-panel.hide-used .note-side-row.used, .notes-side-panel.hide-used .note-side-group.all-used { display: none; }
.notes-side-panel.hide-used .notes-n-all { display: none; }
.notes-side-panel:not(.hide-used) .notes-n-open { display: none; }
.note-side-item:first-child { margin-top: 0; }
.var-row.prov-hidden, .link-row.prov-hidden { display: none; }
.notes-side-panel:not(.hide-used) .note-side-group + .note-side-group,
.notes-side-panel.hide-used .note-side-group:not(.all-used) ~ .note-side-group:not(.all-used) { border-top: 1px solid oklch(93% 0.005 70); margin-top: 4px; padding-top: 4px; }
.coded-span {
  border-radius: 4px; padding: 1px 2px; margin: 0 1px;
  box-shadow: none;
  -webkit-box-decoration-break: clone; box-decoration-break: clone;
}
.code-label {
  display:inline;
  font-size: 9.5px; font-weight: 650;
  font-family: -apple-system,BlinkMacSystemFont,"Segoe UI",system-ui,sans-serif;
  border-radius: 4px; padding: 0 2px 1px; margin-right: 2px;
  cursor: pointer; background: oklch(97% 0.006 245);
  white-space: normal; overflow-wrap: anywhere; word-break: break-word; line-height: 1.35;
}
.code-label:hover { background: oklch(93% 0.012 245); }
.code-label span[data-role] {
  display:inline-flex;
  -webkit-box-decoration-break: clone; box-decoration-break: clone;
}
.code-chain {
  display:inline-flex; align-items:center; gap:3px; flex-wrap:wrap;
  vertical-align:1px;
}
body.two-level .code-token--ax, body.two-level .code-token--ax + .code-chain-sep { display:none; }
.code-chain-sep {
  color: oklch(50% 0.025 245); font-size:10px; font-weight:700; line-height:1;
}
.code-token {
  display:inline-flex; align-items:center; gap:4px; max-width:100%;
  border:1px solid var(--code-border, oklch(82% 0.03 245));
  background: var(--code-bg, oklch(97% 0.006 245));
  color: var(--code-fg, oklch(28% 0.025 245));
  border-radius: 4px; padding: 1px 4px 1px 2px;
  font-family: -apple-system,BlinkMacSystemFont,"Segoe UI",system-ui,sans-serif;
  font-size: 10px; font-weight: 650; line-height:1.2;
  cursor:pointer; vertical-align:baseline;
}
.code-token__role {
  display:inline-flex; align-items:center; justify-content:center;
  width:12px; height:12px; flex:0 0 auto; border-radius:3px;
  font-size:8px; font-weight:800; line-height:1; letter-spacing:0;
  background: var(--code-accent, oklch(60% 0.02 245));
  color:#fff; user-select:none;
}
.agree-head { display:flex; align-items:center; justify-content:flex-start; gap:10px; flex-wrap:wrap; }
.agree-file { min-width:0; max-width:100%; }
.agree-file .form-group, .agree-file .shiny-input-container { margin:0; width:auto; max-width:100%; }
.agree-file .input-group { display:flex; flex-wrap:nowrap; width:auto; max-width:100%; }
.agree-file .input-group-btn { width:auto; }
.agree-file .btn-file { font-size:12px; padding:4px 10px; }
.agree-file .form-control { height:28px; font-size:12px; width:200px; flex:0 1 200px; min-width:0; }
.agree-file .progress { display:none; }
.agree-summary { font-size:13px; margin:4px 0 8px; }
.agree-note { font-size:12px; color:#555; margin:4px 0 6px; }
.agree-empty { font-size:12px; color:#6b6b6b; margin:6px 0; }
.agree-level { border:1px solid #ddd; border-radius:6px; background:#fff; padding:6px 10px; margin:0 0 8px; max-width:820px; }
.agree-level > summary, .agree-section > summary { cursor:pointer; font-size:13px; }
.agree-table { font-size:12px; margin:6px 0 2px; }
.agree-table th { font-weight:600; color:#555; }
.agree-heading { margin:16px 0 6px; }
.agree-section { margin:0 0 10px; max-width:820px; }
.agree-section > summary { font-weight:600; margin-bottom:4px; }
.agree-level > summary, .agree-section > summary { list-style:none; }
.agree-level > summary::-webkit-details-marker, .agree-section > summary::-webkit-details-marker { display:none; }
.agree-level:not([open]) > summary .code-panel-arrow::before, .agree-section:not([open]) > summary .code-panel-arrow::before { content:"\25B8"; }
.agree-overview { max-width:820px; margin:0 0 10px; }
.agree-sample-btn { font-size:12px; padding:3px 10px; }
.agree-row { border:1px solid #e0e0e0; border-radius:6px; background:#fff; padding:6px 10px; margin:0 0 6px; cursor:pointer; font-size:13px; }
.agree-row:hover { background:#eef4fb; border-color:#9fb9d4; }
.agree-row:focus-visible { outline:2px solid #245f96; }
.agree-row.tab-return-last { outline:2px solid #245f96; background:#eef4fb; border-color:#9fb9d4; }
.agree-src { font-size:11px; color:#6b6b6b; margin-bottom:2px; }
.agree-row.res-settled { border-left:3px solid #007a5a; }
.agree-row.res-still { border-left:3px solid #c25400; }
.agree-res { display:flex; gap:6px; align-items:flex-start; margin-top:6px; flex-wrap:wrap; cursor:default; }
.agree-res-select { font-size:12px; height:26px; padding:0 4px; border:1px solid #ccc; border-radius:4px; background:#fff; max-width:100%; }
.agree-res-note { flex:1 1 220px; min-width:0; font-size:12px; line-height:1.4; padding:3px 6px; border:1px solid #ccc; border-radius:4px; resize:none; overflow:hidden; min-height:26px; }
.agree-res-note:focus, .agree-res-select:focus { outline:none; border-color:#245f96; }
.agree-res-summary { font-size:12px; color:#555; margin:0 0 8px; }
.agree-table tr.agree-below td.agree-k { color:#c25400; font-weight:600; }
.agree-target .form-group { margin:0; display:flex; align-items:center; gap:6px; }
.agree-target .shiny-input-container { width:auto !important; }
.agree-target label { margin:0; font-size:12px; font-weight:600; color:#555; white-space:nowrap; }
.agree-target select.form-control { height:28px; width:auto; min-width:64px; font-size:12px; padding:2px 6px; }
.agree-items .form-group { margin:4px 0 8px; }
.agree-items .control-label { font-size:12px; font-weight:600; color:#555; margin-right:8px; }
.agree-chain { display:flex; align-items:center; gap:4px; flex-wrap:wrap; font-size:12px; margin-top:4px; }
.agree-chain .code-token { cursor:inherit; }
.agree-who { font-size:11px; font-weight:600; color:#555; min-width:76px; }
.agree-sep { color:#6b6b6b; }
.agree-none { color:#6b6b6b; font-style:italic; }
.compare-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 14px; }
@media (max-width: 700px) { .compare-grid { grid-template-columns: 1fr; } }
.compare-excerpt { border: 1px solid #e3e0dc; border-radius: 6px; padding: 10px 12px; background: #fff; }
.compare-label { font-size: 11px; font-weight: 600; color: #6b6b6b; margin-bottom: 4px; }
.compare-source { font-size: 12px; margin-bottom: 6px; }
.compare-attrs { color: #6b6b6b; }
.compare-text { font-size: 13px; line-height: 1.5; white-space: pre-wrap; max-height: 50vh; overflow-y: auto; }
.compare-nav { margin-top: 6px; display: flex; gap: 6px; justify-content: flex-end; }
.saturation-panel { margin: 0 0 12px; border: 1px solid #e3e0dc; border-radius: 6px; padding: 6px 10px; background: #fff; max-width: 720px; }
.saturation-panel > summary { cursor: pointer; font-weight: 600; font-size: 13px; }
.saturation-panel .form-group { margin: 8px 0 4px; }
.saturation-chart { width: 100%; height: auto; display: block; }
.saturation-chart .sat-grid { stroke: #eceae6; stroke-width: 1; }
.saturation-chart .sat-axis { stroke: #c9c4bd; stroke-width: 1; }
.saturation-chart .sat-tick { font-size: 11px; fill: #6b6b6b; }
.saturation-chart .sat-value { font-size: 12px; font-weight: 600; fill: #3f3a35; }
.saturation-chart .sat-line { fill: none; stroke: #245f96; stroke-width: 2; stroke-linejoin: round; }
.saturation-chart .sat-dot { fill: #245f96; stroke: #fff; stroke-width: 2; }
.saturation-chart .sat-hit { fill: transparent; }
.saturation-chart .sat-hit:hover { fill: rgba(36, 95, 150, .06); }
.sat-readout, .sat-empty { font-size: 12px; color: #555; margin: 4px 0; }
.sat-table > summary { cursor: pointer; font-size: 12px; font-weight: 700; color: #3f3a35; }
.saturation-panel > summary .fa, .saturation-panel > summary svg, .sat-table > summary .fa, .sat-table > summary svg { margin-right: 5px; }
.sat-table table { font-size: 12px; max-width: 360px; margin-top: 4px; }
.memo-attrs { color: #6b6b6b; font-size: 11px; margin: -2px 0 6px; text-align: left; }
.memo-sampling-btn { border: 1px solid #d8d3cc; background: #fff; border-radius: 999px; font-size: 11px; padding: 1px 8px; color: #3f3a35; }
.memo-sampling-btn:hover { background: #f4f2ef; }
.memo-nc-btn { border: 1px solid #d8d3cc; background: #fff; border-radius: 999px; font-size: 11px; padding: 1px 8px; color: #3f3a35; margin-top: 4px; }
.memo-nc-btn:hover { background: #f4f2ef; }
input::placeholder, textarea::placeholder, .form-control::placeholder { color: #6b6b6b; opacity: 1; }
.skip-link { position: absolute; left: 8px; top: -60px; z-index: 2000; background: #245f96; color: #fff; padding: 6px 12px; border-radius: 4px; font-size: 13px; }
.skip-link:focus { top: 8px; color: #fff; outline: 2px solid #174b74; outline-offset: 2px; }
#main-content:focus { outline: none; }
.fold-btn { cursor: pointer; }
.fold-btn:focus-visible, .kbd-link:focus-visible, .memo-quote[tabindex]:focus-visible, .tree-node[tabindex]:focus-visible, .matrix-cell[tabindex]:focus-visible, .interview-text[tabindex]:focus-visible { outline: 2px solid #245f96; outline-offset: 2px; }
.diagram-arrow-label[tabindex]:focus { outline: none; }
.diagram-arrow-label[tabindex]:focus-visible rect { stroke: #245f96; stroke-width: 2.5; }
.sr-only { position: absolute; width: 1px; height: 1px; padding: 0; margin: -1px; overflow: hidden; clip: rect(0, 0, 0, 0); white-space: nowrap; border: 0; }
.code-token[tabindex]:focus-visible, .code-popup .btn:focus-visible, .code-popup summary:focus-visible { outline: 2px solid #245f96; outline-offset: 1px; }
.code-token--ic .code-token__role { background: oklch(66% 0.12 70); }
.code-token--ax .code-token__role { background: oklch(57% 0.11 248); }
.code-token--fc .code-token__role { background: oklch(50% 0.14 300); }
.code-token--ic {
  --code-bg: #fff;
  --code-border: oklch(82% 0.01 70);
  --code-fg: oklch(35% 0.01 70);
  --code-accent: oklch(72% 0.012 70);
}
.code-token--ax {
  --code-bg: #fff;
  --code-border: oklch(82% 0.01 70);
  --code-fg: oklch(28% 0.012 70);
  --code-accent: oklch(55% 0.014 60);
}
.code-token--fc {
  --code-bg: #fff;
  --code-border: oklch(82% 0.01 70);
  --code-fg: oklch(22% 0.012 70);
  --code-accent: oklch(34% 0.012 60);
}
.code-token--wh {
  --code-bg: #fff;
  --code-border: oklch(82% 0.01 70);
  --code-fg: oklch(30% 0.01 70);
  --code-accent: oklch(46% 0.012 70);
}
.code-token.code-token--wh { border-radius:999px; padding:1px 7px; }
.code-token--note {
  --code-bg: oklch(97% 0.025 92);
  --code-border: oklch(80% 0.075 88);
  --code-fg: oklch(34% 0.065 78);
  --code-accent: oklch(68% 0.1 85);
}
.code-token__name {
  min-width:0; overflow:hidden; text-overflow:ellipsis;
}
.code-count {
  color: oklch(42% 0.025 245); font-size:10px; font-weight:650;
}
.code-memo-fold {
  position:absolute; top:-1px; right:-1px; width:0; height:0; pointer-events:none;
  border-top:8px solid var(--code-accent); border-left:8px solid transparent;
  border-top-right-radius:4px;
}
.tree-node .code-token { position:relative; }
.coded-text {
  border-radius:3px; padding:0 1px;
  -webkit-box-decoration-break: clone; box-decoration-break: clone;
}
.coded-text--ic { background: oklch(93.5% 0.014 70); }
.coded-text--ax { background: oklch(93.5% 0.014 70); }
.coded-text--fc { background: oklch(93.5% 0.014 70); }
.wh-inline-label {
  margin-right:3px;
}
::highlight(qualia-sel) { background-color: Highlight; color: HighlightText; }
.code-popup {
  position: fixed; z-index: 9999;
  background: oklch(99% 0.004 245); border: 1px solid oklch(82% 0.018 245);
  border-radius: 7px; padding: 7px;
  box-shadow: 0 12px 28px oklch(28% 0.035 245 / .18);
  min-width: 280px; max-width: 380px;
}
.code-popup.code-menu-main { width: 380px; max-width: calc(100vw - 16px); box-sizing: border-box; }
.code-popup .menu-close { position: absolute; top: 9px; right: 11px; width: 22px; height: 22px; margin: 0; padding: 0;
  display: flex; align-items: center; justify-content: center; border: none; background: transparent; border-radius: 4px;
  font-size: 18px; line-height: 1; color: #6b6b6b; cursor: pointer; z-index: 1; }
.code-popup .menu-close:hover { background: oklch(93% 0.012 245); color: #333; }
.code-menu-main .menu-header { padding-right: 34px; }
.code-menu-main:not(:has(> .menu-header)) { padding-top: 30px; }
.code-popup button {
  display: block; width: 100%; margin-bottom: 3px;
  text-align: left; font-size: 12px; border-radius: 4px;
  white-space: normal;
}
.menu-header {
  padding: 6px 7px 7px; margin-bottom: 5px;
  border:1px solid oklch(88% 0.015 245);
  background:oklch(97% 0.007 245); border-radius:6px;
}
.menu-title {
  font-size:11px; font-weight:700; color:oklch(32% 0.035 245);
  margin-bottom:4px;
}
.menu-group {
  padding-top:5px; margin-top:5px; border-top:1px solid oklch(91% 0.01 245);
}
.menu-group-title {
  font-size:10px; font-weight:700; letter-spacing:.04em; text-transform:uppercase;
  color:oklch(50% 0.025 245); margin:1px 0 4px;
}
.popup-hint { font-size: 12px; color: #6b6b6b; padding: 4px 2px; font-style: italic; }
.menu-wh-excerpts { max-height:300px; overflow-y:auto; }
.menu-wh-excerpt { padding:3px 0 5px; border-bottom:1px solid oklch(93% 0.005 70); }
.menu-wh-excerpt:last-child { border-bottom:none; }
.menu-wh-excerpt .wh-inline-label { display:block; margin:0 0 3px 2px; }
.popup-hint.menu-note-excerpt { max-height:40vh; overflow-y:auto; }
.menu-note-text { font-size:12px; color:#333; padding:2px 2px 0; white-space:pre-wrap; }
.popup-hint.menu-excerpt, .popup-hint.menu-note-excerpt { font-style: normal; color: #222; }
.popup-hint.menu-excerpt {
  display:-webkit-box; -webkit-box-orient:vertical; -webkit-line-clamp:2; overflow:hidden; padding-bottom:0; margin-bottom:4px;
}
.wh-evidence-panel {
  border:1px solid oklch(88% 0.014 245);
  background:oklch(98% 0.005 245);
  border-radius:6px; padding:6px; margin-top:3px;
}
.wh-evidence-search {
  width:100%; box-sizing:border-box; margin-bottom:6px;
  padding:4px 7px; font-size:12px; border:1px solid oklch(82% 0.018 245);
  border-radius:4px; outline:none; background:oklch(99% 0.004 245);
}
.wh-assign-list { max-height: 240px; overflow-y:auto; padding-right:2px; }
.wh-assign-row {
  margin-bottom: 5px; padding:5px;
  border:1px solid oklch(90% 0.011 245); border-radius:5px;
  background:oklch(99% 0.003 245);
}
.wh-assign-head {
  display: block; font-weight: 700; text-align: left;
  margin-bottom: 4px !important; font-size: 12px; color:oklch(30% 0.04 245);
  overflow:hidden; text-overflow:ellipsis; white-space:nowrap;
}
.wh-assign-text {
  font-size:11px; line-height:1.35; color:oklch(42% 0.025 245);
  margin-bottom:5px; max-height:2.8em; overflow:hidden;
}
.wh-assign-chips { display: flex; gap: 4px; flex-wrap: wrap; margin-top:5px; margin-bottom:4px; }
.wh-evidence-actions { display:flex; gap:4px; flex-wrap:wrap; }
.wh-status-chip {
  display: inline-block !important; width: auto !important; margin: 0 !important;
  padding: 2px 8px !important; font-size: 11px !important; font-weight: 600;
}
.wh-chip-supports { background: #e3f4ee; border-color: #3aa985; color: #05563f; }
.wh-chip-contradicts { background: #fbebe1; border-color: #e08348; color: #8a3a07; }
.wh-chip-refines { background: #e5f0f8; border-color: #4c95c8; color: #0b4a78; }
.wh-chip-expands { background: #f6eaf2; border-color: #c58bb3; color: #8a3f74; }
.wh-mini-action {
  display:inline-block !important; width:auto !important; margin:0 !important;
  padding:1px 7px !important; font-size:10.5px !important;
}
.menu-evidence { margin:0; }
.menu-evidence > summary {
  cursor:pointer; list-style:none; display:block;
  font-size:12px; font-weight:normal; color:#333; line-height:1.5;
  padding:1px 5px; border:1px solid #ccc; border-radius:3px; background:#fff;
}
.menu-evidence > summary::-webkit-details-marker { display:none; }
.menu-evidence > summary:hover { background:#e6e6e6; border-color:#adadad; }
.menu-evidence-arrow { float:right; font-size:10px; opacity:.7; transition:transform .12s; }
.menu-evidence[open] > summary > .menu-evidence-arrow { transform:rotate(90deg); }
.menu-evidence[open] > summary { margin-bottom:4px; }
.wh-assign-row.wh-assigned {
  border-color: oklch(62% 0.014 70);
  background: oklch(96.5% 0.004 70);
}
.wh-status-chip.wh-chip-active {
  outline:2px solid currentColor; outline-offset:-2px; font-weight:700;
}
.code-list-tools {
  display:grid; grid-template-columns: minmax(0,1fr) auto; gap:5px;
  position:sticky; top:0; z-index:2;
  padding:0 0 6px; margin-bottom:2px;
  background:inherit;
}
.code-list-tools input,
.code-list-tools select {
  height:26px; padding:3px 6px; font-size:12px;
  border:1px solid oklch(82% 0.018 245); border-radius:4px;
  background:oklch(99% 0.004 245);
}
.interview-text.ann-focus .coded-span.ann-highlight .coded-text { background: transparent; }
.interview-text.ann-focus .ann-highlight {
  color: #222 !important;
  background: rgba(255,235,59,0.35) !important;
  border-radius: 2px;
  outline: 2px solid rgba(0,0,0,0.2);
  box-shadow: 0 0 5px rgba(0,0,0,0.12);
}
.interview-text.code-focus .coded-span.code-highlight .coded-text { background: transparent; }
.interview-text.code-focus .coded-span.code-highlight {
  opacity: 1;
  color: #222 !important;
  background: rgba(255,235,59,0.35) !important;
  border-radius: 2px;
  outline: 2px solid rgba(0,0,0,0.2);
  box-shadow: 0 0 5px rgba(0,0,0,0.12);
}
.modal-dialog {
  margin-top: 14px;
  margin-bottom: 14px;
  max-width: calc(100vw - 24px);
}
.modal {
  overflow-y: auto !important;
  z-index: 1210 !important;
}
.modal-backdrop { z-index: 1200 !important; }
.modal-content {
  max-height: calc(100vh - 28px);
  display: flex;
  flex-direction: column;
}
.modal-body {
  max-height: calc(100vh - 170px);
  overflow-y: auto;
}
.data-folder-badge {
  display: inline-block; font-size: 11px; font-weight: 600;
  color: #245f96; background: #eef4fb; padding: 2px 8px;
  border-radius: 10px; margin-left: 4px; vertical-align: middle;
}
a { color: #245f96; }
a:hover, a:focus { color: #174b74; }
.btn-primary, .btn-primary:focus, .btn-primary.focus,
.btn-primary.disabled, .btn-primary[disabled], .btn-primary.disabled:hover, .btn-primary[disabled]:hover,
.btn-primary.disabled:focus, .btn-primary[disabled]:focus { background-color: #245f96; border-color: #245f96; }
.btn-primary:hover, .btn-primary:active, .btn-primary.active, .btn-primary:active:hover, .btn-primary:active:focus,
.btn-primary.active:hover, .btn-primary.active:focus, .btn-primary:active.focus, .btn-primary.active.focus { background-color: #174b74; border-color: #174b74; }
.progress-bar { background-color: #245f96; }
.form-control:focus, .selectize-input.focus { border-color: #245f96; box-shadow: inset 0 1px 1px rgba(0,0,0,.075), 0 0 0 2px rgba(36,95,150,0.14); }
.data-browser {
  display:grid; grid-template-columns:minmax(210px, 260px) minmax(0, 1fr);
  gap:14px; align-items:start; margin-top:10px;
}
.data-browser { display:block; position:relative; }
.data-browser .data-browser-nav {
  position:absolute; top:32px; left:0; z-index:95; width:300px; max-width:90%;
  background:#fff; box-shadow:0 6px 22px rgba(0,0,0,.18);
}
.data-browser.nav-collapsed .data-browser-nav { display:none; }
.data-nav-toggle {
  border:1px solid #cfd8e3; background:#fbfcfe; color:#2f4f6f;
  border-radius:999px; padding:3px 11px; font-size:12px; line-height:1.4;
  cursor:pointer; margin-bottom:8px;
}
.data-nav-toggle:hover, .data-nav-toggle:focus {
  background:#edf4fb; border-color:#9fb9d4; outline:none;
}
.data-nav-toggle.active { background:#dfeeff; color:#174b74; border-color:#9fb9d4; }
.show-all-data-toggle {
  margin:0; font-size:12px; font-weight:normal; display:inline-flex; align-items:center; gap:4px;
}
.tab-head.data-tab-head { display:block; padding:7px 0 0; margin-bottom:8px; border-bottom:0; }
.data-tab-head .data-top-row { margin:0 0 7px; }
.data-view-pills { display:inline-flex; gap:6px; align-items:center; }
.data-item-head {
  position: sticky; top: calc(var(--header-h) + var(--tabs-h, 42px) + var(--tab-head-h, 42px)); z-index: 80;
  background:#fff; display:flex; align-items:center; gap:10px; flex-wrap:wrap;
  padding:4px 0 6px; margin-bottom:4px; border-bottom:1px solid #e8e8e8;
}
.data-pager {
  display:flex; align-items:center; justify-content:center; gap:12px;
  margin:8px 0 12px; font-size:12px; color:#555;
}
.data-ingest { margin:0 0 8px; }
.data-ingest > summary { list-style:none; }
.data-ingest > summary::-webkit-details-marker { display:none; }
.data-ingest-toggle {
  display:inline-flex; align-items:center; gap:5px; cursor:pointer;
  padding:3px 10px; border:1px solid #d6dde5; border-radius:999px;
  background:#f8fafc; color:#475569; font-size:12px;
}
.data-ingest-toggle:hover { background:#eef3f8; }
.data-ingest-summary { display:none; }
.data-top-row { display:flex; gap:6px; align-items:center; flex-wrap:wrap; margin:0 0 8px; }
.data-top.ingest-open .data-ingest-btn { background:#dfeeff; color:#174b74; border-color:#9fb9d4; }
.data-ingest-btn, .data-attrs-btn { font-family:inherit; line-height:inherit; }
.data-browser.data-files-menu { display:inline-block; margin:0; }
.data-files-menu .data-nav-toggle { margin-bottom:0; }
.data-files-menu .data-browser-nav {
  top:calc(100% + 4px); width:max-content; min-width:300px; max-width:min(560px, 90vw);
}
.data-files-menu .data-browser-nav summary { white-space:nowrap; overflow:hidden; text-overflow:ellipsis; }
.attr-help { color:#666; font-size:12px; margin:0 0 8px; }
.attr-layout { display:flex; gap:16px; align-items:flex-start; }
.attr-main { flex:1 1 auto; min-width:0; }
.attr-grid-wrap { overflow:auto; max-height:60vh; border:1px solid #ddd; border-radius:4px; }
.attr-grid { border-collapse:separate; border-spacing:0; font-size:13px; width:100%; }
.attr-grid th, .attr-grid td { border-bottom:1px solid #e6e6e6; border-right:1px solid #e6e6e6; padding:0; }
.attr-grid thead th { position:sticky; top:0; z-index:2; background:#f3f5f7; font-weight:600; text-align:left; white-space:nowrap; }
.attr-grid tbody th { position:sticky; left:0; z-index:1; background:#fff; font-weight:500; padding:4px 10px; white-space:nowrap; }
.attr-grid thead th:first-child { left:0; z-index:3; padding:4px 10px; }
.attr-col-btn { border:none; background:none; font:inherit; font-weight:600; color:#333; padding:5px 10px; width:100%; text-align:left; display:flex; justify-content:space-between; gap:8px; cursor:pointer; }
.attr-col-btn:hover, .attr-col-btn[aria-expanded="true"] { background:#e8ecf0; }
.attr-col-caret { color:#6b6b6b; }
.attr-add-th { padding:2px 6px !important; }
.attr-add-col { border:1.5px solid #8a949e; background:#fff; color:#333; border-radius:999px; font-size:11px; padding:1px 9px; white-space:nowrap; }
.attr-add-col:hover { background:#f1f4f7; }
.attr-grid td.attr-add-td { background:#fafafa; }
.attr-td { min-width:150px; }
.attr-cell.form-control { border:none; box-shadow:none; border-radius:0; height:30px; padding:4px 10px; font-size:13px; background:transparent; }
.attr-cell.form-control:focus { box-shadow:inset 0 0 0 2px #245f96; }
td.attr-missing { background:#fbf3e6; }
.attr-cell::placeholder { color:#a0753a; font-style:italic; opacity:1; }
.attr-missing-note { color:#8a5a1c; font-size:12px; margin-top:6px; }
.attr-suggest { position:fixed; z-index:1400; background:#fff; border:1px solid #c3cbd5; border-radius:4px; box-shadow:0 4px 12px rgba(0,0,0,.15); max-height:220px; overflow-y:auto; font-size:13px; padding:3px 0; }
.attr-suggest-item { padding:4px 10px; cursor:pointer; white-space:nowrap; }
.attr-suggest-item.on, .attr-suggest-item:hover { background:#e6f0fb; color:#174b74; }
.attr-suggest-add { color:#245f96; border-top:1px solid #eee; }
.attr-col-menu { position:fixed; z-index:1400; background:#fff; border:1px solid #c3cbd5; border-radius:4px; box-shadow:0 4px 12px rgba(0,0,0,.15); padding:3px 0; min-width:160px; display:flex; flex-direction:column; }
.attr-col-item { border:none; background:none; text-align:left; padding:5px 12px; font-size:13px; color:#333; }
.attr-col-item:hover, .attr-col-item:focus { background:#e6f0fb; color:#174b74; outline:none; }
.attr-col-item.attr-col-del { color:#8f1d14; border-top:1px solid #eee; }
.attr-col-item.attr-col-del:hover, .attr-col-item.attr-col-del:focus { background:#fdf1f0; color:#7a1810; }
.attr-cat-panel { flex:0 0 260px; border:1px solid #ddd; border-radius:4px; padding:8px; background:#fafbfc; }
.attr-cat-head { display:flex; justify-content:space-between; align-items:center; margin-bottom:6px; font-size:13px; }
.attr-cat-close { border:none; background:none; font-size:16px; line-height:1; color:#6b6b6b; padding:0 4px; }
.attr-cat-close:hover { color:#333; }
.attr-cat-list { display:flex; flex-direction:column; gap:3px; margin-bottom:6px; }
.attr-cat-row { display:flex; align-items:center; gap:4px; }
.attr-cat-row.attr-cat-dragging { opacity:.45; }
.attr-cat-handle { cursor:grab; color:#8a949e; font-size:11px; letter-spacing:-2px; padding:0 4px; user-select:none; }
.attr-cat-name.form-control { height:26px; padding:2px 6px; font-size:12px; flex:1 1 auto; }
.attr-cat-row-new .attr-cat-name { margin-left:19px; margin-right:52px; }
.attr-cat-n { font-size:11px; color:#6b6b6b; background:#eef1f4; border-radius:999px; padding:0 6px; min-width:22px; text-align:center; }
.attr-cat-del { border:none; background:none; color:#6b6b6b; font-size:14px; line-height:1; padding:0 4px; border-radius:999px; }
.attr-cat-del:hover { background:#fdf1f0; color:#8f1d14; }
.attr-cat-add { border:1.5px solid #8a949e; background:#fff; color:#333; border-radius:999px; font-size:11px; padding:1px 9px; }
.attr-cat-add:hover { background:#f1f4f7; }
.attr-col-btn:focus-visible, .attr-add-col:focus-visible, .attr-cat-add:focus-visible, .attr-cat-del:focus-visible, .attr-cat-close:focus-visible { outline:2px solid #245f96; outline-offset:1px; }
.attr-grid-wrap { max-height:50vh; overflow:auto; }
.attr-grid { border-collapse:collapse; font-size:12px; }
.attr-grid th, .attr-grid td { border:1px solid #e3ded6; padding:3px 6px; text-align:left; }
.attr-grid thead th { background:#f4f1ec; position:sticky; top:0; }
.attr-grid tbody th { font-weight:600; background:#faf8f5; }
.attr-grid select { min-width:120px; height:26px; padding:2px 4px; }
.data-top .data-ingest-open, .data-top.ingest-open .data-ingest-closed { display:none; }
.data-top.ingest-open .data-ingest-open { display:inline; }
.data-ingest-panel {
  border:1px solid #e2e8f0; border-radius:6px; background:#fafbfc;
  padding:10px 12px; margin:0 0 12px;
  display:grid; grid-template-columns:1fr; gap:2px;
}
.data-ingest-panel .form-group { margin-bottom:8px; }
.data-ingest-panel textarea { min-height:42px; max-height:58px; resize:vertical; }
.data-ingest-meta { display:grid; grid-template-columns:1fr 1fr; gap:0 14px; }
.data-ingest-row { display:flex; gap:8px; align-items:flex-start; }
.data-ingest-row > .form-group { flex:1 1 auto; min-width:0; }
.data-ingest-row > .btn { flex:0 0 auto; margin-top:25px; }
.data-ingest-panel .shiny-file-input-progress { height:4px; margin:3px 0 0; }
.data-browser-nav {
  border:1px solid #dfe6ee; border-radius:6px; background:#f8fafc;
  max-height:calc(100vh - var(--header-h, 56px) - var(--tabs-h, 42px) - var(--tab-head-h, 42px) - 36px);
  overflow-y:auto; padding:6px;
}
.data-browser-nav details { border-bottom:1px solid #e7edf4; padding:4px 0; }
.data-nav-caret { font-size:10px; margin-left:2px; }
.code-panel-head { margin:0 0 4px; font-weight:bold; cursor:pointer; user-select:none; }
.code-panel-arrow::before { content:"\25BE"; display:inline-block; width:12px; color:#6b6b6b; }
.code-panel.collapsed .code-panel-arrow::before { content:"\25B8"; }
.code-panel.collapsed .code-panel-head { margin-bottom:0; }
.code-panel.collapsed .code-panel-body { display:none; }
.code-panel.collapsed .concept-diagram { min-height:0; padding-bottom:0; }
.code-panel.collapsed .diagram-download-menu { display:none; }
.data-browser-nav details:last-child { border-bottom:0; }
.data-browser-nav summary {
  cursor:pointer; font-weight:700; font-size:12px; color:#40566d;
  padding:5px 6px; border-radius:4px;
}
.data-browser-nav summary:hover { background:#edf4fb; }
.data-file-row { display:flex; align-items:center; gap:4px; border-radius:4px; }
.data-file-row.data-drag-over { outline:2px dashed #7fb2df; background:#eef7ff; }
.data-file-drag {
  border:0; background:transparent; color:#8a97a8; padding:4px 3px;
  cursor:grab; font-size:13px; line-height:1;
}
.data-file-drag:active { cursor:grabbing; }
.data-file-btn {
  display:block; flex:1; min-width:0; border:0; background:transparent; text-align:left;
  padding:5px 7px; border-radius:4px; color:#2f4f6f; font-size:12px;
  overflow:hidden; text-overflow:ellipsis; white-space:nowrap;
  cursor:pointer;
}
.data-file-btn:hover, .data-file-btn:focus { background:#eef4fb; outline:none; }
.data-file-btn.active { background:#dfeeff; color:#174b74; font-weight:700; }
.data-browser-nav summary.data-drag-over {
  outline:2px dashed #7fb2df; background:#eef7ff;
}
.data-file-meta { color:#667085; font-size:11px; margin-left:4px; font-weight:400; }
.data-browser-main { min-width:0; }
.data-meta-grid .form-group { margin-bottom: 10px; }
.data-meta-help { font-size: 12px; color: #667085; margin: 2px 0 0; }
.coding-sidebar {
  position: fixed;
  top: calc(var(--header-h, 56px) + var(--tabs-h, 42px));
  right: 18px;
  width: calc((100vw - 54px) * 0.3333);
  min-width: 280px;
  max-width: 420px;
  max-height: calc(100vh - var(--header-h, 56px) - var(--tabs-h, 42px) - 10px);
  overflow-y: auto;
  padding-right: 2px;
  z-index: 80;
}
@media (max-width: 991px) {
  .data-browser { grid-template-columns:1fr; }
  .data-ingest-panel { grid-template-columns:1fr; }
  .data-browser-nav { max-height:260px; }
  .coding-sidebar {
    position: static;
    width: auto;
    min-width: 0;
    max-width: none;
    max-height: none;
    overflow: visible;
    padding-right: 0;
  }
}
.tree-block {
  margin-bottom: 10px;
  padding: 9px 11px;
  border: 1px solid #ddd;
  border-left: 3px solid oklch(34% 0.012 60);
  background: #fff;
  border-radius: 6px;
}
.tree-block.tree-unassigned {
  border-color: #e3e3e3;
  border-left: 3px solid oklch(85% 0.008 245);
  background: #fff;
  opacity: 0.82;
}
.tree-add-btn .memo-chip-role { width:14px; height:14px; font-size:9px; }
.tree-add-n { color:#6b6b6b; }
.coding-sidebar .side-tree-panel .code-panel-headrow { column-gap:4px; }
.coding-sidebar .side-tree-panel .code-panel-headrow .tree-add-btn { gap:3px; }
.tree-node   { display:inline-flex; cursor:pointer; user-select:none; }
.tree-node .code-token { font-size:11px; padding:1px 6px; }
.ic-node, .ax-node, .fc-node { cursor:pointer; user-select:none; }
.ic-node:hover, .ax-node:hover, .fc-node:hover { filter:none; }
.pin-example-btn { float:right; border:0; background:none; font-size:11px; color:#8a7f73; padding:0 2px; cursor:pointer; }
.pin-example-btn:hover, .pin-example-btn.on { color:#7a5a00; font-weight:700; }
.tree-cb-label { font-size:12px; color:#555; display:block; margin:6px 0 3px; font-weight:600; }
.tree-cb-example { font-size:12px; color:#333; background:#faf8f5; border:1px dashed #cfc7bc; border-radius:4px; padding:6px 8px; }
.tree-cb-example-item + .tree-cb-example-item { margin-top:6px; padding-top:6px; border-top:1px dashed #e0d9cf; }
.tree-snippet-card {
  background:#fff; border:1px solid #e0e0e0; border-radius:5px;
  padding:6px 10px; margin-bottom:7px; font-size:12px; line-height:1.55;
}
.tree-snip-src { font-size:11px; color:#6b6b6b; margin-bottom:3px; }
.tree-wh-line { font-size:11px; margin-bottom:3px; }
.tree-wh-line:empty { display:none; }
body.two-level #new_ac_btn { display:none; }
.coding-sidebar .code-panel-headrow .tree-add-btn { height:18px; padding:0 7px 0 5px; gap:4px; font-size:11px; }
.coding-sidebar { scroll-padding-top: 72px; }
.coding-sidebar .side-sticky { position: sticky; top: 0; z-index: 3; background: inherit; margin: -8px -8px 0; padding: 8px 8px 2px; }
.coding-sidebar .side-sticky .code-list-tools { margin-bottom: 4px; }
.code-panel.collapsed .side-sticky .code-list-tools { display:none; }
.coding-sidebar .notes-side-panel .code-panel-body { max-height: none; overflow: visible; }
body.tree-drag-fold .side-tree .tree-block > .tree-ul > li:not(.tree-drag-src),
body.tree-drag-fold .side-tree .tree-drag-src > .tree-ul,
body.tree-drag-fold .side-tree .tree-block.tree-unassigned:not(:has(.tree-drag-src)) { display:none; }
.side-tree-tools { display:flex; flex-wrap:wrap; align-items:center; }
.side-tree-tools > #tree_filter, .side-tree-tools > .search-wrap { flex:1 1 140px; min-width:0; }
.side-tree-tools .form-group, .side-tree-tools .checkbox { margin:0; }
.side-tree-tools .checkbox > label > input[type="checkbox"] + span { gap:4px; padding:0 7px 0 5px; font-size:11px; line-height:1.45; }
.side-tree-tools .checkbox > label > input[type="checkbox"] + span::before { width:10px; height:10px; }
.side-tree .tree-block { padding:5px 7px; margin-bottom:6px; }
.side-tree .tree-ul { padding-left:12px; }
.side-tree .tree-ul li { padding-left:8px; margin:2px 0; }
.side-tree .tree-node-row [data-drag-target-ax], .side-tree .tree-node-row [data-drag-target-fc] { cursor:pointer; }
.tree-node-row.tree-new-code { outline:2px solid #245f96; outline-offset:1px; background:#eef4fb; }
.tree-snippet-card > .menu-evidence { margin-top:5px; cursor:default; }
.tree-snip-text { color:#444; }
.tree-snip-coded { background: oklch(93.5% 0.014 70); border-radius:3px; padding:0 1px; color:#222; -webkit-box-decoration-break: clone; box-decoration-break: clone; }
.tree-node-row { display:flex; align-items:center; gap:5px; flex-wrap:wrap; vertical-align:middle; border-radius:4px; padding:1px 3px; }
.tree-node-row:hover { background: oklch(97% 0.01 245); }
.tree-node[data-code-type] { cursor:pointer; }
.tree-node[data-code-type]:hover .code-token { background:oklch(94% 0.018 245); }
.tree-block.tree-collapsed > .tree-ul { display:none; }
.tree-toggle { border:0; background:none; padding:0 4px 0 0; cursor:pointer; color:#6b6b6b; font-size:12px; line-height:1; }
.tree-toggle::before { content:"\25BE"; }
.tree-block.tree-collapsed .tree-toggle::before { content:"\25B8"; }
.tree-block.tree-filter-hidden,
.tree-ul li.tree-filter-hidden { display:none !important; }
.tree-search-hit .code-token { outline:2px solid oklch(76% 0.08 245 / .42); outline-offset:1px; }
#tree-memo-box { padding:10px 14px 4px; }
#tree-pane-chain { margin-bottom:8px; }
.code-popup .btn-danger { background:#fdf1f0; color:#8f1d14; border-color:#f1c9c4; }
.code-popup .btn-danger:hover, .code-popup .btn-danger:focus, .code-popup .btn-danger:active { background:#f9e1de; color:#7a1810; border-color:#e8b4ae; }
#tree-pane-chain:empty { display:none; }
.search-wrap { position:relative; display:block; min-width:0; }
.search-wrap > input { width:100%; box-sizing:border-box; padding-right:24px !important; margin-bottom:0 !important; }
.search-wrap:has(> .wh-evidence-search) { margin-bottom:6px; }
.memo-panel-tools .search-wrap { order:2; flex:1; }
.search-clear { position:absolute; right:3px; top:50%; transform:translateY(-50%); display:flex; align-items:center; justify-content:center; width:18px; height:18px; padding:0; border:none; border-radius:50%; background:transparent; color:#6b6b6b; font-size:15px; line-height:1; cursor:pointer; }
.search-clear:hover { background:#eef0f3; color:#333; }
.search-clear:focus-visible { outline:2px solid #245f96; outline-offset:1px; }
.search-wrap > input:placeholder-shown + .search-clear { display:none; }
.memo-link-opt { display:flex; align-items:center; gap:5px; }
.memo-link-item { display:inline-flex; align-items:center; gap:4px; }
.tree-memo-label { font-size:12px; font-weight:700; color:#174b74; display:block; margin-bottom:4px; }
.tree-pane { display:none; }
.tree-pane.active { display:block; padding:10px 14px; }
.tree-memo-input { width:100%; box-sizing:border-box; min-height:54px; background:#fff; padding:8px; font-size:13px; border:1px solid #ccc; border-radius:4px; resize:vertical; font-family:inherit; overflow:hidden; }
.tree-memo-input:focus { border-color:#245f96; outline:none; }
#tree-preview-panel {
  position: fixed; top: calc(var(--header-h) + var(--tabs-h, 42px)); right: -410px;
  width: 370px; max-height: calc(100vh - var(--header-h) - var(--tabs-h, 42px)); overflow-y: auto; scrollbar-gutter: stable;
  background: #f3f6f9; border: 1px solid #c9d6e3; border-left: 3px solid #245f96; border-right: none;
  box-shadow: -4px 0 20px rgba(0,0,0,0.10);
  z-index: 700; border-radius: 6px 0 0 6px;
  transition: right 0.22s ease;
}
#tree-preview-panel.open { right: 0; }
body.memo-open #tree-preview-panel.open { right: 480px; }
#memo-panel {
  display: none; position: fixed; top: calc(var(--header-h) + 42px); right: 0;
  width: 480px; max-width: 100%; height: calc(100vh - var(--header-h) - 42px);
  flex-direction: column; background: #fff; border-left: 3px solid #766B5D;
  box-shadow: -4px 0 20px rgba(0,0,0,0.15); z-index: 720; border-radius: 6px 0 0 6px;
}
#memo-panel.open { display: flex; }
:root { --side-w: clamp(min(480px, 45vw), 30vw, 600px); }
.tab-pane[data-value="t6"], #wh_panel_ui { --shiny-fade-opacity: 1; }
@media (min-width: 768px) {
  .tab-pane[data-value="t3"] > .row > .col-sm-8,
  .tab-pane[data-value="t6"] > .row > .col-sm-7 { width: calc(100% - var(--side-w)); }
  .tab-pane[data-value="t3"] > .row > .col-sm-4,
  .tab-pane[data-value="t6"] > .row > .col-sm-5 { width: var(--side-w); }
  body:not(.memo-open) .tab-pane[data-value="t3"] .data-tab-head,
  body.memo-beside .tab-pane[data-value="t3"] .data-tab-head { margin-right: var(--beside-w, var(--side-w)); }
  .coding-sidebar { position: fixed; right: 15px; width: calc(var(--side-w) - 30px); min-width: 0; max-width: none;
    max-height: calc(100vh - var(--header-h, 56px) - var(--tabs-h, 42px) - 10px); overflow-y: auto; padding-right: 2px; }
  #memo-panel { width: var(--side-w); }
  #tree-preview-panel { width: var(--side-w); right: calc(-1 * var(--side-w) - 40px); }
  #tree-preview-panel.open { right: 0; }
  body.memo-open #tree-preview-panel.open { right: var(--side-w); }
  #tree-preview-panel.open.side-origin { right: var(--side-w); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) { --beside-w: var(--side-w); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])):has(#tree-preview-panel.open) { --beside-w: min(var(--side-w), calc((100vw - 16px) / 3)); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) #memo-panel { width: var(--beside-w); right: var(--beside-w); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])):has(#tree-preview-panel.open.side-origin) #memo-panel { right: calc(2 * var(--beside-w)); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) #tree-preview-panel.open { width: var(--beside-w); right: calc(2 * var(--beside-w)); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) #tree-preview-panel.open.side-origin { right: var(--beside-w); }
  body.memo-beside:has(#tree-preview-panel.open.table-origin) #memo-panel { right: var(--side-w); }
  body.memo-beside #tree-preview-panel.open.table-origin { right: 0; }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) .coding-sidebar { width: calc(var(--beside-w) - 30px); }
  body.memo-beside:has(.tab-pane.active:is([data-value="t3"], [data-value="t6"])) .tab-pane[data-value="t6"] > .row > .col-sm-5 > * { max-width: calc(var(--beside-w) - 30px); margin-left: auto; }
}
#memo_nb_btn { background: #F1EEE9; border-color: #C8BFB2; color: #574E43; }
#memo_nb_btn:hover, #memo_nb_btn:focus { background: #E7E2DA; border-color: #766B5D; color: #574E43; }
#memo_nb_btn:focus-visible { outline: 2px solid #766B5D; outline-offset: 2px; }
#memo_nb_btn.memo-open { background: #766B5D; border-color: #766B5D; color: #fff; }
#memo_nb_btn.memo-open:hover, #memo_nb_btn.memo-open:focus { background: #665C4F; border-color: #574E43; color: #fff; }
.memo-panel-head { display: flex; align-items: center; gap: 8px; padding: 9px 14px; background: #F1EEE9; border-bottom: 1px solid #C8BFB2; }
.memo-panel-head h5 { margin: 0; flex: 1; font-weight: 600; font-size: 14px; color: #574E43; }
.memo-hist-btn { border: 1.5px solid #766B5D; background: #fff; color: #3f3a35; border-radius: 4px; font-size: 18px; font-weight: 800; line-height: 1; padding: 0 10px 2px; cursor: pointer; }
.memo-hist-btn:hover:not(:disabled) { background: #E7E2DA; }
.memo-hist-btn:disabled { opacity: .35; cursor: default; }
.memo-hist-btn:focus-visible { outline: 2px solid #766B5D; outline-offset: 1px; }
#memo-new { background: #766B5D; border-color: #766B5D; color: #fff; }
#memo-new:hover, #memo-new:focus, #memo-new:active { background: #665C4F; border-color: #574E43; color: #fff; }
#memo-new:focus-visible { outline: 2px solid #766B5D; outline-offset: 2px; }
#memo-close { border: none; background: none; font-size: 20px; line-height: 1; color: #555; padding: 0 2px; }
.memo-panel-tools { display: flex; flex-wrap: wrap; gap: 6px 8px; padding: 8px 14px; border-bottom: 1px solid #e6e6e6; }
#memo_tools_ui { display: contents; }
.memo-group { order: 1; display: flex; align-items: center; gap: 6px; }
.memo-group-label { font-size: 12px; color: #666; }
.memo-group-switch { display: inline-flex; border: 1px solid #c8c8c8; border-radius: 5px; overflow: hidden; }
.memo-group-btn { border: none; border-left: 1px solid #ddd; background: #fff; font-size: 12px; padding: 3px 11px; color: #444; }
.memo-group-btn:first-child { border-left: none; }
.memo-group-btn:hover { background: #F7F5F2; }
.memo-group-btn:focus-visible { outline: 2px solid #766B5D; outline-offset: -2px; }
.memo-group-btn.active { background: #F1EEE9; color: #574E43; font-weight: 600; box-shadow: inset 0 0 0 1px #C8BFB2; }
.memo-panel-tools .memo-search { order: 2; }
.memo-chips { order: 3; display: flex; flex-wrap: wrap; gap: 4px; width: 100%; }
.memo-chip-filter { border: 1px solid #c8c8c8; border-radius: 999px; background: #fff; font-size: 12px; padding: 1px 6px; color: #333; }
.memo-chip-filter:hover { background: #F7F5F2; }
.memo-chip-filter:focus-visible { outline: 2px solid #766B5D; outline-offset: 1px; }
.memo-chip-filter.empty { color: #6b6b6b; }
.memo-chip-filter.active { background: #F1EEE9; border-color: #C8BFB2; color: #574E43; }
.memo-chip-count { color: #6b6b6b; margin-left: 2px; }
.memo-chip-filter.active .memo-chip-count { color: #574E43; }
.memo-show-empty-label { order: 4; display: flex; align-items: center; gap: 5px; width: 100%; margin: 0; font-size: 12px; font-weight: 400; color: #555; }
.memo-panel-tools .memo-show-empty { flex: none; width: 13px; height: 13px; margin: 0; }
.memo-hide-used-label { order: 4; display: none; margin: 0; }
#memo-panel.notes-filter .memo-hide-used-label { display: inline-flex; }
#memo-panel .memo-hide-used + span { gap: 4px; padding: 0 7px 0 5px; font-size: 11px; line-height: 1.45; }
#memo-panel .memo-hide-used + span::before { width: 10px; height: 10px; }
.memo-panel-tools select, .memo-panel-tools input { flex: 1; min-width: 0; height: 28px; font-size: 12.5px; border: 1px solid #ccc; border-radius: 4px; padding: 2px 6px; background: #fff; }
.memo-panel-body { flex: 1; overflow-y: auto; padding: 10px 14px 16px; }
.memo-empty { color: #666; font-size: 13px; margin: 6px 0; }
.memo-card { border: 1px solid #ddd; border-radius: 6px; padding: 8px 10px; margin-bottom: 10px; background: #fff; }
.memo-card.memo-dragging { opacity: 0.45; }
#memo-panel .memo-card:hover, #memo-panel .memo-card.memo-card-worked { background: #eef4fb; border-color: #9fb9d4; }
.memo-card-head { display: flex; align-items: flex-start; gap: 6px; margin-bottom: 6px; }
.memo-card-head .memo-type, .memo-card-head .memo-delete, .memo-card-head .memo-drag-handle { margin-top: 2px; }
.memo-drag-handle { color: #6b6b6b; cursor: grab; user-select: none; font-size: 14px; line-height: 1.2; padding: 1px 3px; border-radius: 3px; }
.memo-drag-handle:hover { background: #f2f4f7; color: #555; }
.memo-title { flex: 1; min-width: 0; min-height: 26px; font-size: 13px; font-weight: 600; line-height: 1.35; border: 1px solid transparent; border-radius: 4px; padding: 3px 4px; resize: none; overflow: hidden; }
.memo-title:hover, .memo-title:focus { border-color: #ccc; outline: none; }
.memo-delete { border: none; background: none; color: #6b6b6b; font-size: 16px; line-height: 1; padding: 0 3px; white-space: nowrap; }
.memo-delete.armed { color: #b71c1c; font-size: 12px; font-weight: 600; }
.memo-type { flex: none; max-width: 190px; height: 22px; font-size: 11.5px; border: 1px solid #ddd3e3; border-radius: 999px; background: #f6f1f8; color: #5d3a6e; padding: 0 4px 0 8px; }
.memo-text { display: block; width: 100%; min-height: calc(1.45em + 12px); font-size: 13px; line-height: 1.45; border: 1px solid #ddd; border-radius: 4px; padding: 5px 7px; resize: vertical; }
.memo-links { display: flex; flex-wrap: wrap; gap: 4px; align-items: center; margin-top: 6px; }
.memo-chip { display: inline-flex; align-items: center; gap: 4px; max-width: 100%; font-size: 11.5px; line-height: 1.4; background: #f5f4f2; border: 1px solid #e0ddd8; border-radius: 4px; padding: 1px 5px; }
.memo-chip-role { display: inline-flex; align-items: center; justify-content: center; width: 12px; height: 12px; flex: 0 0 auto; border-radius: 3px; font-size: 8px; font-weight: 800; line-height: 1; color: #fff; background: oklch(60% 0.02 245); user-select: none; }
.memo-chip-code { align-items: flex-start; }
.memo-chip-code .memo-chip-role { margin-top: 2px; }
.memo-chip-code .memo-chip-x { align-self: flex-start; }
.memo-chip-role.memo-role-ic { background: oklch(66% 0.12 70); }
.memo-chip-role.memo-role-ax { background: oklch(57% 0.11 248); }
.memo-chip-role.memo-role-fc { background: oklch(50% 0.14 300); }
.memo-chip-role.memo-role-note { width: auto; min-width: 12px; padding: 0 3px; background: oklch(60% 0.11 80); }
.memo-card-bank .memo-delete { margin-left: auto; }
.memo-chip-wh { border-radius: 999px; font-weight: 600; }
.memo-chip-seg, .memo-chip-code { cursor: pointer; }
.memo-chip-code:hover { background: #F1EEE9; }
.memo-chip-seg:hover { background: #F1EEE9; }
.memo-chip.memo-chip-seg { background: none; border: none; padding: 1px 0; align-items: flex-start; line-height: 1.5; font-size: 12px; }
.memo-seg-src { font-size: 11px; color: #6b6b6b; }
.memo-chip-x { border: none; background: none; color: #6b6b6b; padding: 0 1px; font-size: 13px; line-height: 1; }
.memo-link-btn { border: none; background: none; color: #766B5D; font-size: 11.5px; padding: 1px 3px; }
.memo-link-btn:focus-visible { outline: 2px solid #766B5D; outline-offset: 1px; border-radius: 3px; }
.memo-link-btn:hover { text-decoration: underline; }
.memo-time { color: #6b6b6b; font-size: 11px; margin-top: 4px; }
.memo-section-title { margin: 12px 0 6px; padding-bottom: 3px; border-bottom: 1px solid #e6e6e6; font-size: 12.5px; font-weight: 700; line-height: 1.35; color: #444; }
.memo-section:first-child .memo-section-title { margin-top: 0; }
.memo-section-title { display: flex; gap: 5px; cursor: pointer; user-select: none; }
.memo-section-title:hover { color: #574E43; }
.memo-section-arrow::before { content: "\25BE"; color: #6b6b6b; }
.memo-section.collapsed .memo-section-arrow::before { content: "\25B8"; }
.memo-section.collapsed > .memo-card { display: none !important; }
.memo-section.collapsed > .memo-section { display: none !important; }
.memo-subsection { margin-left: 10px; }
.memo-subsection > .memo-section-title { margin-top: 8px; font-size: 12px; font-weight: 600; border-bottom-style: dashed; }
.memo-card-bank { background: #fbfbfa; }
.memo-kind { font-size: 11.5px; font-weight: 600; color: #766B5D; white-space: nowrap; }
.memo-about { display: flex; flex-wrap: wrap; align-items: center; gap: 4px; min-width: 0; font-size: 11.5px; color: #555; }
.memo-quote { margin-top: 5px; font-size: 12px; line-height: 1.5; color: #222; cursor: pointer; border-radius: 3px; }
.memo-quote:hover { background: #F1EEE9; color: #333; }
.memo-two-lines { display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical; overflow: hidden; min-width: 0; }
.memo-about .wh-status-pill, .memo-about .wh-verdict-tag { margin: 0; }
.memo-link-form { min-height: 360px; }
#tree-preview-header {
  position: sticky; top: 0; z-index: 1;
  background: #e6eef6; padding: 9px 14px;
  border-bottom: 1px solid #c9d6e3;
  display: flex; align-items: center; justify-content: space-between;
}
#tree-preview-title { font-size: 14px; font-weight: 700; color: #174b74; margin: 0; flex: 1; }
#tree-preview-close {
  background: none; border: none; cursor: pointer;
  font-size: 20px; color: #666; padding: 0 2px; line-height: 1;
}
#tree-preview-close:hover { color: #c00; }
#tab-return-btn { display:none; position:fixed; left:16px; bottom:16px; z-index:1000; padding:7px 14px;
  border:1px solid #245f96; border-radius:999px; background:#245f96; color:#fff; font-size:13px; font-weight:600;
  box-shadow:0 4px 14px rgba(0,0,0,.15); cursor:pointer; }
#tab-return-btn.show { display:inline-block; }
#tab-return-btn:hover { background:#174b74; }
.tree-snippet-card.tab-return-last, .wh-evidence-card.tab-return-last { outline:2px solid #245f96; outline-offset:1px; background:#eef4fb; border-color:#9fb9d4; }
.code-tbl td.tbl-link-cell { cursor:pointer; }
.code-tbl td.tbl-link-cell:hover { background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.code-tbl td.memo-src, .code-tbl .tbl-wh.memo-src, .code-tbl .tbl-nc.memo-src { background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.tbl-seg:focus-visible, .tbl-code:focus-visible, .tbl-wh:focus-visible, .tbl-data:focus-visible, .tbl-nc:focus-visible { outline:2px solid #245f96; }
.code-tbl .tbl-wh { cursor:pointer; }
.code-tbl .tbl-nc { cursor:pointer; color:#c8324b; font-style:italic; }
.code-tbl .tbl-nc:hover { background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.code-tbl td:not(.tbl-link-cell) .tbl-wh:hover { background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.code-tbl td.tab-return-last { outline:2px solid #245f96; outline-offset:-2px; background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.code-tbl .tbl-wh.tab-return-last, .code-tbl .tbl-nc.tab-return-last { outline:2px solid #245f96; background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.checkbox > label, label.show-all-data-toggle, label.memo-show-empty-label { position: relative; padding-left: 0 !important; margin-bottom: 0; cursor: pointer; }
.checkbox > label > input[type="checkbox"], .data-view-cb, #memo-panel .memo-show-empty {
  position: absolute !important; opacity: 0; width: 1px !important; height: 1px !important; margin: 0 !important; pointer-events: none;
}
.checkbox > label > input[type="checkbox"] + span, .data-view-cb + span, .memo-show-empty + span {
  display: inline-flex; align-items: center; gap: 6px; padding: 3px 11px 3px 8px; border: 1px solid #c3cbd5; border-radius: 999px;
  background: #fff; color: #333; font-size: 12px; font-weight: 400; line-height: 1.5; white-space: nowrap; user-select: none; cursor: pointer;
}
.checkbox > label > input[type="checkbox"] + span::before, .data-view-cb + span::before, .memo-show-empty + span::before {
  content: ""; flex: none; width: 12px; height: 12px; box-sizing: border-box; border: 1.5px solid #8a949e; border-radius: 3px; background: #fff;
}
.checkbox > label:hover > span, label.show-all-data-toggle:hover > span, label.memo-show-empty-label:hover > span { background: #f3f6f9; }
.checkbox > label > input[type="checkbox"]:checked + span, .data-view-cb:checked + span, .memo-show-empty:checked + span {
  background: #e6f0fb; border-color: #245f96; color: #174b74;
}
.checkbox > label > input[type="checkbox"]:checked + span::before, .data-view-cb:checked + span::before, .memo-show-empty:checked + span::before {
  border-color: #245f96; background: #245f96 url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 12 12'%3E%3Cpath d='M2.6 6.3l2.2 2.2 4.6-5' fill='none' stroke='white' stroke-width='1.9' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E") center / 10px no-repeat;
}
.audit-tools .checkbox-inline, .agree-items .checkbox-inline { position: relative; padding-left: 0; margin: 0 4px 0 0; }
.audit-tools .checkbox-inline > input[type="checkbox"], .agree-items .checkbox-inline > input[type="checkbox"] { position: absolute; opacity: 0; width: 1px; height: 1px; margin: 0; pointer-events: none; }
.audit-tools .checkbox-inline > input[type="checkbox"] + span, .agree-items .checkbox-inline > input[type="checkbox"] + span {
  display: inline-flex; align-items: center; gap: 6px; padding: 3px 11px 3px 8px; border: 1px solid #c3cbd5; border-radius: 999px;
  background: #fff; color: #333; font-size: 12px; font-weight: 400; line-height: 1.5; white-space: nowrap; user-select: none; cursor: pointer;
}
.audit-tools .checkbox-inline > input[type="checkbox"] + span::before, .agree-items .checkbox-inline > input[type="checkbox"] + span::before {
  content: ""; flex: none; width: 12px; height: 12px; box-sizing: border-box; border: 1.5px solid #8a949e; border-radius: 3px; background: #fff;
}
.audit-tools .checkbox-inline:hover > span, .agree-items .checkbox-inline:hover > span { background: #f3f6f9; }
.audit-tools .checkbox-inline > input[type="checkbox"]:checked + span, .agree-items .checkbox-inline > input[type="checkbox"]:checked + span { background: #e6f0fb; border-color: #245f96; color: #174b74; }
.audit-tools .checkbox-inline > input[type="checkbox"]:checked + span::before, .agree-items .checkbox-inline > input[type="checkbox"]:checked + span::before { border-color: #245f96; background: #245f96 url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 12 12'%3E%3Cpath d='M2.6 6.3l2.2 2.2 4.6-5' fill='none' stroke='white' stroke-width='1.9' stroke-linecap='round' stroke-linejoin='round'/%3E%3C/svg%3E") center / 10px no-repeat; }
.audit-tools .checkbox-inline > input[type="checkbox"]:focus-visible + span, .agree-items .checkbox-inline > input[type="checkbox"]:focus-visible + span { outline: 2px solid #245f96; outline-offset: 2px; }
.tree-snippet-card[data-seg-id] { cursor: pointer; }
.tree-snippet-card[data-seg-id]:hover, .wh-evidence-card:hover { background: #eef4fb; border-color: #9fb9d4; }
.wh-assign-row.memo-src, .tree-snippet-card.memo-src, .code-popup .btn.memo-src { background: #eef4fb; border-color: #9fb9d4; }
.checkbox > label > input[type="checkbox"]:focus-visible + span, .data-view-cb:focus-visible + span, .memo-show-empty:focus-visible + span { outline: 2px solid #245f96; outline-offset: 2px; }
.fc-node     { background:transparent; border:none; font-weight:bold; }
.tree-ul     { list-style:none; padding-left:20px; margin:4px 0; border-left:2px solid #e8e8e8; }
.tree-ul li  { margin:4px 0; position:relative; padding-left:12px; }
.tree-ul li::before {
  content: "\2514\2500 ";
  position: absolute; left: -4px;
  color: #bbb; font-size: 11px; line-height: 1.8;
}
.wh-just-textarea { resize: none; min-height: 34px; overflow: hidden; }
.qualia-prompt-overlay {
  position: fixed; top: 0; left: 0; width: 100%; height: 100%;
  background: rgba(0,0,0,0.38); z-index: 19999;
  display: flex; align-items: center; justify-content: center;
}
.qualia-prompt-box {
  background: #fff; border-radius: 8px; padding: 22px 24px 18px;
  min-width: 320px; max-width: 560px; width: 90%;
  box-shadow: 0 8px 32px rgba(0,0,0,0.28);
}
.qualia-prompt-msg { margin: 0 0 10px; font-size: 14px; font-weight: 600; color: #333; }
.qualia-prompt-detail { margin: -4px 0 14px; font-size: 13px; color: #444; }
.qualia-prompt-input {
  width: 100%; box-sizing: border-box; padding: 8px 10px; font-size: 14px;
  border: 1px solid #ccc; border-radius: 4px; outline: none; margin-bottom: 14px;
  font-family: inherit; display: block;
}
.qualia-prompt-input:focus { border-color: #3498db; box-shadow: 0 0 0 2px rgba(52,152,219,0.18); }
.qualia-prompt-btns { display: flex; justify-content: flex-end; gap: 8px; }
.excerpt-picker label { display: block; font-size: 12px; font-weight: 600; color: #333; margin: 8px 0 3px; }
.excerpt-picker select { width: 100%; margin-bottom: 4px; }
.excerpt-picker-label { font-size: 12px; font-weight: 600; color: #333; margin: 10px 0 3px; }
.excerpt-picker-preview { max-height: 30vh; overflow-y: auto; font-size: 13px; line-height: 1.5; background: oklch(93.5% 0.014 70); padding: 6px 8px; border-radius: 3px; margin: 0 0 14px; white-space: pre-wrap; }
.qualia-merge-choice { display: block; font-size: 13px; font-weight: normal; margin: 2px 0 4px; cursor: pointer; }
[data-drag-type] { cursor: grab; user-select: none; }
[data-drag-type]:active { cursor: grabbing; }
.tree-drag-over { outline: 2px dashed #4caf50 !important; background: #f1f8e9 !important; border-radius: 4px; }
.tab-head.codebook-head { flex-wrap: wrap; }
.codebook-head .saturation-panel { flex-basis: 100%; margin: 7px 0 0; max-height: 45vh; overflow-y: auto; }
.tab-head.export-head { display:flex; justify-content:flex-start; align-items:flex-end; gap:10px; flex-wrap:wrap; }
.export-scope .form-group { margin:0; }
.export-scope label { font-size:12px; font-weight:600; margin-bottom:2px; }
.export-scope select { height:30px; padding:4px 8px; font-size:13px; min-width:200px; }
.export-opts { display:flex; align-items:center; gap:6px; flex-wrap:wrap; row-gap:6px; }
.export-opts .form-group { margin: 0; display: inline-flex; align-items: center; width:auto !important; }
.export-opts .shiny-input-radiogroup { margin-right: 12px; padding-right: 18px; border-right: 1px solid #ddd; }
.export-opts .radio-inline, .export-opts .checkbox-inline { margin-left:0; margin-right:14px; }
.export-opts .radio, .export-opts .checkbox  { margin: 0; display: inline-flex; align-items: center; }
.export-opts .checkbox label { font-size: 13px; font-weight: normal; cursor: pointer; padding-left: 6px; white-space:nowrap; margin-bottom:0; }
.export-opts .radio label { font-size:13px; font-weight:normal; cursor:pointer; padding-left:6px; white-space:nowrap; margin-bottom:0; }
.code-tbl .code-freq { font-weight: 700; }
.code-tbl .cell-memo { font-style: italic; font-size: 12px; color: #555; font-weight: normal; }
.code-tbl-wrap { margin-top: 6px; }
.code-tbl { width: 100%; border-collapse: collapse; font-size: 13px; }
.code-tbl th { background: #f4f4f4; font-weight: 600; padding: 8px 12px; border: 1px solid #d0d0d0; text-align: left; }
.code-tbl thead th { position: sticky; top: calc(var(--header-h) + var(--tabs-h, 42px) + var(--tab-head-h, 42px)); z-index: 5; box-shadow: inset 0 1px 0 #d0d0d0, inset 0 -1px 0 #d0d0d0; }
.code-tbl td { padding: 7px 12px; border: 1px solid #d0d0d0; vertical-align: top; }
.code-tbl td.fc-cell { font-weight: 600; vertical-align: middle; }
.code-tbl td.ac-cell, .code-tbl td.ic-cell { vertical-align: middle; }
.var-card { border:1px solid #ddd; border-radius:6px; padding:10px 12px; background:#fafafa; margin-bottom:10px; }
.var-card h5 { margin-top:0; font-weight:700; }
.variable-setup-grid { display:grid; grid-template-columns:minmax(300px, 0.82fr) minmax(440px, 1.3fr); gap:18px; align-items:start; margin-top:12px; }
.variable-left-pane { padding-right:14px; }
.variable-right-pane { padding-left:2px; }
.variable-section { margin-bottom:16px; padding-bottom:14px; border-bottom:1px solid #eee; }
.variable-section h5 { margin:0 0 8px; font-weight:700; }
.variable-section h6 { margin:8px 0 6px; font-weight:700; }
.variable-add-row { margin-top:6px; }
.variable-group-divider { margin-top:14px; padding-top:14px; border-top:1px solid #eee; }
.wh-list { margin-top:14px; padding-top:12px; border-top:1px solid #e5e5e5; }
.wh-row { display:flex; align-items:flex-start; gap:6px; margin-bottom:7px; font-size:13px; padding:4px 0; }
.wh-row .wh-text { flex:1; }
.wh-row[data-wh-reorder-key] { cursor: grab; }
.wh-row[data-wh-reorder-key]:active { cursor: grabbing; }
.wh-drag-handle { color:#6b6b6b; cursor:grab; user-select:none; font-size:14px; line-height:1.2; padding:1px 3px; border-radius:3px; }
.wh-drag-handle:hover { background:#f2f4f7; color:#555; }
.wh-row.wh-drag-over { background:#f7fbff; outline:1px dashed #8fb6de; outline-offset:2px; }
.wh-row.wh-row-dragging { opacity:.55; }
.wh-row.wh-drop-before { border-top:2px solid #245f96; }
.wh-row.wh-drop-after { border-bottom:2px solid #245f96; }
.wh-remove { border:1px solid #ddd; background:#fff; color:#6b6b6b; border-radius:3px; line-height:1; padding:1px 6px; }
.wh-remove:hover { color:#b71c1c; border-color:#e0a6a6; background:#fff5f5; }
.wh-just-container { margin-top:18px; padding-top:12px; border-top:1px solid #e5e5e5; }
.wh-just-item { margin-bottom:14px; padding:10px 12px 12px; background:#f7f8fa; border:1px solid #dfe3e8; border-left:4px solid #57534e; border-radius:6px; }
.wh-just-label { display:block; margin-bottom:6px; font-size:13px; font-weight:400; color:#333; line-height:1.35; }
.wh-just-item .wh-just-textarea { background:#fff; }
.wh-just-item.just-focus { background:#eef4fb; border-color:#9fb9d4; outline:2px solid #245f96; outline-offset:1px; }
.wh-just-textarea { width:100%; box-sizing:border-box; padding:6px 8px; font-size:13px; line-height:1.4; border:1px solid #ccc; border-radius:4px; font-family:inherit; }
.wh-just-textarea:focus { border-color:#245f96; outline:none; box-shadow:0 0 0 2px rgba(36,95,150,0.14); }
.link-row { display:grid; grid-template-columns:minmax(0,1fr) minmax(0,1fr) minmax(0,1fr) 28px; gap:8px; align-items:end; margin-bottom:5px; }
.link-row.link-row-head { margin-bottom:3px; }
.link-col-label { font-size:12px; font-weight:600; color:#555; }
.link-row .form-group, .link-row .shiny-input-container { margin-bottom:0; width:100% !important; }
.link-row select { width:100% !important; }
.link-delete { width:26px; height:30px; padding:0; color:#6b6b6b; border-color:#ccc; background:#fff; }
.link-delete:hover { color:#b71c1c; border-color:#e0a6a6; background:#fff5f5; }
.wh-diagram-section { margin-top: 0; }
.wh-diagram-chips { display: flex; flex-wrap: wrap; gap: 6px; margin-bottom: 10px; }
.wh-set-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 6px; margin-bottom: 10px; }
.wh-set-bar select { height: 30px; max-width: 260px; font-size: 13px; }
.t6-diagram-tab-panel { padding-top: 4px; }
#t6_diagram_tab > ul.nav-tabs { border-bottom: 1px solid #ddd; margin-bottom: 12px; }
#t6_diagram_tab > ul.nav-tabs > li > a { padding: 8px 14px; font-size: 13px; font-weight: 600; color: #555; }
#t6_diagram_tab > ul.nav-tabs > li.active > a { color: #174b74; font-weight: 700; }
.diagram-arrow-label.wh-pathway-active rect { fill:#f4f3f1; stroke:#57534e; stroke-width:1.5; }
.diagram-download-menu { position:relative; display:inline-block; }
body:not(.show-model-tabs) #t2_model_tab, body:not(.show-model-tabs) #t6_model_tab > li:has(> a[data-value="provisional"]) { display:none; }
body:not(.show-model-tabs) #t6_model_tab .mt-label-revised, body.show-model-tabs #t6_model_tab .mt-label-all { display:none; }
#t2_model_tab, #t6_model_tab { margin-bottom:10px; }
#t2_model_tab > li > a, #t6_model_tab > li > a { padding:5px 16px; font-size:13px; font-weight:700; color:#245f96; border:1px solid #245f96; border-radius:6px; }
#t2_model_tab > li.active > a, #t6_model_tab > li.active > a,
#t2_model_tab > li.active > a:hover, #t6_model_tab > li.active > a:hover,
#t2_model_tab > li.active > a:focus, #t6_model_tab > li.active > a:focus { background:#245f96; border-color:#245f96; color:#fff; }
.model-record-bar { display:flex; align-items:center; gap:10px; flex-wrap:wrap; margin:0 0 10px; padding:8px 10px; background:#f3f7fb; border:1px solid #d3e0ec; border-radius:6px; font-size:12px; }
.btn-model-record, .btn-model-record:focus { background:#245f96; border:1px solid #245f96; color:#fff; font-size:13px; font-weight:700; padding:6px 14px; border-radius:6px; box-shadow:0 1px 3px rgba(0,0,0,.25); }
.btn-model-record:hover, .btn-model-record:active { background:#1b4a76; border-color:#1b4a76; color:#fff; }
.btn-model-record.again, .btn-model-record.again:focus { background:#fff; color:#245f96; font-size:12px; padding:4px 10px; box-shadow:none; }
.btn-model-record.again:hover { background:#e9f0f7; color:#1b4a76; }
.model-record-status { color:#666; }
.model-record-status.done { color:#333; font-weight:600; }
.diagram-download-menu .dropdown-menu { min-width:100px; font-size:12px; }
.wh-diagram-chip { border: 1px solid #d9d5ce; background: #fff; color: #333; border-radius: 4px; padding: 4px 12px; font-size: 13px; font-weight: 600; cursor: pointer; }
.wh-diagram-chip:hover { background: #f7f6f4; border-color: #a8a29e; }
.wh-diagram-chip.active { background: #ecebe8; border-color: #57534e; color: #1c1a17; }
.wh-diagram-panel { margin-top: 8px; }
.wh-diagram-links { margin-top: 14px; padding-top: 10px; border-top: 1px solid #eee; }
.wh-diagram-links h6 { margin: 0 0 4px; font-weight: 700; }
.wh-diagram-link-label { font-size: 13px; line-height: 30px; padding: 0 8px; background: #f7f7f7; border: 1px solid #ddd; border-radius: 4px; min-height: 30px; word-break: break-word; }
.wh-diagram-dir-wrap .selectize-control { width: 100%; }
.wh-diagram-dir-wrap .selectize-input { min-height: 30px; font-size: 13px; }
.diagram-node.axial rect { fill: #e8f4fc; stroke: #90caf9; }
.diagram-node.axial .diagram-node-text { fill: #1565c0; }
.concept-diagram { border:0; background:#fff; padding:10px 4px 18px; min-height:220px; }
.concept-map-canvas { position:relative; min-height:360px; overflow:auto; }
.wh-diagram-canvas { margin-bottom: 4px; }
.wh-diagram-links { margin-top: 16px; clear: both; }
.wh-diagram-toolbar { display:flex; justify-content:flex-end; align-items:center; gap:14px; margin-bottom:8px; flex-wrap:wrap; }
.wh-diagram-tab { position: relative; }
.sel-wh-toolbar { justify-content:flex-start; gap:6px 14px; }
.sel-wh-toolbar .form-group, .sel-wh-toolbar .checkbox, .sel-wh-toolbar .shiny-input-container { margin:0; width:auto; }
.sel-wh-view-tabs { margin:14px 0 10px; }
.sel-wh-pick-row { display:flex; align-items:center; justify-content:space-between; gap:8px 14px; flex-wrap:wrap; margin-bottom:8px; }
.sel-wh-pick-row .wh-diagram-chips { margin:0; }
.sel-wh-pick-tools { display:flex; align-items:center; gap:12px; margin-left:auto; }
.wh-diagram-tab .wh-diagram-toolbar { position: absolute; top: 5px; right: 112px; margin: 0; z-index: 2; }
.wh-diagram-tab .wh-diagram-toolbar .form-group, .wh-diagram-tab .wh-diagram-toolbar .checkbox { margin: 0; }
.wh-diagram-tab .wh-diagram-toolbar .shiny-input-container { width: auto; }
.wh-diagram-tab .wh-diagram-dl { position: absolute; top: 4px; right: 0; margin: 0 !important; z-index: 2; }
.wh-diagram-tab .wh-diagram-chips { padding-right: 300px; min-height: 32px; align-items: center; margin-bottom: 4px; }
.wh-diagram-tab .wh-diagram-panel { margin-top: 0; padding-top: 0; }
.diagram-node { display:inline-block; border:1.5px solid #bbb; border-radius:5px; padding:5px 9px; margin:5px; font-weight:600; background:#f2f2f2; }
.diagram-node.factor { background:#eef7ff; border-color:#7db7e8; color:#174b74; }
.diagram-node.outcome { background:#eeeeee; border-color:#bdbdbd; color:#444; }
.diagram-node.map-node { box-shadow:0 1px 0 rgba(0,0,0,.12); }
.diagram-arrow-svg { width:100%; height:auto; max-width:100%; min-width:1000px; overflow:visible; display:block; }
.diagram-arrow-label { cursor:pointer; pointer-events:bounding-box; }
.diagram-arrow-label rect { pointer-events:all; }
.diagram-arrow-label.plain { cursor:default; }
.diagram-arrow-label.plain:hover rect { fill:#fff; stroke:#b9c3d1; }
.diagram-arrow-label.plain.just-link { cursor:pointer; }
.diagram-arrow-label.plain.just-link:hover rect { fill:#eef4fb; stroke:#9fb9d4; }
.diagram-arrow-label rect { fill:#fff; stroke:#b9c3d1; stroke-width:1; rx:4; filter:drop-shadow(0 1px 1px rgba(0,0,0,.10)); }
.diagram-arrow-label:hover rect { fill:#f7f6f4; stroke:#a8a29e; }
.diagram-arrow-label text { font-size:9.5px; font-weight:600; fill:#2f3e52; dominant-baseline:middle; text-anchor:middle; pointer-events:none; }
.diagram-count-supports { fill:#007a5a; }
.diagram-count-contradicts { fill:#c25400; }
.diagram-count-refines { fill:#0072b2; }
.diagram-count-expands { fill:#8a3f74; }
.diagram-legend { font-size:11px; font-weight:600; fill:#555; }
.diagram-node-text { font-size:13px; font-weight:700; text-anchor:middle; dominant-baseline:middle; pointer-events:none; }
.wh-card { display:block; border:1px solid #d9d5ce; border-radius:6px; background:#fff; padding:7px 8px; margin:5px 0; cursor:pointer; text-align:left; width:100%; white-space:normal; }
.wh-card:hover { border-color:#a8a29e; background:#f7f6f4; }
.wh-card.active { border-color:#57534e; box-shadow:0 0 0 2px rgba(87,83,78,.14); }
.wh-accordion-details > summary { list-style:none; }
.wh-accordion-details > summary::-webkit-details-marker { display:none; }
.wh-id { font-weight:700; color:#3f3a35; }
.wh-count { font-size:11px; color:#666; margin-top:3px; }
.wh-inline-label { font-size:12px; white-space:normal; }
.code-label .wh-inline-label, .code-label .code-chain { display:contents; }
.code-label .code-token, .code-label .code-chain-sep { margin-right:3px; vertical-align:1px; }
.wh-evidence-card { border:1px solid #e0e0e0; border-radius:5px; padding:6px 7px; margin:5px 0; background:#fff; font-size:12px; cursor:pointer; }
.wh-ev-memo {
  font-size:11.5px; color:#333; margin-top:7px; padding:5px 8px;
  background:#fff; border:1px solid #e3ded6; border-left:3px solid oklch(55% 0.014 60); border-radius:0 4px 4px 0;
}
.wh-ev-memo-label { font-weight:700; color:#555; }
.tree-snippet-card .wh-ev-memo[data-wh-id][tabindex] { cursor: pointer; }
.tree-snippet-card .wh-ev-memo[data-wh-id][tabindex]:hover { background:#F1EEE9; border-color:#C8BFB2; }
.tree-snippet-card .wh-ev-memo[data-wh-id][tabindex]:focus-visible { outline:2px solid #245f96; outline-offset:1px; }
.wh-evidence-card .pin-example-btn { margin-right:8px; }
.wh-status-pill { display:inline-block; border-radius:9px; padding:1px 6px; font-size:10px; background:#e3f4ee; color:#007a5a; margin-left:4px; }
.wh-status-pill.contradicts { background:#fbebe1; color:#c25400; }
.wh-status-pill.refines { background:#e5f0f8; color:#0b4a78; }
.wh-status-pill.expands { background:#f6eaf2; color:#8a3f74; }
.wh-status-pill.unlinked { background:#f1f1f1; color:#6b6b6b; }
.tree-node-row.tree-row-open { background:#e6f0fb; }
.wh-inline-label .contradicts { color:#c25400; font-weight:700; }
.wh-inline-label .refines { color:#0072b2; font-weight:700; }
.wh-inline-label .expands { color:#8a3f74; font-weight:700; }
.wh-inline-label .supports { color:#007a5a; font-weight:700; }
.wh-counts > span + span { margin-left:4px; }
.wh-count-supports { color:#007a5a; font-weight:700; }
.wh-count-contradicts { color:#c25400; font-weight:700; }
.wh-count-refines { color:#0072b2; font-weight:700; }
.wh-count-expands { color:#8a3f74; font-weight:700; }
.wh-legend { font-size:11px; color:#666; margin:4px 0 0; }
.var-origin-toggle { display:inline-flex; border:1px solid #d9d5ce; border-radius:999px; overflow:hidden; }
.var-origin-btn { border:none; background:#fff; color:#6b6b6b; font-size:11px; padding:1px 8px; line-height:1.5; cursor:pointer; }
.var-origin-btn.on { background:#f2f0ed; color:#3f3a35; font-weight:600; }
.var-origin-btn.emergent.on { background:#f2f0ed; color:#3f3a35; outline:1px dashed #6b6b6b; outline-offset:-3px; border-radius:999px; }
.wh-verdict-block { margin:0 0 8px; padding-bottom:8px; border-bottom:1px solid #e6e2dc; }
.wh-verdict-row { display:flex; flex-wrap:wrap; align-items:center; gap:6px; }
.wh-verdict-btn { border:1px solid #d9d5ce; background:#fff; color:#555; border-radius:999px; font-size:11px; padding:2px 10px; cursor:pointer; }
.wh-verdict-btn:hover { border-color:#a8a29e; }
.wh-verdict-tag { display:inline-block; border:1px solid #d9d5ce; border-radius:999px; font-size:10px; font-weight:600; padding:0 7px; margin-top:4px; }
.wh-verdict-row .wh-verdict-tag { margin-top:0; }
.wh-verdict-btn.on.supported, .wh-verdict-tag.supported { background:#e3f4ee; border-color:#3aa985; color:#05563f; }
.wh-verdict-btn.on.refined, .wh-verdict-tag.refined { background:#e5f0f8; border-color:#4c95c8; color:#0b4a78; }
.wh-verdict-btn.on.contradicted, .wh-verdict-tag.contradicted { background:#fbebe1; border-color:#e08348; color:#8a3a07; }
.wh-verdict-btn.on.expanded, .wh-verdict-tag.expanded { background:#f6eaf2; border-color:#c58bb3; color:#8a3f74; }
.var-origin-tag { display:inline-block; border:1px dashed #6b6b6b; border-radius:999px; font-size:10px; font-weight:600; padding:0 7px; background:#fff; color:#3f3a35; }
.wh-verdict-hint { font-size:11px; color:#6b6b6b; margin:4px 0 0; }
.wh-verdict-label { display:block; font-size:11px; font-weight:700; color:#5b544c; margin:9px 0 3px; }
.wh-verdict-text { font-size:12px !important; resize:vertical; overflow:hidden; }
.revised-statements { margin-top:10px; font-size:12px; }
.revised-statements h6 { margin:8px 0 4px; font-weight:600; }
.revised-why { color:#6b6b6b; }
.wh-condition-head { display:flex; align-items:center; gap:6px; margin:9px 0 3px; }
.wh-condition-head .wh-verdict-label { margin:0; }
.wh-condition-head select { font-size:12px; height:22px; padding:0 4px; }
.revisions-table { border-collapse:collapse; width:100%; margin-top:4px; font-size:12px; }
.revisions-table th, .revisions-table td { border:1px solid #e3ded6; padding:4px 6px; text-align:left; vertical-align:top; }
.revisions-table thead th { background:#f4f1ec; font-weight:600; }
.revisions-table td:last-child { white-space:pre-line; }
.revisions-table .wh-verdict-tag { margin-top:2px; white-space:nowrap; }
.audit-head { display:flex; flex-wrap:wrap; gap:6px 12px; align-items:center; justify-content:space-between; margin:10px 0 8px; }
.audit-day { font-size:12px; font-weight:600; color:#555; padding:12px 2px 4px; border-bottom:1px solid #e3ded6; }
.audit-tools { display:flex; gap:12px; align-items:center; }
.audit-tools .form-group, .audit-tools .checkbox { margin:0; }
.audit-count { color:#666; font-size:12px; margin:0 0 4px; }
.audit-list { border-top:1px solid #e3ded6; }
.audit-edit { font-size:11px; border:none; background:none; padding:0 4px; color:#2c6fad; cursor:pointer; }
.audit-edit:hover { text-decoration:underline; }
.audit-edited { color:#6b6b6b; font-size:11px; margin-left:6px; }
.audit-row { padding:5px 2px; border-bottom:1px solid #eee; font-size:12px; }
.audit-row.decision { background:#faf7f0; }
.audit-time { color:#6b6b6b; margin-right:10px; white-space:nowrap; }
.audit-why { color:#555; margin:2px 0 0 0; padding-left:12px; }
.evidence-matrix { font-size:12px; }
.matrix-toolbar { margin-bottom:6px; min-height:24px; }
.matrix-toolbar .form-group { margin-bottom:0; }
.matrix-scroll { overflow-x:auto; }
.matrix-table { border-collapse:collapse; width:100%; }
.matrix-table th, .matrix-table td { border:1px solid #e3ded6; padding:4px 6px; text-align:center; vertical-align:middle; }
.matrix-table th.matrix-item, .matrix-table thead th:first-child, .matrix-table tfoot th { text-align:left; font-weight:600; background:#faf8f5; }
.matrix-table th.matrix-item-grouped { padding-left:22px; font-weight:400; }
.matrix-table thead th { background:#f4f1ec; }
.matrix-verdict { font-weight:400; font-size:11px; color:#666; }
.matrix-cell { cursor:pointer; }
.matrix-cell:hover { background:#f6f3ee; }
.matrix-cell.nc { box-shadow: inset 0 0 0 2px #c8324b; }
.level-labels-inline { margin: -6px 0 6px 26px; }
.level-labels-inline .radio { margin: 2px 0; }
.nc-mark { margin-left:6px; color:#c8324b; font-family:sans-serif; font-size:10.5px; font-style:italic; }
.nc-mark .nc-link { cursor:pointer; border-radius:3px; padding:0 2px; text-decoration:underline dotted; text-underline-offset:2px; }
.nc-mark .nc-link:hover { background:#eef4fb; box-shadow: inset 0 0 0 1px #9fb9d4; }
.nc-mark .nc-link:focus-visible { outline:2px solid #245f96; }
.matrix-none { color:#bbb; }
.matrix-group td { background:#eee9e1; font-weight:600; text-align:left; }
.matrix-group td + td { text-align:center; font-weight:400; }
.matrix-table tfoot td, .matrix-table tfoot th { background:#faf8f5; }
.matrix-hint { color:#6b6b6b; font-size:11px; margin:6px 0 0; }
.wh-negative-cases { margin:6px 0 8px; font-size:12px; }
.wh-nc-row { margin:2px 0; }
.emergent-list { margin-top:12px; padding-top:8px; border-top:1px solid #e6e2dc; }
.emergent-row { display:flex; align-items:center; gap:8px; padding:4px 0; font-size:13px; }
.emergent-row .emergent-add-link { margin-left:auto; }
.wh-just-relations { display:flex; flex-direction:column; gap:6px; margin-top:8px; }
.wh-just-relations .wh-relation-row { display:grid; grid-template-columns:110px minmax(0, 420px); align-items:center; gap:8px; margin:0; padding:5px 8px; border-radius:4px; background:#fff; }
.wh-just-relations .wh-relation-row > span { font-size:12px; font-weight:600; }
.wh-just-relations .wh-relation-row select { width:100%; }
.wh-just-relations .rel-from { border:1px solid #d9bfd2; border-left:3px solid #8a3f74; }
.wh-just-relations .rel-from > span { color:#8a3f74; }
.wh-just-relations .rel-rival { border:1px dashed #b4bcc6; border-left:3px dashed #6b7480; }
.wh-just-relations .rel-rival > span { color:#4b5563; }
.ew-hint { font-size:12px; color:#6b6b6b; }
.ew-row { display:flex; gap:10px; flex-wrap:wrap; }
.ew-row > .form-group { flex:1 1 200px; }
.wh-relation-tag { display:inline-block; border:1px dashed #c58bb3; border-radius:999px; font-size:10px; font-weight:600; padding:0 7px; margin:4px 0 0 4px; color:#8a3f74; background:#fff; }
.wh-model-tags .wh-verdict-tag { margin:0 0 0 6px; }
.wh-relation-row { display:flex; flex-wrap:wrap; align-items:center; gap:6px; margin-top:8px; font-size:12px; color:#555; }
.wh-relation-row select { font-size:12px; height:24px; padding:0 4px; max-width:100%; }
.wh-relation-tag.rival, .wh-relation-tag.conditional { border-color:#a8a29a; color:#5b544c; }
.wh-nowh { margin-top:10px; border:1px dashed #b9b2a8; border-radius:6px; background:#faf8f5; }
.wh-nowh > summary { list-style:none; display:flex; align-items:center; gap:7px; padding:6px 9px;
  font-size:12px; font-weight:600; color:#4a4540; cursor:pointer; }
.wh-nowh > summary::-webkit-details-marker { display:none; }
.wh-nowh > summary::before { content:"\25B6"; font-size:9px; color:#8a847d; transition:transform .12s; }
.wh-nowh[open] > summary::before { transform:rotate(90deg); }
.wh-nowh > summary:hover { background:#f1ede7; }
.wh-nowh[open] > summary { border-bottom:1px dashed #d4cec6; }
.wh-nowh > :not(summary) { margin:6px 8px; }
.menu-code-n::after { content: attr(data-count); margin-left:6px; font-size:11px; color:#6b6b6b; font-weight:400; }
@media (max-width: 900px) {
  .variable-setup-grid { grid-template-columns:1fr; }
  .variable-left-pane { border-right:0; padding-right:0; }
  .link-row { grid-template-columns:1fr; gap:4px; }
  .link-row.link-row-head { display:none; }
})---")),
    tags$script(HTML(r"---(let _initialCodes = [];
let _axialCodes   = [];
let _focusedCodes = [];
let _workingHypotheses = [];
let _popup          = null;
let _submenu        = null;
let _subsubmenu     = null;
let _subLeaveTimer  = null;
let _savedSel       = null;
let _ncKeys = new Set();
let _codeMemos       = {};
let _pendingFocusSeg = null;
let _dragInfo        = null;
let _menuCascade     = "right";
function setMenuCascade(x) {
  _menuCascade = (x > window.innerWidth * 0.55) ? "left" : "right";
}
function positionFlyout(el, rowRect, sideRect) {
  if (!el.isConnected) return;
  const headerEl = document.getElementById("app-header");
  const minTop = (headerEl ? headerEl.offsetHeight : 0) + 6;
  const vw = window.innerWidth, vh = window.innerHeight;
  if (el.offsetHeight > vh - 4 - minTop) {
    el.style.maxHeight = (vh - 4 - minTop) + "px";
    el.style.overflowY = "auto";
  }
  const w = el.offsetWidth;
  const h = el.offsetHeight;
  const gap = 4;
  function leftOnSide(side) {
    return side === "left" ? sideRect.left - w - gap : sideRect.right + gap;
  }
  let left = leftOnSide(_menuCascade);
  const altSide = _menuCascade === "left" ? "right" : "left";
  if (left < 4 || left + w > vw - 4) {
    const alt = leftOnSide(altSide);
    if (alt >= 4 && alt + w <= vw - 4) left = alt;
    else left = Math.max(4, Math.min(left, vw - w - 4));
  }
  let top = rowRect.top - 7;
  if (top + h > vh - 4) top = vh - 4 - h;
  if (top < minTop) top = minTop;
  el.style.left = left + "px";
  el.style.top = top + "px";
}
$(document).on("click", ".code-panel-head", function() {
  const panel = this.closest(".code-panel");
  panel.classList.toggle("collapsed");
  syncFoldStates(panel);
  panel.querySelectorAll("textarea[data-wh-just-key]").forEach(autoResizeWhJust);
});
function scrollToIngest(det) {
  const styles = getComputedStyle(document.documentElement);
  const offset = (parseFloat(styles.getPropertyValue('--header-h')) || 0) +
    (parseFloat(styles.getPropertyValue('--tabs-h')) || 0) +
    (parseFloat(styles.getPropertyValue('--tab-head-h')) || 0) + 8;
  const top = det.getBoundingClientRect().top;
  if (top >= offset && top < window.innerHeight - 120) return;
  const y = Math.max(0, top + window.scrollY - offset);
  window.scrollTo({ top: y, behavior: Math.abs(y - window.scrollY) > 2 * window.innerHeight ? 'auto' : 'smooth' });
}
$(document).on("click", ".data-ingest-btn", function() {
  const det = document.querySelector("details.data-ingest");
  if (!det) return;
  det.open = !det.open;
  if (det.open) scrollToIngest(det);
});
document.addEventListener("toggle", function(e) {
  if (!e.target.matches || !e.target.matches("details.data-ingest")) return;
  document.querySelectorAll(".data-top").forEach(function(top) { top.classList.toggle("ingest-open", e.target.open); });
}, true);
let _dataItemCount = -1;
$(document).on("shiny:value", function(e) {
  if (e.name !== "data_files_ui") return;
  setTimeout(function() {
    const det = document.querySelector("details.data-ingest");
    const pill = document.querySelector(".data-nav-toggle");
    const m = pill ? pill.textContent.match(/\((\d+)\)/) : null;
    const n = m ? parseInt(m[1], 10) : 0;
    if (det && n !== _dataItemCount) det.open = n === 0;
    _dataItemCount = n;
  }, 0);
});
function updateHeaderH() {
  const h = document.getElementById('app-header');
  if (h) document.documentElement.style.setProperty('--header-h', h.offsetHeight + 'px');
  const tabs = document.querySelector('ul#tabs.nav-tabs');
  if (tabs) document.documentElement.style.setProperty('--tabs-h', tabs.offsetHeight + 'px');
  const tabHead = document.querySelector('.tab-pane.active .tab-head') || document.querySelector('.tab-head');
  if (tabHead) document.documentElement.style.setProperty('--tab-head-h', tabHead.offsetHeight + 'px');
}
window.addEventListener('resize', updateHeaderH);
$(document).on('shiny:idle shiny:value', updateHeaderH);
$(document).on('shown.bs.tab', 'a[data-toggle="tab"]', updateHeaderH);
setTimeout(updateHeaderH, 200);
$(function() {
  if (!window.ResizeObserver) return;
  const ro = new ResizeObserver(updateHeaderH);
  document.querySelectorAll('.tab-head').forEach(function(el) { ro.observe(el); });
});
window.addEventListener('scroll', sendCurrentCycleInterviewId, { passive: true });
$(document).on('shown.bs.tab', 'a[data-toggle="tab"]', sendCurrentCycleInterviewId);
$(document).on('change', '#cycle_current_data', sendCurrentCycleInterviewId);
$(document).on('shiny:value', function(e) {
  if (e.name === 'intv_panel' || e.name === 'itv_selected' || e.name === 'itv_all' || /^itv_/.test(e.name || '')) {
    sendCurrentCycleInterviewId();
    if (_pendingFocusSeg) {
      const pfs = _pendingFocusSeg;
      setTimeout(function() { applySegFocus(pfs.segId, pfs.intvId); }, 80);
    }
  }
});
setTimeout(sendCurrentCycleInterviewId, 400);
let _dataNavCollapsed = true;
function applyDataNavState() {
  document.querySelectorAll('.data-browser').forEach(function(b) {
    b.classList.toggle('nav-collapsed', _dataNavCollapsed);
  });
  document.querySelectorAll('.data-nav-toggle').forEach(function(t) {
    t.classList.toggle('active', !_dataNavCollapsed);
  });
}
$(document).on('click', '.data-nav-toggle', function() {
  _dataNavCollapsed = !_dataNavCollapsed;
  applyDataNavState();
});
document.addEventListener('mousedown', function(e) {
  if (_dataNavCollapsed || e.target.closest('.data-browser-nav, .data-nav-toggle')) return;
  _dataNavCollapsed = true;
  applyDataNavState();
});
$(document).on('shiny:value', function(e) {
  if (e.name === 'data_files_ui') requestAnimationFrame(applyDataNavState);
});
let _pendingDataScroll = null;
$(document).on('change', '.show-all-data-cb', function() {
  Shiny.setInputValue('show_all_data', this.checked, { priority: 'event' });
});
$(document).on('change', '.show-lbl-cb', function() {
  Shiny.setInputValue('show_lbl', this.checked, { priority: 'event' });
});
$(document).on('click', '.data-file-btn[data-data-name]', function() {
  _dataNavCollapsed = true;
  applyDataNavState();
  const name = this.dataset.dataName;
  _pendingDataScroll = { name: name, until: Date.now() + 3000 };
  setTimeout(function() { scrollToDataItem(name); }, 180);
});
$(document).on('click', '.data-page-btn[data-first]', function() {
  const name = this.dataset.first;
  if (!name) return;
  _pendingDataScroll = { name: name, until: Date.now() + 3000 };
  selectDataItem(name);
});
let _dataScrollTimer = null;
$(document).on('shiny:value', function(e) {
  if (!_pendingDataScroll || !/^(intv_panel|itv_all|itv_selected)$/.test(e.name || '')) return;
  clearTimeout(_dataScrollTimer);
  _dataScrollTimer = setTimeout(function() {
    const pending = _pendingDataScroll;
    _pendingDataScroll = null;
    if (pending && Date.now() < pending.until) scrollToDataItem(pending.name);
  }, 80);
});
function scrollToDataItem(name) {
  const els = Array.from(document.querySelectorAll('.interview-text[data-interview-id]'));
  const el = els.find(function(c) { return c.dataset.interviewId === name; }) || els[0];
  if (!el) return;
  const styles = getComputedStyle(document.documentElement);
  const offset =
    (parseFloat(styles.getPropertyValue('--header-h')) || 0) +
    (parseFloat(styles.getPropertyValue('--tabs-h')) || 0) +
    (parseFloat(styles.getPropertyValue('--tab-head-h')) || 0) + 72;
  const y = el.getBoundingClientRect().top + window.scrollY - offset;
  const far = Math.abs(y - window.scrollY) > 2 * window.innerHeight;
  window.scrollTo({ top: Math.max(0, y), behavior: far ? 'auto' : 'smooth' });
}
if (window.top === window.self && !/Electron|RStudio/i.test(navigator.userAgent)) {
  window.addEventListener("beforeunload", function(e) {
    if (!document.querySelector("#save_rds.btn-danger")) return;
    if (document.getElementById("shiny-disconnected-overlay")) return;
    e.preventDefault();
    e.returnValue = "";
  });
}
var _twoLevel = false, _icSelective = {}, _icAxial = {}, _axSelective = {};
Shiny.addCustomMessageHandler("coding_levels", function(d) {
  _twoLevel = !!d.two;
  document.body.classList.toggle("two-level", _twoLevel);
  ROLE_META.ic.label = d.ic || "Open code"; ROLE_META.ic.letter = d.ic_letter || "O";
  ROLE_META.fc.label = d.fc || "Selective code"; ROLE_META.fc.letter = d.fc_letter || "S";
  ["new_ic_btn_side"].forEach(function(id) {
    const icBtn = document.getElementById(id);
    if (!icBtn) return;
    icBtn.querySelector(".memo-chip-role").textContent = ROLE_META.ic.letter;
    icBtn.querySelector(".tree-add-label").textContent = lv("ic").split(" ")[0].charAt(0).toUpperCase() + lv("ic").split(" ")[0].slice(1);
    icBtn.setAttribute("aria-label", "Add " + lv("ic")); icBtn.title = "Create an " + lv("ic") + "; with words selected, code them with it";
  });
  const fcBtn = document.getElementById("new_fc_btn");
  if (fcBtn) {
    fcBtn.querySelector(".memo-chip-role").textContent = ROLE_META.fc.letter;
    fcBtn.querySelector(".tree-add-label").textContent = lv("fc").split(" ")[0].charAt(0).toUpperCase() + lv("fc").split(" ")[0].slice(1);
    fcBtn.setAttribute("aria-label", "Add " + lv("fc"));
    fcBtn.title = "Create a " + lv("fc") + " and add it as a factor variable";
  }
  syncAddBtns();
});
let _codeCounts = { ic: 0, ax: 0, fc: 0 };
function syncAddBtns() {
  document.querySelectorAll(".tree-add-btn").forEach(function(b) {
    const s = b.querySelector(".tree-add-n");
    if (!s) return;
    const r = s.dataset.countRole, n = _codeCounts[r] || 0;
    s.textContent = "(" + n + ")";
    const name = r === "ax" ? "axial code" : lv(r);
    b.setAttribute("aria-label", "Add " + name + " (" + n + " so far)");
  });
}
Shiny.addCustomMessageHandler("code_counts", function(d) { _codeCounts = d; syncAddBtns(); });
Shiny.addCustomMessageHandler("update_state", function(d) {
  _icSelective = d.ic_selective || {};
  _icAxial = d.ic_axial || {};
  _axSelective = d.ax_selective || {};
  _initialCodes = d.initial_codes || [];
  _axialCodes   = d.axial_codes   || [];
  _focusedCodes = d.focused_codes || [];
  _workingHypotheses = d.working_hypotheses || [];
  _ncKeys = new Set(d.nc_keys || []);
  syncNcMarks(document);
  _codeMemos = {};
  _initialCodes.forEach(function(ic) { _codeMemos['ic:'+ic.name] = ic.memo || ''; });
  _axialCodes.forEach(function(ac) { _codeMemos['ax:'+ac.name] = ac.memo || ''; });
  (d.focused_memos || []).forEach(function(fc) { _codeMemos['fc:'+fc.name] = fc.memo || ''; });
  _codeBook = {};
  (d.codebook || []).forEach(function(c) { _codeBook[c.key] = c; });
  const ta = document.getElementById('tree-memo-ta');
  if (ta && ta.dataset.codeName) {
    setPaneChain(ta.dataset.codeType, ta.dataset.codeName);
    if (document.activeElement !== ta) ta.value = _codeMemos[ta.dataset.codeType + ':' + ta.dataset.codeName] || '';
    fillCodebookPane(ta.dataset.codeName, ta.dataset.codeType);
  }
});
function closeSubmenu() {
  clearTimeout(_subLeaveTimer);
  if (_subsubmenu) { _subsubmenu.remove(); _subsubmenu = null; }
  if (_submenu) { _submenu.remove(); _submenu = null; }
}
function closePopup() {
  const ae = document.activeElement;
  const inMenu = !!ae && ((_popup && _popup.contains(ae)) || (_submenu && _submenu.contains(ae)) || (_subsubmenu && _subsubmenu.contains(ae)));
  closeSubmenu();
  if (!_popup) return;
  const back = inMenu ? _menuReturn : null;
  _popup.remove(); _popup = null;
  if (back && back.isConnected && back !== document.body) back.focus({ preventScroll: true });
  setTimeout(function() { if (!_popup && !document.querySelector(".qualia-prompt-overlay") && window.CSS && CSS.highlights) CSS.highlights.delete("qualia-sel"); }, 0);
}
var _menuReturn = null, _submenuTrigger = null, _kbdMode = false;
document.addEventListener("keydown", function() { _kbdMode = true; }, true);
document.addEventListener("mousedown", function() { _kbdMode = false; }, true);
function menuItems(menu) {
  return Array.from(menu.querySelectorAll("button, input, select, textarea, summary")).filter(function(el) {
    return !el.disabled && el.offsetParent !== null && !el.classList.contains("menu-close");
  });
}
function menuKeyNav(e) {
  if (!_popup) return;
  const active = document.activeElement;
  const inSub = !!(_submenu && _submenu.contains(active));
  const menu = inSub ? _submenu : _popup;
  const inMenu = menu.contains(active);
  const typing = !!active && (active.tagName === "INPUT" || active.tagName === "TEXTAREA");
  const stop = function() { e.preventDefault(); e.stopImmediatePropagation(); };
  if (inSub && (e.key === "Escape" || (e.key === "ArrowLeft" && !typing))) {
    stop();
    const back = _submenuTrigger;
    closeSubmenu();
    if (back && back.isConnected) back.focus({ preventScroll: true });
    return;
  }
  if (e.key === "ArrowRight" && inMenu && !inSub && active.dataset && active.dataset.submenu) { stop(); active.click(); return; }
  if (e.key !== "ArrowDown" && e.key !== "ArrowUp" && e.key !== "Home" && e.key !== "End") return;
  if (typing && (e.key === "Home" || e.key === "End")) return;
  const items = menuItems(menu);
  if (!items.length) return;
  stop();
  let i = items.indexOf(active);
  if (e.key === "Home") i = 0;
  else if (e.key === "End") i = items.length - 1;
  else if (i < 0) i = e.key === "ArrowDown" ? 0 : items.length - 1;
  else i = (i + (e.key === "ArrowDown" ? 1 : -1) + items.length) % items.length;
  items[i].focus({ preventScroll: true });
  items[i].scrollIntoView({ block: "nearest" });
}
document.addEventListener("keydown", menuKeyNav, true);
function tokenKeyOpen(e) {
  const t = e.target;
  if (!t || !t.matches || !t.matches(".code-label .code-token[tabindex]")) return;
  if (e.key !== "Enter" && e.key !== " ") return;
  e.preventDefault();
  const r = t.getBoundingClientRect();
  t.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, view: window,
    clientX: r.left + 4, clientY: r.bottom }));
}
document.addEventListener("keydown", tokenKeyOpen);
function trapTab(e, box) {
  if (e.key !== "Tab") return;
  const f = Array.prototype.filter.call(box.querySelectorAll('button, [href], input, select, textarea, [tabindex]:not([tabindex="-1"])'),
    function(el) { return !el.disabled && el.offsetParent !== null; });
  if (!f.length) return;
  const first = f[0], last = f[f.length - 1];
  if (e.shiftKey && document.activeElement === first) { e.preventDefault(); last.focus(); }
  else if (!e.shiftKey && document.activeElement === last) { e.preventDefault(); first.focus(); }
}
function kbdActivate(e) {
  if (e.key !== "Enter" && e.key !== " ") return;
  const t = e.target;
  if (!t || !t.matches || !t.matches(".tree-node[tabindex], .fold-btn, .kbd-link, .memo-quote[data-ann-id], .wh-ev-memo[data-wh-id][tabindex], .nc-link[data-nc-key], .matrix-cell[tabindex], .diagram-arrow-label[tabindex]")) return;
  e.preventDefault();
  const target = t.matches(".diagram-arrow-label") ? (t.querySelector("rect[onclick]") || t) : t;
  const r = target.getBoundingClientRect();
  target.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, view: window,
    clientX: r.left + Math.min(8, r.width / 2), clientY: r.top + Math.min(8, r.height / 2) }));
}
document.addEventListener("keydown", kbdActivate);
function clearJustFocus() { document.querySelectorAll(".wh-just-item.just-focus").forEach(function(el) { el.classList.remove("just-focus"); }); }
function showWhJustification(id) {
  const item = Array.from(document.querySelectorAll(".wh-just-item[data-just-wh-id]")).find(function(el) { return el.dataset.justWhId === id; });
  if (!item) return;
  const fold = item.closest(".code-panel.collapsed");
  if (fold) {
    fold.classList.remove("collapsed");
    syncFoldStates(fold);
    fold.querySelectorAll("textarea[data-wh-just-key]").forEach(autoResizeWhJust);
  }
  clearJustFocus();
  item.classList.add("just-focus");
  item.scrollIntoView({ block: "center", behavior: Math.abs(item.getBoundingClientRect().top) > 2 * window.innerHeight ? "auto" : "smooth" });
}
$(document).on("click", ".diagram-arrow-label.just-link", function() { showWhJustification(this.dataset.justWhId || ""); });
document.addEventListener("mousedown", function(e) {
  if (!document.querySelector(".wh-just-item.just-focus")) return;
  if (!e.target.closest(".just-focus")) clearJustFocus();
}, true);
function syncFoldStates(root) {
  (root || document).querySelectorAll(".fold-btn").forEach(function(b) {
    const box = b.closest(".code-panel, .memo-section");
    b.setAttribute("aria-expanded", box && box.classList.contains("collapsed") ? "false" : "true");
  });
}
function addTabHeadings() {
  const tabs = document.getElementById("tabs");
  const content = tabs ? tabs.nextElementSibling : null;
  if (!content) return;
  tabs.querySelectorAll(":scope > li > a[data-value]").forEach(function(a) {
    const pane = content.querySelector(':scope > .tab-pane[data-value="' + a.dataset.value + '"]');
    if (!pane || pane.querySelector(":scope > h2.tab-heading")) return;
    const h = document.createElement("h2");
    h.className = "sr-only tab-heading";
    h.textContent = a.textContent.trim();
    pane.insertBefore(h, pane.firstChild);
  });
}
function announceNotification(n) {
  clearTimeout(n._a11yTimer);
  n._a11yTimer = setTimeout(function() { announceNow(n); }, 80);
}
function announceNow(n) {
  if (!n.isConnected) return;
  const c = n.querySelector(".shiny-notification-content-text") || n.querySelector(".shiny-notification-content") || n;
  const text = (c.textContent || "").replace(/\s+/g, " ").trim();
  if (!text || text === n._a11yText) return;
  n._a11yText = text;
  const urgent = n.classList.contains("shiny-notification-error") || n.classList.contains("shiny-notification-warning");
  const region = document.getElementById(urgent ? "a11y-alert" : "a11y-status");
  if (!region) return;
  region.textContent = "";
  setTimeout(function() { region.textContent = text; }, 60);
}
function watchNotifications() {
  const hook = function(panel) {
    if (panel.dataset.a11yWatched) return;
    panel.dataset.a11yWatched = "1";
    panel.querySelectorAll(".shiny-notification").forEach(announceNotification);
    new MutationObserver(function(ms) {
      ms.forEach(function(m) {
        const t = m.target.nodeType === 1 ? m.target : m.target.parentElement;
        const n = t && t.closest ? t.closest(".shiny-notification") : null;
        if (n) { announceNotification(n); return; }
        m.addedNodes.forEach(function(nd) {
          if (nd.nodeType === 1 && nd.classList.contains("shiny-notification")) announceNotification(nd);
        });
      });
    }).observe(panel, { childList: true, subtree: true, characterData: true });
  };
  const p = document.getElementById("shiny-notification-panel");
  if (p) hook(p);
  new MutationObserver(function() {
    const q = document.getElementById("shiny-notification-panel");
    if (q) hook(q);
  }).observe(document.body, { childList: true });
}
$(document).on("click", ".skip-link", function(e) {
  e.preventDefault();
  const tabs = document.getElementById("tabs");
  const pane = tabs && tabs.nextElementSibling ? tabs.nextElementSibling.querySelector(":scope > .tab-pane.active") : null;
  const target = pane || document.getElementById("main-content");
  if (!target.hasAttribute("tabindex")) target.setAttribute("tabindex", "-1");
  target.focus();
});
$(document).on("shiny:value", function() { setTimeout(function() { syncFoldStates(); }, 50); });
$(function() { watchNotifications(); addTabHeadings(); syncFoldStates(); });
function clearAnnFocus() {
  document.querySelectorAll(".ann-highlight").forEach(el => el.classList.remove("ann-highlight"));
  document.querySelectorAll(".interview-text.ann-focus").forEach(el => el.classList.remove("ann-focus"));
}
function clearCodeFocus() {
  document.querySelectorAll(".code-highlight").forEach(el => el.classList.remove("code-highlight"));
  document.querySelectorAll(".interview-text.code-focus").forEach(el => el.classList.remove("code-focus"));
}
function selectDataItem(iid) {
  if (!iid || !window.Shiny) return;
  Shiny.setInputValue('select_data_item', iid, { priority: 'event' });
}
function visibleInterviewContainers() {
  return Array.from(document.querySelectorAll('.interview-text[data-interview-id]'))
    .filter(el => el.offsetParent !== null);
}
function activeDataTabInterviewId(containers) {
  const ids = new Set(containers.map(el => el.dataset.interviewId || ""));
  const activeLinks = Array.from(document.querySelectorAll('.nav-tabs li.active a[data-value]'));
  for (let i = activeLinks.length - 1; i >= 0; i--) {
    const value = activeLinks[i].dataset.value || "";
    if (value && value !== "All" && !/^t[0-9]+$/.test(value) && ids.has(value)) return value;
  }
  return "";
}
function currentCycleInterviewId() {
  const containers = visibleInterviewContainers();
  if (!containers.length) return "";
  const activeDataId = activeDataTabInterviewId(containers);
  if (activeDataId) return activeDataId;
  if (containers.length === 1) return containers[0].dataset.interviewId || "";
  const styles = getComputedStyle(document.documentElement);
  const headerH = parseFloat(styles.getPropertyValue('--header-h')) || 0;
  const tabsH = parseFloat(styles.getPropertyValue('--tabs-h')) || 0;
  const tabHeadH = parseFloat(styles.getPropertyValue('--tab-head-h')) || 0;
  const targetY = headerH + tabsH + tabHeadH + 12;
  let best = containers[0];
  let bestScore = Infinity;
  containers.forEach(function(el) {
    const rect = el.getBoundingClientRect();
    const coversTarget = rect.top <= targetY && rect.bottom >= targetY;
    const score = coversTarget ? 0 : Math.abs(rect.top - targetY);
    if (score < bestScore) {
      best = el;
      bestScore = score;
    }
  });
  return best.dataset.interviewId || "";
}
let _currentIidTimer = null;
let _lastSentCycleIid = null;
function sendCurrentCycleInterviewId() {
  if (!window.Shiny) return;
  clearTimeout(_currentIidTimer);
  _currentIidTimer = setTimeout(function() {
    const iid = currentCycleInterviewId();
    if (iid === _lastSentCycleIid) return;
    _lastSentCycleIid = iid;
    Shiny.setInputValue('current_cycle_iid', iid, { priority: 'event' });
  }, 80);
}
document.addEventListener('keydown', function(e) {
  if (e.key === 'Escape' && _popup) closePopup();
});
$(document).on("show.bs.modal", function() { if (_popup) closePopup(); });
function makePopup(x, y) {
  closePopup();
  setMenuCascade(x);
  const p = document.createElement("div");
  p.className = "code-popup code-menu-main";
  p.setAttribute("role", "menu");
  _menuReturn = document.activeElement;
  const vw = window.innerWidth, vh = window.innerHeight;
  const headerEl = document.getElementById("app-header");
  const minTop = (headerEl ? headerEl.offsetHeight : 0) + 6;
  p.style.left = Math.max(8, Math.min(x + 4, vw - 388)) + "px";
  p.style.top  = Math.max(minTop, y + 4) + "px";
  p.addEventListener("mousedown", e => e.preventDefault());
  p.addEventListener("toggle", function() { fitPopupInView(p); }, true);
  const x0 = document.createElement("button");
  x0.type = "button";
  x0.className = "menu-close";
  x0.tabIndex = -1;
  x0.setAttribute("aria-label", "Close menu");
  x0.title = "Close (Esc)";
  x0.textContent = "\u00d7";
  x0.addEventListener("click", function(e) { e.stopPropagation(); closePopup(); });
  p.appendChild(x0);
  document.body.appendChild(p);
  _popup = p;
  if (_kbdMode) setTimeout(function() {
    if (!p.isConnected || p.contains(document.activeElement)) return;
    const first = menuItems(p)[0];
    if (first) first.focus({ preventScroll: true });
  }, 0);
  requestAnimationFrame(function() {
    if (!p.isConnected) return;
    const rect = p.getBoundingClientRect();
    if (rect.bottom > vh - 4) p.style.top  = Math.max(minTop, y - rect.height - 4) + "px";
    if (rect.top    < minTop) p.style.top  = minTop + "px";
    if (rect.right  > vw - 4) p.style.left = Math.max(4, x - rect.width  - 4) + "px";
  });
  return p;
}
function fitPopupInView(p) {
  if (!p.isConnected) return;
  const vh = window.innerHeight;
  const headerEl = document.getElementById("app-header");
  const minTop = (headerEl ? headerEl.offsetHeight : 0) + 6;
  p.style.maxHeight = "";
  p.style.overflowY = "";
  const rect = p.getBoundingClientRect();
  if (rect.bottom > vh - 4) p.style.top = Math.max(minTop, vh - 4 - rect.height) + "px";
  if (rect.height > vh - 4 - minTop) {
    p.style.maxHeight = (vh - 4 - minTop) + "px";
    p.style.overflowY = "auto";
  }
}
const CONTENT_LABEL = /^(\u24D8 )?(Show|See\/edit) /;
function setActionLabel(b, text) {
  b.textContent = text;
  b.classList.toggle("has-content", CONTENT_LABEL.test(text));
}
function addBtn(parent, label, cls, fn, extraStyle) {
  const b = document.createElement("button");
  b.className = "btn btn-xs " + cls;
  b.setAttribute("role", "menuitem");
  if (extraStyle) b.style.cssText = extraStyle;
  b.textContent = label;
  b.onclick = () => { closePopup(); fn(); };
  parent.appendChild(b);
}
function addHint(parent, text) {
  const d = document.createElement("div");
  d.className = "popup-hint";
  d.textContent = text;
  parent.appendChild(d);
}
function escapeHtml(s) {
  return String(s || '').replace(/[&<>"']/g, function(ch) {
    return ({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'})[ch];
  });
}
const ROLE_META = {
  ic:   { letter: "O", label: "Open code" },
  ax:   { letter: "A", label: "Axial code" },
  fc:   { letter: "S", label: "Selective code" },
  note: { letter: "N", label: "Excerpt note" }
};
function lv(role) { return ROLE_META[role].label.toLowerCase(); }
function codeTokenHtml(role, name, count) {
  const meta = ROLE_META[role];
  const glyph = meta ? '<span class="code-token__role" aria-hidden="true">' + meta.letter + '</span><span class="sr-only">' + escapeHtml(meta.label) + ': </span>' : '';
  const cnt = (count === undefined || count === null || count === '') ? '' :
    '<span class="code-count">' + escapeHtml(count) + '</span>';
  return '<span class="code-token code-token--' + role + '">' + glyph +
    '<span class="code-token__name">' + escapeHtml(name) + '</span>' + cnt + '</span>';
}
function codeChainHtml(ic, ax, fc, lead) {
  const parts = [];
  if (fc) parts.push(codeTokenHtml('fc', fc, ''));
  if (ax) parts.push(codeTokenHtml('ax', ax, ''));
  if (ic) parts.push(codeTokenHtml('ic', ic, ''));
  return '<span class="code-chain">' + (lead || '') +
    parts.join('<span class="code-chain-sep">&#8250;</span>') + '</span>';
}
function whNum(id) {
  const n = parseInt(String(id || "").replace(/^\D*/, ""), 10);
  return isNaN(n) ? Infinity : n;
}
function whChipsHtml(wh) {
  const parts = (wh || "").split("|").filter(Boolean).sort(function(a, b) {
    return whNum(a.split(":")[0]) - whNum(b.split(":")[0]);
  }).map(function(s) {
    const i = s.indexOf(":");
    const id = s.slice(0, i), status = s.slice(i + 1) || "supports";
    const st = '<span class="' + escapeHtml(status) + '">' + escapeHtml(status) + '</span>';
    return '<span class="code-token code-token--wh"><span class="code-token__name">' +
      escapeHtml(id) + ': ' + st + '</span></span>';
  });
  return parts.length ? '<span class="wh-inline-label">' + parts.join(" ") + '</span>' : "";
}
function addMenuHeader(parent, title, chainHtml) {
  const d = document.createElement("div");
  d.className = "menu-header";
  d.innerHTML = '<div class="menu-title">' + escapeHtml(title) + '</div>' + (chainHtml || '');
  parent.appendChild(d);
}
function addMenuGroup(parent, title) {
  const d = document.createElement("div");
  d.className = "menu-group";
  const h = document.createElement("div");
  h.className = "menu-group-title";
  h.textContent = title;
  d.appendChild(h);
  parent.appendChild(d);
  return d;
}
function addMenuAction(parent, label, cls, fn, extraStyle) {
  addBtn(parent, label, cls, fn, extraStyle);
}
function addMemoMenuAction(parent, label, cls, fn) {
  addBtn(parent, label, cls, fn);
  const b = parent.lastElementChild;
  setActionLabel(b, label);
  b.onclick = () => { closeSubmenu(); fn(); markMemoSource([b]); keepPopupBesideMemo(); };
  return b;
}
function addSubMenu(parent, btnLabel, btnCls, itemNodes, extraTopNode, triggerStyle) {
  const btn = document.createElement("button");
  btn.className = "btn btn-xs " + btnCls;
  btn.style.cssText = "display:block;width:100%;text-align:left;font-size:12px;" +
    "border-radius:3px;margin-bottom:2px;" + (triggerStyle || "");
  btn.innerHTML = btnLabel + ' <span aria-hidden="true" style="float:right;font-size:10px;opacity:.7;">&#9654;</span>';
  btn.setAttribute("role", "menuitem");
  btn.setAttribute("aria-haspopup", "menu");
  btn.dataset.submenu = "1";
  function openFlyout(mx, my) {
    clearTimeout(_subLeaveTimer);
    closeSubmenu();
    const sub = document.createElement("div");
    sub.className = "code-popup";
    sub.style.minWidth = "180px";
    sub.style.maxHeight = "320px";
    sub.style.overflowY = "auto";
    const srch = document.createElement("input");
    srch.type = "text";
    srch.placeholder = "Search\u2026";
    srch.style.cssText = "width:100%;box-sizing:border-box;margin-bottom:6px;" +
      "padding:3px 6px;font-size:12px;border:1px solid #ccc;border-radius:3px;outline:none;";
    srch.addEventListener("input", () => {
      const q = srch.value.toLowerCase();
      Array.from(sub.children).forEach(ch => {
        if (ch === srch || ch === srchWrap || ch === extraTopNode) return;
        const hay = (ch.textContent + " " + (ch.title || "") + " " + (ch.dataset.searchText || "")).toLowerCase();
        ch.style.display = (!q || hay.includes(q)) ? "" : "none";
      });
    });
    srch.addEventListener("mousedown", e => e.stopPropagation());
    srch.addEventListener("click",     e => e.stopPropagation());
    sub.appendChild(srch);
    const srchWrap = addSearchClear(srch);
    if (extraTopNode) sub.appendChild(extraTopNode);
    itemNodes.forEach(n => sub.appendChild(n));
    sub.style.zIndex = "10000";
    document.body.appendChild(sub);
    _submenu = sub;
    _submenuTrigger = btn;
    sub.setAttribute("role", "menu");
    srch.setAttribute("aria-label", "Search");
    requestAnimationFrame(function() {
      const menu = btn.closest(".code-popup") || parent;
      positionFlyout(sub, btn.getBoundingClientRect(), menu.getBoundingClientRect());
    });
    sub.addEventListener("mouseenter", () => clearTimeout(_subLeaveTimer));
    sub.addEventListener("mouseleave", () => {
      _subLeaveTimer = setTimeout(closeSubmenu, 320);
    });
    setTimeout(() => srch.focus(), 30);
  }
  btn.addEventListener("click", e => {
    e.stopPropagation();
    if (_submenu) closeSubmenu(); else openFlyout(e.clientX, e.clientY);
  });
  parent.appendChild(btn);
}
function sendCoded(container, payload) {
  const saved = container.scrollTop;
  const pageY = window.scrollY;
  const iid   = container.dataset.interviewId;
  let done = false;
  const obs = new MutationObserver(function() {
    if (done) return;
    const fresh = document.querySelector('.interview-text[data-interview-id="' + iid + '"]');
    if (fresh && fresh !== container) {
      done = true;
      obs.disconnect();
      if (saved > 0) fresh.scrollTop = saved;
      window.scrollTo(0, pageY);
    }
  });
  obs.observe(document.body, { childList: true, subtree: true });
  setTimeout(function() {
    if (!done) { done = true; obs.disconnect(); window.scrollTo(0, pageY); }
  }, 3000);
  Shiny.setInputValue("text_action", payload, { priority: "event" });
}
const _siv = (n, v, o) => Shiny.setInputValue(n, v, o);
function sendCodeAction(payload, opts) {
  const pageY = window.scrollY;
  const saved = {};
  document.querySelectorAll('.interview-text[data-interview-id]').forEach(function(c) {
    saved[c.dataset.interviewId] = { el: c, top: c.scrollTop };
  });
  let done = false;
  const obs = new MutationObserver(function() {
    if (done) return;
    let anyNew = false;
    Object.keys(saved).forEach(function(iid) {
      const fresh = document.querySelector('.interview-text[data-interview-id="' + iid + '"]');
      if (fresh && fresh !== saved[iid].el) {
        anyNew = true;
        if (saved[iid].top > 0) fresh.scrollTop = saved[iid].top;
        saved[iid].el = fresh;
      }
    });
    if (anyNew) { done = true; obs.disconnect(); window.scrollTo(0, pageY); }
  });
  obs.observe(document.body, { childList: true, subtree: true });
  setTimeout(function() {
    if (!done) { done = true; obs.disconnect(); window.scrollTo(0, pageY); }
  }, 3000);
  _siv("code_action", payload, opts || { priority: "event" });
}
function isLabelTextNode(n) {
  return n.parentElement && n.parentElement.closest(".code-label");
}
function domPointToRawOffset(container, node, offset) {
  if (!container || !node) return -1;
  const range = document.createRange();
  range.selectNodeContents(container);
  try {
    range.setEnd(node, offset);
  } catch (err) {
    return -1;
  }
  let count = 0;
  const walker = document.createTreeWalker(
    range.cloneContents(),
    NodeFilter.SHOW_TEXT,
    {
      acceptNode(n) {
        return isLabelTextNode(n) ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT;
      }
    }
  );
  while (walker.nextNode()) count += walker.currentNode.length;
  return count;
}
function rawOffsetToPoint(container, target) {
  let off = 0;
  const walker = document.createTreeWalker(container, NodeFilter.SHOW_TEXT, {
    acceptNode(n) {
      return isLabelTextNode(n) ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT;
    }
  });
  while (walker.nextNode()) {
    const n = walker.currentNode;
    const len = n.length;
    if (off + len >= target) return { node: n, offset: target - off };
    off += len;
  }
  return null;
}
function getSelectionRawBounds(container, range) {
  if (!container || !range || range.collapsed) return null;
  let start = domPointToRawOffset(container, range.startContainer, range.startOffset);
  let end = domPointToRawOffset(container, range.endContainer, range.endOffset);
  if (start < 0 || end < 0) return null;
  if (end < start) { const tmp = start; start = end; end = tmp; }
  if (end <= start) return null;
  const sp = rawOffsetToPoint(container, start);
  const ep = rawOffsetToPoint(container, end);
  if (!sp || !ep) return null;
  const tr = document.createRange();
  tr.setStart(sp.node, sp.offset);
  tr.setEnd(ep.node, ep.offset);
  const frag = tr.cloneContents();
  frag.querySelectorAll(".code-label").forEach(n => n.remove());
  const text = frag.textContent;
  if (!text.length || !/\S/.test(text)) return null;
  return { start: start + 1, end: end, text: text };
}
document.addEventListener("keydown", function(e) {
  if (e.target.closest && e.target.closest("#memo-panel input, #memo-panel textarea")) return;
  if ((e.ctrlKey || e.metaKey) && !e.shiftKey && e.key === "z") {
    e.preventDefault();
    Shiny.setInputValue("undo_btn", Math.random(), {priority:"event"});
  } else if ((e.ctrlKey || e.metaKey) && (e.key === "y" || (e.shiftKey && e.key === "z"))) {
    e.preventDefault();
    Shiny.setInputValue("redo_btn", Math.random(), {priority:"event"});
  }
});
function noteRowJump(row) {
  navigateToSeg("ann-" + row.dataset.annId, row.dataset.intvId);
}
$(document).on("click", ".note-side-row", function(e) { if (e.target.closest(".note-used-btn")) return; noteRowJump(this); });
$(document).on("click", ".note-used-btn", function(e) {
  e.stopPropagation();
  const used = !this.classList.contains("on");
  const card = this.closest("#memo-panel .memo-card");
  if (card) {
    card.classList.toggle("note-used", used);
    this.classList.toggle("on", used);
    this.setAttribute("aria-pressed", used ? "true" : "false");
    this.setAttribute("aria-label", used ? "Addressed" : "Mark as addressed");
    applyMemoFilter();
  }
  sendMemo({ type: "note_used", key: this.dataset.annId, used: used });
});
$(document).on("change", ".notes-hide-used", function() {
  const panel = this.closest(".notes-side-panel");
  if (panel) panel.classList.toggle("hide-used", this.checked);
});
$(document).on("keydown", ".note-side-row", function(e) {
  if (e.key !== "Enter" && e.key !== " ") return;
  if (e.target.closest(".note-used-btn")) return;
  e.preventDefault();
  noteRowJump(this);
});
$(document).on('change', '.wh-diagram-dir-wrap select', function() {
  const wrap = this.closest('.wh-diagram-dir-wrap');
  if (!wrap || !wrap.dataset.whId || !wrap.dataset.edgeKey) return;
  Shiny.setInputValue('wh_diag_dir_evt', {
    wh_id: wrap.dataset.whId,
    edge_key: wrap.dataset.edgeKey,
    direction: this.value || ''
  }, { priority: 'event' });
});
function autoResizeTextarea(el, minHeight) {
  if (!el) return;
  el.style.height = 'auto';
  el.style.height = Math.max(minHeight || 34, el.scrollHeight) + 'px';
}
function autoResizeWhJust(el) {
  autoResizeTextarea(el, 34);
}
function collectWhJustifications() {
  const out = {};
  document.querySelectorAll('textarea[data-wh-just-key]').forEach(function(el) {
    out[el.dataset.whJustKey] = el.value || '';
  });
  return out;
}
let _whMouseDrag = null;
let _whReorderTimer = null;
function clearWhMouseDragMarks() {
  document.querySelectorAll('.wh-row-dragging, .wh-drop-before, .wh-drop-after').forEach(function(el) {
    el.classList.remove('wh-row-dragging');
    el.classList.remove('wh-drop-before');
    el.classList.remove('wh-drop-after');
  });
}
function whRowFromPoint(x, y) {
  const el = document.elementFromPoint(x, y);
  return el ? el.closest('.wh-row[data-wh-reorder-key]') : null;
}
function whDropInfoFromPoint(x, y) {
  const row = whRowFromPoint(x, y);
  if (!row || !_whMouseDrag || row === _whMouseDrag.row) return null;
  const rect = row.getBoundingClientRect();
  return {
    row: row,
    key: row.dataset.whReorderKey || '',
    position: y > rect.top + rect.height / 2 ? 'after' : 'before'
  };
}
function currentWhOrderTokens() {
  return Array.from(document.querySelectorAll('.wh-list .wh-row[data-wh-reorder-key]'))
    .map(function(row) { return row.dataset.whReorderKey || ''; })
    .filter(function(x) { return x.length > 0; });
}
function whReorderPayload() {
  const tokens = currentWhOrderTokens();
  return {
    order_tokens: tokens,
    order_text: tokens.join('\n'),
    justifications: collectWhJustifications(),
    nonce: Math.random()
  };
}
function sendWhReorderNow() {
  if (typeof Shiny === 'undefined' || !Shiny.setInputValue) return;
  if (_whReorderTimer) {
    clearTimeout(_whReorderTimer);
    _whReorderTimer = null;
  }
  Shiny.setInputValue('wh_reorder', whReorderPayload(), { priority: 'event' });
}
function scheduleWhReorder() {
  if (_whReorderTimer) clearTimeout(_whReorderTimer);
  _whReorderTimer = setTimeout(sendWhReorderNow, 120);
}
function renumberWhRowsInDom() {
  document.querySelectorAll('.wh-list .wh-row[data-wh-reorder-key]').forEach(function(row, idx) {
    const id = row.querySelector('.wh-id');
    if (id) id.textContent = 'WH' + (idx + 1) + ':';
  });
}
document.addEventListener('input', function(e) {
  if (e.target && e.target.matches('textarea[data-wh-just-key]')) autoResizeWhJust(e.target);
});
$(document).on('shiny:value', function() {
  setTimeout(function() {
    document.querySelectorAll('textarea[data-wh-just-key]').forEach(autoResizeWhJust);
  }, 80);
});
function setTreePreviewMemo(codeName, codeType, memo) {
  const ta = document.getElementById('tree-memo-ta');
  if (ta) { ta.value = memo || ''; ta.dataset.codeType = codeType; ta.dataset.codeName = codeName; }
  fillCodebookPane(codeName, codeType);
}
function growTreeInputs() {
  requestAnimationFrame(function() {
    document.querySelectorAll('#tree-preview-panel .tree-memo-input').forEach(function(ta) {
      if (!ta.offsetParent) return;
      ta.style.height = 'auto';
      ta.style.height = (ta.scrollHeight + 2) + 'px';
    });
  });
}
$(document).on('input', '#tree-preview-panel .tree-memo-input', growTreeInputs);
$(document).on('click', '.data-attrs-btn', function(e) {
  e.preventDefault(); e.stopPropagation();
  Shiny.setInputValue('data_attrs_open', Date.now(), {priority:'event'});
});
let _attrCellFocus = null, _attrDrag = null, _attrCatAdd = null, _attrSug = null, _attrMenu = null;
function sendAttrCat(msg) { msg.nonce = Date.now() + Math.random(); Shiny.setInputValue('attr_cat', msg, {priority:'event'}); }
function attrColValues(attr) {
  const b = Array.from(document.querySelectorAll('.attr-col-btn')).find(x => x.dataset.attr === attr);
  try { return b ? JSON.parse(b.dataset.values || '[]') : []; } catch (err) { return []; }
}
function attrLayer() { return document.querySelector('.modal.in') || document.body; }
function closeAttrSuggest() { if (_attrSug) { _attrSug.box.remove(); _attrSug = null; } }
function attrSuggest(inp, all) {
  const q = all ? '' : inp.value.trim(), ql = q.toLowerCase();
  const vals = attrColValues(inp.dataset.attr);
  const hits = vals.filter(v => !ql || v.toLowerCase().includes(ql));
  const opts = hits.map(v => ({ value: v, label: v }));
  if (q && !vals.some(v => v.toLowerCase() === ql)) opts.push({ value: q, label: 'Add \u201C' + q + '\u201D as a new category', add: true });
  closeAttrSuggest();
  if (!opts.length) return;
  const box = document.createElement('div');
  box.className = 'attr-suggest';
  box.setAttribute('role', 'listbox');
  opts.forEach(function(o, k) {
    const it = document.createElement('div');
    it.className = 'attr-suggest-item' + (o.add ? ' attr-suggest-add' : '');
    it.setAttribute('role', 'option');
    it.textContent = o.label;
    it.addEventListener('mousedown', function(e) { e.preventDefault(); commitAttrCell(inp, o.value); closeAttrSuggest(); });
    box.appendChild(it);
  });
  attrLayer().appendChild(box);
  const r = inp.getBoundingClientRect();
  box.style.left = r.left + 'px';
  box.style.minWidth = Math.max(r.width, 180) + 'px';
  const below = window.innerHeight - r.bottom;
  if (below < 180 && r.top > below) box.style.bottom = (window.innerHeight - r.top + 2) + 'px'; else box.style.top = (r.bottom + 2) + 'px';
  const cur = inp.value.trim().toLowerCase();
  _attrSug = { box: box, inp: inp, opts: opts, i: q ? 0 : (all ? opts.findIndex(o => o.value.toLowerCase() === cur) : -1) };
  markAttrSuggest();
}
function markAttrSuggest() {
  if (!_attrSug) return;
  Array.from(_attrSug.box.children).forEach((c, k) => c.classList.toggle('on', k === _attrSug.i));
  const on = _attrSug.box.children[_attrSug.i];
  if (on) on.scrollIntoView({ block: 'nearest' });
}
function commitAttrCell(inp, val) {
  val = (val == null ? inp.value : val).trim();
  const prev = inp.dataset.prev || '';
  const vals = attrColValues(inp.dataset.attr);
  const same = vals.find(v => v.toLowerCase() === val.toLowerCase());
  if (same) val = same;
  inp.value = val;
  if (val === prev) return;
  inp.dataset.prev = val;
  const td = inp.closest('td');
  if (td) td.classList.toggle('attr-missing', !val);
  const add = !!val && !same;
  if (add) _attrCellFocus = _attrCellFocus || { item: inp.dataset.item, attr: inp.dataset.attr };
  Shiny.setInputValue('attr_cell_set', { item: inp.dataset.item, attr: inp.dataset.attr, value: val, add: add }, {priority:'event'});
}
function attrCellBelow(inp, step) {
  const cells = Array.from(document.querySelectorAll('input.attr-cell')).filter(x => x.dataset.attr === inp.dataset.attr);
  return cells[cells.indexOf(inp) + step] || null;
}
function closeAttrColMenu(back) {
  if (!_attrMenu) return;
  const b = _attrMenu.btn;
  _attrMenu.box.remove(); _attrMenu = null;
  if (back && b && document.body.contains(b)) b.focus();
}
function openAttrColMenu(btn) {
  closeAttrColMenu(false);
  const attr = btn.dataset.attr, index = btn.dataset.index;
  const box = document.createElement('div');
  box.className = 'attr-col-menu';
  box.setAttribute('role', 'menu');
  const acts = [
    function() { Shiny.setInputValue('attr_panel', attr, {priority:'event'}); },
    function() {
      showPrompt('Rename the attribute \u201C' + attr + '\u201D', attr, function(v) {
        if (v && v.trim() && v.trim() !== attr) Shiny.setInputValue('attr_def_action', { type: 'rename', index: index, name: v.trim() }, {priority:'event'});
      });
    },
    function() {
      showConfirm('Delete the attribute \u201C' + attr + '\u201D?', 'Its categories are removed from every data item.', 'Delete', function() {
        Shiny.setInputValue('attr_def_action', { type: 'remove', index: index }, {priority:'event'});
      });
    }
  ];
  ['Categories\u2026', 'Rename\u2026', 'Delete'].forEach(function(label, k) {
    const it = document.createElement('button');
    it.type = 'button';
    it.className = 'attr-col-item' + (k === 2 ? ' attr-col-del' : '');
    it.setAttribute('role', 'menuitem');
    it.textContent = label;
    it.addEventListener('click', function() { closeAttrColMenu(k !== 1 && k !== 2); acts[k](); });
    box.appendChild(it);
  });
  attrLayer().appendChild(box);
  const r = btn.getBoundingClientRect();
  box.style.top = (r.bottom + 2) + 'px';
  box.style.left = Math.min(r.left, window.innerWidth - 180) + 'px';
  btn.setAttribute('aria-expanded', 'true');
  _attrMenu = { box: box, btn: btn };
  box.firstChild.focus();
}
$(document).on('click', '.attr-col-btn', function(e) {
  e.stopPropagation();
  if (_attrMenu && _attrMenu.btn === this) { closeAttrColMenu(true); return; }
  openAttrColMenu(this);
});
$(document).on('click', '.attr-add-col', function() {
  showPrompt('New attribute, e.g. Age group', '', function(v) {
    if (v && v.trim()) Shiny.setInputValue('attr_new', { name: v.trim(), nonce: Date.now() }, {priority:'event'});
  });
});
document.addEventListener('mousedown', function(e) {
  if (_attrMenu && !_attrMenu.box.contains(e.target) && !e.target.closest('.attr-col-btn')) closeAttrColMenu(false);
}, true);
$(document).on('input', 'input.attr-cell', function() { attrSuggest(this); });
$(document).on('click', 'input.attr-cell', function() { if (!_attrSug || _attrSug.inp !== this) attrSuggest(this, true); });
document.addEventListener('focusin', function(e) { if (e.target.matches && e.target.matches('input.attr-cell')) attrSuggest(e.target, true); });
document.addEventListener('focusout', function(e) {
  const t = e.target;
  if (!t.matches) return;
  if (t.matches('input.attr-cell')) { closeAttrSuggest(); commitAttrCell(t); return; }
  if (!t.matches('input.attr-cat-new')) return;
  const row = t.closest('.attr-cat-row'), list = t.closest('.attr-cat-list');
  if (!row || !list) return;
  const v = t.value.trim();
  if (v) {
    if (e.relatedTarget && e.relatedTarget.closest && e.relatedTarget.closest('.attr-cat-add')) _attrCatAdd = list.dataset.attr;
    sendAttrCat({ type: 'add', attr: list.dataset.attr, values: [v] });
  } else _attrCatAdd = null;
  row.remove();
});
document.addEventListener('keydown', function(e) {
  const t = e.target;
  if (_attrMenu && _attrMenu.box.contains(t)) {
    const items = Array.from(_attrMenu.box.children), k = items.indexOf(t);
    if (e.key === 'Escape') { e.preventDefault(); e.stopPropagation(); closeAttrColMenu(true); }
    else if (e.key === 'ArrowDown' || e.key === 'ArrowUp') { e.preventDefault(); items[(k + (e.key === 'ArrowDown' ? 1 : items.length - 1)) % items.length].focus(); }
    else if (e.key === 'Tab') closeAttrColMenu(false);
    return;
  }
  if (!t.classList) return;
  if (t.classList.contains('attr-cell')) {
    if (e.isComposing) return;
    if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
      e.preventDefault();
      if (!_attrSug || _attrSug.inp !== t) { attrSuggest(t, true); if (!_attrSug) return; }
      const n = _attrSug.opts.length;
      _attrSug.i = e.key === 'ArrowDown' ? (_attrSug.i + 1) % n : (_attrSug.i <= 0 ? n - 1 : _attrSug.i - 1);
      _attrSug.moved = true;
      markAttrSuggest();
    } else if (e.key === 'Tab') {
      if (_attrSug && _attrSug.inp === t && _attrSug.moved && _attrSug.i >= 0) t.value = _attrSug.opts[_attrSug.i].value;
    } else if (e.key === 'Enter') {
      e.preventDefault(); e.stopPropagation();
      const pick = _attrSug && _attrSug.inp === t && _attrSug.i >= 0 ? _attrSug.opts[_attrSug.i].value : null;
      closeAttrSuggest();
      const next = attrCellBelow(t, e.shiftKey ? -1 : 1);
      if (next) _attrCellFocus = { item: next.dataset.item, attr: next.dataset.attr };
      commitAttrCell(t, pick);
      if (next) next.focus(); else t.select();
    } else if (e.key === 'Escape') {
      e.preventDefault(); e.stopPropagation();
      if (_attrSug) { closeAttrSuggest(); return; }
      t.value = t.dataset.prev || '';
      t.blur();
    }
    return;
  }
  if (t.classList.contains('attr-cat-name') && (e.key === 'Enter' || e.key === 'Escape')) {
    e.preventDefault(); e.stopPropagation();
    if (e.key === 'Escape') t.value = t.classList.contains('attr-cat-new') ? '' : (t.closest('.attr-cat-row').dataset.value || '');
    if (e.key === 'Enter' && t.classList.contains('attr-cat-new') && t.value.trim()) _attrCatAdd = t.closest('.attr-cat-panel').dataset.attr;
    t.blur();
  }
}, true);
$(document).on('change', 'input.attr-cat-name', function() {
  const inp = this, row = inp.closest('.attr-cat-row'), attr = inp.closest('.attr-cat-list').dataset.attr;
  if (!row || inp.classList.contains('attr-cat-new')) return;
  const v = inp.value.trim();
  if (!v) { inp.value = row.dataset.value; return; }
  if (v !== row.dataset.value) sendAttrCat({ type: 'rename', attr: attr, value: row.dataset.value, new: v });
});
$(document).on('click', '.attr-cat-add', function() {
  const list = this.closest('.attr-cat-panel').querySelector('.attr-cat-list');
  let inp = list.querySelector('.attr-cat-new');
  if (!inp) {
    const row = document.createElement('div');
    row.className = 'attr-cat-row attr-cat-row-new';
    inp = document.createElement('input');
    inp.type = 'text';
    inp.className = 'attr-cat-name attr-cat-new form-control input-sm';
    inp.placeholder = 'New category';
    inp.autocomplete = 'off';
    inp.setAttribute('aria-label', 'New category');
    row.appendChild(inp);
    list.appendChild(row);
  }
  inp.focus();
});
$(document).on('click', '.attr-cat-del', function() {
  const row = this.closest('.attr-cat-row'), attr = this.closest('.attr-cat-list').dataset.attr, v = row.dataset.value;
  const n = parseInt(row.dataset.n || '0', 10);
  const go = function() { sendAttrCat({ type: 'delete', attr: attr, value: v }); };
  if (!n) { go(); return; }
  showConfirm('Delete the category \u201C' + v + '\u201D?', n + (n === 1 ? ' data item has' : ' data items have') + ' it and will lose it.', 'Delete', go);
});
$(document).on('click', '.attr-cat-close', function() { Shiny.setInputValue('attr_panel', '', {priority:'event'}); });
$(document).on('dragstart', '.attr-cat-handle', function(e) {
  _attrDrag = this.closest('.attr-cat-row');
  _attrDrag.classList.add('attr-cat-dragging');
  e.originalEvent.dataTransfer.effectAllowed = 'move';
  e.originalEvent.dataTransfer.setData('text/plain', _attrDrag.dataset.value);
  e.originalEvent.dataTransfer.setDragImage(_attrDrag, 10, 10);
});
$(document).on('dragover', '.attr-cat-list', function(e) {
  if (!_attrDrag || _attrDrag.parentNode !== this) return;
  e.preventDefault();
  const over = e.target.closest('.attr-cat-row');
  if (!over || over === _attrDrag || !over.dataset.value) return;
  const r = over.getBoundingClientRect();
  this.insertBefore(_attrDrag, e.originalEvent.clientY > r.top + r.height / 2 ? over.nextSibling : over);
});
$(document).on('drop', '.attr-cat-list', function(e) { if (_attrDrag) e.preventDefault(); });
$(document).on('dragend', '.attr-cat-handle', function() {
  const row = _attrDrag;
  _attrDrag = null;
  if (!row) return;
  row.classList.remove('attr-cat-dragging');
  const list = row.parentNode;
  if (list) sendAttrCat({ type: 'reorder', attr: list.dataset.attr, values: Array.from(list.querySelectorAll('.attr-cat-row[data-value]')).map(c => c.dataset.value) });
});
Shiny.addCustomMessageHandler('attr_cell_focus', function(d) {
  const c = Array.from(document.querySelectorAll('input.attr-cell')).find(x => x.dataset.attr === d.attr);
  _attrCellFocus = { attr: d.attr, item: c ? c.dataset.item : null };
});
$(document).on('shiny:value', function(e) {
  if (e.name === 'data_attrs_table') {
    closeAttrSuggest(); closeAttrColMenu(false);
    if (_attrCellFocus) setTimeout(function() {
      const f = _attrCellFocus;
      _attrCellFocus = null;
      const c = Array.from(document.querySelectorAll('input.attr-cell')).find(x => x.dataset.attr === f.attr && (!f.item || x.dataset.item === f.item));
      if (c) { c.focus(); c.select(); }
    }, 0);
  }
  if (e.name === 'data_attrs_body' && _attrCatAdd) setTimeout(function() {
    const a = _attrCatAdd;
    _attrCatAdd = null;
    const p = Array.from(document.querySelectorAll('.attr-cat-panel')).find(x => x.dataset.attr === a);
    if (p) p.querySelector('.attr-cat-add').click();
  }, 0);
});
let _codeBook = {};
function fillCodebookPane(codeName, codeType) {
  const cb = _codeBook[codeType + ':' + codeName] || {};
  const ex = document.getElementById('tree-cb-example');
  const ids = cb.examples || [], texts = cb.example_texts || [];
  if (ex) {
    document.getElementById('tree-cb-wrap').style.display = (codeType === 'fc' || !texts.length) ? 'none' : '';
    ex.textContent = '';
    texts.forEach(function(t) {
      const line = document.createElement('div');
      line.className = 'tree-cb-example-item';
      line.textContent = t;
      ex.appendChild(line);
    });
  }
  document.querySelectorAll('#tree-pane-seg .pin-example-btn').forEach(function(b) {
    const on = ids.indexOf(b.dataset.segId) >= 0;
    b.classList.toggle('on', on);
    b.textContent = on ? '\u2605 Example' : '\u2606 Pin as example';
  });
  growTreeInputs();
}
$(document).on('click', '.pin-example-btn', function(e) {
  e.stopPropagation();
  if (this.closest('.evidence-sidebar')) keepEvidenceScroll();
  sendCodeAction({ type:'pin_example', code_type:this.dataset.codeType, code_name:this.dataset.codeName,
    seg_id:this.dataset.segId }, {priority:'event'});
});
function openSidebarSeg(codeName, snipsHtml, codeType) {
  const panel = document.getElementById('tree-preview-panel');
  if (!panel) return;
  document.getElementById('tree-preview-title').textContent = codeName;
  const segPane = document.getElementById('tree-pane-seg');
  if (segPane) {
    segPane.innerHTML = snipsHtml || '<p style="color:#6b6b6b;font-size:12px;"><em>No excerpts assigned yet.</em></p>';
  }
  if (codeType) setTreePreviewMemo(codeName, codeType, _codeMemos[codeType+':'+codeName] || '');
  panel.classList.add('open');
  growTreeInputs();
}
function openSidebarCode(codeName, codeType, snipsHtml) {
  openSidebarSeg(codeName, snipsHtml, codeType);
}
let _treePanelOrigin = "", _treePanelCode = "";
function markOpenTreeRow() {
  document.querySelectorAll('.tree-node-row.tree-row-open').forEach(function(r) { r.classList.remove('tree-row-open'); });
  const panel = document.getElementById('tree-preview-panel');
  if (!_treePanelCode || !panel.classList.contains('open')) return;
  const i = _treePanelCode.indexOf(':'), ct = _treePanelCode.slice(0, i), cn = _treePanelCode.slice(i + 1);
  document.querySelectorAll('.tree-node[data-code-type="' + ct + '"]').forEach(function(n) {
    if (n.dataset.codeName === cn && n.closest('.tree-node-row')) n.closest('.tree-node-row').classList.add('tree-row-open');
  });
}
function closeTreePanel() {
  document.getElementById('tree-preview-panel').classList.remove('open', 'side-origin', 'table-origin');
  _treePanelCode = "";
  markOpenTreeRow();
}
function dropPanelReturn() {
  if (_tabReturn && (_tabReturn.tab === 't3' || (_tabReturn.tab === 't5' && _tabReturn.panel))) { _tabReturn = null; showTabReturn(false); }
}
$(document).on('click', '#tree-preview-close', function() {
  closeTreePanel();
  dropPanelReturn();
});
$(document).on('shown.bs.tab', function(e) {
  if (!$(e.target).closest('#tabs').length) return;
  const panel = document.getElementById('tree-preview-panel');
  const tab = $(e.target).data('value');
  if (panel && ((_treePanelOrigin === "side" && tab !== 't3') || (_treePanelOrigin === "table" && tab !== 't5'))) closeTreePanel();
});
let _treeCardsNonce = 0;
function setPaneChain(ct, cn) {
  const el = document.getElementById('tree-pane-chain');
  if (!el) return;
  let ic = "", ax = "", fc = "";
  if (ct === "ic") {
    ic = cn;
    if (_twoLevel) fc = _icSelective[cn] || "";
    else { ax = _icAxial[cn] || ""; fc = ax ? (_axSelective[ax] || "") : ""; }
  } else if (ct === "ax") { ax = cn; fc = _axSelective[cn] || ""; }
  else fc = cn;
  el.innerHTML = codeChainHtml(ic, ax, fc);
}
function openTreeCode(ct, cn, origin) {
  _treeOpenedAt = Date.now();
  dropPanelReturn();
  document.getElementById('tree-preview-panel').classList.toggle('side-origin', origin === "side");
  document.getElementById('tree-preview-panel').classList.toggle('table-origin', origin === "table");
  _treePanelOrigin = origin;
  _treePanelCode = ct + ":" + cn;
  openSidebarCode(cn, ct, '<p style="color:#6b6b6b;font-size:12px;"><em>Loading excerpts\u2026</em></p>');
  setPaneChain(ct, cn);
  _treeCardsNonce += 1;
  Shiny.setInputValue('tree_cards_req', { type: ct, name: cn, nonce: _treeCardsNonce }, { priority: 'event' });
  markOpenTreeRow();
}
$(document).on('click', '.side-tree .tree-node[data-code-type]', function(e) {
  e.stopImmediatePropagation();
  const ct = this.dataset.codeType, cn = this.dataset.codeName;
  const saved = _savedSel;
  if (saved) {
    _savedSel = null;
    if (ct === "ic") sendCoded(saved.container, { type: "assign_initial_code", interview_id: saved.iid, start: saved.start, end: saved.end, text: saved.text, code_name: cn });
    else Shiny.setInputValue("sel_code_assign", { level: ct, interview_id: saved.iid, start: saved.start, end: saved.end, code_name: cn, nonce: Date.now() + Math.random() }, { priority: "event" });
    return;
  }
  const panel = document.getElementById('tree-preview-panel');
  if (panel.classList.contains('open') && _treePanelCode === ct + ":" + cn) { closeTreePanel(); return; }
  openTreeCode(ct, cn, "side");
});
$(document).on("click", ".code-tbl .tbl-seg", function() {
  const segId = this.dataset.segId, intvId = this.dataset.intvId || "";
  _tabReturn = { tab: 't5', segId: segId, idx: Array.from(document.querySelectorAll('.code-tbl .tbl-seg')).indexOf(this), pageY: window.scrollY };
  _pendingFocusSeg = { segId: segId, intvId: intvId };
  Shiny.setInputValue("nav_to_seg", { seg_id: segId, intv_id: intvId }, { priority: "event" });
});
let _cbLastLink = null;
function memoJumpReturn() {
  if (!document.querySelector('.nav-tabs li.active a[data-value="t5"]')) return;
  const link = _cbLastLink && document.contains(_cbLastLink) ? _cbLastLink : null;
  const sel = '.code-tbl .' + (link ? link.classList[0] : 'tbl-wh');
  _tabReturn = { tab: 't5', sel: sel, segId: '', idx: link ? Array.from(document.querySelectorAll(sel)).indexOf(link) : -1, pageY: window.scrollY };
}
function leaveMemoForData(segId) {
  memoJumpReturn();
  const tp = document.getElementById('tree-preview-panel');
  if (tp.classList.contains('open') && _treePanelOrigin === "side" && document.querySelector('.nav-tabs li.active a[data-value="t3"]')) {
    _tabReturn = { tab: 't3', segId: segId, boxTop: tp.scrollTop, pageY: window.scrollY, panel: true, code: _treePanelCode };
    tp.classList.remove('open');
    markOpenTreeRow();
    showTabReturn(true);
  } else if (tp.classList.contains('open') && _treePanelOrigin !== "table") closeTreePanel();
  if (!_memoPinned) closeMemoPanel();
}
$(document).on("click", ".code-tbl .tbl-code", function() {
  const code = this.dataset.code || "", i = code.indexOf(":");
  if (i < 0) return;
  const panel = document.getElementById('tree-preview-panel');
  if (panel.classList.contains('open') && _treePanelOrigin === "table" && _treePanelCode === code) { closeTreePanel(); return; }
  openTreeCode(code.slice(0, i), code.slice(i + 1), "table");
});
$(document).on("click", ".code-tbl .tbl-nc", function() {
  _cbLastLink = this;
  markCodebookSource(this);
  openMemoAt("kind:nc", { type: "focus_nc", key: this.dataset.ncKey || "", filter: "kind:nc" });
});
$(document).on("click", ".code-tbl .tbl-data", function() {
  const name = this.dataset.intvId || "";
  if (!name) return;
  _tabReturn = { tab: 't5', sel: '.code-tbl .tbl-data', segId: '', idx: Array.from(document.querySelectorAll('.code-tbl .tbl-data')).indexOf(this), pageY: window.scrollY };
  _pendingFocusSeg = null;
  $('.nav-tabs a[data-value="t3"]').one('shown.bs.tab', function() {
    _pendingDataScroll = { name: name, until: Date.now() + 3000 };
    let tries = 0;
    const waitForText = function() {
      const el = Array.from(document.querySelectorAll('.interview-text[data-interview-id]')).find(function(c) { return c.dataset.interviewId === name; });
      if (el && el.offsetHeight) { scrollToDataItem(name); return; }
      if (++tries < 50) setTimeout(waitForText, 100);
    };
    setTimeout(waitForText, 120);
  });
  Shiny.setInputValue("nav_to_seg", { seg_id: "", intv_id: name }, { priority: "event" });
});
$(document).on("click", ".code-tbl .tbl-wh", function() {
  _cbLastLink = this;
  markCodebookSource(this);
  Shiny.setInputValue("wh_ev_memo_open", { seg_id: this.dataset.segId || "", wh_id: this.dataset.whId || "", nonce: Date.now() }, { priority: "event" });
});
$(document).on("click", ".code-tbl td.tbl-link-cell", function(e) {
  if (e.target.closest(".tbl-seg, .tbl-code, .tbl-wh, .tbl-data, .tbl-nc")) return;
  const link = this.querySelector(".tbl-seg, .tbl-code, .tbl-wh, .tbl-data");
  if (link) link.click();
});
$(document).on("click", ".agree-row", function(e) {
  if ($(e.target).closest(".agree-res").length) return;
  const segId = this.dataset.segId || "", intvId = this.dataset.intvId || "";
  _tabReturn = { tab: 't7', agree: true, segId: segId, idx: Array.from(document.querySelectorAll('.agree-row')).indexOf(this), pageY: window.scrollY };
  _pendingFocusSeg = segId ? { segId: segId, intvId: intvId } : null;
  Shiny.setInputValue("nav_to_seg", { seg_id: segId, intv_id: intvId }, { priority: "event" });
});
$(document).on("keydown", ".agree-row", function(e) {
  if ($(e.target).closest(".agree-res").length) return;
  if (e.key !== "Enter" && e.key !== " ") return;
  e.preventDefault();
  this.click();
});
$(document).on("change", ".agree-res-select, .agree-res-note", function() {
  const row = this.closest(".agree-row");
  if (!row) return;
  const sel = row.querySelector(".agree-res-select"), note = row.querySelector(".agree-res-note");
  const oc = sel ? sel.value : "";
  row.classList.toggle("res-settled", ["kept", "adopted", "changed"].indexOf(oc) >= 0);
  row.classList.toggle("res-still", oc === "still");
  Shiny.setInputValue("agree_resolve", { key: row.dataset.agreeKey || "", outcome: oc, note: note ? note.value : "",
    nonce: Date.now() }, { priority: "event" });
});
$(document).on("input", ".agree-res-note", function() { growTextToFit(this); });
var _agreeFold = {};
document.addEventListener("toggle", function(e) {
  const d = e.target;
  if (d && d.matches && d.matches("details.agree-level, details.agree-section") && d.dataset.fold) _agreeFold[d.dataset.fold] = d.open;
}, true);
$(document).on("shiny:value", function(e) {
  if (e.name !== "agreement_ui") return;
  setTimeout(function() {
    document.querySelectorAll("details.agree-level, details.agree-section").forEach(function(d) {
      if (d.dataset.fold in _agreeFold) d.open = _agreeFold[d.dataset.fold];
    });
    document.querySelectorAll(".agree-res-note").forEach(function(t) { if (t.value) growTextToFit(t); });
  }, 0);
});
$(document).on("keydown", ".code-tbl .tbl-seg, .code-tbl .tbl-code, .code-tbl .tbl-wh, .code-tbl .tbl-data, .code-tbl .tbl-nc", function(e) {
  if (e.key !== "Enter" && e.key !== " ") return;
  e.preventDefault();
  this.click();
});
Shiny.addCustomMessageHandler('tree_cards', function(d) {
  if (d.nonce !== _treeCardsNonce) return;
  const pane = document.getElementById('tree-pane-seg');
  if (!pane) return;
  pane.innerHTML = d.html;
  initCardWhPanels(pane);
});
function applyTreeFilter() {
  const input = document.getElementById("tree_filter");
  const q = input ? input.value.toLowerCase().trim() : "";
  document.querySelectorAll(".side-tree .tree-block").forEach(function(block) {
    let any = !q;
    block.querySelectorAll(".tree-search-hit").forEach(function(n) { n.classList.remove("tree-search-hit"); });
    const headerNodes = Array.from(block.querySelectorAll(":scope > p .tree-node[data-code-name]"));
    const headerMatch = headerNodes.some(function(n) {
      return (n.dataset.codeName || "").toLowerCase().includes(q);
    });
    headerNodes.forEach(function(n) {
      if (q && (n.dataset.codeName || "").toLowerCase().includes(q)) n.classList.add("tree-search-hit");
    });
    if (headerMatch) any = true;
    Array.from(block.querySelectorAll("li")).reverse().forEach(function(li) {
      const nodes = Array.from(li.querySelectorAll(".tree-node[data-code-name]"));
      const match = !q || nodes.some(function(n) {
        return (n.dataset.codeName || "").toLowerCase().includes(q);
      });
      li.classList.toggle("tree-filter-hidden", !match);
      if (match) any = true;
      nodes.forEach(function(n) {
        if (q && (n.dataset.codeName || "").toLowerCase().includes(q)) n.classList.add("tree-search-hit");
      });
    });
    block.classList.toggle("tree-filter-hidden", !any);
    block.classList.toggle("tree-collapsed", !q && _treeCollapsed.has(treeFoldKey(block)));
  });
}
document.addEventListener("input", function(e) {
  if (e.target && e.target.id === "tree_filter") applyTreeFilter();
});
const _treeCollapsed = new Set();
function treeFoldKey(b) { return (b.closest(".side-tree") ? "side:" : "") + b.dataset.treeKey; }
function applyTreeCollapsed() {
  document.querySelectorAll(".tree-block[data-tree-key]").forEach(function(b) {
    b.classList.toggle("tree-collapsed", _treeCollapsed.has(treeFoldKey(b)));
  });
}
document.addEventListener("click", function(e) {
  const tg = e.target.closest && e.target.closest(".tree-toggle");
  if (tg) {
    e.stopPropagation();
    const key = treeFoldKey(tg.closest(".tree-block"));
    if (_treeCollapsed.has(key)) _treeCollapsed.delete(key); else _treeCollapsed.add(key);
    applyTreeCollapsed();
  }
});
$(document).on("shiny:value", function(e) { if (e.name === "tree_side_ui") setTimeout(function() { applyTreeCollapsed(); applyTreeFilter(); markOpenTreeRow(); }, 0); });
document.addEventListener("click", function(e) {
  const panel = document.getElementById("tree-preview-panel");
  if (!panel.classList.contains("open") || !e.target.closest) return;
  if (e.target.closest('#tree-preview-panel, #memo-panel, .code-popup, .modal, .modal-backdrop, .qualia-prompt-overlay, .selectize-dropdown, #shiny-notification-panel, #tab-return-btn')) return;
  if (_treePanelOrigin === "side" && !e.target.closest('.side-tree .tree-node[data-code-type]')) closeTreePanel();
  else if (_treePanelOrigin === "table" && !e.target.closest('.tbl-code, td.tbl-link-cell:has(.tbl-code)')) closeTreePanel();
  else if (_treePanelOrigin === "memo") closeTreePanel();
}, true);
let _sideTreeScroll = { tree: 0, bar: 0 };
document.addEventListener("scroll", function(e) {
  const t = e.target;
  if (!t || !t.classList) return;
  if (t.classList.contains("side-tree")) _sideTreeScroll.tree = t.scrollTop;
  else if (t.classList.contains("coding-sidebar")) _sideTreeScroll.bar = t.scrollTop;
}, true);
$(document).on("shiny:value", function(e) {
  if (e.name !== "tree_side_ui" || _treeFocusCode) return;
  const keep = { tree: _sideTreeScroll.tree, bar: _sideTreeScroll.bar };
  const put = function() {
    const st = document.querySelector(".side-tree"), sb = document.querySelector(".coding-sidebar");
    if (st) st.scrollTop = keep.tree;
    if (sb) sb.scrollTop = keep.bar;
  };
  requestAnimationFrame(put);
  setTimeout(put, 0);
});
$(document).on("shiny:value", function() { setTimeout(applyTreeFilter, 60); });
$(document).on('change', '#tree-memo-ta', function() {
  const ta = this;
  if (!ta.dataset.codeType || !ta.dataset.codeName) return;
  _codeMemos[ta.dataset.codeType + ":" + ta.dataset.codeName] = ta.value.trim();
  sendMemo({ type: "edit", kind: "code", key: ta.dataset.codeType + ":" + ta.dataset.codeName, value: ta.value, redraw: true });
});
function jumpToSpan(el) {
  const segId = el.dataset && el.classList.contains('coded-span') ? el.dataset.segId : '';
  const r = el.getBoundingClientRect();
  const far = Math.abs(r.top - window.innerHeight / 2) > 2 * window.innerHeight;
  el.scrollIntoView({ behavior: far ? 'auto' : 'smooth', block: 'center' });
  setTimeout(function() {
    let t = el;
    if (!t.isConnected) {
      if (!segId || document.querySelector('.code-highlight')) return;
      t = document.querySelector('.coded-span[data-seg-id="' + segId + '"]');
      if (!t) return;
      t.classList.add('code-highlight');
      const c = t.closest('.interview-text');
      if (c) c.classList.add('code-focus');
    }
    const q = t.getBoundingClientRect();
    if (q.bottom < 0 || q.top > window.innerHeight) t.scrollIntoView({ block: 'center' });
  }, 1000);
}
function applySegFocus(segId, intvId) {
  const container = document.querySelector('.interview-text[data-interview-id="'+intvId+'"]');
  if (!container) return;
  _pendingFocusSeg = null;
  clearCodeFocus();
  clearAnnFocus();
  if (segId.indexOf('ann-') === 0) {
    const parts = container.querySelectorAll('.note-range[data-ann-ids~="' + segId.slice(4) + '"]');
    const label = container.querySelector('[data-seg-id="'+segId+'"]');
    if (!parts.length && !label) return;
    container.classList.add('ann-focus');
    if (parts.length) parts.forEach(el => el.classList.add('ann-highlight'));
    else (label.closest('.coded-span') || label).classList.add('ann-highlight');
    jumpToSpan(parts[0] || label);
    return;
  }
  container.classList.add('code-focus');
  const span = container.querySelector('.coded-span[data-seg-id="'+segId+'"]');
  if (span) { span.classList.add('code-highlight'); jumpToSpan(span); }
}
let _memoActive = null;
let _memoFilter = "";
let _memoPendingFocus = null;
let _memoDrag = null;
let _memoPinned = false, _memoOpenedAt = 0, _treeOpenedAt = 0;
function setMemoPanel(on, reset, quiet) {
  if (!on) memoHistSave();
  if (on) _memoOpenedAt = Date.now();
  if (!on) { _memoPinned = false; _memoActive = null; }
  else if (reset) _memoPinned = true;
  document.body.classList.toggle("memo-beside", on);
  const panel = document.getElementById("memo-panel");
  panel.classList.toggle("open", on);
  document.getElementById("memo_nb_btn").classList.toggle("memo-open", on);
  document.body.classList.toggle("memo-open", on);
  if (!on && _treePanelOrigin === "memo") closeTreePanel();
  $(panel).trigger(on ? "shown" : "hidden");
  if (on && !quiet) { memoHistSave(); memoHistPush(_memoFilter, null); sendMemo({ type: "refresh", reset: !!reset }); refreshMemoList(); }
}
let _memoHist = [], _memoHistI = -1, _memoHistNav = false, _memoLastCard = null;
function memoCardSel(card) {
  return card.dataset.memoId ? '.memo-card[data-memo-id="' + CSS.escape(card.dataset.memoId) + '"]'
    : '.memo-card[data-edit-kind="' + card.dataset.editKind + '"][data-edit-key="' + CSS.escape(card.dataset.editKey || "") + '"]';
}
function memoHistSave() {
  const cur = _memoHist[_memoHistI];
  if (!cur || !document.getElementById("memo-panel").classList.contains("open")) return;
  cur.top = document.querySelector(".memo-panel-body").scrollTop;
  cur.sel = _memoLastCard;
}
function memoHistButtons() {
  document.getElementById("memo-back").disabled = _memoHistI <= 0;
  document.getElementById("memo-fwd").disabled = _memoHistI >= _memoHist.length - 1;
}
function memoHistPush(filter, sel) {
  if (_memoHistNav) return;
  const cur = _memoHist[_memoHistI];
  _memoLastCard = sel;
  if (cur && cur.filter === filter && cur.sel === sel) return;
  _memoHist = _memoHist.slice(0, _memoHistI + 1);
  _memoHist.push({ filter: filter, sel: sel, top: 0 });
  if (_memoHist.length > 200) _memoHist.shift();
  _memoHistI = _memoHist.length - 1;
  memoHistButtons();
}
function memoHistGo(step) {
  const i = _memoHistI + step;
  if (i < 0 || i >= _memoHist.length) return;
  memoHistSave();
  _memoHistI = i;
  const h = _memoHist[i];
  _memoHistNav = true;
  _memoFilter = h.filter;
  document.querySelector(".memo-search").value = "";
  const card = h.sel ? document.querySelector("#memo-panel " + h.sel) : null;
  if (card) for (let sec = card.closest(".memo-section"); sec; sec = sec.parentElement.closest(".memo-section"))
    if (sec.classList.contains("collapsed")) { _memoFolded.delete(memoSectionKey(sec)); sec.classList.remove("collapsed"); }
  syncFoldStates(document.getElementById("memo-panel"));
  applyMemoFilter();
  const body = document.querySelector(".memo-panel-body");
  clearMemoCardFocus();
  if (card && card.offsetParent) {
    _memoFocusSel = h.sel;
    _memoFocusEdit = false;
    card.classList.add("memo-card-worked");
    body.scrollTop += card.getBoundingClientRect().top - body.getBoundingClientRect().top - 40;
  } else body.scrollTop = h.top || 0;
  _memoLastCard = h.sel;
  _memoHistNav = false;
  memoHistButtons();
}
$(document).on("click", "#memo-back", function() { memoHistGo(-1); });
$(document).on("click", "#memo-fwd", function() { memoHistGo(1); });
document.addEventListener("focusin", function(e) {
  const card = e.target.closest && e.target.closest("#memo-panel .memo-card");
  if (card && !_memoHistNav) _memoLastCard = memoCardSel(card);
});
let _memoPendingTimer = null;
function openMemoAt(filter, payload) {
  memoHistSave();
  clearMemoFilter();
  _memoFilter = filter;
  const panel = document.getElementById("memo-panel");
  panel.classList.add("memo-pending");
  clearTimeout(_memoPendingTimer);
  _memoPendingTimer = setTimeout(function() { panel.classList.remove("memo-pending"); }, 2500);
  setMemoPanel(true, false, true);
  if (payload) sendMemo(payload);
}
function openCodeMemoPane(codeType, codeName) {
  const panel = document.getElementById('tree-preview-panel');
  if (!(panel.classList.contains('open') && _treePanelCode === codeType + ":" + codeName)) openTreeCode(codeType, codeName, "side");
  panel.scrollTop = 0;
  setTimeout(function() {
    const ta = document.getElementById('tree-memo-ta');
    if (!ta) return;
    ta.focus({ preventScroll: true });
    ta.setSelectionRange(ta.value.length, ta.value.length);
    growTreeInputs();
  }, 0);
}
function openNcMemo(key) {
  openMemoAt("kind:nc", { type: "focus_nc", key: key });
}
function openNoteMemo(annId) {
  openMemoAt("kind:note", { type: "focus_note", key: annId });
}
function sendMemo(payload) {
  Shiny.setInputValue("memo_action", Object.assign(payload, { nonce: Date.now() + Math.random() }), { priority: "event" });
}
function clearMemoFilter() {
  _memoFilter = "";
  document.querySelector(".memo-search").value = "";
}
function applyMemoFilter() {
  const val = _memoFilter;
  document.querySelectorAll("#memo-panel .memo-chip-filter").forEach(function(c) { c.classList.toggle("active", c.dataset.filter === val); });
  const q = document.querySelector(".memo-search").value.trim().toLowerCase();
  const notesOnly = val === "kind:note";
  document.getElementById("memo-panel").classList.toggle("notes-filter", notesOnly);
  const hideUsed = notesOnly && document.querySelector("#memo-panel .memo-hide-used").checked;
  const fsel = memoFocusSelector();
  document.querySelectorAll("#memo-panel .memo-card").forEach(function(card) {
    const part = function(sel) { const el = card.querySelector(sel); return el ? el.textContent : ""; };
    const title = card.querySelector(".memo-title");
    const text = [title ? title.value : "", card.querySelector(".memo-text").value, part(".memo-links"), part(".memo-about"),
      part(".memo-kind"), part(".memo-quote"), card.dataset.memoType || ""].join(" ").toLowerCase();
    const shown = !val || card.dataset.memoKind === val.slice(5);
    card.style.display = shown && (!q || text.includes(q)) && !(hideUsed && card.classList.contains("note-used") && !(fsel && card.matches(fsel))) ? "" : "none";
  });
  document.querySelectorAll("#memo-panel .memo-section").forEach(function(sec) {
    const any = Array.from(sec.querySelectorAll(".memo-card")).some(function(c) { return c.style.display !== "none"; });
    sec.style.display = any ? "" : "none";
  });
  growVisibleMemoText();
}
function growMemoText(t) {
  t.style.height = "0px";
  t.style.height = Math.min(t.scrollHeight + 2, Math.round(window.innerHeight * 0.65)) + "px";
}
function growVisibleMemoText() {
  document.querySelectorAll("#memo-panel .memo-text, #memo-panel .memo-title").forEach(function(t) { if (t.offsetParent) growMemoText(t); });
}
const _memoFolded = new Set();
function memoSectionKey(sec) {
  const g = document.querySelector("#memo-panel .memo-group-btn.active");
  return (g ? g.dataset.view : "") + "|" + sec.querySelector(".memo-section-title").textContent;
}
$(document).on("click", "#memo-panel .memo-section-title", function() {
  const sec = this.closest(".memo-section"), key = memoSectionKey(sec);
  if (_memoFolded.has(key)) _memoFolded.delete(key); else _memoFolded.add(key);
  sec.classList.toggle("collapsed", _memoFolded.has(key));
  syncFoldStates(sec);
  growVisibleMemoText();
});
function refreshMemoList() {
  document.querySelectorAll("#memo-panel .memo-section").forEach(function(sec) {
    sec.classList.toggle("collapsed", _memoFolded.has(memoSectionKey(sec)));
  });
  syncFoldStates(document.getElementById("memo-panel"));
  if (document.querySelector('#memo-panel .memo-chip-filter') && !document.querySelector('#memo-panel .memo-chip-filter[data-filter="' + _memoFilter + '"]')) _memoFilter = "";
  applyMemoFilter();
  if (!_memoPendingFocus) { reapplyMemoCardFocus(); return; }
  const sel = memoFocusSelector();
  const card = document.querySelector('#memo-panel ' + sel);
  if (!card) return;
  _memoPendingFocus = null;
  clearTimeout(_memoPendingTimer);
  document.getElementById("memo-panel").classList.remove("memo-pending");
  for (let sec = card.closest(".memo-section"); sec; sec = sec.parentElement.closest(".memo-section"))
    if (sec.classList.contains("collapsed")) { _memoFolded.delete(memoSectionKey(sec)); sec.classList.remove("collapsed"); }
  syncFoldStates(document.getElementById("memo-panel"));
  const body = document.querySelector(".memo-panel-body");
  body.scrollTop += card.getBoundingClientRect().top - body.getBoundingClientRect().top - 40;
  clearMemoCardFocus();
  _memoFocusSel = sel;
  memoHistPush(_memoFilter, memoCardSel(card));
  card.classList.add("memo-card-worked");
  const t = card.querySelector(".memo-text");
  _memoFocusEdit = !t.value.trim();
  if (_memoFocusEdit) {
    t.focus({ preventScroll: true });
    t.setSelectionRange(t.value.length, t.value.length);
  } else if (document.activeElement && document.activeElement.closest && document.activeElement.closest("#memo-panel .memo-card")) document.activeElement.blur();
}
let _memoFocusSel = null;
let _memoFocusEdit = false;
function markMemoCardWorked(card) {
  clearMemoCardFocus();
  _memoFocusSel = '.memo-card[data-memo-id="' + CSS.escape(card.dataset.memoId) + '"]';
  _memoFocusEdit = false;
  card.classList.add("memo-card-worked");
}
function memoFocusSelector() {
  const f = _memoPendingFocus;
  if (!f) return _memoFocusSel;
  return f.id ? '.memo-card[data-memo-id="' + f.id + '"]'
    : '.memo-card[data-edit-kind="' + (f.kind || "code") + '"][data-edit-key="' + CSS.escape(f.key) + '"]';
}
function clearMemoCardFocus(e) {
  if (e && e.target.closest && e.target.closest(".modal, .modal-backdrop, .selectize-dropdown, .code-popup, .qualia-prompt-overlay")) return;
  document.querySelectorAll("#memo-panel .memo-card-worked").forEach(function(c) {
    if (!e || !c.contains(e.target)) { c.classList.remove("memo-card-worked"); _memoFocusSel = null; }
  });
}
function reapplyMemoCardFocus() {
  if (!_memoFocusSel) return;
  const card = document.querySelector("#memo-panel " + _memoFocusSel);
  if (!card) return;
  card.classList.add("memo-card-worked");
  if (_memoFocusEdit && document.activeElement === document.body) {
    const t = card.querySelector(".memo-text");
    t.focus({ preventScroll: true });
    t.setSelectionRange(t.value.length, t.value.length);
  }
}
document.addEventListener("mousedown", clearMemoCardFocus, true);
Shiny.addCustomMessageHandler("memo_focus", function(d) {
  if (d.id) _memoActive = d.id;
  _memoPendingFocus = d;
  setTimeout(function() { refreshMemoList(); document.getElementById("memo-panel").classList.remove("memo-pending"); }, 1500);
});
function noPasswordManager(root) {
  (root || document).querySelectorAll('.selectize-input > input:not([data-bwignore])').forEach(function(i) {
    // Selectize's new-password hint can trigger Bitwarden on editable relationship directions.
    if (i.id.startsWith("link_dir_")) i.autocomplete = "off";
    i.setAttribute("data-bwignore", "true");
    i.setAttribute("data-1p-ignore", "true");
    i.setAttribute("data-lpignore", "true");
    i.setAttribute("data-form-type", "other");
    const sel = i.id ? document.getElementById(i.id.replace(/-selectized$/, "")) : null;
    if (sel && !i.getAttribute("aria-label")) {
      const lab = sel.getAttribute("aria-label") || ((document.querySelector('label[for="' + sel.id + '"]') || {}).textContent || "").trim();
      if (lab) i.setAttribute("aria-label", lab);
    }
  });
}
$(document).on("shiny:bound", function(e) { if (e.target && e.target.parentNode) noPasswordManager(e.target.parentNode); });
document.addEventListener("focusin", function(e) {
  const t = e.target;
  if (t && t.matches && t.matches(".selectize-input > input")) noPasswordManager(t.parentNode);
}, true);
$(function() { noPasswordManager(); });
Shiny.addCustomMessageHandler("note_created", function(d) {
  const card = document.querySelector('#memo-panel .memo-card-bank[data-edit-kind="note"][data-edit-key="new"]');
  if (!card) return;
  card.dataset.editKey = d.id;
  const about = card.querySelector(".memo-about");
  if (about && d.num && !about.querySelector(".memo-role-note")) {
    const sq = document.createElement("span");
    sq.className = "memo-chip-role memo-role-note";
    sq.textContent = d.num;
    about.appendChild(sq);
  }
  const del = card.querySelector(".memo-card-head .memo-delete");
  if (del && !card.querySelector(".note-used-btn")) del.insertAdjacentHTML("beforebegin", d.used_btn);
  Object.keys(d.nums || {}).forEach(function(id) {
    const sq = document.querySelector('#memo-panel .memo-card-bank[data-edit-kind="note"][data-edit-key="' + id + '"] .memo-role-note');
    if (sq) sq.textContent = d.nums[id];
  });
});
Shiny.addCustomMessageHandler("memo_close", function(d) { setMemoPanel(false); });
Shiny.addCustomMessageHandler("memo_open", function(d) { openMemoAt(d.filter || "", null); });
$(document).on("shiny:value", function(e) {
  if (e.name !== "memo_list_ui" && e.name !== "memo_tools_ui") return;
  const body = document.querySelector(".memo-panel-body");
  const top = body.scrollTop;
  const keep = e.name === "memo_list_ui";
  const sel = _memoFocusSel, old = sel ? document.querySelector("#memo-panel " + sel) : null;
  const at = old && old.offsetParent ? old.getBoundingClientRect().top - body.getBoundingClientRect().top : null;
  setTimeout(function() {
    const pending = !!_memoPendingFocus;
    refreshMemoList();
    if (!keep || pending) return;
    body.scrollTop = top;
    const card = at !== null && _memoFocusSel === sel ? document.querySelector("#memo-panel " + sel) : null;
    if (card && !card.offsetParent) {
      for (let sec = card.closest(".memo-section"); sec; sec = sec.parentElement.closest(".memo-section"))
        if (sec.classList.contains("collapsed")) { _memoFolded.delete(memoSectionKey(sec)); sec.classList.remove("collapsed"); }
      syncFoldStates(document.getElementById("memo-panel"));
    }
    if (card && card.offsetParent) body.scrollTop += card.getBoundingClientRect().top - body.getBoundingClientRect().top - at;
  }, 0);
});
function closeMemoPanel() {
  const panel = document.getElementById("memo-panel");
  if (panel.contains(document.activeElement)) document.activeElement.blur();
  setMemoPanel(false);
}
window.addEventListener("keydown", function(e) {
  if (e.key !== "Escape" || e.isComposing || e.ctrlKey || e.metaKey || e.altKey) return;
  if (_popup || document.querySelector(".qualia-prompt-overlay, .modal.in, .selectize-dropdown:not([style*='display: none'])")) return;
  const tp = document.getElementById("tree-preview-panel");
  const paneOpen = tp.classList.contains("open");
  const memoTemp = document.body.classList.contains("memo-open") && !_memoPinned;
  if (!paneOpen && !memoTemp) return;
  e.preventDefault();
  if (memoTemp && (!paneOpen || _memoOpenedAt >= _treeOpenedAt)) { closeMemoPanel(); return; }
  if (tp.contains(document.activeElement)) document.activeElement.blur();
  closeTreePanel();
  dropPanelReturn();
}, true);
function toggleMemoPanel() {
  if (!document.body.classList.contains("memo-open")) setMemoPanel(true, true);
  else if (_memoPinned) closeMemoPanel();
  else _memoPinned = true;
}
$(document).on("click", "#memo_nb_btn", toggleMemoPanel);
document.addEventListener("keydown", function(e) {
  if (e.key !== "m" && e.key !== "M") return;
  if (e.ctrlKey || e.metaKey || e.altKey || e.repeat || e.defaultPrevented) return;
  const t = e.target;
  if (t && t.closest && t.closest("input, textarea, select, [contenteditable]:not([contenteditable='false'])")) return;
  if (_popup || document.querySelector(".modal.in, .qualia-prompt-overlay")) return;
  const btn = document.getElementById("memo_nb_btn");
  if (!btn || btn.disabled) return;
  e.preventDefault();
  if (document.activeElement && document.activeElement !== document.body) document.activeElement.blur();
  toggleMemoPanel();
});
$(document).on("click", "#memo-close", closeMemoPanel);
$(document).on("click", "#new_note_btn", function() {
  const saved = _savedSel;
  if (!saved) { Shiny.setInputValue("new_note_nosel", Date.now() + Math.random(), { priority: "event" }); return; }
  _savedSel = null;
  openMemoAt("kind:note", { type: "new_note", interview_id: saved.iid, start: saved.start, end: saved.end, text: saved.text });
});
let _treeFocusCode = null;
function applyTreeFocusCode() {
  const f = _treeFocusCode;
  if (!f || Date.now() > f.until) { _treeFocusCode = null; return; }
  const node = Array.from(document.querySelectorAll('.tree-node[data-code-type="' + f.type + '"]'))
    .find(n => n.dataset.codeName === f.name && n.offsetParent);
  if (!node) return;
  _treeFocusCode = null;
  const block = node.closest(".tree-block");
  if (block && block.classList.contains("tree-collapsed")) block.querySelector(".tree-toggle").click();
  const row = node.closest(".tree-node-row");
  row.scrollIntoView({ block: "center" });
  row.classList.add("tree-new-code");
  setTimeout(() => row.classList.remove("tree-new-code"), 2500);
}
Shiny.addCustomMessageHandler("tree_focus_code", function(d) {
  _treeFocusCode = { type: d.type, name: d.name, until: Date.now() + 5000 };
  setTimeout(applyTreeFocusCode, 1500);
});
$(document).on("shiny:value", function(e) {
  if (e.name === "tree_side_ui" && _treeFocusCode) setTimeout(applyTreeFocusCode, 0);
});
$(document).on("click", "#new_ac_btn", function() {
  const saved = _savedSel;
  _savedSel = null;
  Shiny.setInputValue("new_ac_open", saved ? { interview_id: saved.iid, start: saved.start, end: saved.end, nonce: Date.now() + Math.random() }
    : { nonce: Date.now() + Math.random() }, { priority: "event" });
});
$(document).on("click", "#new_ic_btn_side", function() {
  const saved = _savedSel;
  showPrompt("New " + lv("ic") + " name:", "", (name) => {
    if (!name) return;
    if (!saved) { Shiny.setInputValue("new_ic_empty", { name: name, nonce: Date.now() + Math.random() }, { priority: "event" }); return; }
    _savedSel = null;
    sendCoded(saved.container, { type: "new_initial_code", interview_id: saved.iid, start: saved.start, end: saved.end, text: saved.text, code_name: name });
  });
});
document.addEventListener("click", function(e) {
  if (_memoPinned || !document.body.classList.contains("memo-open")) return;
  const t = e.target;
  if (!t || !t.closest || !document.body.contains(t)) return;
  if (t.closest("#memo-panel, #memo_nb_btn, .code-popup, .modal, .modal-backdrop, .qualia-prompt-overlay, .selectize-dropdown, #tree-preview-panel, #shiny-notification-panel, #tab-return-btn")) return;
  closeMemoPanel();
}, true);
let _provHideIds = [], _provKeys = [], _provOn = false;
function applyProvHide() {
  document.querySelectorAll("#factor_inputs .var-row, #outcome_inputs .var-row").forEach(function(r) {
    r.classList.toggle("prov-hidden", _provHideIds.indexOf(r.dataset.varId) >= 0);
  });
  document.querySelectorAll("#link_inputs .link-row:not(.link-row-head)").forEach(function(r) {
    const sel = r.querySelectorAll("select");
    const hit = Array.prototype.some.call(sel, function(x) { return x.value && _provHideIds.indexOf(x.value) >= 0; });
    const v = Array.prototype.map.call(sel, function(x) { return x.value || ""; });
    const out = _provOn && v.length === 3 && v.every(Boolean) && _provKeys.indexOf(v.join("\r")) < 0;
    r.classList.toggle("prov-hidden", hit || out);
  });
}
Shiny.addCustomMessageHandler("prov_hide_vars", function(d) { _provHideIds = d.ids || []; _provOn = !!d.on; _provKeys = d.keys || []; applyProvHide(); });
$(document).on("shiny:value", function(e) {
  if (e.name === "factor_inputs" || e.name === "outcome_inputs" || e.name === "link_inputs") setTimeout(applyProvHide, 0);
});
$(document).on("change", "#link_inputs select", applyProvHide);
$(document).on("click", "#memo-new", function() {
  document.querySelector(".memo-search").value = "";
  _memoFilter = "kind:free";
  sendMemo({ type: "new", memo_type: "" });
});
$(document).on("input", "#memo-panel .memo-search", applyMemoFilter);
$(document).on("change", "#memo-panel .memo-hide-used", applyMemoFilter);
$(document).on("click", "#memo-panel .memo-chip-filter", function() { memoHistSave(); _memoFilter = this.dataset.filter; memoHistPush(_memoFilter, null); applyMemoFilter(); const b = document.querySelector("#memo-panel .memo-panel-body"); if (b) b.scrollTop = 0; });
$(document).on("click", "#memo-panel .memo-group-btn", function() {
  if (this.classList.contains("active")) return;
  sendMemo({ type: "view", value: this.dataset.view });
});
$(document).on("change", "#memo-panel .memo-show-empty", function() { sendMemo({ type: "show_empty", value: this.checked }); });
$(document).on("focusin", "#memo-panel .memo-card[data-memo-id]", function() { _memoActive = this.dataset.memoId; });
$(document).on("input", "#memo-panel .memo-text, #memo-panel .memo-title", function() { growMemoText(this); });
$(document).on("keydown", "#memo-panel .memo-title", function(e) { if (e.key === "Enter") { e.preventDefault(); this.blur(); } });
document.addEventListener("keydown", function(e) {
  if (e.key !== "Enter" || e.shiftKey || e.altKey || e.ctrlKey || e.metaKey || e.isComposing) return;
  const t = e.target;
  if (!t || !t.matches || !t.matches('.modal input[type="text"]') || t.closest(".selectize-control")) return;
  const m = t.closest(".modal");
  if (m.querySelectorAll('input[type="text"]:not(.selectize-control input), textarea, select').length !== 1) return;
  const ok = m.querySelector(".modal-footer .btn-primary:not([disabled])");
  if (!ok) return;
  e.preventDefault();
  setTimeout(function() { if (document.body.contains(ok)) ok.click(); }, 300);
});
$(document).on("change", "#memo-panel .memo-bank-text", function() {
  const card = this.closest(".memo-card");
  sendMemo({ type: "edit", kind: card.dataset.editKind, key: card.dataset.editKey, value: this.value });
});
$(document).on("change", "#memo-panel .memo-card[data-memo-id] .memo-title, #memo-panel .memo-card[data-memo-id] .memo-text, #memo-panel .memo-card[data-memo-id] .memo-type", function() {
  const card = this.closest(".memo-card");
  const field = this.classList.contains("memo-title") ? "title" : this.classList.contains("memo-text") ? "text" : "type";
  if (field === "type") { card.dataset.memoType = this.value; markMemoCardWorked(card); }
  sendMemo({ type: "set", id: card.dataset.memoId, field: field, value: this.value });
  applyMemoFilter();
});
$(document).on("click", "#memo-panel .memo-nc-btn", function() {
  sendMemo({ type: "mark_nc_seg", seg_id: this.dataset.segId, wh_id: this.dataset.whId });
});
$(document).on("click", "#memo-panel .memo-sampling-btn", function() {
  sendMemo({ type: "sampling_note", key: this.closest(".memo-card").dataset.editKey });
});
document.addEventListener("toggle", function(e) {
  if (e.target.id === "saturation_panel" && e.target.open) $(e.target).trigger("shown");
}, true);
$(document).on("click", "#memo-panel .memo-delete", function() {
  const card = this.closest(".memo-card"), note = card.dataset.editKind === "note", nc = card.dataset.editKind === "nc";
  const wh = card.dataset.editKind === "wh_memo" ? (this.dataset.whId || "the WH") : "";
  if (!this.classList.contains("armed")) {
    this.classList.add("armed");
    this.textContent = nc ? "Unmark negative case?" : note ? "Delete excerpt note?" : wh ? "Delete and unlink from " + wh + "?" : "Delete memo?";
    return;
  }
  if (wh) sendMemo({ type: "delete_wh_memo", key: card.dataset.editKey });
  else if (nc) sendMemo({ type: "delete_nc", key: card.dataset.editKey });
  else if (note) sendMemo({ type: "delete_note", key: card.dataset.editKey });
  else sendMemo({ type: "delete", id: card.dataset.memoId });
});
$(document).on("blur", "#memo-panel .memo-delete", function() {
  this.classList.remove("armed");
  this.innerHTML = "&times;";
});
$(document).on("click", "#memo-panel .memo-link-btn", function() {
  markMemoCardWorked(this.closest(".memo-card"));
  sendMemo({ type: "links_open", id: this.closest(".memo-card").dataset.memoId });
});
$(document).on("click", "#memo-panel .memo-chip-x", function(e) {
  e.stopPropagation();
  const id = this.closest(".memo-card").dataset.memoId, chip = this.closest(".memo-chip");
  if (chip.dataset.segId) sendMemo({ type: "unlink_seg", id: id, seg_id: chip.dataset.segId });
  else if (chip.dataset.code) sendMemo({ type: "unlink_code", id: id, code: chip.dataset.code });
  else if (chip.dataset.whId) sendMemo({ type: "unlink_wh", id: id, wh_id: chip.dataset.whId });
});
$(document).on("click", "#memo-panel .memo-chip-code", function(e) {
  if (e.target.closest(".memo-chip-x")) return;
  const code = this.dataset.code || "", i = code.indexOf(":");
  if (i < 0) return;
  const panel = document.getElementById("tree-preview-panel");
  if (panel && panel.classList.contains("open") && _treePanelCode === code) { closeTreePanel(); return; }
  const keep = panel && panel.classList.contains("open") && (_treePanelOrigin === "side" || _treePanelOrigin === "table");
  openTreeCode(code.slice(0, i), code.slice(i + 1), keep ? _treePanelOrigin : "memo");
});
$(document).on("click", "#memo-panel .memo-quote[data-ann-id]", function() {
  const annId = this.dataset.annId, intvId = this.dataset.intvId;
  leaveMemoForData("ann-" + annId);
  if (document.querySelector('.nav-tabs li.active a[data-value="t3"]')) {
    navigateToSeg("ann-" + annId, intvId);
  } else {
    _pendingFocusSeg = { segId: "ann-" + annId, intvId: intvId };
    Shiny.setInputValue("nav_to_seg", { seg_id: "ann-" + annId, intv_id: intvId }, { priority: "event" });
  }
});
$(document).on("click", "#memo-panel .memo-chip-seg", function() {
  const segId = this.dataset.segId, intvId = this.dataset.intvId;
  leaveMemoForData(segId);
  if (document.querySelector('.nav-tabs li.active a[data-value="t3"]')) {
    navigateToSeg(segId, intvId);
  } else {
    _pendingFocusSeg = { segId: segId, intvId: intvId };
    Shiny.setInputValue("nav_to_seg", { seg_id: segId, intv_id: intvId }, { priority: "event" });
  }
});
document.addEventListener("dragstart", function(e) {
  const handle = e.target.closest && e.target.closest(".memo-drag-handle");
  if (!handle) return;
  _memoDrag = handle.closest(".memo-card");
  e.dataTransfer.effectAllowed = "move";
  e.dataTransfer.setData("text/plain", "");
  _memoDrag.classList.add("memo-dragging");
});
document.addEventListener("dragover", function(e) {
  if (!_memoDrag) return;
  e.preventDefault();
  const card = e.target.closest(".memo-card[data-memo-id]");
  if (!card || card === _memoDrag || card.parentNode !== _memoDrag.parentNode) return;
  const r = card.getBoundingClientRect();
  card.parentNode.insertBefore(_memoDrag, e.clientY < r.top + r.height / 2 ? card : card.nextSibling);
});
document.addEventListener("drop", function(e) { if (_memoDrag) e.preventDefault(); });
document.addEventListener("dragend", function() {
  if (!_memoDrag) return;
  _memoDrag.classList.remove("memo-dragging");
  _memoDrag = null;
  sendMemo({ type: "reorder", ids: Array.from(document.querySelectorAll("#memo-panel .memo-card[data-memo-id]")).map(function(c) { return c.dataset.memoId; }) });
});
function navigateToSeg(segId, intvId) {
  _pendingFocusSeg = { segId: segId, intvId: intvId };
  selectDataItem(intvId);
  setTimeout(function() { applySegFocus(segId, intvId); }, 150);
}
function addSearchClear(input) {
  if (!input || input.closest(".search-wrap")) return input && input.closest(".search-wrap");
  const wrap = document.createElement("span");
  wrap.className = "search-wrap";
  if (input.style.marginBottom) wrap.style.marginBottom = input.style.marginBottom;
  input.parentNode.insertBefore(wrap, input);
  wrap.appendChild(input);
  const b = document.createElement("button");
  b.type = "button";
  b.className = "search-clear";
  b.setAttribute("aria-label", "Clear search");
  b.title = "Clear search";
  b.innerHTML = "&times;";
  b.addEventListener("mousedown", function(e) { e.preventDefault(); e.stopPropagation(); });
  b.addEventListener("click", function(e) {
    e.preventDefault(); e.stopPropagation();
    input.value = "";
    input.dispatchEvent(new Event("input", { bubbles: true }));
    input.focus();
  });
  wrap.appendChild(b);
  return wrap;
}
$(function() { document.querySelectorAll("#tree_filter, .memo-search").forEach(addSearchClear); });
let _memoSrc = [];
let _memoSrcKey = null;
function markMemoSource(els, key) {
  _memoSrc.forEach(function(el) { el.classList.remove("memo-src"); });
  _memoSrc = (els || []).filter(Boolean);
  _memoSrc.forEach(function(el) { el.classList.add("memo-src"); });
  _memoSrcKey = _memoSrc.length ? key || null : null;
}
function remarkMemoSource(root) {
  if (!_memoSrcKey || !root) return;
  const card = root.querySelector('.tree-snippet-card[data-seg-id="' + _memoSrcKey.seg + '"]');
  if (!card) return;
  const row = _memoSrcKey.wh ? card.querySelector('.wh-assign-row[data-wh-id="' + _memoSrcKey.wh + '"]') : null;
  markMemoSource([card, row], _memoSrcKey);
}
let _cbSrcSel = null, _cbSrcIdx = 0;
function markCodebookSource(el) {
  const box = el.closest('td.tbl-link-cell') || el;
  markMemoSource([box]);
  _cbSrcSel = el.classList.contains('tbl-nc') ? '.code-tbl .tbl-nc[data-nc-key="' + CSS.escape(el.dataset.ncKey || '') + '"]'
    : '.code-tbl .tbl-wh[data-seg-id="' + CSS.escape(el.dataset.segId || '') + '"][data-wh-id="' + CSS.escape(el.dataset.whId || '') + '"]';
  _cbSrcIdx = Math.max(0, Array.from(document.querySelectorAll(_cbSrcSel)).indexOf(el));
}
$(document).on("shiny:value", function(e) {
  if (e.name === "code_tbl" && _cbSrcSel) {
    setTimeout(function() {
      if (!_memoSrc.length || document.contains(_memoSrc[0])) return;
      const all = document.querySelectorAll(_cbSrcSel);
      const el = all[_cbSrcIdx] || all[0];
      if (el) markCodebookSource(el);
    }, 0);
  }
});
document.addEventListener("mousedown", function(e) {
  if (!_memoSrc.length || document.body.classList.contains("memo-open")) return;
  markMemoSource([]);
}, true);
const _whBoxOpen = new Set();
function whBoxKey(card) {
  const acc = card.closest(".wh-accordion-details");
  const wc = acc && acc.querySelector(".wh-card");
  return (wc ? wc.dataset.whId : "") + "|" + card.dataset.segId;
}
document.addEventListener("toggle", function(e) {
  const d = e.target;
  if (!d.matches || !d.matches("details.menu-evidence")) return;
  const card = d.parentElement;
  if (!card || !card.matches(".tree-snippet-card") || card.closest("#tree-preview-panel")) return;
  if (d.open) _whBoxOpen.add(whBoxKey(card)); else _whBoxOpen.delete(whBoxKey(card));
}, true);
function initCardWhPanels(root) {
  if (!root) return;
  root.querySelectorAll('.tree-snippet-card[data-wh-panel]').forEach(function(card) {
    if (card.querySelector(':scope > details.menu-evidence')) return;
    let ids = null;
    (card.dataset.whIds || "").split("|").filter(Boolean).forEach(function(p) {
      const i = p.indexOf("=");
      ids = ids || {};
      ids[p.slice(0, i)] = p.slice(i + 1);
    });
    addWorkingHypothesisMenus(card, card.dataset.segId, card.dataset.wh, card.dataset.whMemo,
      { label: "Link to WHs", ids: ids });
    const det = card.querySelector(':scope > details.menu-evidence');
    if (det && !card.closest("#tree-preview-panel") && _whBoxOpen.has(whBoxKey(card))) det.open = true;
  });
  remarkMemoSource(root);
}
$(document).on("shiny:value", function(e) {
  if (e.name !== "evidence_detail_ui" && e.name !== "wh_panel_ui") return;
  setTimeout(function() { initCardWhPanels(document.getElementById(e.name)); }, 0);
});
document.addEventListener("click", function(e) {
  if (e.target.closest && e.target.closest(".evidence-sidebar .menu-evidence .wh-status-chip, .evidence-sidebar .menu-evidence .wh-mini-action")) keepEvidenceScroll();
}, true);
let _tabReturn = null;
const TAB_RETURN_LABELS = { t3: 'Back to Code organization \u2192', t6: 'Back to Evidence \u2192', t5: 'Back to Codebook \u2192', t7: 'Back to Coder agreement \u2192' };
function showTabReturn(on) {
  let b = document.getElementById('tab-return-btn');
  if (!b && !on) return;
  if (!b) {
    b = document.createElement('button');
    b.type = 'button';
    b.id = 'tab-return-btn';
    document.body.appendChild(b);
  }
  if (on && _tabReturn) b.textContent = TAB_RETURN_LABELS[_tabReturn.tab] || '';
  b.classList.toggle('show', !!on);
}
function markTabReturnCard(root, selector) {
  document.querySelectorAll('.tab-return-last').forEach(function(c) { c.classList.remove('tab-return-last'); });
  const card = root && root.querySelector(selector);
  if (card) card.classList.add('tab-return-last');
}
function restoreTabReturn(r) {
  window.scrollTo(0, r.pageY);
  if (r.tab === 't7') {
    document.querySelectorAll('.tab-return-last').forEach(function(c) { c.classList.remove('tab-return-last'); });
    const row = document.querySelectorAll('.agree-row')[r.idx];
    if (row) {
      const sec = row.closest('details');
      if (sec && !sec.open) sec.open = true;
      row.classList.add('tab-return-last');
    }
  } else if (r.tab === 't5' && r.panel) {
    const panel = document.getElementById('tree-preview-panel');
    panel.classList.remove('side-origin');
    panel.classList.add('table-origin');
    _treePanelOrigin = "table";
    _treePanelCode = r.code || "";
    panel.classList.add('open');
    panel.scrollTop = r.boxTop;
    markTabReturnCard(panel, '.tree-snippet-card[data-seg-id="' + r.segId + '"]');
  } else if (r.tab === 't5') {
    document.querySelectorAll('.tab-return-last').forEach(function(c) { c.classList.remove('tab-return-last'); });
    let cell = document.querySelectorAll(r.sel || '.code-tbl .tbl-seg')[r.idx];
    if (!r.sel && (!cell || cell.dataset.segId !== r.segId)) cell = document.querySelector('.code-tbl .tbl-seg[data-seg-id="' + r.segId + '"]');
    if (cell) {
      const td = cell.closest('td');
      (td && td.classList.contains('tbl-link-cell') ? td : cell).classList.add('tab-return-last');
    }
  } else if (r.tab === 't3') {
    const panel = document.getElementById('tree-preview-panel');
    panel.classList.remove('table-origin');
    panel.classList.add('side-origin');
    _treePanelOrigin = "side";
    _treePanelCode = r.code || "";
    panel.classList.add('open');
    markOpenTreeRow();
    panel.scrollTop = r.boxTop;
    markTabReturnCard(panel, '.tree-snippet-card[data-seg-id="' + r.segId + '"]');
  } else {
    const box = document.querySelector('.evidence-sidebar');
    if (box) box.scrollTop = r.boxTop;
    markTabReturnCard(box, '.wh-accordion-details[open] .wh-evidence-card[data-seg-id="' + r.segId + '"]');
  }
}
$(document).on('shown.bs.tab', function(e) {
  if (!$(e.target).closest('#tabs').length) return;
  if ($(e.target).data('value') !== 't3') _tabReturn = null;
  showTabReturn(!!_tabReturn);
});
function openEvidenceWh() {
  const card = document.querySelector('.evidence-sidebar .wh-accordion-details[open] .wh-card');
  return card ? card.dataset.whId : '';
}
const _nowhOpen = new Set();
document.addEventListener("toggle", function(e) {
  const d = e.target;
  if (!d.matches || !d.matches(".wh-nowh[data-nowh]")) return;
  if (d.open) _nowhOpen.add(d.dataset.nowh); else _nowhOpen.delete(d.dataset.nowh);
}, true);
function reopenNowh() {
  document.querySelectorAll('.evidence-sidebar .wh-nowh[data-nowh]').forEach(function(d) {
    if (_nowhOpen.has(d.dataset.nowh) && !d.open) d.open = true;
  });
}
$(document).on('shiny:value', function(e) {
  if (e.name !== 'evidence_detail_ui') return;
  requestAnimationFrame(reopenNowh);
  setTimeout(reopenNowh, 0);
});
let _whHold = null;
function inOpenWhBody(t) {
  return !!(t && t.closest && t.closest(".evidence-sidebar .wh-accordion-details[open] .wh-card-body"));
}
$(document).on("shiny:value", function(e) {
  if (!_whHold || !e.binding || !e.binding.el || !e.binding.el.closest('.tab-pane[data-value="t6"]')) return;
  e.preventDefault();
  _whHold[e.name] = { binding: e.binding, value: e.value };
});
function releaseWhHold() {
  const held = _whHold;
  _whHold = null;
  if (!held || !Object.keys(held).length) return;
  keepEvidenceScroll();
  Object.keys(held).forEach(function(name) {
    const h = held[name];
    const evt = $.Event("shiny:value");
    evt.name = name;
    evt.value = h.value;
    evt.binding = h.binding;
    $(h.binding.el).trigger(evt);
    if (!evt.isDefaultPrevented()) h.binding.onValueChange(evt.value);
  });
}
let _whMouse = false;
document.addEventListener("mouseup", function() { _whMouse = false; }, true);
document.addEventListener("mousedown", function(e) {
  _whMouse = true;
  if (inOpenWhBody(e.target)) { if (!_whHold) _whHold = {}; return; }
  if (!_whHold) return;
  document.addEventListener("mouseup", function() { setTimeout(releaseWhHold, 0); }, { once: true, capture: true });
}, true);
document.addEventListener("focusin", function(e) {
  if (inOpenWhBody(e.target)) { if (!_whHold) _whHold = {}; return; }
  if (_whMouse) return;
  if (_whHold) setTimeout(releaseWhHold, 0);
}, true);
$(document).on("shown.bs.tab", function() { if (_whHold) releaseWhHold(); });
let _evidenceScrollTimer = null;
function keepEvidenceScroll() {
  const stopWaiting = function() {
    $(document).off('.evidenceScroll');
    clearTimeout(_evidenceScrollTimer);
  };
  stopWaiting();
  $(document).on('shiny:value.evidenceScroll', function(ev) {
    if (ev.name !== 'evidence_detail_ui') return;
    const box = document.querySelector('.evidence-sidebar');
    const top = box ? box.scrollTop : 0, wh = openEvidenceWh();
    const restore = function() {
      reopenNowh();
      const fresh = document.querySelector('.evidence-sidebar');
      if (fresh && openEvidenceWh() === wh) fresh.scrollTop = top;
    };
    requestAnimationFrame(restore);
    setTimeout(restore, 0);
    setTimeout(restore, 50);
  });
  $(document).on('mousedown.evidenceScroll keydown.evidenceScroll', stopWaiting);
  _evidenceScrollTimer = setTimeout(stopWaiting, 15000);
}
$(document).on('shown.bs.tab', function(e) {
  if (!$(e.target).closest('#tabs').length || $(e.target).data('value') !== 't6') return;
  keepEvidenceScroll();
});
$(document).on('click', '#tab-return-btn', function() {
  const r = _tabReturn;
  _tabReturn = null;
  showTabReturn(false);
  if (r && r.tab === 't3') { restoreTabReturn(Object.assign({}, r, { pageY: window.scrollY })); return; }
  const link = r && document.querySelector('.nav-tabs a[data-value="' + r.tab + '"]');
  if (!link) return;
  $(link).one('shown.bs.tab', function() {
    setTimeout(function() { restoreTabReturn(r); }, 50);
    if (r.tab === 't5') setTimeout(function() { restoreTabReturn(r); }, 600);
    if (r.tab === 't6') {
      setTimeout(function() { restoreTabReturn(r); }, 600);
      const stopWaiting = function() { $(document).off('.tabReturn'); };
      $(document).on('shiny:value.tabReturn', function(ev) {
        if (ev.name !== 'evidence_detail_ui') return;
        stopWaiting();
        setTimeout(function() { restoreTabReturn(r); }, 50);
      });
      $(document).on('mousedown.tabReturn wheel.tabReturn keydown.tabReturn', stopWaiting);
      setTimeout(stopWaiting, 15000);
    }
  });
  link.click();
});
$(document).on('click', '.tree-snippet-card[data-seg-id]', function(e) {
  if (e.target.closest(".wh-ev-memo[data-wh-id], .menu-evidence, .pin-example-btn, .nc-link")) return;
  if (!$(this).closest('#tree-preview-panel').length) return;
  const segId = this.dataset.segId, intvId = this.dataset.intvId;
  const tp = document.getElementById('tree-preview-panel');
  if (_treePanelOrigin === "side") {
    _tabReturn = { tab: 't3', segId: segId, boxTop: tp.scrollTop, pageY: window.scrollY, panel: true, code: _treePanelCode };
    tp.classList.remove('open');
    markOpenTreeRow();
    showTabReturn(true);
  } else if (_treePanelOrigin === "table") {
    _tabReturn = { tab: 't5', segId: segId, boxTop: tp.scrollTop, pageY: window.scrollY, panel: true, code: _treePanelCode };
    tp.classList.remove('open');
  } else if (_treePanelOrigin === "memo") {
    closeTreePanel();
  }
  const onTab3 = document.querySelector('.nav-tabs li.active a[data-value="t3"]');
  if (onTab3) {
    navigateToSeg(segId, intvId);
  } else {
    _pendingFocusSeg = { segId: segId, intvId: intvId };
    Shiny.setInputValue("nav_to_seg", {seg_id: segId, intv_id: intvId}, {priority:"event"});
  }
});
$(document).on('shown.bs.tab', function(e) {
  if ($(e.target).data('value') === 't3' && _pendingFocusSeg) {
    const pfs = _pendingFocusSeg;
    _pendingFocusSeg = null;
    navigateToSeg(pfs.segId, pfs.intvId);
  }
});
let _whToTop = null;
function scrollOpenWhToTop() {
  if (!_whToTop || Date.now() > _whToTop.until) { _whToTop = null; return; }
  const box = document.querySelector('.evidence-sidebar');
  const det = box && box.querySelector('.wh-accordion-details[open]');
  if (!det || openEvidenceWh() !== _whToTop.wh) return;
  box.scrollTop += det.getBoundingClientRect().top - box.getBoundingClientRect().top;
}
$(document).on('shiny:value', function(e) {
  if (e.name !== 'evidence_detail_ui' || !_whToTop) return;
  requestAnimationFrame(scrollOpenWhToTop);
  setTimeout(scrollOpenWhToTop, 0);
  setTimeout(function() { scrollOpenWhToTop(); _whToTop = null; }, 60);
});
function sendWhPathwayClick(whId, pathAx, pathFc, pathTo) {
  if (typeof Shiny === "undefined" || !Shiny.setInputValue) return;
  $(document).off('.evidenceScroll');
  _whToTop = { wh: whId || "", until: Date.now() + 8000 };
  setTimeout(scrollOpenWhToTop, 700);
  const evt = [whId || "", pathAx || "", pathFc || "", pathTo || "", Date.now()].join("\x1f");
  Shiny.setInputValue("wh_pathway_evt", evt);
  Shiny.setInputValue("selected_wh", whId || "");
}
function closeMemoForWhPane(el) {
  if (!document.body.classList.contains("memo-open") || !window.matchMedia("(min-width: 768px)").matches) return;
  if (!el || !el.closest || !el.closest('.tab-pane[data-value="t6"]')) return;
  closeMemoPanel();
}
$(document).on("change", ".sel-wh-hide-other", function() {
  Shiny.setInputValue("sel_wh_hide_other", this.checked, { priority: "event" });
});
function whPathwayLabelClick(evt, el, whId, pathAx, pathFc, pathTo) {
  closeMemoForWhPane(el);
  clearAnnFocus(); clearCodeFocus();
  document.querySelectorAll(".diagram-arrow-label.wh-pathway-active").forEach(function(node) {
    node.classList.remove("wh-pathway-active");
  });
  const label = el && el.closest ? el.closest(".diagram-arrow-label") : null;
  if (label) label.classList.add("wh-pathway-active");
  sendWhPathwayClick(whId, pathAx, pathFc, pathTo);
  if (evt) { evt.stopPropagation(); evt.preventDefault(); }
}
document.addEventListener("click", function(e) {
  const conceptualLabel = e.target.closest(
    ".concept-map-canvas:not(.wh-diagram-canvas) .diagram-arrow-label[data-wh-id]");
  if (conceptualLabel) {
    closeMemoForWhPane(conceptualLabel);
    clearAnnFocus(); clearCodeFocus();
    document.querySelectorAll(".diagram-arrow-label.wh-pathway-active").forEach(function(el) {
      el.classList.remove("wh-pathway-active");
    });
    sendWhPathwayClick(conceptualLabel.getAttribute("data-wh-id"), "", "", "");
    return;
  }
  const whCard = e.target.closest(".wh-card[data-wh-id]");
  if (whCard) {
    const whDetails = whCard.closest(".wh-accordion-details");
    if (whDetails && whDetails.open) {
      whCard.classList.remove("active");
      Shiny.setInputValue("wh_card_closed", whCard.getAttribute("data-wh-id"), { priority: "event" });
      return;
    }
    if (whDetails && whDetails.parentElement) {
      whDetails.parentElement.querySelectorAll(".wh-accordion-details[open]").forEach(function(d) {
        if (d !== whDetails) d.removeAttribute("open");
      });
    }
    document.querySelectorAll(".wh-card.active").forEach(el => el.classList.remove("active"));
    whCard.classList.add("active");
    clearAnnFocus(); clearCodeFocus();
    document.querySelectorAll(".diagram-arrow-label.wh-pathway-active").forEach(function(el) {
      el.classList.remove("wh-pathway-active");
    });
    sendWhPathwayClick(whCard.getAttribute("data-wh-id"), "", "", "");
    return;
  }
  const selView = e.target.closest(".sel-wh-view-tabs a[data-sel-view]");
  if (selView) {
    e.preventDefault();
    Shiny.setInputValue("sel_wh_view", selView.dataset.selView, { priority: "event" });
    return;
  }
  const whDiagChip = e.target.closest(".wh-diagram-chip");
  if (whDiagChip && whDiagChip.dataset.whId && whDiagChip.classList.contains("sel-wh-pick-chip")) {
    closeMemoForWhPane(whDiagChip);
    whDiagChip.closest(".wh-diagram-chips").querySelectorAll(".active").forEach(el => el.classList.remove("active"));
    whDiagChip.classList.add("active");
    Shiny.setInputValue("sel_wh_pick", whDiagChip.dataset.whId, { priority: "event" });
    sendWhPathwayClick(whDiagChip.getAttribute("data-wh-id"), "", "", "");
    return;
  }
  if (whDiagChip && whDiagChip.dataset.whId) {
    if (whDiagChip.closest(".new-conceptual-section")) {
      let active = true;
      if (document.getElementById("wh_diagram_multi")?.checked) {
        active = whDiagChip.classList.toggle("active");
      } else {
        whDiagChip.closest(".wh-diagram-chips").querySelectorAll(".active").forEach(el => {
          el.classList.remove("active");
          el.setAttribute("aria-pressed", "false");
        });
        whDiagChip.classList.add("active");
      }
      whDiagChip.setAttribute("aria-pressed", String(active));
      Shiny.setInputValue("conceptual_wh_sel", whDiagChip.dataset.whId, { priority: "event" });
      return;
    }
    closeMemoForWhPane(whDiagChip);
    whDiagChip.closest(".wh-diagram-chips").querySelectorAll(".active").forEach(el => el.classList.remove("active"));
    whDiagChip.classList.add("active");
    Shiny.setInputValue("wh_diagram_sel", whDiagChip.dataset.whId, { priority: "event" });
    sendWhPathwayClick(whDiagChip.getAttribute("data-wh-id"), "", "", "");
    return;
  }
  const whDiagDel = e.target.closest(".wh-diagram-link-del");
  if (whDiagDel && whDiagDel.dataset.whId && whDiagDel.dataset.edgeKey) {
    Shiny.setInputValue("wh_diag_hide_evt", {
      wh_id: whDiagDel.dataset.whId,
      edge_key: whDiagDel.dataset.edgeKey
    }, { priority: "event" });
    return;
  }
  const whDiagLabel = e.target.closest(".wh-diagram-canvas .diagram-arrow-label[data-wh-id]");
  if (whDiagLabel) {
    whPathwayLabelClick(
      e, whDiagLabel,
      whDiagLabel.getAttribute("data-wh-id") || "",
      whDiagLabel.getAttribute("data-wh-path-ax") || "",
      whDiagLabel.getAttribute("data-wh-path-fc") || "",
      whDiagLabel.getAttribute("data-wh-path-to") || ""
    );
    return;
  }
  const auditEdit = e.target.closest(".audit-edit");
  if (auditEdit) {
    Shiny.setInputValue("audit_edit", { index: auditEdit.dataset.index, nonce: Date.now() }, { priority: "event" });
    return;
  }
  const treeMemo = e.target.closest(".tree-snippet-card .wh-ev-memo[data-wh-id][tabindex]");
  if (treeMemo) {
    const card = treeMemo.closest("[data-seg-id]");
    markMemoSource([card], card ? { seg: card.dataset.segId, wh: "" } : null);
    Shiny.setInputValue("wh_ev_memo_open", { seg_id: card ? card.dataset.segId : "", wh_id: treeMemo.dataset.whId, nonce: Date.now() }, { priority: "event" });
    return;
  }
  const ncLink = e.target.closest(".nc-mark .nc-link[data-nc-key]");
  if (ncLink) {
    const card = ncLink.closest("[data-seg-id]");
    markMemoSource([card], card ? { seg: card.dataset.segId, wh: ncLink.dataset.ncKey.split("|")[0] } : null);
    openNcMemo(ncLink.dataset.ncKey);
    return;
  }
  if (e.target.closest(".pin-example-btn")) return;
  const whEvidence = e.target.closest(".wh-evidence-card[data-seg-id]");
  if (whEvidence && !whEvidence.closest("#tree-preview-panel")) {
    if (e.target.closest(".menu-evidence")) return;
    const segId = whEvidence.dataset.segId, intvId = whEvidence.dataset.intvId || "";
    const onTab3 = document.querySelector('.nav-tabs li.active a[data-value="t3"]');
    if (onTab3) {
      navigateToSeg(segId, intvId);
    } else {
      if (document.querySelector('.nav-tabs li.active a[data-value="t6"]')) {
        const box = whEvidence.closest('.evidence-sidebar');
        _tabReturn = { tab: 't6', segId: segId, boxTop: box ? box.scrollTop : 0, pageY: window.scrollY };
      }
      _pendingFocusSeg = { segId: segId, intvId: intvId };
      Shiny.setInputValue("nav_to_seg", {seg_id: segId, intv_id: intvId}, {priority:"event"});
    }
    return;
  }
  const label = e.target.closest(".code-label");
  if (label) {
    const roleNode = e.target.closest("[data-role]");
    const role = roleNode ? roleNode.dataset.role : null;
    showLabelMenu(e.clientX, e.clientY, label, role, roleNode ? roleNode.dataset.whId : "");
    return;
  }
  const codedSpan = e.target.closest(".coded-span");
  if (codedSpan && codedSpan.dataset.initialCode && !e.target.closest(".code-label")) {
    if (!codedSpan.querySelector(".code-label")) {
      showCodedTextMenu(e.clientX, e.clientY, codedSpan); return;
    }
  }
  if (_popup   && _popup.contains(e.target))   return;
  if (_submenu && _submenu.contains(e.target)) return;
  if (_subsubmenu && _subsubmenu.contains(e.target)) return;
  if (_popup && e.target.closest && e.target.closest("#memo-panel")) return;
  clearAnnFocus(); clearCodeFocus();
  closePopup();
});
function keepPopupBesideMemo() {
  [80, 450].forEach(function(t) {
    setTimeout(function() {
      if (!_popup || !document.body.classList.contains("memo-open")) return;
      const m = document.getElementById("memo-panel").getBoundingClientRect(), r = _popup.getBoundingClientRect();
      if (r.right > m.left - 8) _popup.style.left = Math.max(8, m.left - r.width - 8) + "px";
    }, t);
  });
}
document.addEventListener("input", function(e) {
  if (!_popup || !e.target.closest) return;
  const codeCard = e.target.closest('#memo-panel .memo-card-bank[data-edit-kind="code"]');
  if (codeCard && e.target.classList.contains("memo-bank-text")) {
    const on = !!e.target.value.trim();
    _popup.querySelectorAll("[data-code-memo-key]").forEach(function(b) {
      if (b.dataset.codeMemoKey === codeCard.dataset.editKey) setActionLabel(b, (on ? "\u24D8 Show " : "+ Add ") + b.dataset.codeMemoKind + " memo");
    });
    return;
  }
  const card = e.target.closest('#memo-panel .memo-card-bank[data-edit-kind="wh_memo"]');
  if (!card || !e.target.classList.contains("memo-bank-text")) return;
  const has = !!e.target.value.trim();
  _popup.querySelectorAll("[data-wh-memo-key]").forEach(function(b) {
    if (b.dataset.whMemoKey !== card.dataset.editKey) return;
    const wh = card.dataset.editKey.split("|").pop();
    setActionLabel(b, b.dataset.whMemoShow ? (has ? "Show " : "+ Add ") + wh + " memo" : (has ? "See/edit WH memo" : "+ Add WH memo"));
  });
});
document.addEventListener("mouseup", function(e) {
  if (e.button !== 0) return;
  if (e.target.closest(".side-tree")) return;
  recordSelection(!!e.target.closest(".interview-text"));
});
function textContainerOf(n) {
  while (n) {
    if (n.nodeType === Node.ELEMENT_NODE && n.dataset && n.dataset.interviewId && n.classList.contains("interview-text")) return n;
    n = n.parentElement || n.parentNode;
  }
  return null;
}
function recordSelection(inText) {
  const sel = window.getSelection();
  if (!sel || sel.isCollapsed || !sel.rangeCount) {
    if (inText) _savedSel = null;
    return;
  }
  const range = sel.getRangeAt(0);
  const container = textContainerOf(range.startContainer) || textContainerOf(range.endContainer);
  if (!container) { if (inText) _savedSel = null; return; }
  const bounds = getSelectionRawBounds(container, range);
  if (bounds) {
    _savedSel = { container, iid: container.dataset.interviewId,
      start: bounds.start, end: bounds.end, text: bounds.text };
  } else { _savedSel = null; }
}
document.addEventListener("keyup", function(e) {
  const t = e.target;
  if (t && t.closest && t.closest("input, textarea, select, [contenteditable='true'], .code-popup, .qualia-prompt-overlay, .modal")) return;
  const sel = window.getSelection();
  if (!sel || !sel.rangeCount || !textContainerOf(sel.anchorNode)) return;
  recordSelection(true);
});
document.addEventListener("keydown", function(e) {
  const t = e.target;
  if (!t || !t.matches || e.ctrlKey || e.metaKey || e.altKey) return;
  if (t.matches(".interview-text") && e.key === "Enter") { e.preventDefault(); openExcerptPicker(t); }
});
var _textFocusIid = "";
document.addEventListener("focusin", function(e) {
  const t = e.target;
  _textFocusIid = (t && t.matches && t.matches(".interview-text")) ? t.dataset.interviewId : "";
});
$(document).on("shiny:value", function(e) {
  if (!_kbdMode || !_textFocusIid || !/^itv_/.test(e.name || "")) return;
  setTimeout(function() {
    if (document.activeElement && document.activeElement !== document.body) return;
    const c = [...document.querySelectorAll(".interview-text")].find(function(x) { return x.dataset.interviewId === _textFocusIid; });
    if (c) c.focus({ preventScroll: true });
  }, 0);
});
function selectionMenuPoint(container) {
  const sel = window.getSelection();
  if (sel && sel.rangeCount && !sel.isCollapsed) {
    const r = sel.getRangeAt(0).getBoundingClientRect();
    if (r.width || r.height) return { x: r.left, y: r.bottom + 4 };
  }
  const r = container.getBoundingClientRect();
  return { x: r.left + 20, y: Math.max(r.top, 80) + 20 };
}
function rawTextOf(container) {
  let out = "";
  const walker = document.createTreeWalker(container, NodeFilter.SHOW_TEXT, {
    acceptNode(n) { return isLabelTextNode(n) ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT; }
  });
  while (walker.nextNode()) out += walker.currentNode.nodeValue;
  return out;
}
function splitSentences(text) {
  const out = [];
  const re = /[^.!?\n]+(?:[.!?]+["'\u201D\u2019)\]]*)?/g;
  let m;
  while ((m = re.exec(text))) {
    const body = m[0].trim();
    if (!body) continue;
    const start = m.index + (m[0].length - m[0].replace(/^\s+/, "").length);
    out.push({ start: start, end: start + body.length, text: body });
  }
  return out;
}
function openExcerptPicker(container) {
  const raw = rawTextOf(container);
  const sents = splitSentences(raw);
  if (!sents.length) return;
  const prevFocus = document.activeElement;
  const overlay = document.createElement('div');
  overlay.className = 'qualia-prompt-overlay';
  const box = document.createElement('div');
  box.className = 'qualia-prompt-box excerpt-picker';
  box.setAttribute('role', 'dialog');
  box.setAttribute('aria-modal', 'true');
  const title = document.createElement('p');
  title.className = 'qualia-prompt-msg';
  title.id = 'excerpt-picker-title';
  title.textContent = 'Select words in ' + container.dataset.interviewId;
  box.setAttribute('aria-labelledby', title.id);
  box.appendChild(title);
  const pick = function(label, id) {
    const lab = document.createElement('label');
    lab.textContent = label;
    lab.htmlFor = id;
    const sel = document.createElement('select');
    sel.id = id;
    sel.className = 'form-control input-sm';
    sents.forEach(function(x, i) {
      const o = document.createElement('option');
      o.value = String(i);
      o.textContent = (i + 1) + '. ' + (x.text.length > 90 ? x.text.slice(0, 90) + '\u2026' : x.text);
      sel.appendChild(o);
    });
    box.appendChild(lab); box.appendChild(sel);
    return sel;
  };
  const from = pick('From sentence', 'excerpt-picker-from');
  const to = pick('To sentence', 'excerpt-picker-to');
  const prevLabel = document.createElement('p');
  prevLabel.className = 'excerpt-picker-label';
  prevLabel.textContent = 'Selected words';
  const prev = document.createElement('p');
  prev.className = 'excerpt-picker-preview';
  prev.setAttribute('aria-live', 'polite');
  box.appendChild(prevLabel); box.appendChild(prev);
  if (_savedSel && _savedSel.iid === container.dataset.interviewId) {
    let a = sents.findIndex(function(x) { return x.end >= _savedSel.start; });
    let b = sents.findIndex(function(x) { return x.end >= _savedSel.end; });
    if (a >= 0) from.value = String(a);
    if (b >= 0) to.value = String(Math.max(a, b));
  }
  const update = function(changed) {
    let a = +from.value, b = +to.value;
    if (b < a) { if (changed === from) { to.value = from.value; b = a; } else { from.value = to.value; a = b; } }
    prev.textContent = raw.slice(sents[a].start, sents[b].end);
  };
  from.addEventListener('change', function() { update(from); });
  to.addEventListener('change', function() { update(to); });
  update(from);
  const row = document.createElement('div');
  row.className = 'qualia-prompt-btns';
  const cancelBtn = document.createElement('button');
  cancelBtn.type = 'button'; cancelBtn.textContent = 'Cancel'; cancelBtn.className = 'btn btn-default btn-sm';
  const okBtn = document.createElement('button');
  okBtn.type = 'button'; okBtn.textContent = 'Select'; okBtn.className = 'btn btn-primary btn-sm';
  row.appendChild(cancelBtn); row.appendChild(okBtn); box.appendChild(row);
  const close = function() { if (overlay.parentNode) overlay.parentNode.removeChild(overlay); };
  cancelBtn.addEventListener('click', function() { close(); if (prevFocus && prevFocus.focus) prevFocus.focus(); });
  okBtn.addEventListener('click', function() {
    const a = +from.value, b = +to.value;
    close();
    const sp = rawOffsetToPoint(container, sents[a].start);
    const ep = rawOffsetToPoint(container, sents[b].end);
    if (!sp || !ep) { container.focus(); return; }
    const range = document.createRange();
    range.setStart(sp.node, sp.offset);
    range.setEnd(ep.node, ep.offset);
    const sel = window.getSelection();
    sel.removeAllRanges();
    sel.addRange(range);
    recordSelection(true);
    container.focus({ preventScroll: true });
    const el = sp.node.parentElement;
    if (el) el.scrollIntoView({ block: 'center' });
    setTimeout(function() {
      const pt = selectionMenuPoint(container);
      container.dispatchEvent(new MouseEvent('contextmenu', { bubbles: true, cancelable: true, view: window, clientX: pt.x, clientY: pt.y }));
    }, 0);
  });
  box.addEventListener('keydown', function(e) {
    if (e.key === 'Escape') { e.preventDefault(); cancelBtn.click(); return; }
    trapTab(e, box);
  });
  overlay.addEventListener('mousedown', function(e) { if (e.target === overlay) cancelBtn.click(); });
  overlay.appendChild(box);
  document.body.appendChild(overlay);
  requestAnimationFrame(function() { from.focus(); });
}
function growTextToFit(ta) {
  ta.style.height = "auto";
  ta.style.height = Math.min(ta.scrollHeight + 2, Math.round(window.innerHeight * 0.65)) + "px";
}
function showPrompt(message, defaultVal, callback, opts) {
  opts = opts || {};
  const overlay = document.createElement('div');
  overlay.className = 'qualia-prompt-overlay';
  const box = document.createElement('div');
  box.className = 'qualia-prompt-box';
  const msg = document.createElement('p');
  msg.className = 'qualia-prompt-msg';
  msg.textContent = message;
  msg.id = 'qualia-prompt-msg-' + Date.now();
  box.setAttribute('role', 'dialog');
  box.setAttribute('aria-modal', 'true');
  box.setAttribute('aria-labelledby', msg.id);
  const prevFocus = document.activeElement;
  let inp;
  if (opts.multiline) {
    inp = document.createElement('textarea');
    inp.rows = 3;
    inp.style.resize = 'vertical';
  } else {
    inp = document.createElement('input');
    inp.type = 'text';
  }
  inp.className = 'qualia-prompt-input';
  inp.setAttribute('aria-labelledby', msg.id);
  inp.value = defaultVal || '';
  const btnRow = document.createElement('div');
  btnRow.className = 'qualia-prompt-btns';
  const cancelBtn = document.createElement('button');
  cancelBtn.textContent = 'Cancel';
  cancelBtn.className = 'btn btn-default btn-sm';
  const okBtn = document.createElement('button');
  okBtn.textContent = 'OK';
  okBtn.className = 'btn btn-primary btn-sm';
  function close(cancelled) {
    if (overlay.parentNode) overlay.parentNode.removeChild(overlay);
    if (window.CSS && CSS.highlights) CSS.highlights.delete("qualia-sel");
    if (prevFocus && prevFocus.focus && document.contains(prevFocus)) prevFocus.focus();
    callback(cancelled ? null : (inp.value || '').trim());
  }
  box.addEventListener('keydown', function(e) {
    if (e.key === 'Escape') { e.preventDefault(); e.stopPropagation(); close(true); return; }
    trapTab(e, box);
  });
  cancelBtn.addEventListener('click', () => close(true));
  okBtn.addEventListener('click',     () => close(false));
  overlay.addEventListener('mousedown', e => { if (e.target === overlay) close(true); });
  inp.addEventListener('keydown', function(e) {
    if (e.key === 'Enter' && !opts.multiline) { e.preventDefault(); e.stopPropagation(); close(false); }
  });
  btnRow.appendChild(cancelBtn);
  btnRow.appendChild(okBtn);
  box.appendChild(msg); box.appendChild(inp); box.appendChild(btnRow);
  overlay.appendChild(box);
  (document.querySelector('.modal.in') || document.body).appendChild(overlay);
  if (opts.multiline) {
    growTextToFit(inp);
    inp.addEventListener("input", function() { growTextToFit(inp); });
  }
  requestAnimationFrame(function() { inp.focus(); if (defaultVal) inp.select(); });
}
$(document).on("click", "[data-delete-item]", function() {
  const nm = this.getAttribute("data-delete-item");
  showConfirm("Delete data item \u201C" + nm + "\u201D?", "Its coded excerpts and excerpt notes are deleted with it. This cannot be undone.", "Delete", function() {
    Shiny.setInputValue("delete_data_item", nm, { priority: "event" });
  });
});
const _histOpen = {};
document.addEventListener("toggle", function(e) {
  const d = e.target;
  if (d && d.matches && d.matches("details.hist-proj")) _histOpen[d.dataset.proj] = d.open;
}, true);
$(document).on("shiny:value", function(e) {
  if (e.name !== "history_ui") return;
  const y = window.scrollY;
  setTimeout(function() {
    document.querySelectorAll("#history_ui details.hist-proj").forEach(function(d) {
      const v = _histOpen[d.dataset.proj];
      if (v !== undefined && d.open !== v) d.open = v;
    });
    window.scrollTo(0, y);
  }, 0);
});
$(document).on("click", ".delete-save-btn[data-fp]", function() {
  const fp = this.getAttribute("data-fp");
  const auto = this.getAttribute("data-what") === "auto-save";
  showConfirm(auto ? "Delete this auto-save?" : "Delete this session?", "The file is deleted from the save folder. This cannot be undone.", "Delete", function() {
    Shiny.setInputValue("delete_path", fp, { priority: "event" });
  });
});
function showConfirm(title, detail, okLabel, onOk) {
  const overlay = document.createElement('div');
  overlay.className = 'qualia-prompt-overlay';
  const box = document.createElement('div');
  box.className = 'qualia-prompt-box';
  box.setAttribute('role', 'alertdialog');
  box.setAttribute('aria-modal', 'true');
  const msg = document.createElement('p');
  msg.className = 'qualia-prompt-msg';
  msg.textContent = title;
  const det = document.createElement('p');
  det.className = 'qualia-prompt-detail';
  det.textContent = detail;
  const btnRow = document.createElement('div');
  btnRow.className = 'qualia-prompt-btns';
  const cancelBtn = document.createElement('button');
  cancelBtn.type = 'button';
  cancelBtn.textContent = 'Cancel';
  cancelBtn.className = 'btn btn-default btn-sm';
  const okBtn = document.createElement('button');
  okBtn.type = 'button';
  okBtn.textContent = okLabel;
  okBtn.className = 'btn btn-danger btn-sm';
  function close(ok) {
    if (overlay.parentNode) overlay.parentNode.removeChild(overlay);
    if (ok) onOk();
  }
  cancelBtn.addEventListener('click', () => close(false));
  okBtn.addEventListener('click', () => close(true));
  overlay.addEventListener('mousedown', e => { if (e.target === overlay) close(false); });
  box.addEventListener('keydown', function(e) {
    if (e.key === 'Escape') { e.preventDefault(); e.stopPropagation(); close(false); }
    if (e.key === 'Tab') { e.preventDefault(); (document.activeElement === okBtn ? cancelBtn : okBtn).focus(); }
  });
  btnRow.appendChild(cancelBtn);
  btnRow.appendChild(okBtn);
  box.appendChild(msg); box.appendChild(det); box.appendChild(btnRow);
  overlay.appendChild(box);
  (document.querySelector('.modal.in') || document.body).appendChild(overlay);
  setTimeout(function() { cancelBtn.focus(); }, 0);
}
function showMergeDialog(role, a, b) {
  const kind = role === "ic" ? lv("ic").replace(/ code$/, "") : "axial";
  const memoOf = (n) => (_codeMemos[role + ":" + n] || "").trim();
  const overlay = document.createElement('div');
  overlay.className = 'qualia-prompt-overlay';
  const box = document.createElement('div');
  box.className = 'qualia-prompt-box';
  const msg = document.createElement('p');
  msg.className = 'qualia-prompt-msg';
  msg.textContent = 'Merge ' + kind + ' codes “' + a + '” and “' + b + '”. Name of the merged code:';
  box.appendChild(msg);
  const choices = [a, b, ""];
  const radios = choices.map(function(val, i) {
    const lab = document.createElement('label');
    lab.className = 'qualia-merge-choice';
    const r = document.createElement('input');
    r.type = 'radio'; r.name = 'qualia-merge-name'; r.checked = i === 0;
    lab.appendChild(r);
    lab.appendChild(document.createTextNode(' ' + (i < 2 ? val : 'New name')));
    box.appendChild(lab);
    return r;
  });
  const newInp = document.createElement('input');
  newInp.type = 'text';
  newInp.className = 'qualia-prompt-input';
  newInp.placeholder = 'New code name';
  newInp.style.display = 'none';
  box.appendChild(newInp);
  const memoLbl = document.createElement('p');
  memoLbl.className = 'qualia-prompt-msg';
  memoLbl.style.marginTop = '10px';
  memoLbl.textContent = 'Code memo';
  box.appendChild(memoLbl);
  const memoTa = document.createElement('textarea');
  memoTa.className = 'qualia-prompt-input';
  memoTa.rows = 4;
  memoTa.style.resize = 'vertical';
  box.appendChild(memoTa);
  let memoEdited = false;
  memoTa.addEventListener('input', () => { memoEdited = true; });
  const keptIdx = () => radios.findIndex(r => r.checked);
  function fillMemo() {
    if (memoEdited) return;
    const first = keptIdx() === 1 ? b : a, second = first === a ? b : a;
    const m1 = memoOf(first), m2 = memoOf(second);
    memoTa.value = m1 && m2 ? m1 + '\n\n[From “' + second + '”] ' + m2 : (m1 || m2);
  }
  radios.forEach(r => r.addEventListener('change', () => {
    newInp.style.display = keptIdx() === 2 ? '' : 'none';
    if (keptIdx() === 2) newInp.focus();
    fillMemo();
  }));
  fillMemo();
  const btnRow = document.createElement('div');
  btnRow.className = 'qualia-prompt-btns';
  const cancelBtn = document.createElement('button');
  cancelBtn.textContent = 'Cancel';
  cancelBtn.className = 'btn btn-default btn-sm';
  const okBtn = document.createElement('button');
  okBtn.textContent = 'Merge';
  okBtn.className = 'btn btn-primary btn-sm';
  function close(ok) {
    const nm = keptIdx() === 2 ? newInp.value.trim() : choices[keptIdx()];
    if (ok && !nm) { newInp.focus(); return; }
    if (overlay.parentNode) overlay.parentNode.removeChild(overlay);
    if (ok) sendCodeAction(
      { type: role === "ic" ? "merge_initial" : "merge_axial",
        from: a, into: b, new_name: nm, memo: memoTa.value.trim() },
      { priority: "event" });
  }
  cancelBtn.addEventListener('click', () => close(false));
  okBtn.addEventListener('click', () => close(true));
  overlay.addEventListener('mousedown', e => { if (e.target === overlay) close(false); });
  box.addEventListener('keydown', function(e) {
    if (e.key === 'Escape') close(false);
    if (e.key === 'Enter' && e.target === newInp) { e.preventDefault(); close(true); }
  });
  btnRow.appendChild(cancelBtn);
  btnRow.appendChild(okBtn);
  box.appendChild(btnRow);
  overlay.appendChild(box);
  document.body.appendChild(overlay);
  requestAnimationFrame(() => okBtn.focus());
}
function makeWhStatusChip(label, cls, status, segId, whId, onPick) {
  const chip = document.createElement("button");
  chip.type = "button";
  chip.className = "btn btn-xs wh-status-chip " + cls;
  chip.dataset.status = status;
  chip.textContent = label;
  chip.onclick = (e) => {
    e.stopPropagation();
    onPick(status);
    sendCodeAction({ type: "assign_wh", seg_id: segId, wh_id: whId, status: status }, { priority: "event" });
  };
  return chip;
}
function parseWhAttr(whAttr) {
  const assigned = {};
  String(whAttr || "").split("|").forEach(function(t) {
    const i = t.indexOf(":");
    if (i > 0) assigned[t.slice(0, i)] = t.slice(i + 1);
  });
  return assigned;
}
document.addEventListener("click", function(e) {
  const ob = e.target.closest(".var-origin-btn");
  if (ob) {
    const wrap = ob.closest(".var-origin-toggle");
    wrap.querySelectorAll(".var-origin-btn").forEach(b => b.classList.toggle("on", b === ob));
    Shiny.setInputValue("var_origin_set", { id: wrap.dataset.varId, origin: ob.dataset.origin }, { priority: "event" });
    return;
  }
  const vb = e.target.closest(".wh-verdict-btn");
  if (vb) {
    keepEvidenceScroll();
    const row = vb.closest(".wh-verdict-row");
    const was = row ? row.querySelector(".wh-verdict-btn.on") : null;
    const value = vb.classList.contains("on") ? "" : vb.dataset.verdict;
    if (row) {
      row.querySelectorAll(".wh-verdict-btn").forEach(function(b) {
        const on = b === vb && !!value;
        b.classList.toggle("on", on);
        b.setAttribute("aria-pressed", on ? "true" : "false");
      });
      const hint = row.querySelector(".wh-verdict-hint");
      if (hint) hint.style.display = value ? "none" : "";
    }
    if (value === "expanded" || (was && was.dataset.verdict === "expanded")) releaseWhHold();
    Shiny.setInputValue("wh_verdict_set", { key: vb.dataset.whKey, field: "verdict", value: value }, { priority: "event" });
    return;
  }
  const mc = e.target.closest(".matrix-cell");
  if (mc) {
    if (mc.classList.contains("nc")) openNcMemo(mc.dataset.whId + "|" + mc.dataset.item);
    else {
      const p = makePopup(e.clientX, e.clientY);
      const whLabel = mc.dataset.whLabel || mc.dataset.whId;
      addMenuHeader(p, whLabel + " \u00B7 " + mc.dataset.item, "");
      addMenuAction(addMenuGroup(p, "Negative case"), "Mark as negative case for " + whLabel, "btn-default", () => {
        clearMemoFilter();
        setMemoPanel(true);
        sendMemo({ type: "mark_nc", key: mc.dataset.whKey, item: mc.dataset.item });
      });
    }
    return;
  }
  const ab = e.target.closest(".emergent-add-link");
  if (ab) Shiny.setInputValue("emergent_add_link", ab.dataset.varId, { priority: "event" });
});
document.addEventListener("focusin", function(e) {
  const t = e.target;
  if (t && t.id && /^(f[0-9]+|outc[0-9]*)$/.test(t.id) && t.tagName === "INPUT" && t.value.trim()) t.dataset.origName = t.value;
});
document.addEventListener("change", function(e) {
  const t = e.target;
  if (!t || !t.id || !/^(f[0-9]+|outc[0-9]*)$/.test(t.id) || t.tagName !== "INPUT") return;
  const was = (t.dataset.origName || "").trim();
  const now = (t.value || "").trim();
  if (!now) {
    if (was) Shiny.setInputValue("var_rename_check", { input_id: t.id, old: was, new: "", nonce: Date.now() }, { priority: "event" });
    return;
  }
  t.dataset.origName = t.value;
  if (!was || was === now) return;
  Shiny.setInputValue("var_rename_check", { input_id: t.id, old: was, new: now, nonce: Date.now() }, { priority: "event" });
});
function growVerdictText(ta) {
  if (!ta.offsetParent) return;
  ta.style.height = "auto";
  ta.style.height = (ta.scrollHeight + 2) + "px";
}
function growAllVerdictText() { document.querySelectorAll(".wh-verdict-text").forEach(growVerdictText); }
document.addEventListener("input", function(e) {
  const ta = e.target.closest && e.target.closest(".wh-verdict-text");
  if (ta) growVerdictText(ta);
});
document.addEventListener("toggle", function(e) {
  if (e.target.open && e.target.querySelectorAll)
    e.target.querySelectorAll(".wh-verdict-text").forEach(growVerdictText);
}, true);
$(document).on("shiny:value", function(e) {
  if (e.name === "evidence_detail_ui") setTimeout(growAllVerdictText, 0);
});
$(document).on("shown.bs.tab", 'a[data-toggle="tab"]', growAllVerdictText);
document.addEventListener("change", function(e) {
  const fs = e.target.closest(".wh-relation-from");
  if (fs) Shiny.setInputValue("wh_verdict_set", { key: fs.dataset.whKey, field: "from",
    value: fs.value }, { priority: "event" });
  const cc = e.target.closest(".wh-condition-connector");
  if (cc) {
    keepEvidenceScroll();
    Shiny.setInputValue("wh_verdict_set", { key: cc.dataset.whKey, field: "connector",
      value: cc.value }, { priority: "event" });
  }
  const rs = e.target.closest(".wh-rival-of");
  if (rs) {
    keepEvidenceScroll();
    Shiny.setInputValue("wh_verdict_set", { key: rs.dataset.whKey, field: "rival",
      value: rs.value }, { priority: "event" });
  }
  const tb = e.target.closest(".wh-verdict-text");
  if (fs || tb) keepEvidenceScroll();
  if (tb) Shiny.setInputValue("wh_verdict_set", { key: tb.dataset.whKey, field: tb.dataset.field,
    value: tb.value }, { priority: "event" });
});
let _whExcerptsReq = null;
function requestCodeExcerptsWh(group, name) {
  const nonce = Date.now() + ":" + Math.random();
  const det = document.createElement("details");
  det.className = "menu-evidence";
  const sum = document.createElement("summary");
  sum.innerHTML = 'Excerpts and WHs<span class="menu-evidence-arrow">&#9654;</span>';
  sum.addEventListener("mousedown", e => e.stopPropagation());
  det.appendChild(sum);
  group.appendChild(det);
  _whExcerptsReq = { nonce: nonce, group: group, details: det, summary: sum };
  Shiny.setInputValue("wh_excerpts_req", { name: name, nonce: nonce }, { priority: "event" });
}
Shiny.addCustomMessageHandler("wh_excerpts", function(d) {
  const req = _whExcerptsReq;
  if (!req || req.nonce !== d.nonce || !req.group.isConnected) return;
  _whExcerptsReq = null;
  const group = req.group;
  const items = d.items || [];
  if (!d.full || !items.length) { group.remove(); return; }
  req.summary.firstChild.textContent = "Excerpts and WHs (" + items.length + ")";
  const list = document.createElement("div");
  list.className = "menu-wh-excerpts";
  items.forEach(function(it) {
    const row = document.createElement("div");
    row.className = "menu-wh-excerpt";
    row.innerHTML = '<div class="popup-hint menu-excerpt"><span class="tree-snip-coded">' + escapeHtml(it.text) + '</span></div>' +
      whChipsHtml(it.wh);
    addWorkingHypothesisMenus(row, it.seg_id, it.wh, it.wh_memo);
    list.appendChild(row);
  });
  req.details.appendChild(list);
});
function syncNcMark(card) {
  const src = card.querySelector(".tree-snip-src");
  if (!src || !card.dataset.intvId) return;
  const item = card.dataset.intvId;
  const ids = {};
  (card.dataset.whIds || "").split("|").filter(Boolean).forEach(function(p) { const kv = p.split("="); ids[kv[0]] = kv[1]; });
  const linked = (card.dataset.wh || "").split("|").filter(Boolean).map(p => p.split(":")[0]);
  const nc = _workingHypotheses.map(w => w.id).filter(id => linked.includes(id) && _ncKeys.has(id + "|" + item) && (!card.dataset.whIds || id in ids));
  const old = src.querySelector(".nc-mark");
  const html = nc.length ? '<span class="nc-mark" title="This data item is flagged as a negative case (Evidence, Attributes table and negative cases)">Negative case \u00B7 ' +
    nc.map(id => '<span class="nc-link" data-nc-key="' + escapeHtml(id + "|" + item) + '" tabindex="0" role="button" title="' +
      escapeHtml("Show the negative case for " + (ids[id] || id) + " in the Memobook") + '">' + escapeHtml(ids[id] || id) + '</span>').join(", ") + '</span>' : "";
  if (old && old.outerHTML === html) return;
  if (old) { if (html) old.outerHTML = html; else old.remove(); return; }
  if (!html) return;
  const first = src.firstChild;
  if (first) first.after(document.createRange().createContextualFragment(" " + html + " "));
}
function syncNcMarks(root) {
  root.querySelectorAll(".tree-snippet-card[data-wh-panel][data-intv-id]").forEach(syncNcMark);
}
function addWorkingHypothesisMenus(parent, segId, whAttr, whMemo, opts) {
  if (!segId || !_workingHypotheses.length) return;
  opts = opts || {};
  const label = opts.label || "Click to expand";
  const assigned = parseWhAttr(whAttr);
  let withMemo = (whMemo || "").split("|").filter(Boolean);
  const nAssigned = Object.keys(assigned).length;
  const ids = opts.ids || null;
  const dispId = id => ids && ids[id] ? ids[id] : id;
  const base = (ids ? _workingHypotheses.filter(w => w.id in ids) : _workingHypotheses).slice()
    .sort((a, b) => whNum(dispId(a.id)) - whNum(dispId(b.id)));
  const whList = base.filter(w => assigned[w.id]).concat(base.filter(w => !assigned[w.id]));
  const syncHeader = function() {
    const n = Object.keys(assigned).length;
    sum.firstChild.textContent = label + (n ? " (" + n + " linked)" : "");
    if (parent.classList.contains("tree-snippet-card")) {
      parent.querySelectorAll(":scope > .wh-ev-memo[data-wh-id]").forEach(function(m) {
        m.style.display = assigned[m.dataset.whId] && withMemo.includes(m.dataset.whId) ? "" : "none";
      });
    }
    const keys = Object.keys(assigned).sort((a, b) => whNum(dispId(a)) - whNum(dispId(b)));
    const wh = keys.map(id => id + ":" + assigned[id]).join("|");
    const line = parent.classList.contains("tree-snippet-card") ? parent.querySelector(".tree-wh-line") : null;
    if (parent.classList.contains("tree-snippet-card")) { parent.dataset.wh = wh; syncNcMark(parent); }
    if (line) {
      line.innerHTML = keys.map(id => '<span class="wh-status-pill ' + escapeHtml(assigned[id]) + '">' +
        escapeHtml(dispId(id) + ": " + assigned[id]) + '</span>').join(" ");
      return;
    }
    const inRow = parent.classList.contains("menu-wh-excerpt");
    const popup = parent.closest(".code-popup");
    const host = inRow ? parent : popup && popup.querySelector(".code-chain");
    if (!host) return;
    host.querySelectorAll(":scope > .wh-inline-label").forEach(n => n.remove());
    if (inRow) host.querySelector(".menu-excerpt").insertAdjacentHTML("afterend", whChipsHtml(wh));
    else host.insertAdjacentHTML("afterbegin", whChipsHtml(wh));
  };
  const panel = document.createElement("div");
  panel.className = "wh-evidence-panel";
  const search = document.createElement("input");
  search.type = "search";
  search.className = "wh-evidence-search";
  search.placeholder = "Search working hypotheses";
  const listWrap = document.createElement("div");
  listWrap.className = "wh-assign-list";
  whList.forEach(function(wh) {
    const curStatus = assigned[wh.id] || "";
    const row = document.createElement("div");
    row.className = "wh-assign-row" + (curStatus ? " wh-assigned" : "");
    row.dataset.whId = wh.id;
    row.dataset.searchText = (dispId(wh.id) + " " + wh.text).toLowerCase();
    const head = document.createElement("div");
    head.className = "wh-assign-head";
    head.title = dispId(wh.id) + ": " + wh.text;
    head.textContent = dispId(wh.id) + (curStatus ? " — " + curStatus : "");
    const txt = document.createElement("div");
    txt.className = "wh-assign-text";
    txt.textContent = wh.text || "";
    const chips = document.createElement("div");
    chips.className = "wh-assign-chips";
    [["supports","wh-chip-supports"],["contradicts","wh-chip-contradicts"],
     ["refines","wh-chip-refines"],["expands","wh-chip-expands"]]
      .forEach(function(sc) {
        const chip = makeWhStatusChip(sc[0], sc[1], sc[0], segId, wh.id, function(picked) {
          assigned[wh.id] = picked;
          syncRow();
        });
        if (curStatus === sc[0]) chip.classList.add("wh-chip-active");
        chips.appendChild(chip);
      });
    const actions = document.createElement("div");
    actions.className = "wh-evidence-actions";
    const memo = document.createElement("button");
    memo.type = "button";
    memo.className = "btn btn-xs btn-default wh-mini-action";
    setActionLabel(memo, curStatus && withMemo.includes(wh.id) ? "See/edit WH memo" : "+ Add WH memo");
    memo.dataset.whMemoKey = segId + "|" + wh.id;
    memo.onclick = (e) => {
      e.stopPropagation();
      closeSubmenu();
      Shiny.setInputValue("wh_ev_memo_open", { seg_id: segId, wh_id: wh.id }, { priority: "event" });
      markMemoSource([row, parent.closest(".tree-snippet-card")], { seg: segId, wh: wh.id });
      keepPopupBesideMemo();
    };
    const segEl = document.querySelector('.coded-span[data-seg-id="' + segId + '"]');
    const segItem = segEl && segEl.closest("[data-interview-id]") ? segEl.closest("[data-interview-id]").dataset.interviewId :
      (parent.dataset && parent.dataset.intvId) || "";
    const nc = document.createElement("button");
    nc.type = "button";
    nc.className = "btn btn-xs btn-default wh-mini-action";
    setActionLabel(nc, segItem && _ncKeys.has(wh.id + "|" + segItem) ? "Show negative case" : "+ Negative case");
    nc.title = "Mark " + (segItem || "this data item") + " as a negative case for " + dispId(wh.id) + " and write why";
    nc.onclick = (e) => {
      e.stopPropagation();
      closeSubmenu();
      sendMemo({ type: "mark_nc_seg", seg_id: segId, wh_id: wh.id });
      markMemoSource([row, parent.closest(".tree-snippet-card")], { seg: segId, wh: wh.id });
      setActionLabel(nc, "Show negative case");
      keepPopupBesideMemo();
    };
    const remove = document.createElement("button");
    remove.type = "button";
    remove.className = "btn btn-xs btn-default wh-mini-action";
    remove.textContent = "Unassign";
    remove.onclick = (e) => {
      e.stopPropagation();
      delete assigned[wh.id];
      withMemo = withMemo.filter(id => id !== wh.id);
      syncRow();
      sendCodeAction({ type: "unassign_wh", seg_id: segId, wh_id: wh.id }, { priority: "event" });
    };
    const syncRow = function() {
      const st = assigned[wh.id] || "";
      row.classList.toggle("wh-assigned", !!st);
      head.textContent = dispId(wh.id) + (st ? " \u2014 " + st : "");
      chips.querySelectorAll(".wh-status-chip").forEach(c => c.classList.toggle("wh-chip-active", c.dataset.status === st));
      setActionLabel(memo, st && withMemo.includes(wh.id) ? "See/edit WH memo" : "+ Add WH memo");
      actions.style.display = st ? "" : "none";
      syncHeader();
    };
    actions.appendChild(memo);
    actions.appendChild(nc);
    actions.appendChild(remove);
    actions.style.display = curStatus ? "" : "none";
    row.appendChild(head);
    row.appendChild(txt);
    row.appendChild(chips);
    row.appendChild(actions);
    listWrap.appendChild(row);
  });
  search.addEventListener("input", function() {
    const q = search.value.toLowerCase().trim();
    listWrap.querySelectorAll(".wh-assign-row").forEach(function(row) {
      row.style.display = !q || (row.dataset.searchText || "").includes(q) ? "" : "none";
    });
  });
  search.addEventListener("mousedown", e => e.stopPropagation());
  search.addEventListener("click", e => e.stopPropagation());
  panel.appendChild(search);
  addSearchClear(search);
  panel.appendChild(listWrap);
  const det = document.createElement("details");
  det.className = "menu-evidence";
  const sum = document.createElement("summary");
  sum.innerHTML = escapeHtml(label) + (nAssigned ? " (" + nAssigned + " linked)" : "") +
    '<span class="menu-evidence-arrow">&#9654;</span>';
  sum.addEventListener("mousedown", e => e.stopPropagation());
  det.appendChild(sum);
  det.appendChild(panel);
  const firstMemo = parent.querySelector(":scope > .wh-ev-memo");
  if (firstMemo) parent.insertBefore(det, firstMemo); else parent.appendChild(det);
}
function makeItemBtn(label, fn, primary) {
  const b = document.createElement("button");
  b.className = "btn btn-xs " + (primary ? "btn-primary" : "btn-default");
  b.setAttribute("role", "menuitem");
  b.textContent = label;
  b.onmousedown = e => e.stopPropagation();
  b.onclick = () => { closePopup(); fn(); };
  return b;
}
function codedSpanText(span) {
  const t = span && span.querySelector(".coded-text");
  return t ? t.textContent.trim() : "";
}
function codeItemBtn(c, fn) {
  const b = makeItemBtn(c.name, fn);
  b.classList.add("menu-code-n");
  b.dataset.count = c.n == null ? "" : c.n;
  return b;
}
function sortByName(codes) {
  return codes.slice().sort((a, b) => a.name.localeCompare(b.name, undefined, { sensitivity: "base" }));
}
function showCodeMenu(x, y, ctx) {
  if (_twoLevel) {
    if (ctx.role === "ax") ctx.role = "ic";
    if (ctx.role === "ic" && ctx.ic) {
      ctx.ax = ctx.ax || ctx.ic;
      ctx.fc = ctx.fc || _icSelective[ctx.ic] || "";
    }
  }
  const meta = ROLE_META[ctx.role] || ROLE_META.ic;
  const name = ctx.role === "ic" ? ctx.ic : ctx.role === "ax" ? ctx.ax : ctx.fc;
  if (!name) return;
  const p = makePopup(x, y);
  if (ctx.scope === "segment") {
    const ex = ctx.excerpt || "";
    addMenuHeader(p, "Coded excerpt",
      '<div class="popup-hint menu-excerpt"><span class="tree-snip-coded">' + escapeHtml(ex.length > 240 ? ex.slice(0, 240) + "\u2026" : ex) +
      '</span></div>' + codeChainHtml(ctx.ic, ctx.ax, ctx.fc, whChipsHtml(ctx.wh)));
  } else {
    addMenuHeader(p, meta.label, codeChainHtml(ctx.ic, ctx.ax, ctx.fc));
  }

  if (ctx.scope === "segment" && ctx.ic && ctx.ax && ctx.fc)
    addWorkingHypothesisMenus(addMenuGroup(p, "Working hypothesis"), ctx.segId, ctx.wh, ctx.whMemo);
  else if (ctx.scope === "code" && ctx.role === "ic" && _workingHypotheses.length)
    requestCodeExcerptsWh(addMenuGroup(p, "Working hypothesis"), name);

  const codeGroup = addMenuGroup(p, meta.label);
  if (ctx.scope === "segment" && ctx.role === "ic") {
    const newIc = makeItemBtn("+ New " + lv("ic"), () => {
      showPrompt("New " + lv("ic") + " name:", "", (nm) => {
        if (nm) sendCodeAction(
          { type: "reassign_initial", seg_id: ctx.segId, new_code: nm },
          { priority: "event" });
      });
    }, true);
    const icBtns = sortByName(_initialCodes.filter(c => c.name !== ctx.ic)).map(c =>
      codeItemBtn(c, () => sendCodeAction(
        { type: "reassign_initial", seg_id: ctx.segId, new_code: c.name },
        { priority: "event" })));
    addSubMenu(codeGroup, "Change " + lv("ic") + " here", "btn-default", icBtns, newIc);
  } else if (ctx.scope === "segment" && ctx.role === "ax") {
    const sendAx = (axName) => sendCodeAction(
      { type: "change_axial", initial_code: ctx.ic, old_axial: ctx.ax, new_axial: axName },
      { priority: "event" });
    const newAx = makeItemBtn("+ New axial code", () => {
      showPrompt("New axial code name:", "", (nm) => { if (nm) sendAx(nm); });
    }, true);
    const axBtns = sortByName(_axialCodes.filter(a => a.name !== ctx.ax)).map(a =>
      codeItemBtn(a, () => sendAx(a.name)));
    addSubMenu(codeGroup, "Change axial code here", "btn-default", axBtns, newAx);
  } else if (ctx.scope === "segment" && ctx.role === "fc") {
    const sendFc = (fcName) => sendCodeAction(
      { type: "assign_focused", axial_code: ctx.ax, focused_name: fcName },
      { priority: "event" });
    const newFc = makeItemBtn("+ New " + lv("fc"), () => {
      showPrompt("New " + lv("fc") + " name:", "", (nm) => { if (nm) sendFc(nm); });
    }, true);
    const fcBtns = _focusedCodes.filter(f => f !== ctx.fc)
      .sort((a, b) => a.localeCompare(b, undefined, { sensitivity: "base" }))
      .map(f => makeItemBtn(f, () => sendFc(f)));
    addSubMenu(codeGroup, "Change " + lv("fc") + " here", "btn-default", fcBtns, newFc);
  }
  if (ctx.role === "fc") {
    addHint(codeGroup, "Rename or delete " + lv("fc") + "s in Conceptual model.");
  } else {
    addMenuAction(codeGroup, "Rename " + meta.label.toLowerCase() + "\u2026", "btn-default", () => {
      showPrompt("Rename " + meta.label.toLowerCase() + " \u201C" + name + "\u201D everywhere to:", name, (nm) => {
        if (nm && nm !== name) sendCodeAction(
          { type: "rename_code", code_type: ctx.role, old_name: name, new_name: nm },
          { priority: "event" });
      });
    });
    const pool = ctx.role === "ic" ? _initialCodes : _axialCodes;
    const others = pool.filter(c => c.name !== name);
    if (others.length) {
      const mBtns = sortByName(others).map(c => codeItemBtn(c, () =>
        showMergeDialog(ctx.role, name, c.name)));
      addSubMenu(codeGroup, "Merge into", "btn-default", mBtns);
    }
  }
  if (ctx.scope === "segment" && ctx.segId && ctx.role !== "fc") {
    const pinned = ((_codeBook[ctx.role + ":" + name] || {}).examples || []).indexOf(ctx.segId) >= 0;
    addMenuAction(codeGroup, pinned ? "\u2605 Unpin example" : "\u2606 Pin as example", "btn-default", () => sendCodeAction(
      { type: "pin_example", code_type: ctx.role, code_name: name, seg_id: ctx.segId },
      { priority: "event" }));
  }
  if (ctx.scope === "segment" && ctx.segId && ctx.role === "ic")
    addMenuAction(codeGroup, "Compare with other excerpts", "btn-default", () =>
      Shiny.setInputValue("compare_open", { seg_id: ctx.segId, nonce: Date.now() }, { priority: "event" }));
  const memoGroup = addMenuGroup(p, "Memo");
  addMemoBtn(memoGroup, ctx.role, name);
  if (ctx.scope === "segment" && ctx.segId) {
    const addSeg = (into) => {
      clearMemoFilter();
      _memoFilter = "kind:free";
      setMemoPanel(true);
      sendMemo({ type: "add_seg", id: into, seg_id: ctx.segId });
    };
    const panelOpen = document.getElementById("memo-panel").classList.contains("open");
    const actCard = panelOpen && _memoActive ? document.querySelector('#memo-panel .memo-card[data-memo-id="' + CSS.escape(_memoActive) + '"]') : null;
    if (actCard) {
      const tEl = actCard.querySelector(".memo-title");
      let t = tEl ? tEl.value.trim() : "";
      if (t.length > 40) t = t.slice(0, 39) + "…";
      const into = _memoActive;
      addMemoMenuAction(memoGroup, t ? "+ Add excerpt to “" + t + "”" : "+ Add excerpt to the open memo", "btn-default", () => addSeg(into));
    }
    addMemoMenuAction(memoGroup, "+ Add excerpt to new memo", "btn-default", () => addSeg(""));
  }
  if (ctx.scope !== "segment" && (ctx.role === "fc" || (ctx.role === "ax" && !_twoLevel))) {
    const kidRole = ctx.role === "ax" || _twoLevel ? "ic" : "ax";
    const kids = kidRole === "ic" ? _initialCodes : _axialCodes;
    const parentOf = ctx.role === "ax" ? _icAxial : _twoLevel ? _icSelective : _axSelective;
    const kidBtns = sortByName(kids.filter(c => (parentOf[c.name] || "") !== name)).map(c => {
      const cur = parentOf[c.name] || "";
      return codeItemBtn(c, () => sendCodeAction(ctx.role === "ax"
        ? (cur ? { type: "change_axial", initial_code: c.name, old_axial: cur, new_axial: name }
               : { type: "assign_axial", initial_code: c.name, axial_name: name })
        : { type: "assign_focused", axial_code: c.name, focused_name: name }, { priority: "event" }));
    });
    addSubMenu(addMenuGroup(p, kidRole === "ic" ? ROLE_META.ic.label + "s" : "Axial codes"),
      "+ Add " + (kidRole === "ic" ? lv("ic") : "axial code"), "btn-default", kidBtns);
  }
  if (ctx.role === "ic" && _twoLevel) {
    const sendFc = (fcName) => sendCodeAction(
      { type: "assign_focused", axial_code: name, focused_name: fcName },
      { priority: "event" });
    const newFc = makeItemBtn("+ New " + lv("fc"), () => {
      showPrompt("New " + lv("fc") + " name:", "", (nm) => { if (nm) sendFc(nm); });
    }, true);
    const fcBtns = _focusedCodes.filter(f => f !== ctx.fc).map(f => makeItemBtn(f, () => sendFc(f)));
    addSubMenu(addMenuGroup(p, ROLE_META.fc.label), ctx.fc ? "Move to another " + lv("fc") : "Assign to " + lv("fc"),
      "btn-default", fcBtns, newFc);
  } else if (ctx.role === "ic") {
    const sendAx = (axName) => sendCodeAction(
      ctx.ax ? { type: "change_axial", initial_code: name, old_axial: ctx.ax, new_axial: axName }
             : { type: "assign_axial", initial_code: name, axial_name: axName },
      { priority: "event" });
    const newAx = makeItemBtn("+ New axial code", () => {
      showPrompt("New axial code name:", "", (nm) => { if (nm) sendAx(nm); });
    }, true);
    const axBtns = _axialCodes.filter(a => a.name !== ctx.ax).map(a =>
      codeItemBtn(a, () => sendAx(a.name)));
    addSubMenu(addMenuGroup(p, "Axial code"), ctx.ax ? "Move to another axial code" : "Assign to axial code",
      "btn-default", axBtns, newAx);
  } else if (ctx.role === "ax") {
    const newFc = makeItemBtn("+ New " + lv("fc"), () => {
      showPrompt("New " + lv("fc") + " name:", "", (nm) => {
        if (nm) sendCodeAction(
          { type: "assign_focused", axial_code: name, focused_name: nm },
          { priority: "event" });
      });
    }, true);
    const fcBtns = _focusedCodes.filter(f => f !== ctx.fc).map(f =>
      makeItemBtn(f, () => sendCodeAction(
        { type: "assign_focused", axial_code: name, focused_name: f },
        { priority: "event" })));
    addSubMenu(addMenuGroup(p, ROLE_META.fc.label), ctx.fc ? "Move to another " + lv("fc") : "Assign to " + lv("fc"),
      "btn-default", fcBtns, newFc);
  }

  const rem = addMenuGroup(p, "Remove");
  if (ctx.scope === "segment") {
    if (ctx.role === "ic") {
      addMenuAction(rem, "Remove code from this excerpt", "btn-danger", () =>
        sendCodeAction(
          { type: "unassign_segment", seg_id: ctx.segId, initial_code: ctx.ic },
          { priority: "event" }));
    } else if (ctx.role === "ax") {
      addMenuAction(rem, "Remove \u201C" + ctx.ic + "\u201D from \u201C" + ctx.ax + "\u201D", "btn-danger", () =>
        sendCodeAction({ type: "unassign_axial", initial_code: ctx.ic }, { priority: "event" }));
    } else {
      addMenuAction(rem, "Remove \u201C" + ctx.ax + "\u201D from \u201C" + ctx.fc + "\u201D", "btn-danger", () =>
        sendCodeAction({ type: "unassign_focused", axial_code: ctx.ax }, { priority: "event" }));
    }
    addCodeWideRemove(rem, ctx, name, meta);
  } else {
    if (ctx.role === "ic" && _twoLevel && ctx.fc)
      addMenuAction(rem, "Remove \u201C" + name + "\u201D from \u201C" + ctx.fc + "\u201D", "btn-danger", () =>
        sendCodeAction({ type: "unassign_focused", axial_code: name }, { priority: "event" }));
    if (ctx.role === "ic" && !_twoLevel && ctx.ax)
      addMenuAction(rem, "Remove \u201C" + name + "\u201D from \u201C" + ctx.ax + "\u201D", "btn-danger", () =>
        sendCodeAction({ type: "unassign_axial", initial_code: name }, { priority: "event" }));
    if (ctx.role === "ax" && !_twoLevel && ctx.fc)
      addMenuAction(rem, "Remove \u201C" + name + "\u201D from \u201C" + ctx.fc + "\u201D", "btn-danger", () =>
        sendCodeAction({ type: "unassign_focused", axial_code: name }, { priority: "event" }));
    addCodeWideRemove(rem, ctx, name, meta);
  }
}
function addCodeWideRemove(rem, ctx, name, meta) {
    const removeAll = ctx.role === "ic" ? "Remove code from all excerpts" :
      (ctx.role === "ax" || _twoLevel) ? "Remove all " + lv("ic") + "s from this code" : "Remove all axial codes from this code";
    addMenuAction(rem, removeAll, "btn-danger", () => {
      showConfirm("Remove all assignments under \u201C" + name + "\u201D?", "The code itself will remain.", "Remove", () =>
        sendCodeAction({ type: "unassign_all", code_type: ctx.role, code_name: name }, { priority: "event" }));
    });
    if (ctx.role === "fc") {
      if (ctx.scope !== "segment") addHint(rem, "Delete " + lv("fc") + "s in Conceptual model.");
    } else {
      addMenuAction(rem, "Delete " + meta.label.toLowerCase(), "btn-danger", () => {
        showConfirm("Permanently delete " + meta.label.toLowerCase() + " \u201C" + name + "\u201D?", "This removes it from all assigned excerpts.", "Delete", () =>
          sendCodeAction({ type: "delete_code", code_type: ctx.role, code_name: name }, { priority: "event" }));
      });
    }
}
function showCodedTextMenu(x, y, codedSpan) {
  const ic = codedSpan.dataset.initialCode;
  if (!ic) return;
  const ax = codedSpan.dataset.axialCode || "";
  const fc = codedSpan.dataset.focusedCode || "";
  if (!codedSpan.querySelector(".code-label")) {
    const p = makePopup(x, y);
    addMenuHeader(p, "Coded excerpt", codeChainHtml(ic, ax, fc));
    addHint(p, "Turn on \u201CShow code & WH badges\u201D to edit codes.");
    return;
  }
  showCodeMenu(x, y, {
    role: "ic", scope: "segment", ic: ic, ax: ax, fc: fc,
    segId: codedSpan.dataset.segId, wh: codedSpan.dataset.wh || "", whMemo: codedSpan.dataset.whMemo || "",
    excerpt: codedSpanText(codedSpan)
  });
}
document.addEventListener("contextmenu", function(e) {
  let container = null, node = e.target;
  while (node) {
    if (node.nodeType === Node.ELEMENT_NODE && node.dataset && node.dataset.interviewId) {
      container = node; break;
    }
    node = node.parentElement;
  }
  const kbdMenu = _kbdMode || (e.clientX === 0 && e.clientY === 0);
  if (!container && kbdMenu) {
    const ks = window.getSelection();
    if (ks && ks.rangeCount && !ks.isCollapsed) container = textContainerOf(ks.anchorNode);
  }
  if (!container) return;
  e.preventDefault();
  const atEl = function(el) {
    if (e.clientX !== 0 || e.clientY !== 0) return { x: e.clientX, y: e.clientY };
    const r = el.getBoundingClientRect();
    return { x: r.left, y: r.bottom + 4 };
  };
  const label = e.target.closest(".code-label");
  if (label) {
    const roleNode = e.target.closest("[data-role]");
    const role = roleNode ? roleNode.dataset.role : null;
    const pt = atEl(roleNode || label);
    showLabelMenu(pt.x, pt.y, label, role, roleNode ? roleNode.dataset.whId : "");
    return;
  }
  const liveSel = window.getSelection();
  const hasSel = liveSel && !liveSel.isCollapsed && liveSel.toString().trim() &&
    container.contains(liveSel.getRangeAt(0).commonAncestorContainer);
  const codedSpan = e.target.closest(".coded-span");
  if (codedSpan && codedSpan.dataset.initialCode && !hasSel) {
    const pt = atEl(codedSpan);
    showCodedTextMenu(pt.x, pt.y, codedSpan); return;
  }
  let mx = e.clientX, my = e.clientY;
  if (kbdMenu) { const pt = selectionMenuPoint(container); mx = pt.x; my = pt.y; }
  const iid = container.dataset.interviewId;
  let start = null, end = null, selText = "";
  const sel = window.getSelection();
  if (sel && !sel.isCollapsed && sel.toString().trim()) {
    const range = sel.getRangeAt(0);
    const bounds = getSelectionRawBounds(container, range);
    if (bounds) {
      start = bounds.start; end = bounds.end; selText = bounds.text;
    }
  }
  if ((!selText || start === null) && _savedSel && _savedSel.iid === iid) {
    start = _savedSel.start; end = _savedSel.end; selText = _savedSel.text;
  }
  const p = makePopup(mx, my);
  if (!selText || start === null) {
    addHint(p, kbdMenu ? "Select words first: press Enter in the data text to select by sentence, or use Shift and the arrow keys." : "Highlight text first, then right-click.");
    return;
  }
  addMenuHeader(p, "Selected text", '<div class="popup-hint">' + escapeHtml(selText.length > 80 ? selText.slice(0, 80) + '...' : selText) + '</div>');
  if (hasSel && window.CSS && CSS.highlights && window.Highlight) CSS.highlights.set("qualia-sel", new Highlight(liveSel.getRangeAt(0).cloneRange()));
  let insideCoded = !!(codedSpan && codedSpan.dataset.initialCode);
  if (!insideCoded && kbdMenu && hasSel) {
    const kr = liveSel.getRangeAt(0);
    insideCoded = [...container.querySelectorAll(".coded-span[data-initial-code]")].some(function(sp) { return kr.intersectsNode(sp); });
    if (insideCoded) addHint(p, "These words overlap a coded excerpt, so only an excerpt note can be added. Choose sentences outside it to code them.");
  }
  const codeGroup = insideCoded ? null : addMenuGroup(p, "Code");
  if (codeGroup) {
    addMenuAction(codeGroup, "Create " + lv("ic"), "btn-default", () => {
      showPrompt("New code name:", "", (name) => {
        if (name) sendCoded(container,
          { type: "new_initial_code", interview_id: iid, start, end,
            text: selText, code_name: name });
      });
    });
    if (_initialCodes.length) {
      const icBtns = sortByName(_initialCodes).map(ic => {
        const b = document.createElement("button");
        b.className = "btn btn-xs btn-default";
        b.style.cssText = "display:block;width:100%;margin-bottom:2px;text-align:left;" +
          "font-size:12px;border-radius:3px;";
        b.textContent = ic.name;
        b.classList.add("menu-code-n");
        b.dataset.count = ic.n;
        b.onclick = () => { closePopup(); sendCoded(container,
          { type: "assign_initial_code", interview_id: iid, start, end,
            text: selText, code_name: ic.name }); };
        return b;
      });
      addSubMenu(codeGroup, "Use existing " + lv("ic"), "btn-default", icBtns);
    }
  }
  const noteGroup = addMenuGroup(p, "Excerpt note");
  addMemoMenuAction(noteGroup, "+ Add excerpt note", "btn-default", () => {
    openMemoAt("kind:note", { type: "new_note", interview_id: iid, start: start, end: end, text: selText });
  });
});
function addMemoBtn(p, codeType, codeName) {
  const cur = _codeMemos[codeType + ':' + codeName] || '';
  const kind = (ROLE_META[codeType] || { label: 'Code' }).label.toLowerCase();
  const label = cur ? '\u24D8 Show ' + kind + ' memo' : '+ Add ' + kind + ' memo';
  addBtn(p, label, 'btn-default', function() { openCodeMemoPane(codeType, codeName); });
  const b = p.lastElementChild;
  setActionLabel(b, label);
  b.dataset.codeMemoKey = codeType + ':' + codeName;
  b.dataset.codeMemoKind = kind;
}
function showLabelMenu(x, y, label, clickedRole, whId) {
  const codeType = label.dataset.codeType;
  const segId    = label.dataset.segId;
  if (codeType === "annotation" && !clickedRole) {
    const p = makePopup(x, y);
    const noted = (label.dataset.noteExcerpt || "").trim();
    addMenuHeader(p, "Noted excerpt",
      (noted ? '<div class="popup-hint menu-note-excerpt"><span class="tree-snip-coded">' + escapeHtml(noted) + '</span></div>' : '') +
      '<div class="menu-note-text">' + escapeHtml(label.dataset.codeName || "") + '</div>');
    const noteGroup = addMenuGroup(p, "Excerpt note");
    addMemoMenuAction(noteGroup, "Show excerpt note", "btn-default", () => openNoteMemo(segId.replace(/^ann-/, "")));
    const deleteGroup = addMenuGroup(p, "Delete");
    addMenuAction(deleteGroup, "Delete excerpt note", "btn-danger", () =>
      sendCodeAction({ type: "unassign_annotation", seg_id: segId }, { priority: "event" }));
    return;
  }
  if (clickedRole === "wh" && whId) {
    const span = label.closest(".coded-span");
    if (!span) return;
    const p = makePopup(x, y);
    const ex = codedSpanText(span);
    addMenuHeader(p, "Coded excerpt",
      '<div class="popup-hint menu-excerpt"><span class="tree-snip-coded">' + escapeHtml(ex.length > 240 ? ex.slice(0, 240) + "\u2026" : ex) +
      '</span></div>' + codeChainHtml(span.dataset.initialCode || "", span.dataset.axialCode || "", span.dataset.focusedCode || "",
        whChipsHtml(span.dataset.wh || "")));
    const g = addMenuGroup(p, "Working hypothesis");
    const withMemo = (span.dataset.whMemo || "").split("|").includes(whId);
    const whMemoItem = addMemoMenuAction(g, (withMemo ? "Show " : "+ Add ") + whId + " memo", "btn-default", () =>
      Shiny.setInputValue("wh_ev_memo_open", { seg_id: segId, wh_id: whId }, { priority: "event" }));
    whMemoItem.dataset.whMemoKey = segId + "|" + whId;
    whMemoItem.dataset.whMemoShow = "1";
    addWorkingHypothesisMenus(g, segId, span.dataset.wh || "", span.dataset.whMemo || "");
    return;
  }
  let role = clickedRole || codeType;
  if (role === "initial") role = "ic";
  if (role === "axial")   role = "ax";
  if (role === "focused") role = "fc";
  if (role !== "ic" && role !== "ax" && role !== "fc") role = "ic";
  const span = label.closest(".coded-span");
  showCodeMenu(x, y, {
    role: role, scope: "segment",
    ic: label.dataset.initialCode || label.dataset.codeName,
    ax: label.dataset.axialCode || "",
    fc: label.dataset.focusedCode || "",
    segId: segId,
    wh: (span && span.dataset.wh) || "",
    whMemo: (span && span.dataset.whMemo) || "",
    excerpt: codedSpanText(span)
  });
}
document.addEventListener('contextmenu', function(e) {
  const node = e.target.closest('.tree-node[data-code-type]');
  if (!node) return;
  e.preventDefault();
  const ct = node.dataset.codeType, cn = node.dataset.codeName;
  const li = node.closest('li[data-drag-type]');
  const parentName = li ? (li.dataset.dragFrom || '') : '';
  if (ct === 'ic')      showCodeMenu(e.clientX, e.clientY, { role:'ic', scope:'code', ic:cn, ax:_twoLevel ? cn : parentName, fc:'' });
  else if (ct === 'ax') showCodeMenu(e.clientX, e.clientY, { role:'ax', scope:'code', ic:'', ax:cn, fc:parentName });
  else                  showCodeMenu(e.clientX, e.clientY, { role:'fc', scope:'code', ic:'', ax:'', fc:cn });
});
document.addEventListener('mousedown', function(e) {
  const row = e.target.closest('.wh-row[data-wh-reorder-key]');
  if (!row || e.button !== 0) return;
  if (e.target.closest('button, textarea, input, select, a')) return;
  e.preventDefault();
  clearWhMouseDragMarks();
  _whMouseDrag = { key: row.dataset.whReorderKey || '', row: row, moved: false };
  row.classList.add('wh-row-dragging');
});
document.addEventListener('mousemove', function(e) {
  if (!_whMouseDrag) return;
  e.preventDefault();
  const info = whDropInfoFromPoint(e.clientX, e.clientY);
  document.querySelectorAll('.wh-drop-before, .wh-drop-after').forEach(function(el) {
    el.classList.remove('wh-drop-before');
    el.classList.remove('wh-drop-after');
  });
  if (!info) return;
  info.row.classList.add(info.position === 'after' ? 'wh-drop-after' : 'wh-drop-before');
  const list = info.row.parentElement;
  if (!list) return;
  if (info.position === 'after') {
    list.insertBefore(_whMouseDrag.row, info.row.nextSibling);
  } else {
    list.insertBefore(_whMouseDrag.row, info.row);
  }
  _whMouseDrag.moved = true;
  renumberWhRowsInDom();
  scheduleWhReorder();
});
document.addEventListener('mouseup', function(e) {
  if (!_whMouseDrag) return;
  if (_whMouseDrag.moved) sendWhReorderNow();
  _whMouseDrag = null;
  clearWhMouseDragMarks();
});
document.addEventListener('dragstart', function(e) {
  const li = e.target.closest('[data-drag-type]');
  if (!li) return;
  const type = li.dataset.dragType;
  const dragName = li.dataset.dragName || '';
  _dragInfo = { type: type, name: dragName, from: li.dataset.dragFrom || '' };
  e.dataTransfer.effectAllowed = 'move';
  e.dataTransfer.setData('text/plain', dragName);
  setTimeout(function() {
    li.style.opacity = '0.45';
    if (type === 'ax' && document.querySelector('.side-tree .tree-block')) {
      li.classList.add('tree-drag-src');
      document.body.classList.add('tree-drag-fold');
      const sb = li.closest('.coding-sidebar') || document.querySelector('.tab-pane.active .coding-sidebar');
      const box = sb && sb.querySelector('.side-tree-panel');
      if (box) sb.scrollTop += box.getBoundingClientRect().top - sb.getBoundingClientRect().top;
    }
  }, 0);
});
document.addEventListener('dragover', function(e) {
  if (!_dragInfo) return;
  const sb = document.querySelector('.tab-pane.active .coding-sidebar');
  if (!sb || sb.scrollHeight <= sb.clientHeight + 1) return;
  const r = sb.getBoundingClientRect(), band = 48;
  if (e.clientX < r.left || e.clientX > r.right) return;
  if (e.clientY < r.top + band && e.clientY > r.top - 2 * band) sb.scrollTop -= Math.min(24, Math.ceil((r.top + band - e.clientY) / 3));
  else if (e.clientY > r.bottom - band && e.clientY < r.bottom + 2 * band) sb.scrollTop += Math.min(24, Math.ceil((e.clientY - (r.bottom - band)) / 3));
});
document.addEventListener('dragend', function(e) {
  const li = e.target.closest('[data-drag-type]');
  if (li) li.style.opacity = '';
  document.body.classList.remove('tree-drag-fold');
  document.querySelectorAll('.tree-drag-src').forEach(function(el) { el.classList.remove('tree-drag-src'); });
  document.querySelectorAll('.tree-drag-over').forEach(function(el) { el.classList.remove('tree-drag-over'); });
  document.querySelectorAll('.wh-drag-over').forEach(function(el) { el.classList.remove('wh-drag-over'); });
  document.querySelectorAll('.data-drag-over').forEach(function(el) { el.classList.remove('data-drag-over'); });
  _dragInfo = null;
});
document.addEventListener('dragover', function(e) {
  if (!_dragInfo) return;
  const axT = e.target.closest('[data-drag-target-ax]');
  const fcT = e.target.closest('[data-drag-target-fc]');
  const whT = e.target.closest('[data-drag-target-wh]');
  const dataT = e.target.closest('[data-drag-target-data]');
  const folderT = e.target.closest('[data-drag-target-folder]');
  if (_dragInfo.type === 'folder' && folderT) {
    e.preventDefault();
    e.dataTransfer.dropEffect = 'move';
    document.querySelectorAll('.data-drag-over').forEach(function(el) { el.classList.remove('data-drag-over'); });
    if (folderT.dataset.dragTargetFolder !== _dragInfo.name) folderT.classList.add('data-drag-over');
    return;
  }
  if (_dragInfo.type === 'data' && (dataT || folderT)) {
    e.preventDefault();
    e.dataTransfer.dropEffect = 'move';
    document.querySelectorAll('.data-drag-over').forEach(function(el) { el.classList.remove('data-drag-over'); });
    const target = dataT || folderT;
    if (!dataT || dataT.dataset.dragTargetData !== _dragInfo.name) target.classList.add('data-drag-over');
    return;
  }
  if ((_dragInfo.type === 'ic' && axT) || (_dragInfo.type === 'ax' && fcT) || (_dragInfo.type === 'wh' && whT)) {
    e.preventDefault();
    e.dataTransfer.dropEffect = 'move';
    document.querySelectorAll('.tree-drag-over, .wh-drag-over').forEach(function(el) {
      el.classList.remove('tree-drag-over');
      el.classList.remove('wh-drag-over');
    });
    const target = axT || fcT || whT;
    target.classList.add(_dragInfo.type === 'wh' ? 'wh-drag-over' : 'tree-drag-over');
  }
});
document.addEventListener('dragleave', function(e) {
  const t = e.target.closest('.tree-drag-over');
  if (t && !t.contains(e.relatedTarget)) t.classList.remove('tree-drag-over');
  const wh = e.target.closest('.wh-drag-over');
  if (wh && !wh.contains(e.relatedTarget)) wh.classList.remove('wh-drag-over');
  const data = e.target.closest('.data-drag-over');
  if (data && !data.contains(e.relatedTarget)) data.classList.remove('data-drag-over');
});
document.addEventListener('drop', function(e) {
  document.querySelectorAll('.tree-drag-over, .wh-drag-over').forEach(function(el) {
    el.classList.remove('tree-drag-over');
    el.classList.remove('wh-drag-over');
  });
  document.querySelectorAll('.data-drag-over').forEach(function(el) { el.classList.remove('data-drag-over'); });
  if (!_dragInfo) return;
  const axT = e.target.closest('[data-drag-target-ax]');
  const fcT = e.target.closest('[data-drag-target-fc]');
  const whT = e.target.closest('[data-drag-target-wh]');
  const dataT = e.target.closest('[data-drag-target-data]');
  const folderT = e.target.closest('[data-drag-target-folder]');
  if (_dragInfo.type === 'folder' && folderT) {
    e.preventDefault();
    const targetFolder = folderT.dataset.dragTargetFolder || '';
    if (targetFolder !== _dragInfo.name)
      Shiny.setInputValue('folder_reorder', { drag: _dragInfo.name, target: targetFolder }, { priority: 'event' });
  } else if (_dragInfo.type === 'data' && (dataT || folderT)) {
    e.preventDefault();
    const target = dataT ? (dataT.dataset.dragTargetData || '') : '';
    const folder = folderT ? (folderT.dataset.dragTargetFolder || '') : null;
    if (target !== _dragInfo.name)
      Shiny.setInputValue('data_reorder', { drag: _dragInfo.name, target: target, folder: folder }, { priority: 'event' });
  } else if (_dragInfo.type === 'ic' && axT) {
    e.preventDefault();
    const toAx = axT.dataset.dragTargetAx;
    if (toAx && toAx !== _dragInfo.from)
      Shiny.setInputValue('tree_drag', { type: 'ic', name: _dragInfo.name, from: _dragInfo.from, to: toAx }, { priority: 'event' });
  } else if (_dragInfo.type === 'ax' && fcT) {
    e.preventDefault();
    const toFc = fcT.dataset.dragTargetFc;
    if (toFc && toFc !== _dragInfo.from)
      Shiny.setInputValue('tree_drag', { type: 'ax', name: _dragInfo.name, from: _dragInfo.from, to: toFc }, { priority: 'event' });
  } else if (_dragInfo.type === 'wh' && whT) {
    e.preventDefault();
    const dropKey = whT.dataset.dragTargetWh;
    const rect = whT.getBoundingClientRect();
    const dropPosition = e.clientY > (rect.top + rect.height / 2) ? 'after' : 'before';
    if (dropKey && dropKey !== _dragInfo.name)
      Shiny.setInputValue('wh_reorder', {
        drag_key_token: _dragInfo.name,
        drop_key_token: dropKey,
        drop_position: dropPosition,
        justifications: collectWhJustifications()
      }, { priority: 'event' });
  }
  _dragInfo = null;
});
function diagramScope(el) {
  if (!el) return null;
  if (el.classList && (el.classList.contains('concept-diagram') || el.classList.contains('wh-diagram-panel')))
    return el;
  return el.closest ? el.closest('.wh-diagram-panel, .concept-diagram') : null;
}
function diagramDownloadName(scopeOrBtn, ext) {
  const scope = diagramScope(scopeOrBtn);
  const whId = scope && scope.dataset && scope.dataset.whId ? scope.dataset.whId : '';
  const base = scope && scope.dataset.diagramName ? scope.dataset.diagramName :
    (whId ? ('wh_diagram_' + whId) : 'conceptual_diagram');
  return base + '.' + ext;
}
function diagramSvgNode(scopeOrBtn) {
  const scope = diagramScope(scopeOrBtn);
  return scope
    ? scope.querySelector('.diagram-arrow-svg')
    : (document.querySelector('.tab-pane.active .diagram-arrow-svg') || document.querySelector('.diagram-arrow-svg'));
}
function diagramSvgPrepared(scopeOrBtn) {
  const originalSvg = diagramSvgNode(scopeOrBtn);
  if (!originalSvg) return null;
  const svg = originalSvg.cloneNode(true);
  const style = document.createElement('style');
  style.textContent = `
    .diagram-node.factor rect { fill: #eef7ff; stroke: #7db7e8; rx: 5; }
    .diagram-node.axial rect { fill: #e8f4fc; stroke: #90caf9; rx: 5; }
    .diagram-node.outcome rect { fill: #eeeeee; stroke: #bdbdbd; rx: 5; }
    .diagram-arrow-label rect { fill: #fff; stroke: #b9c3d1; stroke-width: 1; rx: 4; }
    .diagram-node-text { font-family: sans-serif; font-size: 13px; font-weight: 700; text-anchor: middle; dominant-baseline: middle; }
    .diagram-node.factor .diagram-node-text { fill: #174b74; }
    .diagram-node.axial .diagram-node-text { fill: #1565c0; }
    .diagram-node.outcome .diagram-node-text { fill: #444; }
    .diagram-arrow-label text { font-family: sans-serif; font-size: 9.5px; font-weight: 600; fill: #2f3e52; dominant-baseline: middle; text-anchor: middle; }
    .diagram-count-supports { fill: #007a5a; }
    .diagram-count-contradicts { fill: #c25400; }
    .diagram-count-refines { fill: #0072b2; }
    .diagram-count-expands { fill: #8a3f74; }
    .diagram-legend { font-family: sans-serif; font-size: 11px; font-weight: 600; fill: #555; }
  `;
  svg.insertBefore(style, svg.firstChild);
  const serializer = new XMLSerializer();
  let source = serializer.serializeToString(svg);
  if (!source.match(/^<svg[^>]+xmlns="http\:\/\/www\.w3\.org\/2000\/svg"/)) {
    source = source.replace(/^<svg/, '<svg xmlns="http://www.w3.org/2000/svg"');
  }
  const vb = originalSvg.viewBox && originalSvg.viewBox.baseVal
    ? originalSvg.viewBox.baseVal
    : { x: 0, y: 0, width: originalSvg.width.baseVal || 960, height: originalSvg.height.baseVal || 600 };
  return { source: source, width: vb.width, height: vb.height };
}
function downloadDiagram(btn, format) {
  const prep = diagramSvgPrepared(btn);
  if (!prep) return;
  if (format === 'svg') {
    const blob = new Blob([prep.source], {type: 'image/svg+xml;charset=utf-8'});
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url;
    a.download = diagramDownloadName(btn, 'svg');
    document.body.appendChild(a);
    a.click();
    document.body.removeChild(a);
    URL.revokeObjectURL(url);
    return;
  }
  const blob = new Blob([prep.source], {type: 'image/svg+xml;charset=utf-8'});
  const url = URL.createObjectURL(blob);
  const img = new Image();
  img.onload = function() {
    const canvas = document.createElement('canvas');
    canvas.width = Math.max(1, Math.round(prep.width));
    canvas.height = Math.max(1, Math.round(prep.height));
    const ctx = canvas.getContext('2d');
    ctx.fillStyle = '#ffffff';
    ctx.fillRect(0, 0, canvas.width, canvas.height);
    ctx.drawImage(img, 0, 0, canvas.width, canvas.height);
    canvas.toBlob(function(pngBlob) {
      if (!pngBlob) return;
      const pngUrl = URL.createObjectURL(pngBlob);
      const a = document.createElement('a');
      a.href = pngUrl;
      a.download = diagramDownloadName(btn, 'png');
      document.body.appendChild(a);
      a.click();
      document.body.removeChild(a);
      URL.revokeObjectURL(pngUrl);
    }, 'image/png');
    URL.revokeObjectURL(url);
  };
  img.onerror = function() { URL.revokeObjectURL(url); };
  img.src = url;
}
)---"))
  ),
  div(id="app-header", role="banner",
    tags$h1(class="sr-only", "Qualia"),
    HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="-139 -139 597 278" height="48" aria-hidden="true" focusable="false" style="display:block;flex-shrink:0;"><circle r="116" fill="none" stroke="#111111" stroke-width="18"/><circle r="61.2" fill="#111111"/><rect x="118" y="-13.0" width="325.8" height="26" rx="7.0" fill="#111111"/><rect x="218.8" y="8.0" width="26" height="59" rx="4.9" fill="#111111"/><rect x="308.8" y="8.0" width="26" height="43" rx="4.9" fill="#111111"/><rect x="398.8" y="8.0" width="26" height="53" rx="4.9" fill="#111111"/><path fill="#111111" d="m 194.27,-16 h -29.17 v -3.67 q 1.7,-0.11 3.34,-0.27 1.64,-0.16 2.96,-0.55 1.7,-0.55 2.35,-1.92 0.66,-1.37 0.66,-3.23 v -19.92 l -0.33,-0.11 q -0.88,0.99 -2.52,2.3 -1.59,1.26 -3.34,2.08 -2.19,1.15 -4.21,1.75 -2.03,0.66 -5.09,0.66 -4.93,0 -9.31,-2.03 -4.32,-2.08 -7.55,-5.86 -3.23,-3.72 -5.15,-9.14 -1.86,-5.47 -1.86,-11.99 0,-6.19 2.19,-11.22 2.19,-5.09 5.8,-8.87 3.45,-3.56 8.27,-5.64 4.87,-2.13 9.63,-2.13 3.56,0 6.29,0.71 2.79,0.66 4.76,1.59 1.7,0.71 3.39,1.86 1.7,1.09 2.41,1.48 l 4.65,-7.12 3.12,0.44 q -0.22,4.05 -0.6,9.96 -0.33,5.91 -0.33,10.35 v 49.92 q 0,1.92 0.71,3.28 0.71,1.42 2.3,2.13 1.31,0.55 3.34,0.93 2.03,0.44 3.28,0.55 z m -19.87,-34.32 v -32.24 q -0.44,-1.37 -1.48,-3.01 -1.04,-1.7 -2.46,-2.96 -1.53,-1.31 -3.78,-2.19 -2.19,-0.88 -5.09,-0.88 -6.4,0 -10.78,6.62 -4.32,6.62 -4.32,18.23 0,4.6 0.82,8.32 0.88,3.72 2.96,6.95 1.97,3.07 4.98,4.93 3.01,1.81 7.61,1.81 3.94,0 6.73,-1.64 2.79,-1.7 4.82,-3.94 z m 81.23,9.03 -17.57,1.2 -0.82,-0.77 v -6.84 h -0.33 q -1.31,1.37 -2.96,2.96 -1.64,1.53 -3.78,2.79 -2.46,1.48 -4.76,2.24 -2.3,0.77 -6.51,0.77 -7.17,0 -10.95,-4.65 -3.72,-4.71 -3.72,-13.63 v -25.84 q 0,-1.97 -0.77,-3.28 -0.71,-1.37 -2.13,-2.35 -0.99,-0.66 -2.46,-0.93 -1.48,-0.33 -3.12,-0.44 v -3.56 l 18.01,-1.31 0.82,0.77 v 37.49 q 0,5.86 2.63,8.81 2.63,2.96 6.29,2.96 3.01,0 5.36,-0.93 2.35,-0.93 3.94,-2.19 1.48,-1.15 2.57,-2.41 1.15,-1.31 1.75,-2.41 v -30.6 q 0,-1.81 -0.77,-3.17 -0.77,-1.42 -2.13,-2.41 -0.99,-0.66 -2.96,-0.77 -1.92,-0.16 -4.32,-0.27 v -3.56 l 19.6,-1.31 0.82,0.77 v 42.86 q 0,1.86 0.77,3.17 0.77,1.31 2.13,2.24 0.99,0.6 2.35,0.82 1.37,0.16 3.01,0.22 z m 57.75,0 q -2.57,0.93 -4.54,1.48 -1.92,0.6 -4.38,0.6 -4.27,0 -6.84,-1.97 -2.52,-2.03 -3.23,-5.86 h -0.33 q -3.56,3.94 -7.66,6.02 -4.05,2.08 -9.8,2.08 -6.08,0 -10.02,-3.72 -3.89,-3.72 -3.89,-9.74 0,-3.12 0.88,-5.58 0.88,-2.46 2.63,-4.43 1.37,-1.64 3.61,-2.9 2.24,-1.31 4.21,-2.08 2.46,-0.93 9.96,-3.45 7.55,-2.52 10.18,-3.94 v -5.42 q 0,-0.71 -0.33,-2.74 -0.27,-2.03 -1.26,-3.83 -1.09,-2.03 -3.12,-3.5 -1.97,-1.53 -5.64,-1.53 -2.52,0 -4.71,0.88 -2.13,0.82 -3.01,1.75 0,1.09 0.49,3.23 0.55,2.13 0.55,3.94 0,1.92 -1.75,3.5 -1.7,1.59 -4.76,1.59 -2.74,0 -4.05,-1.92 -1.26,-1.97 -1.26,-4.38 0,-2.52 1.75,-4.82 1.81,-2.3 4.65,-4.11 2.46,-1.53 5.97,-2.57 3.5,-1.09 6.84,-1.09 4.6,0 7.99,0.66 3.45,0.6 6.24,2.68 2.79,2.03 4.21,5.53 1.48,3.45 1.48,8.92 0,7.83 -0.16,13.9 -0.16,6.02 -0.16,13.19 0,2.13 0.71,3.39 0.77,1.26 2.3,2.13 0.82,0.49 2.57,0.55 1.81,0.05 3.67,0.05 z M 294.27,-70.19 q -4.65,1.37 -8.16,2.68 -3.5,1.31 -6.51,3.28 -2.74,1.86 -4.32,4.43 -1.59,2.52 -1.59,6.02 0,4.54 2.35,6.68 2.41,2.13 6.08,2.13 3.89,0 6.84,-1.86 2.96,-1.92 4.98,-4.49 z m 49.76,29.89 h -26.33 v -3.61 q 1.26,-0.11 2.68,-0.22 1.42,-0.16 2.35,-0.44 1.53,-0.49 2.3,-1.7 0.77,-1.26 0.77,-3.23 v -62.51 q 0,-1.97 -0.88,-3.67 -0.82,-1.75 -2.19,-2.74 -0.99,-0.66 -3.61,-1.2 -2.63,-0.55 -4.21,-0.66 v -3.5 l 20.31,-1.26 0.77,0.82 v 74.06 q 0,1.92 0.71,3.17 0.71,1.2 2.3,1.86 1.2,0.55 2.35,0.82 1.2,0.27 2.68,0.38 z m 33.01,0 h -26.11 v -3.61 q 1.26,-0.11 2.57,-0.22 1.37,-0.11 2.35,-0.44 1.53,-0.49 2.24,-1.7 0.77,-1.26 0.77,-3.23 v -33.33 q 0,-1.75 -0.82,-3.17 -0.77,-1.48 -2.19,-2.46 -1.04,-0.66 -3.01,-1.09 -1.97,-0.49 -3.61,-0.6 v -3.56 l 19.05,-1.2 0.77,0.77 v 44.01 q 0,1.92 0.71,3.17 0.77,1.26 2.35,1.86 1.2,0.49 2.35,0.82 1.15,0.27 2.57,0.38 z m -6.9,-75.92 q 0,3.12 -2.08,5.47 -2.03,2.3 -5.04,2.3 -2.79,0 -4.87,-2.19 -2.03,-2.24 -2.03,-5.09 0,-3.01 2.03,-5.25 2.08,-2.24 4.87,-2.24 3.12,0 5.09,2.13 2.03,2.08 2.03,4.87 z m 64.64,74.93 q -2.57,0.93 -4.54,1.48 -1.92,0.6 -4.38,0.6 -4.27,0 -6.84,-1.97 -2.52,-2.03 -3.23,-5.86 h -0.33 q -3.56,3.94 -7.66,6.02 -4.05,2.08 -9.8,2.08 -6.08,0 -10.02,-3.72 -3.89,-3.72 -3.89,-9.74 0,-3.12 0.88,-5.58 0.88,-2.46 2.63,-4.43 1.37,-1.64 3.61,-2.9 2.24,-1.31 4.21,-2.08 2.46,-0.93 9.96,-3.45 7.55,-2.52 10.18,-3.94 v -5.42 q 0,-0.71 -0.33,-2.74 -0.27,-2.03 -1.26,-3.83 -1.09,-2.03 -3.12,-3.5 -1.97,-1.53 -5.64,-1.53 -2.52,0 -4.71,0.88 -2.13,0.82 -3.01,1.75 0,1.09 0.49,3.23 0.55,2.13 0.55,3.94 0,1.92 -1.75,3.5 -1.7,1.59 -4.76,1.59 -2.74,0 -4.05,-1.92 -1.26,-1.97 -1.26,-4.38 0,-2.52 1.75,-4.82 1.81,-2.3 4.65,-4.11 2.46,-1.53 5.97,-2.57 3.5,-1.09 6.84,-1.09 4.6,0 7.99,0.66 3.45,0.6 6.24,2.68 2.79,2.03 4.21,5.53 1.48,3.45 1.48,8.92 0,7.83 -0.16,13.9 -0.16,6.02 -0.16,13.19 0,2.13 0.71,3.39 0.77,1.26 2.3,2.13 0.82,0.49 2.57,0.55 1.81,0.05 3.67,0.05 z m -19.1,-28.9 q -4.65,1.37 -8.16,2.68 -3.5,1.31 -6.51,3.28 -2.74,1.86 -4.32,4.43 -1.59,2.52 -1.59,6.02 0,4.54 2.35,6.68 2.41,2.13 6.08,2.13 3.89,0 6.84,-1.86 2.96,-1.92 4.98,-4.49 z"/></svg>'),
    div(id="save-panel",
      actionButton("undo_btn", "\u21A9", class="btn-sm btn-default", title="Undo (Ctrl+Z)"),
      actionButton("redo_btn", "\u21AA", class="btn-sm btn-default", title="Redo (Ctrl+Shift+Z)"),
      tags$span(style="width:1px;height:20px;background:#ccc;display:inline-block;margin:0 2px;vertical-align:middle;"),
      actionButton("save_rds", "Save", class="btn-sm btn-default"),
      tags$span(id="dirty-star", "*", style="display:none;color:red;font-weight:bold;font-size:18px;margin-left:-2px;"),
      tags$a(
        href="https://qualia-docs.ttezcan.com/",
        target="_blank",
        class="btn btn-sm btn-default",
        title="Open course documentation",
        icon("book"), " Docs"
      ),
      actionButton("memo_nb_btn", "Memobook", icon = icon("feather"), class="btn-sm btn-default",
                   title="Open or close the Memobook (M)", `aria-keyshortcuts`="M")
    )
  ),
  div(style = "position:absolute;left:-9999px;width:1px;height:1px;overflow:hidden;", `aria-hidden`="true", tabindex="-1",
    tagAppendAttributes(textInput("wh_pathway_evt", NULL, value = ""), .cssSelector = "input", tabindex = "-1")),
  div(id="a11y-status", class="sr-only", role="status", `aria-live`="polite"),
  div(id="a11y-alert", class="sr-only", role="alert"),
  div(id="tree-preview-panel",
    div(id="tree-preview-header",
      tags$p(id="tree-preview-title", ""),
      tags$button(id="tree-preview-close", HTML("&times;"), title="Close preview")
    ),
    div(id="tree-memo-box",
      div(id="tree-pane-chain"),
      tags$label(`for`="tree-memo-ta", class="tree-memo-label", "Code memo"),
      tags$textarea(id="tree-memo-ta", class="tree-memo-input", placeholder="Write your memo"),
      div(id="tree-cb-wrap",
        tags$label(class="tree-cb-label", "Example excerpts"),
        div(id="tree-cb-example", class="tree-cb-example"))
    ),
    div(id="tree-pane-seg", class="tree-pane active")
  ),
  div(id="memo-panel",
    div(class="memo-panel-head",
      tags$button(id="memo-back", type="button", class="memo-hist-btn", disabled=NA, title="Back to the previous place in the Memobook", `aria-label`="Back", HTML("&#8249;")),
      tags$button(id="memo-fwd", type="button", class="memo-hist-btn", disabled=NA, title="Forward to the next place in the Memobook", `aria-label`="Forward", HTML("&#8250;")),
      tags$h5("Memobook"),
      tags$button(id="memo-new", type="button", class="btn btn-primary btn-xs", "+ New analytic memo"),
      tags$button(id="memo-close", type="button", title="Close", HTML("&times;"))),
    div(class="memo-panel-tools",
      uiOutput("memo_tools_ui"),
      tags$input(class="memo-search", type="search", placeholder="Search memos", `aria-label`="Search memos"),
      tags$label(class="show-all-data-toggle memo-hide-used-label",
        tags$input(type="checkbox", class="data-view-cb memo-hide-used", checked=NA), tags$span("Hide addressed"))),
    div(class="memo-panel-body", uiOutput("memo_list_ui"))),
  tags$main(id="main-content", tabindex="-1",
  tabsetPanel(id="tabs",

    tabPanel("Project setup", value="t1",
      icon = tab_icon('<path d="M12 10v6M9 13h6M20 20a2 2 0 0 0 2-2V8a2 2 0 0 0-2-2h-7.9a2 2 0 0 1-1.69-.9L9.6 3.9A2 2 0 0 0 7.93 3H4a2 2 0 0 0-2 2v13a2 2 0 0 0 2 2Z"/>'),
      div(style="max-width:680px;margin-top:20px;",
        div(style="display:flex;gap:16px;margin-bottom:24px;",
          actionButton("new_proj_btn",
            tagList(icon("file-circle-plus"),
                    tags$span(style="display:block;font-size:13px;margin-top:6px;", "Create new project")),
            class="btn-primary",
            style="flex:1;height:80px;font-size:15px;white-space:normal;"),
          actionButton("open_proj_btn",
            tagList(icon("folder-open"),
                    tags$span(style="display:block;font-size:13px;margin-top:6px;", "Open existing project")),
            class="btn-default",
            style="flex:1;height:80px;font-size:15px;white-space:normal;"),
          if (!POSIT_CLOUD && requireNamespace("rstudioapi", quietly = TRUE)) {
            actionButton("import_proj_local",
              tagList(icon("file-import"),
                      tags$span(style="display:block;font-size:13px;margin-top:6px;", "Import project (.rds)")),
              class="btn-default",
              style="flex:1;height:80px;font-size:15px;white-space:normal;")
          } else {
            div(class="import-card-wrap",
              fileInput("import_proj", label=NULL, accept=".rds",
                buttonLabel=tagList(
                  icon("file-import"),
                  tags$span(style="display:block;font-size:13px;margin-top:4px;", "Import project (.rds)")
                ),
                placeholder="")
            )
          },
          actionButton("sample_proj_btn",
            tagList(icon("flask"),
                    tags$span(style="display:block;font-size:13px;margin-top:6px;", "Open sample project")),
            class="btn-sample",
            onclick="window.open(location.origin + location.pathname + '?sample=1', '_blank');",
            style="flex:1;height:80px;font-size:15px;white-space:normal;"),
          actionButton("sample_simple_btn",
            tagList(icon("flask"),
                    tags$span(style="display:block;font-size:13px;margin-top:6px;",
                      HTML("Open sample project (<em>simple</em>)"))),
            class="btn-sample-simple",
            onclick="window.open(location.origin + location.pathname + '?sample=simple', '_blank');",
            style="flex:1;height:80px;font-size:15px;white-space:normal;")
        ),
        shinyjs::hidden(
          div(id="new_proj_form",
            tags$label(HTML('Project name: <span style="color:red;font-weight:bold;">*</span>'),
                       `for`="project_name_in", class="control-label"),
            div(style="display:flex;align-items:center;gap:8px;margin-bottom:4px;",
              textInput("project_name_in", label=NULL,
                        placeholder="e.g. My thesis project", width="100%"),
              actionButton("save_new_proj", "Save", class="btn-sm btn-primary",
                           style="white-space:nowrap;flex-shrink:0;")
            ),
            helpText("Sessions saved under this name will be grouped together in Project records."),
            if (!POSIT_CLOUD) {
              tagList(
                tags$label("Save location (optional):", `for`="save_dir_in",
                           class="control-label", style="margin-top:12px;display:block;"),
                div(style="display:flex;align-items:center;gap:8px;margin-bottom:4px;",
                  textInput("save_dir_in", label=NULL,
                            placeholder="Leave blank to use the qualia-saves folder", width="100%"),
                  actionButton("browse_save_dir", "Browse\u2026", class="btn-sm btn-default",
                               style="white-space:nowrap;flex-shrink:0;")
                )
              )
            }
          )
        ),
        shinyjs::hidden(
          div(id="existing_proj_display",
            style="padding:12px 16px;background:#f8f9fa;border:1px solid #e0e0e0;border-radius:6px;margin-bottom:4px;",
            uiOutput("existing_proj_info")
          )
        ),
        shinyjs::hidden(
          div(id="rtype_section",
            div(id="auto_save_block",
              hr(),
              tags$label("Auto-save interval:", class="control-label"),
              selectInput("auto_save_interval", label=NULL,
                choices=c("Off"="0", "Every 5 minutes"="5", "Every 10 minutes"="10"),
                selected="5", width="200px", selectize=FALSE)),
            hr(),
            tags$label(
              HTML('Analysis approach <span id="approach_star" style="color:red;font-weight:bold;">*</span>'),
              class="control-label", style="font-size:15px;"
            ),
            radioButtons("analysis_approach", NULL,
              choiceNames = list(
                tagList(
                  tags$span(style="font-weight:600;", "Theory-first"),
                  tags$div(style="font-size:12px;color:#666;margin-top:3px;margin-left:2px;margin-bottom:4px;white-space:nowrap;",
                    tags$em("Start with theory to develop a conceptual model and working hypotheses.")
                  )
                ),
                tagList(
                  tags$span(style="font-weight:600;", "Data-first"),
                  tags$div(style="font-size:12px;color:#666;margin-top:3px;margin-left:2px;margin-bottom:4px;white-space:nowrap;",
                    tags$em("Start with coding to develop a conceptual model and working hypotheses.")
                  )
                )
              ),
              choiceValues = list("deductive", "inductive"),
              selected = character(0)
            ),
            hr(),
            tags$label(
              HTML('Coding levels <span id="levels_star" style="color:red;font-weight:bold;">*</span>'),
              class="control-label", style="font-size:15px;"
            ),
            radioButtons("coding_levels_in", NULL,
              choiceNames = list(
                tagList(
                  tags$span(style="font-weight:600;", "Three levels"),
                  tags$div(style="font-size:12px;color:#666;margin-top:3px;margin-left:2px;margin-bottom:4px;white-space:nowrap;",
                    tags$em("Open, axial and selective codes.")
                  )
                ),
                tagList(
                  tags$span(style="font-weight:600;", "Two levels"),
                  tags$div(style="font-size:12px;color:#666;margin-top:3px;margin-left:2px;margin-bottom:4px;white-space:nowrap;",
                    tags$em("Choose labels.")
                  )
                )
              ),
              choiceValues = list("3", "2"),
              selected = character(0)
            ),
            conditionalPanel("input.coding_levels_in == '2'", class = "level-labels-inline",
              radioButtons("level_labels_in", NULL,
                choiceNames = list("Open \u2013 selective", "Initial \u2013 focused"),
                choiceValues = list("open_selective", "initial_focused"),
                selected = character(0)))
          )
        )
      )),

    tabPanel("Conceptual model", value="t2",
      icon = tab_icon('<circle cx="18" cy="5" r="3"/><circle cx="6" cy="12" r="3"/><circle cx="18" cy="19" r="3"/><path d="m8.59 13.51 6.83 3.98M15.41 6.51l-6.82 3.98"/>'),
      div(class="variable-setup-grid",
        div(class="variable-left-pane",
          div(class="variable-section",
            h5("Variables"),
            uiOutput("factor_inputs"),
            div(class="variable-add-row",
              actionButton("add_fac", "+ Add factor variable", class="btn-sm btn-default")),
            div(class="variable-group-divider",
              uiOutput("outcome_inputs"),
              div(class="variable-add-row",
                actionButton("add_outc", "+ Add outcome variable", class="btn-sm btn-default"))
            )
          ),
          div(class="variable-section",
            h5("Relationships"),
            uiOutput("link_inputs"),
            actionButton("add_link", "+ Add relationship", class="btn-sm btn-default")
          )),
        div(class="variable-right-pane",
          div(class="code-panel model-fold",
            h5(class="code-panel-head", title="Click to fold or unfold", style="margin:0 0 8px;",
              fold_btn(tags$span(class="code-panel-arrow"), "Conceptual diagram")),
            div(class="code-panel-body",
              tabsetPanel(id = "t2_model_tab", selected = "revised", type = "pills",
                tabPanel("Revised model", value = "revised", uiOutput("conceptual_diagram_ui")),
                tabPanel("Provisional model", value = "provisional", uiOutput("model_record_ui"), uiOutput("setup_provisional_ui"))))),
          div(class="code-panel model-fold", uiOutput("working_hypotheses_ui")),
          div(class="code-panel model-fold", uiOutput("wh_justifications_ui")))
      )),

      tabPanel("Data and coding", value="t3",
        icon = tab_icon('<path d="M14.364 13.634a2 2 0 0 0-.506.854l-.837 2.87a.5.5 0 0 0 .62.62l2.87-.837a2 2 0 0 0 .854-.506l4.013-4.009a1 1 0 0 0-3.004-3.004zM14.487 7.858A1 1 0 0 1 14 7V2"/><path d="M20 19.645V20a2 2 0 0 1-2 2H6a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h8a2.4 2.4 0 0 1 1.704.706l2.516 2.516M8 18h1"/>'),
      div(class="tab-head data-tab-head data-top",
          div(class="data-top-row",
            tags$button(type="button", class="data-ingest-toggle data-ingest-btn",
              tags$span(class="data-ingest-closed", icon("plus"), " Add data"),
              tags$span(class="data-ingest-open", icon("minus"), " Hide add data")),
            tags$button(type="button", class="data-ingest-toggle data-attrs-btn",
              title="Define attributes such as age group, and their categories",
              icon("plus"), " Data attributes"),
            uiOutput("data_files_ui", inline=TRUE))),
      fluidRow(
        column(8,
          div(class="data-top",
          tags$details(class="data-ingest",
          tags$summary(class="data-ingest-summary"),
          div(class="data-ingest-panel",
            div(class="data-ingest-row",
              fileInput("ufiles", "Upload .txt or .docx files:",
                multiple=TRUE, accept=c(".txt", ".docx")),
              actionButton("add_uploads", "Add uploaded file(s)", class="btn-sm btn-default")),
            div(class="data-ingest-row",
              textAreaInput("ptxt", "Or paste text:", rows=1, width="100%"),
              actionButton("addpaste", "Add as textual data", class="btn-sm btn-default")),
            div(class="data-ingest-meta",
              textInput("upload_name", "Data name (optional)", value="",
                placeholder="Leave blank for default"),
              uiOutput("upload_folder_ui"))
          ))),
          uiOutput("intv_panel")
        ),
        column(4,
          div(class="coding-sidebar",
            wellPanel(class="code-panel notes-side-panel hide-used", style="padding:8px;margin-bottom:6px;background:#fff;border-top:3px solid oklch(72% 0.012 70);",
              div(class="side-sticky", div(class="code-panel-headrow", uiOutput("notes_heading_ui", inline=TRUE),
                tags$button(id="new_note_btn", type="button", class="panel-add-btn", `aria-label`="Add excerpt note", title="Select words in the data text, then add an excerpt note on them", "+ Add"),
                tags$label(class="show-all-data-toggle notes-hide-used-label",
                  tags$input(type="checkbox", class="data-view-cb notes-hide-used", checked=NA),
                  tags$span("Hide addressed")))),
              div(class="code-panel-body",
                uiOutput("notes_side_ui"))),
            wellPanel(class="code-panel side-tree-panel", style="padding:8px;margin-bottom:6px;background:#fff;border-top:3px solid oklch(34% 0.012 60);",
              div(class="side-sticky", div(class="code-panel-headrow",
                h6(class="code-panel-head", title="Click to fold or unfold", fold_btn(tags$span(class="code-panel-arrow"), "Code organization")),
                tags$button(id="new_ic_btn_side", type="button", class="panel-add-btn tree-add-btn", `aria-label`="Add open code", title="Create an open code; with words selected, code them with it", "+",
                  tags$span(class="memo-chip-role memo-role-ic", `aria-hidden`="true", "O"), tags$span(class="tree-add-label", "Open"), tags$span(class="tree-add-n", `data-count-role`="ic")),
                tags$button(id="new_ac_btn", type="button", class="panel-add-btn tree-add-btn", `aria-label`="Add axial code",
                  title="Create an axial code; with coded words selected, put their open code in it", "+",
                  tags$span(class="memo-chip-role memo-role-ax", `aria-hidden`="true", "A"), tags$span(class="tree-add-label", "Axial"), tags$span(class="tree-add-n", `data-count-role`="ax")),
                tags$button(id="new_fc_btn", type="button", class="action-button panel-add-btn tree-add-btn", `aria-label`="Add selective code",
                  title="Create a selective code and add it as a factor variable", "+",
                  tags$span(class="memo-chip-role memo-role-fc", `aria-hidden`="true", "S"), tags$span(class="tree-add-label", "Selective"), tags$span(class="tree-add-n", `data-count-role`="fc"))),
                div(class="code-list-tools side-tree-tools",
                  tags$input(id="tree_filter", type="search", placeholder="Search codes", `aria-label`="Search codes in Code organization"),
                  tags$select(id="tree_order", `aria-label`="Order of codes in Code organization",
                    tags$option(value="created", "As created"),
                    tags$option(value="az", "A-Z"),
                    tags$option(value="freq", "Most excerpts")),
                  div(title="Count only the excerpts in the data item you are reading",
                    checkboxInput("cycle_current_data", "Current data only", value=FALSE)))),
              div(class="code-panel-body",
                div(class="side-tree", uiOutput("tree_side_ui")))),
            wellPanel(class="code-panel wh-side-panel", style="padding:8px;margin-bottom:6px;background:#eef4fb;",
              div(class="side-sticky", uiOutput("wh_heading_ui")),
              div(class="code-panel-body",
                uiOutput("wh_panel_ui"))),
          )
        )
      )),

    tabPanel("Evidence", value="t6",
      icon = tab_icon('<path d="M12 3v18M19 8l3 8a5 5 0 0 1-6 0zV7"/><path d="M3 7h1a17 17 0 0 0 8-2 17 17 0 0 0 8 2h1M5 8l3 8a5 5 0 0 1-6 0zV7M7 21h10"/>'),
      fluidRow(
        column(7,
          tabsetPanel(id = "t6_model_tab", selected = "revised", type = "pills",
            tabPanel(tagList(tags$span(class = "mt-label-revised", "Revised model"), tags$span(class = "mt-label-all", "All WHs")),
              value = "revised"),
            tabPanel("Provisional model", value = "provisional"),
            tabPanel("Selected WHs", value = "selected")),
          conditionalPanel("input.t6_model_tab != 'selected'", tabsetPanel(
            id = "t6_diagram_tab",
            selected = "conceptual",
            type = "tabs",
            tabPanel("Conceptual diagram", value = "conceptual",
              div(class = "t6-diagram-tab-panel", uiOutput("evidence_conceptual_ui"))),
            tabPanel("WH diagram", value = "hypotheses",
              div(class = "t6-diagram-tab-panel wh-diagram-tab",
                div(class = "wh-diagram-toolbar",
                  checkboxInput("wh_diagram_hide_other", "Hide other linked codes", value = FALSE)),
                uiOutput("evidence_hypotheses_ui"))),
            tabPanel("Attributes table and negative cases", value = "matrix",
              div(class = "t6-diagram-tab-panel", uiOutput("evidence_matrix_ui")))
          )),
          conditionalPanel("input.t6_model_tab == 'selected'",
            div(class = "t6-diagram-tab-panel sel-wh-main",
              div(class = "wh-diagram-toolbar sel-wh-toolbar",
                checkboxInput("wh_diagram_multi", "Multiple select", value = TRUE),
                checkboxInput("wh_diagram_renumber", "Renumber WHs for this diagram", value = FALSE)),
              uiOutput("selected_conceptual_ui")))
        ),
        column(5, uiOutput("evidence_detail_ui"))
      )),

    tabPanel("Codebook", value="t5",
      icon = tab_icon('<path d="M3 9h18M9 3v18"/><rect width="18" height="18" x="3" y="3" rx="2"/>'),
      div(class="tab-head codebook-head",
        div(style="display:flex;align-items:center;gap:10px;flex-wrap:wrap;",
          h5(style="margin:0;", "Coded excerpts"),
          div(id="codebook_scope_wrap", class="export-scope", style="display:none;", selectInput("codebook_scope", "Covers", choices = c("Whole project" = ""), selectize = FALSE)),
          div(class="export-opts",
            radioButtons("code_tbl_sort", NULL,
              choices=c("By code"="code", "By WH"="wh"),
              selected="code", inline=TRUE),
            checkboxInput("show_code_freq_cb", "Show frequency of codes", value=TRUE),
            checkboxInput("show_memos_cb",     "Show code memos",          value=TRUE),
            checkboxInput("show_segments_cb",  "Show coded excerpts",       value=TRUE),
            checkboxInput("show_wh_cb",        "Show working hypotheses",  value=TRUE),
            checkboxInput("show_wh_memos_cb",  "Show WH memos",            value=TRUE),
            checkboxInput("show_data_cb",      "Show data",                value=TRUE))),
        tags$details(id="saturation_panel", class="saturation-panel",
          tags$summary(icon("chart-line"), "Saturation"),
          uiOutput("saturation_ui"))),
      uiOutput("code_tbl")),

    tabPanel("Project records", value="t7",
      icon = tab_icon('<rect width="20" height="5" x="2" y="3" rx="1"/><path d="M4 8v11a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8M10 12h4"/>'),
      tabsetPanel(id = "t7_sub", type = "tabs", selected = "saves",
        tabPanel("Saves", value = "saves",
          div(class="tab-head",
            h5(style="margin:0;", "Saved sessions"),
            actionButton("refresh_history", "\u21BB Refresh", class="btn-sm btn-default")),
          uiOutput("history_ui")),
        tabPanel("Export", value = "export",
          div(class="tab-head export-head",
            actionButton("prep_docx", "Export to Word (.docx)", icon = icon("download"), class="btn-sm btn-default"),
            shinyjs::hidden(downloadButton("dl_docx", "Download the Word report again", class="btn-sm btn-default")),
            downloadButton("dl", "Download CSV", class="btn-sm btn-default"))),
        tabPanel("Audit trail", value = "audit",
          div(class="audit-head",
            tags$span(style="color:#666;font-size:12px;",
              "Changes to the model, verdicts, evidence, codes and data are logged here. Add your own decisions."),
            div(class="audit-tools",
              checkboxGroupInput("audit_type", NULL, inline = TRUE, selected = "all", choices = c("All" = "all",
                "Decisions" = "decision", "Verdicts and model" = "model", "Evidence" = "evidence",
                "Codes" = "codes", "Data" = "data")),
              actionButton("add_decision", "+ Add decision", class="btn-sm btn-default"))),
          uiOutput("audit_trail_ui")),
        tabPanel("Coder agreement", value = "agreement",
          div(class="tab-head agree-head",
            h5(style="margin:0;", "Coder agreement"),
            div(class="agree-file",
              fileInput("agree_file", label = NULL, accept = ".rds",
                buttonLabel = "Compare with a collaborator's file\u2026", placeholder = "")),
            div(class = "agree-target",
              selectInput("agree_target_in", "Target \u03BA", choices = c(".60" = "0.6", ".70" = "0.7", ".75" = "0.75",
                ".80" = "0.8", ".90" = "0.9"), selected = "0.7", selectize = FALSE)),
            uiOutput("agree_sample_ui", inline = TRUE)),
          uiOutput("agree_items_ui"),
          uiOutput("agreement_ui"))))
  ))
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    unlocked=7, n_fac=3, n_outc=1, n_links=0, dirty=FALSE,
    fac_reload=0L, outc_reload=0L, link_reload=0L, pending_del_fac=0L,
    fac_names=character(0),
    fac_vals=rep("", VAR_SLOTS), outc_vals=rep("", VAR_SLOTS),
    fac_ids=paste0("fac_", seq_len(VAR_SLOTS)), outc_ids=paste0("outc_", seq_len(VAR_SLOTS)),
    link_from_vals=rep("", LINK_SLOTS), link_dir_vals=rep("", LINK_SLOTS), link_to_vals=rep("", LINK_SLOTS),
    link_row_last=list(), link_inputs_pending=FALSE,
    outc="", analysis_approach="",
    var_links=list(), working_hypotheses=list(), wh_justifications=list(), wh_assignments=list(),
    var_origin=list(), wh_verdicts=list(), hidden_wh_keys=character(0),
    wh_order_keys=character(0),
    coding_levels=3L, axial_archive=NULL, pending_levels=NULL, fc_by_fac=list(),
    intv_attrs=list(), attr_defs=list(), attr_editing=NULL, attr_panel="", negative_cases=list(), memos=list(), memo_rev=0L, pending_memo=NULL, pending_note=NULL, level_labels="open_selective", pending_labels=NULL, levels_ui="", setup_nav=FALSE, memo_view="", memo_show_empty=FALSE, memo_focus=list(kind="", key=""), model_record=NULL, diagram_rows=list(), pending_rename=NULL, pending_nc=NULL,
    wh_order_rev=0L, selected_wh="", wh_cards_closed=FALSE, wh_diagram_sel="", sel_wh_pick="", wh_diagram_keys=character(0), wh_diagram_sets=list(), wh_pathway_rev=0L,
    wh_pathway_filter=NULL,
    wh_diagram_edge_dirs=list(), wh_diagram_hidden_edges=list(),
    var_label_sig="",
    project_name="",
    save_dir=DEFAULT_SAVE_ROOT,
    restoring=FALSE, is_sample=FALSE, sample_simple=FALSE, variable_inputs_pending=FALSE,
    renaming_path=NULL, renaming_project=NULL, renaming_data=NULL,
    active_intv="",
    setup_locked=TRUE, history_refresh=0L,
    intv=list(), intv_folder=list(), segs=list(),
    ic=list(), ac=list(), fc=list(),
    ann=list(), log=list(),
    next_seg_id=1L, next_ann_id=1L,
    history=list(), redo_stack=list(),
    agreement=NULL, agreement_record=NULL, agree_res=list(), agree_target=0.7
  )
  add_log <- function(action, why = NULL) {
    rv$log[[length(rv$log)+1]] <- c(list(time=Sys.time(), action=action),
      if (!is.null(why)) list(kind="decision", why=why))
  }
  LOG_MERGE_SECS <- 120
  add_log_merged <- function(key, build) {
    n <- length(rv$log)
    last <- if (n) rv$log[[n]] else NULL
    same <- !is.null(last) && identical(last$key, key) &&
      as.numeric(difftime(Sys.time(), last$time, units = "secs")) < LOG_MERGE_SECS
    e <- build(if (same) last else NULL)
    if (!is.null(e)) e <- c(list(time = Sys.time(), key = key), e)
    if (same) { lg <- rv$log; lg[[n]] <- e; rv$log <- lg }
    else if (!is.null(e)) rv$log[[n + 1]] <- e
    invisible()
  }

  code_index <- reactive({
    build_code_index(rv$segs, rv$ac, rv$fc)
  })

  idx_code_ids <- function(idx, type, name) {
    if (!nchar(name %||% "")) return(character(0))
    ids <- switch(type,
      ic = idx$seg_ids_by_ic[[name]],
      ax = idx$seg_ids_by_ax[[name]],
      fc = idx$seg_ids_by_fc[[name]],
      character(0))
    ids %||% character(0)
  }

  idx_code_count <- function(idx, type, name, iid="") {
    ids <- idx_code_ids(idx, type, name)
    if (!length(ids)) return(0L)
    if (!nchar(iid %||% "")) return(length(ids))
    scoped <- idx$seg_ids_by_intv[[iid]] %||% character(0)
    if (!length(scoped)) return(0L)
    sum(ids %in% scoped)
  }

  idx_intv_segs <- function(idx, iid) {
    idx$segs_by_intv[[iid]] %||% list()
  }

  idx_intv_seg_count <- function(idx, iid) {
    length(idx$seg_ids_by_intv[[iid]] %||% character(0))
  }

  active_save_dir <- function() {
    isolate(rv$save_dir %||% DEFAULT_SAVE_ROOT)
  }
  save_search_dirs <- function() {
    dirs <- active_save_dir()
    legacy <- LEGACY_SAVE_DIR()
    if (dir.exists(legacy)) dirs <- c(dirs, legacy)
    unique(normalizePath(dirs, winslash="/", mustWork=FALSE))
  }
  path_in_dir <- function(path, dir) {
    p <- normalizePath(path, winslash="/", mustWork=FALSE)
    d <- normalizePath(dir, winslash="/", mustWork=FALSE)
    identical(p, d) || startsWith(p, paste0(d, "/"))
  }
  save_path_allowed <- function(path) {
    any(vapply(save_search_dirs(), function(d) path_in_dir(path, d), logical(1)))
  }
  strip_machine_paths <- function(d) {
    d$save_dir <- NULL
    d
  }

  two_level <- function() identical(rv$coding_levels, 2L)
  if_labels <- function() two_level() && identical(rv$level_labels, "initial_focused")
  lv <- function(role) if (if_labels()) c(ic = "initial", ax = "axial", fc = "focused")[[role]] else
    c(ic = "open", ax = "axial", fc = "selective")[[role]]
  Lv <- function(role) { x <- lv(role); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }
  lv_letters <- function() if (if_labels()) c(ic = "I", ax = "A", fc = "F") else c(ic = "O", ax = "A", fc = "S")
  chain_hint <- function() if (two_level())
    paste0("Assign this ", lv("ic"), " code to a ", lv("fc"), " code before linking working hypothesis evidence.")
  else "Assign open, axial, and selective codes before linking working hypothesis evidence."
  observe({
    session$sendCustomMessage("coding_levels", list(two = identical(rv$coding_levels, 2L),
      ic = paste(Lv("ic"), "code"), fc = paste(Lv("fc"), "code"), ic_letter = lv_letters()[["ic"]], fc_letter = lv_letters()[["fc"]]))
  })
  observe({
    if (!identical(rv$coding_levels, 2L)) return()
    m <- mirror_axial_codes(rv$ic, rv$ac, rv$fc)
    if (identical(m$ac, rv$ac) && identical(m$fc, rv$fc)) return()
    rv$ac <- m$ac; rv$fc <- m$fc
    isolate(push_state(session, rv))
  }, priority = 100)
  observe({
    a <- rv$wh_assignments
    if (isTRUE(rv$restoring) || !length(a)) return()
    idx <- code_index()
    keep <- vapply(a, function(x) seg_has_full_wh_chain(x$seg_id %||% "", idx), logical(1))
    if (all(keep)) return()
    n <- sum(!keep)
    rv$wh_assignments <- a[keep]
    isolate({
      ids <- sort(unique(vapply(a[!keep], function(x) x$wh_id %||% "", "")))
      msg <- paste0("Unlinked ", n, if (n == 1) " excerpt" else " excerpts", " from ", paste(ids, collapse = ", "),
        ": ", if (n == 1) "its " else "their ", lv("ic"), if (n == 1) " code is" else " codes are", " no longer under ",
        if (identical(rv$coding_levels, 2L)) "a " else "an axial code and a ", lv("fc"), " code.")
      add_log(msg)
      showNotification(paste(msg, "Undo brings the links back."), type = "message", duration = 6)
      rv$dirty <- TRUE
      push_state(session, rv)
    })
  }, priority = -1)
  history_snap <- function() {
    list(segs=rv$segs, ic=rv$ic, ac=rv$ac, fc=rv$fc, ann=rv$ann,
         wh_assignments=rv$wh_assignments, links=link_model(), intv=rv$intv,
         coding_levels=rv$coding_levels, axial_archive=rv$axial_archive, fc_by_fac=rv$fc_by_fac,
         negative_cases=rv$negative_cases, wh_verdicts=rv$wh_verdicts, wh_justifications=rv$wh_justifications,
         memo_codes=setNames(lapply(rv$memos, function(m) m$codes), vapply(rv$memos, function(m) m$id, "")))
  }
  history_tag <- NULL
  push_history <- function(tag = NULL) {
    if (!is.null(tag) && identical(tag, history_tag)) return(invisible(NULL))
    history_tag <<- tag
    snap <- history_snap()
    rv$history    <- c(list(snap), rv$history[seq_len(min(length(rv$history), 49L))])
    rv$redo_stack <- list()
  }
  restore_snap <- function(snap) {
    rv$segs <- snap$segs; rv$ic <- snap$ic; rv$ac <- snap$ac
    rv$fc   <- snap$fc;   rv$ann <- snap$ann
    rv$wh_assignments <- snap$wh_assignments %||% list()
    rv$coding_levels <- snap$coding_levels %||% 3L
    rv$axial_archive <- snap$axial_archive
    if (!is.null(snap$negative_cases)) rv$negative_cases <- snap$negative_cases
    if (!is.null(snap$wh_verdicts)) rv$wh_verdicts <- snap$wh_verdicts
    if (!is.null(snap$wh_justifications)) {
      for (k in union(names(rv$wh_justifications), names(snap$wh_justifications))) {
        val <- snap$wh_justifications[[k]] %||% ""
        if (identical(rv$wh_justifications[[k]] %||% "", val)) next
        updateTextAreaInput(session, paste0("wh_just_", gsub("[^A-Za-z0-9]", "_", k)), value = val)
      }
      rv$wh_justifications <- snap$wh_justifications
    }
    rv$levels_ui <- as.character(rv$coding_levels)
    updateRadioButtons(session, "coding_levels_in", selected = rv$levels_ui)
    for (nm in intersect(names(snap$intv), names(rv$intv)))
      if (!identical(rv$intv[[nm]], snap$intv[[nm]])) rv$intv[[nm]] <- snap$intv[[nm]]
    restore_link_model(snap$links)
    rv$fc_by_fac <- snap$fc_by_fac %||% rv$fc_by_fac
    sync_selective_codes(rv$fac_vals[seq_len(rv$n_fac)])
    memo_restore_codes(snap$memo_codes)
    memo_bump()
    rv$dirty <- TRUE
    push_state(session, rv)
  }
  observeEvent(input$undo_btn, {
    if (!length(rv$history)) return()
    history_tag <<- NULL
    rv$redo_stack <- c(list(history_snap()), rv$redo_stack)
    snap <- rv$history[[1]]; rv$history <- rv$history[-1]
    restore_snap(snap)
  }, ignoreInit=TRUE)
  observeEvent(input$redo_btn, {
    if (!length(rv$redo_stack)) return()
    history_tag <<- NULL
    rv$history <- c(list(history_snap()), rv$history)
    snap <- rv$redo_stack[[1]]; rv$redo_stack <- rv$redo_stack[-1]
    restore_snap(snap)
  }, ignoreInit=TRUE)

  observe({
    if (isTRUE(rv$dirty) && !isTRUE(rv$is_sample)) {
      shinyjs::addClass("save_rds", "btn-danger")
      shinyjs::removeClass("save_rds", "btn-default")
      shinyjs::show("dirty-star")
    } else {
      shinyjs::removeClass("save_rds", "btn-danger")
      shinyjs::addClass("save_rds", "btn-default")
      shinyjs::hide("dirty-star")
    }
  })

  variable_in_use <- function(id, name) {
    rec <- isolate(rv$fc[[name]])
    any(vapply(isolate(rv$var_links), function(x) id %in% c(x$from_id %||% "", x$to_id %||% ""), logical(1))) ||
      length(rec$axials) > 0 || nchar(trimws(rec$memo %||% "")) > 0
  }
  held_name <- function(typed, last, id) {
    last <- trimws(last %||% "")
    typed <- trimws(typed %||% last)
    if (!nchar(typed) && nchar(last) && variable_in_use(id %||% "", last)) last else typed
  }
  fac_box_name <- function(i) held_name(isolate(input[[paste0("f", i)]]), isolate(rv$fac_vals[i]), isolate(rv$fac_ids[i]))
  outc_box_name <- function(i) {
    box <- if (i == 1) "outc" else paste0("outc", i)
    held_name(isolate(input[[box]]), isolate(rv$outc_vals[i]), isolate(rv$outc_ids[i]))
  }
  current_variable_records <- function() {
    outs <- lapply(seq_len(isolate(rv$n_outc)), function(i) {
      nm <- if (isTRUE(isolate(rv$restoring)) || isTRUE(isolate(rv$variable_inputs_pending))) {
        trimws(isolate(rv$outc_vals[i] %||% ""))
      } else {
        outc_box_name(i)
      }
      if (!nchar(nm)) return(NULL)
      list(id=rv$outc_ids[i] %||% paste0("outc_", i), name=nm, role="outcome")
    })
    facs <- lapply(seq_len(isolate(rv$n_fac)), function(i) {
      nm <- if (isTRUE(isolate(rv$restoring)) || isTRUE(isolate(rv$variable_inputs_pending))) {
        trimws(isolate(rv$fac_vals[i] %||% ""))
      } else {
        fac_box_name(i)
      }
      if (!nchar(nm)) return(NULL)
      list(id=rv$fac_ids[i] %||% paste0("fac_", i), name=nm, role="factor")
    })
    Filter(Negate(is.null), c(outs, facs))
  }
  variable_name_by_id <- function(records=current_variable_records()) {
    ids <- vapply(records, function(x) x$id %||% "", character(1))
    nms <- vapply(records, function(x) x$name %||% "", character(1))
    keep <- nchar(ids) > 0
    setNames(nms[keep], ids[keep])
  }
  variable_id_by_name <- function(records=current_variable_records()) {
    ids <- vapply(records, function(x) x$id %||% "", character(1))
    nms <- tolower(trimws(vapply(records, function(x) x$name %||% "", character(1))))
    out <- ids
    names(out) <- nms
    out
  }
  named_lookup <- function(x, nm, default="") {
    nm <- nm %||% ""
    if (!nchar(nm) || is.null(names(x)) || !nm %in% names(x)) return(default)
    x[[nm]]
  }
  complete_link <- function(from_id, direction, to_id, records=current_variable_records(),
                            from_label=NULL, to_label=NULL) {
    names_by_id <- variable_name_by_id(records)
    from <- named_lookup(names_by_id, from_id, from_label %||% "")
    to <- named_lookup(names_by_id, to_id, to_label %||% "")
    list(from_id=from_id, direction=direction, to_id=to_id, from=from, to=to)
  }
  link_rows <- function() {
    lapply(seq_len(isolate(rv$n_links)), function(i) list(
      from_id=trimws(isolate(input[[paste0("link_from_", i)]] %||% rv$link_from_vals[i] %||% "")),
      direction=trimws(isolate(input[[paste0("link_dir_", i)]] %||% rv$link_dir_vals[i] %||% "")),
      to_id=trimws(isolate(input[[paste0("link_to_", i)]] %||% rv$link_to_vals[i] %||% ""))))
  }
  resolve_link_rows <- function(rows, last=isolate(rv$link_row_last), records=current_variable_records()) {
    ids <- vapply(records, function(x) x$id %||% "", character(1))
    valid <- function(x) !is.null(x) && nchar(x$direction %||% "") > 0 &&
      (x$from_id %||% "") %in% ids && (x$to_id %||% "") %in% ids
    held <- lapply(seq_along(rows), function(i) if (i <= length(last) && valid(last[[i]])) last[[i]] else NULL)
    held_keys <- vapply(held, function(x) if (is.null(x)) "" else link_key(x), character(1))
    raw_keys <- vapply(rows, function(x) if (valid(x)) link_key(x) else "", character(1))
    eff <- vector("list", length(rows))
    key_map <- character(0)
    for (i in seq_along(rows)) {
      k <- raw_keys[i]
      if (nchar(k) && k != held_keys[i] && k %in% c(raw_keys[-i], held_keys[-i])) k <- ""
      src <- if (nchar(k)) rows[[i]] else held[[i]]
      if (is.null(src)) next
      eff[[i]] <- complete_link(src$from_id, src$direction, src$to_id, records)
      if (nchar(k) && nchar(held_keys[i]) && k != held_keys[i] && !held_keys[i] %in% held_keys[-i])
        key_map[held_keys[i]] <- k
    }
    list(links=Filter(Negate(is.null), eff), last=eff, key_map=key_map)
  }
  current_links <- function() resolve_link_rows(link_rows())$links
  normalize_relationship_links <- function(d) {
    nth <- function(v, i) {
      if (is.null(v) || length(v) < i || is.na(v[i])) "" else v[i]
    }
    records <- current_variable_records()
    id_by_name <- variable_id_by_name(records)
    resolve_id <- function(id, label) {
      id <- trimws(id %||% "")
      label <- trimws(label %||% "")
      record_ids <- vapply(records, function(x) x$id %||% "", character(1))
      if (nchar(id) && id %in% record_ids) return(id)
      resolved <- named_lookup(id_by_name, tolower(label), "")
      if (nchar(resolved)) resolved else ""
    }
    src <- d$relationship_links %||% d$var_links %||% list()
    links <- lapply(src, function(x) {
      from <- trimws(x$from %||% "")
      dir <- trimws(x$direction %||% x$dir %||% "")
      to <- trimws(x$to %||% "")
      from_id <- resolve_id(x$from_id %||% "", from)
      to_id <- resolve_id(x$to_id %||% "", to)
      if (!nchar(from_id) || !nchar(dir) || !nchar(to_id)) return(NULL)
      complete_link(from_id, dir, to_id, records, from, to)
    })
    links <- Filter(Negate(is.null), links)
    if (length(links)) return(links)
    n <- max(length(d$link_from_vals %||% character(0)),
             length(d$link_dir_vals %||% d$dirs %||% character(0)),
             length(d$link_to_vals %||% character(0)))
    if (!n) return(list())
    out <- list()
    from_vals <- d$link_from_vals %||% character(0)
    dir_vals <- d$link_dir_vals %||% d$dirs %||% character(0)
    to_vals <- d$link_to_vals %||% character(0)
    for (i in seq_len(n)) {
      from <- trimws(nth(from_vals, i))
      dir <- trimws(nth(dir_vals, i))
      to <- trimws(nth(to_vals, i))
      from_id <- resolve_id(from, from)
      to_id <- resolve_id(to, to)
      if (nchar(from_id) && nchar(dir) && nchar(to_id))
        out[[length(out) + 1L]] <- complete_link(from_id, dir, to_id, records, from, to)
    }
    out
  }
  sync_variable_state <- function() {
    stale <- isTRUE(isolate(rv$variable_inputs_pending))
    outs <- sapply(seq_len(isolate(rv$n_outc)), function(i)
      if (stale) trimws(isolate(rv$outc_vals[i] %||% "")) else outc_box_name(i))
    facs <- sapply(seq_len(isolate(rv$n_fac)), function(i)
      if (stale) trimws(isolate(rv$fac_vals[i] %||% "")) else fac_box_name(i))
    links <- current_links()
    rv$outc_vals <- pad_slots(outs, length(isolate(rv$outc_ids)))
    rv$fac_vals <- pad_slots(facs, length(isolate(rv$fac_ids)))
    rv$outc <- if (any(nchar(outs) > 0)) outs[nchar(outs) > 0][1] else ""
    rv$fac_names <- facs[nchar(facs) > 0]
    rv$var_links <- links
    if (length(links) != isolate(rv$n_links)) rv$link_inputs_pending <- TRUE
    rv$link_row_last <- links
    rv$n_links <- length(links)
    rv$link_from_vals <- pad_links(vapply(links, `[[`, character(1), "from_id"))
    rv$link_dir_vals <- pad_links(vapply(links, `[[`, character(1), "direction"))
    rv$link_to_vals <- pad_links(vapply(links, `[[`, character(1), "to_id"))
  }
  pad_links <- function(v) pad_slots(v, LINK_SLOTS)
  ensure_var_slots <- function(role, n) {
    vals <- isolate(rv[[paste0(role, "_vals")]])
    ids <- isolate(rv[[paste0(role, "_ids")]])
    if (length(ids) < n) rv[[paste0(role, "_ids")]] <- c(ids, fresh_slot_ids(role, ids, n - length(ids)))
    if (length(vals) < max(n, length(ids))) rv[[paste0(role, "_vals")]] <- pad_slots(vals, max(n, length(ids)))
  }
  ensure_link_slots <- function(n) {
    for (f in c("link_from_vals", "link_dir_vals", "link_to_vals"))
      if (length(isolate(rv[[f]])) < n) rv[[f]] <- pad_slots(isolate(rv[[f]]), n)
  }
  var_origin <- function(id) {
    if (identical(rv$var_origin[[id %||% ""]] %||% "", "emergent")) "emergent" else "provisional"
  }
  wh_is_expanded <- function(wh) identical(rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% "", "expanded")
  wh_reason_heading <- function() REASON_HEADING
  wh_from_coding <- function(wh) identical(rv$analysis_approach %||% "", "inductive") ||
    any(vapply(c(wh$from_id %||% "", wh$to_id %||% ""), function(id) identical(var_origin(id), "emergent"), TRUE))
  wh_condition_parts <- function(wh) {
    r <- rv$wh_verdicts[[wh$key %||% ""]] %||% list()
    x <- trimws(sub("^condition\\s*:\\s*", "", trimws(r$condition %||% ""), ignore.case = TRUE, perl = TRUE))
    x <- sub("^holds\\s+(?=(only\\s+)?when\\b|if\\b|unless\\b)", "", x, ignore.case = TRUE, perl = TRUE)
    lead_re <- "^(only\\s+when|when|if|unless)\\b"
    lead <- tolower(gsub("\\s+", " ", regmatches(x, regexpr(lead_re, x, ignore.case = TRUE, perl = TRUE))))
    conn <- r$connector %||% ""
    own <- identical(conn, "own")
    if (!own && !conn %in% CONDITION_CONNECTORS) conn <- if (length(lead)) lead else "when"
    if (!own && identical(lead, conn)) x <- sub(paste0(lead_re, "\\s*[:,]?"), "", x, ignore.case = TRUE, perl = TRUE)
    list(choice = conn, connector = if (own) "" else conn, clause = trimws(sub("[.!?;,\\s]+$", "", trimws(x), perl = TRUE)))
  }
  wh_full_text <- function(wh) {
    p <- wh_condition_parts(wh)
    if (!nchar(p$clause)) return(wh$text %||% "")
    paste0(sub("[.!?\\s]+$", "", wh$text %||% "", perl = TRUE), " ", if (nchar(p$connector)) paste0(p$connector, " "), p$clause, ".")
  }
  wh_verdict_label <- function(wh) {
    v <- rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% ""
    if (v %in% names(WH_VERDICTS)) tolower(WH_VERDICTS[[v]]) else ""
  }
  wh_verdict_color <- function(wh) {
    v <- rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% ""
    if (v %in% names(WH_VERDICT_COLORS)) WH_VERDICT_COLORS[[v]] else ""
  }
  wh_contradicted <- function(wh) identical(rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% "", "contradicted")
  wh_relation <- function(wh) {
    v <- rv$wh_verdicts[[wh$key %||% ""]] %||% list()
    if (!identical(v$verdict %||% "", "expanded") || !nchar(v$from %||% "")) return(NULL)
    other <- Find(function(w) identical(w$key %||% "", v$from) && !identical(w$key %||% "", wh$key %||% ""),
      rv$working_hypotheses)
    if (is.null(other)) return(NULL)
    list(other = other)
  }
  wh_related_by <- function(wh) {
    Filter(Negate(is.null), lapply(rv$working_hypotheses, function(w) {
      r <- wh_relation(w)
      if (!is.null(r) && identical(r$other$key, wh$key)) list(other = w)
    }))
  }
  wh_relation_text <- function(wh) {
    r <- wh_relation(wh)
    own <- if (!is.null(r)) paste("expanded from", r$other$id)
    by <- vapply(wh_related_by(wh), function(b) paste("expanded by", b$other$id), "")
    paste(c(own, by), collapse = ", ")
  }
  wh_relation_sentences <- function(wh) {
    r <- wh_relation(wh)
    if (!is.null(r) && !ws_has(r$other)) r <- NULL
    by <- Filter(function(b) ws_has(b$other), wh_related_by(wh))
    paste0(if (!is.null(r)) paste0(" Expanded from ", ws_id(r$other$id), "."),
      paste(vapply(by, function(b) paste0(" Expanded by ", ws_id(b$other$id), "."), ""), collapse = ""))
  }
  wh_rivals <- function(wh) {
    key <- wh$key %||% ""
    own <- rv$wh_verdicts[[key]]$rival %||% ""
    Filter(function(w) !identical(w$key %||% "", key) && (identical(w$key %||% "", own) ||
      identical(rv$wh_verdicts[[w$key %||% ""]]$rival %||% "", key)), rv$working_hypotheses)
  }
  wh_rival_text <- function(wh) {
    r <- wh_rivals(wh)
    if (!length(r)) "" else paste("rival of", paste(vapply(r, function(w) w$id %||% "", ""), collapse = ", "))
  }
  wh_rival_sentence <- function(wh) {
    r <- Filter(ws_has, wh_rivals(wh))
    if (length(r)) paste0(" Rival of ", paste(vapply(r, function(w) ws_id(w$id %||% ""), ""), collapse = ", "), ".") else ""
  }
  word_scope <- NULL
  ws_has <- function(w) is.null(word_scope) || (w$key %||% "") %in% word_scope$keys
  ws_id <- function(id) scope_id(word_scope, id)
  ws_whs <- function() if (is.null(word_scope)) rv$working_hypotheses else word_scope$whs
  ws_assigns <- function() if (is.null(word_scope)) rv$wh_assignments else
    Filter(function(a) (a$wh_id %||% "") %in% names(word_scope$ids), rv$wh_assignments)
  in_data_order <- function(x, seg_of = identity) {
    if (length(x) < 2L) return(x)
    ss <- lapply(x, seg_of)
    pos <- match(vapply(ss, function(s) s$intv_id %||% "", ""), unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names = FALSE))
    st <- vapply(ss, function(s) suppressWarnings(as.numeric(s$start %||% NA)), 0)
    x[order(pos, st, na.last = TRUE)]
  }
  assigns_in_data_order <- function(assigns) {
    by_id <- code_index()$seg_by_id
    in_data_order(assigns, function(a) by_id[[a$seg_id %||% ""]])
  }
  scope_codes <- function(sc) {
    ic <- rv$ic; ac <- rv$ac; fc <- rv$fc; segs <- in_data_order(rv$segs)
    if (!is.null(sc)) {
      segs <- Filter(function(x) (x$id %||% "") %in% sc$segs, segs)
      ic <- ic[intersect(names(ic), sc$ic)]
      ac <- lapply(ac[intersect(names(ac), sc$ax)], function(x) { x$initials <- intersect(x$initials, sc$ic); x })
      fc <- lapply(fc[intersect(names(fc), sc$fc)], function(x) { x$axials <- intersect(x$axials, sc$ax); x })
    }
    list(ic = ic, ac = ac, fc = fc, segs = segs)
  }
  ws_codes <- function() scope_codes(word_scope)
  scope_id <- function(sc, id) { m <- sc$ids; if (!is.null(m) && (id %||% "") %in% names(m)) m[[id]] else id }
  scope_seg_assigns <- function(sc, seg_id) {
    a <- wh_assignments_for(seg_id = seg_id)
    if (is.null(sc)) a else Filter(function(x) (x$wh_id %||% "") %in% names(sc$ids), a)
  }
  make_word_scope <- function(name) isolate(make_scope(name))
  make_scope <- function(name) {
    set <- Find(function(x) identical(x$name, name %||% ""), rv$wh_diagram_sets)
    if (is.null(set)) return(NULL)
    whs <- Filter(function(w) (w$key %||% "") %in% set$keys, rv$working_hypotheses)
    if (!length(whs)) return(NULL)
    ids <- vapply(whs, `[[`, "", "id")
    a <- Filter(function(x) (x$wh_id %||% "") %in% ids, rv$wh_assignments)
    seg_ids <- unique(vapply(a, function(x) x$seg_id %||% "", ""))
    ic <- unique(vapply(Filter(function(x) (x$id %||% "") %in% seg_ids, rv$segs), function(x) x$initial_code %||% "", ""))
    ax <- names(Filter(function(x) any((x$initials %||% character(0)) %in% ic), rv$ac))
    fc <- names(Filter(function(x) any((x$axials %||% character(0)) %in% ax), rv$fc))
    list(name = set$name, whs = whs, keys = vapply(whs, `[[`, "", "key"), renumber = isTRUE(set$renumber),
      ids = setNames(if (isTRUE(set$renumber)) paste0("WH", seq_along(whs)) else ids, ids),
      segs = seg_ids, ic = ic, ax = ax, fc = fc)
  }
  wh_grown_from_keys <- function(key) {
    out <- character(0)
    repeat {
      nxt <- names(Filter(function(v) identical(v$verdict %||% "", "expanded") && (v$from %||% "") %in% c(key, out), rv$wh_verdicts))
      nxt <- setdiff(nxt, c(key, out))
      if (!length(nxt)) return(out)
      out <- c(out, nxt)
    }
  }
  LINK_SIGN <- c("increases" = 1, "positively affects" = 1, "decreases" = -1, "negatively affects" = -1)
  link_flip <- function(before, after) {
    for (i in seq_along(after)) {
      a <- if (i <= length(before)) before[[i]] else NULL
      b <- after[[i]]
      if (is.null(a) || is.null(b)) next
      same_vars <- identical(a$from_id, b$from_id) && identical(a$to_id, b$to_id)
      if (same_vars && identical(a$direction, b$direction)) next
      sa <- LINK_SIGN[tolower(a$direction %||% "")]; sb <- LINK_SIGN[tolower(b$direction %||% "")]
      if (same_vars && !is.na(sa) && !is.na(sb) && sa == sb) next
      old_key <- normalize_link_key(link_key(a))
      wh <- Find(function(w) identical(normalize_link_key(w$key %||% ""), old_key), rv$working_hypotheses)
      if (is.null(wh)) next
      n <- length(wh_assignments_for(wh_id = wh$id))
      if (n > 0) return(list(row = i, old = a, new = b, wh_id = wh$id, old_key = wh$key, n = n,
        kind = if (same_vars) "direction" else "variable"))
    }
    NULL
  }
  var_origin_toggle <- function(id) {
    o <- isolate(var_origin(id))
    tags$span(class="var-origin-toggle", `data-var-id`=id,
      title="Provisional: set before coding. Emergent: found while coding.",
      lapply(c("provisional", "emergent"), function(k)
        tags$button(type="button", class=paste("var-origin-btn", k, if (identical(o, k)) "on"),
          `data-origin`=k, if (k == "emergent") "Emergent" else "Provisional")))
  }
  add_factor_from_selective <- function(nm, notify = TRUE) {
    nm <- trimws(nm %||% "")
    if (!nchar(nm)) return(FALSE)
    existing <- trimws(rv$fac_vals)
    if (any(tolower(existing[nchar(existing) > 0]) == tolower(nm))) return(FALSE)
    if (nchar(trimws(rv$fac_vals[rv$n_fac] %||% ""))) {
      ensure_var_slots("fac", rv$n_fac + 1L)
      rv$n_fac <- rv$n_fac + 1L
    }
    slot <- which(!nchar(trimws(rv$fac_vals)))[1]
    if (is.na(slot)) return(FALSE)
    rv$fac_vals[slot] <- nm
    rv$var_origin[[rv$fac_ids[slot]]] <- "emergent"
    rv$fac_names <- unique(c(rv$fac_names, nm))
    rv$fac_reload <- isolate(rv$fac_reload) + 1L
    rv$variable_inputs_pending <- TRUE
    if (notify) showNotification(paste0(Lv("fc"), " code added as a factor variable. Add a relationship and direction in Conceptual model to create its working hypothesis."), type="message", duration=5)
    TRUE
  }
  selective_code_name <- function(nm) {
    nm <- trimws(nm %||% "")
    known <- c(trimws(rv$fac_vals), names(rv$fc))
    hit <- known[nchar(known) > 0 & tolower(known) == tolower(nm)]
    if (length(hit)) hit[1] else nm
  }
  ensure_selective_code <- function(nm, notify = TRUE) {
    typed <- trimws(nm %||% "")
    nm <- selective_code_name(typed)
    if (!nchar(nm)) return(FALSE)
    if (notify && !identical(nm, typed)) showNotification(paste0("\u201C", nm,
      "\u201D is already a ", lv("fc"), " code, so Qualia used it."), type="message", duration=6)
    created <- FALSE
    if (is.null(rv$fc[[nm]])) {
      rv$fc[[nm]] <- list(axials=character(0))
      created <- TRUE
    }
    add_factor_from_selective(nm, notify = notify)
    created
  }
  seg_ids_for_ic <- function(ic) {
    code_index()$seg_ids_by_ic[[ic]] %||% character(0)
  }
  seg_ids_for_axial <- function(ax) {
    code_index()$seg_ids_by_ax[[ax]] %||% character(0)
  }
  clear_wh_for_seg_ids <- function(seg_ids) {
    seg_ids <- unique(seg_ids[nchar(seg_ids) > 0])
    if (!length(seg_ids)) return()
    rv$wh_assignments <- Filter(function(x) !(x$seg_id %||% "" %in% seg_ids), rv$wh_assignments)
  }
  seg_has_full_wh_chain <- function(seg_id, idx = code_index()) {
    seg <- idx$seg_by_id[[seg_id %||% ""]]
    if (is.null(seg)) return(FALSE)
    ic <- seg$initial_code %||% ""
    if (!nchar(ic)) return(FALSE)
    ax <- idx$ic_to_ax[[ic]] %||% ""
    if (!nchar(ax)) return(FALSE)
    fc <- idx$ax_to_fc[[ax]] %||% ""
    nchar(fc) > 0
  }

  make_save_data <- function(sync_inputs = TRUE) {
    if (isTRUE(sync_inputs) && !isTRUE(isolate(rv$restoring))) {
      sync_variable_state()
      isolate(sync_selective_codes(rv$fac_vals[seq_len(rv$n_fac)]))
    }
    n <- isolate(rv$n_fac)
    saved_facs <- isolate(rv$fac_vals[seq_len(n)])
    list(
      unlocked=isolate(rv$unlocked), n_fac=n, n_outc=isolate(rv$n_outc), n_links=isolate(rv$n_links),
      project_name=isolate(rv$project_name),
      session_name="",
      auto_save_interval=isolate(input$auto_save_interval %||% "0"),
      analysis_approach=if (isTRUE(sync_inputs)) {
        isolate(input$analysis_approach %||% rv$analysis_approach %||% "")
      } else {
        isolate(rv$analysis_approach %||% "")
      },
      outc=if (isTRUE(sync_inputs)) {
        outc_box_name(1L)
      } else {
        isolate(rv$outc %||% "")
      },
      outcomes=isolate(rv$outc_vals[seq_len(rv$n_outc)]),
      outcome_ids=isolate(rv$outc_ids),
      factor_ids=isolate(rv$fac_ids),
      facs  = saved_facs,
      fac_names=isolate(rv$fac_names),
      relationship_links=isolate(rv$var_links),
      var_links=isolate(rv$var_links),
      working_hypotheses=isolate(rv$working_hypotheses),
      wh_justifications=isolate(rv$wh_justifications),
      var_origin=isolate(rv$var_origin),
      wh_verdicts=isolate(rv$wh_verdicts),
      wh_adds_field=TRUE,
      wh_expanded_verdict=TRUE,
      wh_refined_in_why=TRUE,
      wh_adds_in_why=TRUE,
      intv_attrs=isolate(rv$intv_attrs),
      attr_defs=isolate(rv$attr_defs),
      negative_cases=isolate(rv$negative_cases),
      memos=isolate(rv$memos),
      level_labels=isolate(rv$level_labels),
      model_record=isolate(rv$model_record),
      diagram_rows=isolate(rv$diagram_rows),
      coding_levels=isolate(rv$coding_levels), axial_archive=isolate(rv$axial_archive),
      wh_assignments=isolate(rv$wh_assignments),
      hidden_wh_keys=isolate(rv$hidden_wh_keys),
      wh_order_keys=isolate(rv$wh_order_keys),
      wh_diagram_edge_dirs=isolate(rv$wh_diagram_edge_dirs),
      wh_diagram_hidden_edges=isolate(rv$wh_diagram_hidden_edges),
      wh_diagram_sets=isolate(rv$wh_diagram_sets),
      agreement_record=isolate(if (is.null(rv$agreement_record)) NULL else c(rv$agreement_record, list(resolutions = rv$agree_res))),
      agree_target=isolate(rv$agree_target),
      intv=isolate(rv$intv), intv_folder=isolate(rv$intv_folder), segs=isolate(rv$segs),
      ic=isolate(rv$ic),     ac=isolate(rv$ac),
      fc=isolate(rv$fc),     ann=isolate(rv$ann), log=isolate(rv$log),
      next_seg_id=isolate(rv$next_seg_id), next_ann_id=isolate(rv$next_ann_id),
      save_time=Sys.time()
    )
  }

  reset_project_state_for_restore <- function() {
    rv$outc_vals <- rep("", VAR_SLOTS)
    rv$fac_vals <- rep("", VAR_SLOTS)
    rv$link_from_vals <- rep("", LINK_SLOTS)
    rv$link_dir_vals <- rep("", LINK_SLOTS)
    rv$link_to_vals <- rep("", LINK_SLOTS)
    rv$link_row_last <- list()
    rv$link_inputs_pending <- FALSE
    rv$n_links <- 0
    rv$outc_ids <- paste0("outc_", seq_len(VAR_SLOTS))
    rv$fac_ids <- paste0("fac_", seq_len(VAR_SLOTS))
    rv$fc_by_fac <- list()
    rv$var_links <- list()
    rv$working_hypotheses <- list()
    rv$wh_justifications <- list()
    rv$var_origin <- list()
    rv$wh_verdicts <- list()
    rv$intv_attrs <- list()
    rv$attr_defs <- list()
    rv$negative_cases <- list()
    rv$memos <- list()
    rv$level_labels <- "open_selective"
    rv$pending_labels <- NULL
    rv$levels_ui <- ""
    rv$setup_nav <- FALSE
    rv$memo_view <- ""
    rv$memo_show_empty <- FALSE
    rv$memo_rev <- isolate(rv$memo_rev) + 1L
    rv$model_record <- NULL
    rv$diagram_rows <- list()
    rv$wh_assignments <- list()
    rv$hidden_wh_keys <- character(0)
    rv$wh_order_keys <- character(0)
    rv$wh_diagram_keys <- character(0)
    rv$wh_diagram_sets <- list()
    rv$agreement_record <- NULL
    rv$agree_res <- list()
    rv$agree_target <- 0.7
    rv$wh_order_rev <- 0L
    rv$wh_diagram_edge_dirs <- list()
    rv$wh_diagram_hidden_edges <- list()
    rv$intv <- list()
    rv$intv_folder <- list()
    rv$segs <- list()
    rv$ic <- list()
    rv$ac <- list()
    rv$fc <- list()
    rv$ann <- list()
    rv$log <- list()
    rv$history <- list()
    rv$redo_stack <- list()
    rv$next_seg_id <- 1L
    rv$next_ann_id <- 1L
    rv$active_intv <- ""
    rv$variable_inputs_pending <- FALSE
  }

  reset_project_state_for_new_project <- function(project_name, save_dir) {
    reset_project_state_for_restore()
    rv$unlocked <- 7
    rv$setup_locked <- TRUE
    rv$n_fac <- 3
    rv$n_outc <- 1
    rv$n_links <- 0
    rv$fac_names <- character(0)
    rv$outc <- ""
    rv$analysis_approach <- ""
    rv$coding_levels <- 3L
    rv$axial_archive <- NULL
    rv$pending_levels <- NULL
    rv$project_name <- project_name
    rv$save_dir <- save_dir
    rv$dirty <- FALSE
    rv$fac_reload <- isolate(rv$fac_reload) + 1L
    rv$outc_reload <- isolate(rv$outc_reload) + 1L
    rv$link_reload <- isolate(rv$link_reload) + 1L
    rv$variable_inputs_pending <- FALSE
    push_state(session, rv)
  }

  update_variable_inputs_from_state <- function() {
    for (i in seq_len(isolate(rv$n_outc))) {
      id <- if (i == 1) "outc" else paste0("outc", i)
      updateTextInput(session, id, value=isolate(rv$outc_vals[i] %||% ""))
    }
    for (i in seq_len(isolate(rv$n_fac))) {
      updateTextInput(session, paste0("f", i), value=isolate(rv$fac_vals[i] %||% ""))
    }
  }
  variable_inputs_match_state <- function() {
    out_ok <- all(vapply(seq_len(isolate(rv$n_outc)), function(i) {
      id <- if (i == 1) "outc" else paste0("outc", i)
      identical(trimws(input[[id]] %||% ""), trimws(isolate(rv$outc_vals[i] %||% "")))
    }, logical(1)))
    fac_ok <- all(vapply(seq_len(isolate(rv$n_fac)), function(i) {
      identical(trimws(input[[paste0("f", i)]] %||% ""),
                trimws(isolate(rv$fac_vals[i] %||% "")))
    }, logical(1)))
    out_ok && fac_ok
  }
  link_inputs_match_state <- function() {
    ids <- vapply(current_variable_records(), function(x) x$id %||% "", character(1))
    shown <- function(v) if ((v %||% "") %in% ids) v else ""
    all(vapply(seq_len(isolate(rv$n_links)), function(i) {
      identical(trimws(input[[paste0("link_from_", i)]] %||% ""), shown(isolate(rv$link_from_vals[i]))) &&
        identical(trimws(input[[paste0("link_dir_", i)]] %||% ""), isolate(rv$link_dir_vals[i]) %||% "") &&
        identical(trimws(input[[paste0("link_to_", i)]] %||% ""), shown(isolate(rv$link_to_vals[i])))
    }, logical(1)))
  }
  restore_inputs_ready <- function() {
    if (!isTRUE(rv$variable_inputs_pending)) return(TRUE)
    if (!variable_inputs_match_state()) return(FALSE)
    rv$variable_inputs_pending <- FALSE
    TRUE
  }

  do_restore <- function(d, from_sample = FALSE) {
    rv$restoring    <- TRUE
    rv$is_sample    <- from_sample
    rv$sample_simple <- FALSE
    rv$agreement    <- NULL
    reset_project_state_for_restore()
    rv$unlocked     <- 7
    rv$setup_locked <- FALSE
    rv$n_fac        <- d$n_fac     %||% 3
    rv$n_outc       <- d$n_outc    %||% max(1L, length(d$outcomes %||% d$outc %||% ""))
    nf <- max(VAR_SLOTS, rv$n_fac, length(d$facs %||% character(0)))
    no <- max(VAR_SLOTS, rv$n_outc, length(d$outcomes %||% d$outc %||% character(0)))
    rv$fac_vals     <- pad_slots(d$facs  %||% character(0), nf)
    rv$fac_names    <- d$fac_names %||% rv$fac_vals[nchar(trimws(rv$fac_vals)) > 0]
    rv$outc_vals    <- pad_slots(d$outcomes %||% d$outc %||% character(0), no)
    rv$outc_ids     <- fill_slot_ids(d$outcome_ids %||% d$outc_ids %||% paste0("outc_", seq_len(VAR_SLOTS)), no, "outc")
    rv$fac_ids      <- fill_slot_ids(d$factor_ids %||% d$fac_ids %||% paste0("fac_", seq_len(VAR_SLOTS)), nf, "fac")
    rv$outc_vals    <- pad_slots(rv$outc_vals, length(rv$outc_ids))
    rv$fac_vals     <- pad_slots(rv$fac_vals, length(rv$fac_ids))
    filled_facs     <- which(nchar(trimws(rv$fac_vals)) > 0)
    rv$fc_by_fac    <- setNames(as.list(trimws(rv$fac_vals[filled_facs])), rv$fac_ids[filled_facs])
    restored_links  <- normalize_relationship_links(d)
    rv$n_links      <- length(restored_links)
    rv$outc         <- if (any(nchar(rv$outc_vals) > 0)) rv$outc_vals[nchar(rv$outc_vals) > 0][1] else ""
    rv$analysis_approach <- d$analysis_approach %||% ""
    rv$coding_levels <- if (identical(as.integer(d$coding_levels %||% 3L), 2L)) 2L else 3L
    rv$axial_archive <- d$axial_archive
    rv$pending_levels <- NULL
    rv$var_links <- restored_links
    rv$working_hypotheses <- lapply(d$working_hypotheses %||% list(), function(w) {
      if (nchar(w$from %||% "") && nchar(w$to %||% "")) w$text <- wh_sentence(w$from, w$direction %||% "", w$to)
      w
    })
    rv$wh_justifications <- d$wh_justifications %||% list()
    rv$var_origin <- d$var_origin %||% list()
    rv$wh_verdicts <- migrate_wh_relations(d$wh_verdicts %||% list())
    if (!isTRUE(d$wh_adds_field))
      rv$wh_verdicts <- migrate_wh_adds(rv$wh_verdicts, rv$working_hypotheses, rv$var_origin)
    if (!isTRUE(d$wh_expanded_verdict))
      rv$wh_verdicts <- migrate_wh_expanded(rv$wh_verdicts, rv$working_hypotheses, rv$var_origin)
    if (!isTRUE(d$wh_refined_in_why))
      rv$wh_verdicts <- migrate_wh_refined(rv$wh_verdicts)
    if (!isTRUE(d$wh_adds_in_why))
      rv$wh_verdicts <- migrate_wh_adds_in_why(rv$wh_verdicts)
    rv$diagram_rows <- d$diagram_rows %||% list()
    rv$negative_cases <- d$negative_cases %||% list()
    rv$memos <- memo_migrate(d$memos %||% list())
    rv$level_labels <- if (identical(d$level_labels %||% (if (identical(d$method, "charmaz")) "initial_focused"), "initial_focused"))
      "initial_focused" else "open_selective"
    rv$pending_labels <- NULL
    rv$setup_nav <- FALSE
    rv$levels_ui <- as.character(if (identical(as.integer(d$coding_levels %||% 3L), 2L)) 2L else 3L)
    rv$memo_view <- ""
    rv$memo_show_empty <- FALSE
    rv$memo_rev <- isolate(rv$memo_rev) + 1L
    rv$model_record <- if (length(d$model_record$links)) d$model_record else NULL
    rv$wh_assignments <- Filter(Negate(is.null), lapply(d$wh_assignments %||% list(), function(a) {
      st <- a$status %||% ""
      if (identical(st, "nuances")) {
        memo <- a$memo %||% ""
        if (!grepl("^\\s*Refines:", memo)) return(NULL)
        a$status <- "refines"
        a$memo <- sub("^\\s*Refines:\\s*", "", memo)
      } else if (identical(st, "unclear")) return(NULL)
      a
    }))
    rv$hidden_wh_keys <- d$hidden_wh_keys %||% character(0)
    rv$wh_order_keys <- d$wh_order_keys %||% vapply(rv$working_hypotheses, function(x) x$key %||% "", character(1))
    rv$wh_diagram_keys <- character(0)
    rv$wh_diagram_sets <- d$wh_diagram_sets %||% list()
    rec <- d$agreement_record
    if (is.list(rec) && is.list(rec$disagreements) && is.list(rec$levels)) {
      rv$agree_res <- rec$resolutions %||% list()
      rec$resolutions <- NULL
      rv$agreement_record <- rec
    }
    tgt <- suppressWarnings(as.numeric(d$agree_target %||% 0.7))
    rv$agree_target <- if (length(tgt) == 1 && is.finite(tgt)) tgt else 0.7
    updateSelectInput(session, "agree_target_in", selected = as.character(rv$agree_target))
    rv$wh_diagram_edge_dirs <- d$wh_diagram_edge_dirs %||% list()
    rv$wh_diagram_hidden_edges <- d$wh_diagram_hidden_edges %||% list()
    old_id <- grepl("^WH[0-9]+$", names(rv$wh_diagram_hidden_edges))
    if (any(old_id)) {
      saved_keys <- setNames(vapply(rv$working_hypotheses, function(x) x$key %||% "", character(1)),
                             vapply(rv$working_hypotheses, function(x) x$id %||% "", character(1)))
      hid <- rv$wh_diagram_hidden_edges
      new_names <- unname(saved_keys[names(hid)[old_id]])
      names(hid)[old_id] <- ifelse(is.na(new_names), "", new_names)
      rv$wh_diagram_hidden_edges <- hid[nchar(names(hid)) > 0]
    }
    rv$link_from_vals <- pad_links(vapply(restored_links, function(x) x$from_id %||% "", character(1)))
    rv$link_dir_vals <- pad_links(vapply(restored_links, function(x) x$direction %||% "", character(1)))
    rv$link_to_vals <- pad_links(vapply(restored_links, function(x) x$to_id %||% "", character(1)))
    rv$link_row_last <- restored_links
    rv$link_inputs_pending <- TRUE
    rv$project_name <- d$project_name %||% ""
    rv$save_dir     <- active_save_dir()
    if (!dir.exists(rv$save_dir)) dir.create(rv$save_dir, recursive = TRUE, showWarnings = FALSE)
    rv$fac_reload <- isolate(rv$fac_reload) + 1L
    rv$outc_reload <- isolate(rv$outc_reload) + 1L
    rv$link_reload <- isolate(rv$link_reload) + 1L
    rv$intv <- d$intv %||% list()
    rv$intv_folder <- sync_intv_folders(rv$intv, d$intv_folder %||% list())
    rv$intv_attrs <- (d$intv_attrs %||% list())[intersect(names(d$intv_attrs %||% list()), names(rv$intv))]
    rv$attr_defs <- complete_attr_defs(d$attr_defs %||% list(), rv$intv_attrs)
    rv$active_intv <- if (length(rv$intv)) names(rv$intv)[1] else ""
    rv$segs <- d$segs %||% list(); rv$ic <- d$ic %||% list()
    rv$ac   <- d$ac   %||% list(); rv$fc   <- d$fc   %||% list()
    rv$segs <- lapply(rv$segs, function(seg) {
      raw <- rv$intv[[seg$intv_id %||% ""]] %||% ""
      if (nchar(raw) && !is.null(seg$start) && !is.null(seg$end)) {
        st <- max(1L, min(as.integer(seg$start), nchar(raw)))
        en <- max(st, min(as.integer(seg$end), nchar(raw)))
        seg$start <- st
        seg$end <- en
        seg$snippet <- substr(raw, st, en)
      }
      seg
    })
    rv$segs <- dedupe_segment_ids(rv$segs)
    rv$ic <- sync_ic_segment_refs(rv$ic, rv$segs)
    rv$wh_assignments <- Filter(function(x) seg_has_full_wh_chain(x$seg_id %||% ""), rv$wh_assignments)
    rv$ann  <- d$ann  %||% list(); rv$log  <- lapply(d$log  %||% list(), function(e) {
      for (a in names(APPROACH_WORDS)) if (identical(e$action, paste0("Analysis approach set: ", a)))
        e$action <- paste0("Analysis approach set: ", APPROACH_WORDS[[a]])
      e
    })
    rv$next_seg_id <- max(as.integer(d$next_seg_id %||% 1L), next_segment_id(rv$segs), na.rm=TRUE)
    rv$next_ann_id <- d$next_ann_id %||% (length(rv$ann)  + 1L)
    rv$dirty <- FALSE
    rv$variable_inputs_pending <- TRUE
    showNotification("Session loaded \u2014 restoring inputs\u2026", type="message", duration=2)
    shinyjs::delay(500, {
      approach_sel <- d$analysis_approach %||% ""
      updateRadioButtons(session, "analysis_approach",
        selected=if (nchar(approach_sel)) approach_sel else character(0))
      updateRadioButtons(session, "coding_levels_in", selected = isolate(rv$levels_ui))
      updateRadioButtons(session, "level_labels_in", selected = isolate(rv$level_labels))
      update_variable_inputs_from_state()
      pn <- d$project_name %||% ""
      updateTextInput(session, "project_name_in", value=pn)
      shinyjs::hide("new_proj_form")
      shinyjs::toggle("auto_save_block", condition = !from_sample)
      if (nchar(trimws(pn))) {
        shinyjs::show("existing_proj_display")
        shinyjs::show("rtype_section")
        shinyjs::hide("approach_star")
        shinyjs::hide("levels_star")
      }
      interval <- d$auto_save_interval %||% "0"
      updateSelectInput(session, "auto_save_interval", selected=interval)
      shinyjs::delay(150, {
        if (rv$n_links > 0) {
          for (i in seq_len(rv$n_links)) {
            updateSelectInput(session, paste0("link_from_", i), selected=rv$link_from_vals[i] %||% "")
            updateSelectizeInput(session, paste0("link_dir_", i), selected=rv$link_dir_vals[i] %||% "")
            updateSelectInput(session, paste0("link_to_", i), selected=rv$link_to_vals[i] %||% "")
          }
        }
      })
      push_state(session, rv)
      updateTabsetPanel(session, "tabs", "t1")
      shinyjs::delay(300, { rv$restoring <- FALSE })
    })
  }



  output$existing_proj_info <- renderUI({
    pn <- rv$project_name
    div(style="font-size:17px;font-weight:700;color:#222;", pn)
  })

  do_save <- function(sync_inputs = TRUE) {
    d     <- make_save_data(sync_inputs = sync_inputs)
    sdir <- active_save_dir()
    if (!dir.exists(sdir)) dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
    fpath <- unique_qualia_rds_path(sdir, isolate(rv$project_name), autosaved=FALSE)
    fname <- basename(fpath)
    tryCatch({
      saveRDS(d, fpath)
      autos <- project_autosave_files(sdir, isolate(rv$project_name))
      if (length(autos)) tryCatch(unlink(autos), error = function(e)
        message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " do_save: cannot delete auto-saves: ", conditionMessage(e)))
      rv$dirty <- FALSE
      rv$history_refresh <- isolate(rv$history_refresh) + 1L
      showNotification(paste0("Saved: ", fname), type="message", duration=3)
    }, error=function(e) showNotification(paste("Save failed:", e$message), type="error"))
  }

  observeEvent(input$save_rds, { if (!isTRUE(rv$is_sample)) do_save() })

  observe({
    sample <- isTRUE(rv$is_sample)
    shinyjs::toggleState("save_rds", condition = !sample)
  })

  pending_replace <- NULL
  confirm_before_replacing <- function(what, load) {
    pn <- trimws(rv$project_name %||% "")
    if (!isTRUE(rv$dirty) || isTRUE(rv$setup_locked) || !nchar(pn) || isTRUE(rv$is_sample)) { load(); return(invisible()) }
    pending_replace <<- load
    showModal(modalDialog(title = "Save your changes first?",
      p(paste0("“", pn, "” has changes you have not saved. ", what, " replaces it on screen.")),
      footer = tagList(modalButton("Cancel"),
        actionButton("replace_discard", "Don't save", class = "btn-danger"),
        actionButton("replace_save_first", "Save first", class = "btn-primary")),
      easyClose = TRUE))
    invisible()
  }
  run_pending_replace <- function() {
    load <- pending_replace
    pending_replace <<- NULL
    removeModal()
    if (is.function(load)) load()
  }
  observeEvent(input$replace_discard, { run_pending_replace() }, ignoreInit = TRUE)

  pending_autosave_offer <- NULL
  save_time_of <- function(d, fp) {
    t <- tryCatch(as.POSIXct(d$save_time), error = function(e) NULL)
    if (length(t) == 1 && !is.na(t)) t else file.mtime(fp)
  }
  open_save_file <- function(fp, d, what) {
    confirm_before_replacing(what, function() {
      do_restore(d)
      if (is_autosave_filename(basename(fp)))
        showNotification("Restored from auto-save.", type="warning", duration=4)
    })
  }
  open_or_offer_autosave <- function(fp, d, what) {
    pending_autosave_offer <<- NULL
    pn <- trimws(d$project_name %||% "")
    if (is_autosave_filename(basename(fp)) || !nchar(pn)) return(open_save_file(fp, d, what))
    autos <- setdiff(project_autosave_files(save_search_dirs(), pn), fp)
    a <- NULL; ad <- NULL; at <- NULL
    for (f in autos) {
      x <- tryCatch(readRDS(f), error = function(e) {
        message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " open_or_offer_autosave: cannot read ", f, ": ", conditionMessage(e))
        NULL
      })
      if (is.null(x) || !identical(trimws(x$project_name %||% ""), pn)) next
      xt <- save_time_of(x, f)
      if (is.null(at) || xt > at) { a <- f; ad <- x; at <- xt }
    }
    st <- save_time_of(d, fp)
    if (is.null(a) || !(at > st)) return(open_save_file(fp, d, what))
    pending_autosave_offer <<- list(save = list(fp = fp, d = d), auto = list(fp = a, d = ad), what = what)
    lbl <- trimws(d$session_name %||% "")
    showModal(modalDialog(title = "Newer work was auto-saved",
      p(paste0("\u201C", pn, "\u201D has work auto-saved on ", log_time_text(at), ", after ",
        if (nchar(lbl)) paste0("the save \u201C", lbl, "\u201D (", log_time_text(st), ")") else paste0("this save (", log_time_text(st), ")"), ".")),
      p("If you open this save, the auto-saved work is replaced at your next save or auto-save."),
      footer = tagList(modalButton("Cancel"),
        actionButton("open_this_save", "Open this save"),
        actionButton("open_autosave_work", "Open the auto-saved work", class = "btn-primary")),
      easyClose = TRUE))
    invisible()
  }
  observeEvent(input$open_autosave_work, {
    o <- pending_autosave_offer; pending_autosave_offer <<- NULL; removeModal()
    if (!is.null(o)) open_save_file(o$auto$fp, o$auto$d, o$what)
  }, ignoreInit = TRUE)
  observeEvent(input$open_this_save, {
    o <- pending_autosave_offer; pending_autosave_offer <<- NULL; removeModal()
    if (!is.null(o)) open_save_file(o$save$fp, o$save$d, o$what)
  }, ignoreInit = TRUE)
  observeEvent(input$replace_save_first, {
    do_save()
    if (isTRUE(rv$dirty)) return()
    run_pending_replace()
  }, ignoreInit = TRUE)

  do_auto_save <- function() {
    if (isTRUE(isolate(rv$is_sample))) return()
    pn <- trimws(isolate(rv$project_name))
    if (!nchar(pn)) return()
    sdir  <- active_save_dir()
    if (!dir.exists(sdir)) dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
    fpath <- unique_qualia_rds_path(sdir, pn, autosaved=TRUE)
    d <- make_save_data()
    tryCatch({
      saveRDS(d, fpath)
      old <- setdiff(normalizePath(project_autosave_files(sdir, pn), mustWork = FALSE), normalizePath(fpath, mustWork = FALSE))
      if (length(old)) unlink(old)
      rv$dirty <- FALSE
      rv$history_refresh <- isolate(rv$history_refresh) + 1L
      showNotification("Auto-saved.", type="message", duration=2)
    }, error=function(e) showNotification(paste("Auto-save failed:", e$message), type="error"))
  }

  observe({
    interval_min <- suppressWarnings(as.integer(input$auto_save_interval %||% "0"))
    req(!is.na(interval_min) && interval_min > 0)
    invalidateLater(interval_min * 60 * 1000)
    isolate({
      if (!isTRUE(rv$setup_locked) && isTRUE(rv$dirty)) do_auto_save()
    })
  })

  save_on_session_end <- function() {
    tryCatch(withReactiveDomain(session, isolate({
      if (!isTRUE(rv$setup_locked) && isTRUE(rv$dirty)) do_auto_save()
    })), error = function(e)
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " save_on_session_end: ", conditionMessage(e)))
  }
  if (!inherits(session, "MockShinySession")) {
    cancel_stop_save <- onStop(save_on_session_end, session = NULL)
    session$onSessionEnded(function() {
      cancel_stop_save()
      save_on_session_end()
    })
  }

  keep_imported_copy <- function(path) {
    sdir <- active_save_dir()
    tryCatch({
      if (!dir.exists(sdir)) dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
      sums <- tools::md5sum(c(path, list.files(sdir, pattern = "\\.rds$", full.names = TRUE)))
      if (!(sums[[1]] %in% sums[-1]) &&
          !file.copy(path, unique_qualia_rds_path(sdir, isolate(rv$project_name), autosaved = FALSE)))
        stop("could not write to ", sdir)
      rv$history_refresh <- isolate(rv$history_refresh) + 1L
    }, error = function(e) {
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " keep_imported_copy: ", conditionMessage(e))
      showNotification(paste("The project is open, but it could not be added to Project records:", conditionMessage(e)),
        type = "warning", duration = 8)
    })
  }

  observeEvent(input$import_proj_local, {
    if (!requireNamespace("rstudioapi", quietly = TRUE) ||
        !tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE)) {
      showNotification("Browse is only available in the RStudio IDE.", type="warning")
      return()
    }
    path <- rstudioapi::selectFile(caption = "Import project", filter = "RDS files (*.rds)")
    if (!is.null(path) && nzchar(path) && file.exists(path)) {
      d <- tryCatch(readRDS(path), error=function(e) NULL)
      if (is.null(d)) { showNotification("Invalid session file.", type="error"); return() }
      required_fields <- c("n_fac", "project_name", "intv", "segs", "ic", "ac", "fc")
      if (!all(required_fields %in% names(d))) {
        showNotification("Incompatible session file (missing required fields).", type="error"); return()
      }
      confirm_before_replacing("Importing this file", function() {
        do_restore(d)
        keep_imported_copy(path)
        showNotification("Project imported.", type="message", duration=5)
      })
    }
  }, ignoreInit = TRUE)

  observeEvent(input$import_proj, {
    req(input$import_proj)
    d <- tryCatch(readRDS(input$import_proj$datapath), error=function(e) NULL)
    if (is.null(d)) { showNotification("Invalid session file.", type="error"); return() }
    required_fields <- c("n_fac", "project_name", "intv", "segs", "ic", "ac", "fc")
    if (!all(required_fields %in% names(d))) {
      showNotification("Incompatible session file (missing required fields).", type="error"); return()
    }
    path <- input$import_proj$datapath
    confirm_before_replacing("Importing this file", function() {
      do_restore(d)
      keep_imported_copy(path)
    })
  })

  read_sample_project <- function(simple = FALSE) {
    f <- file.path(getwd(), "sample", if (simple) "grandparenthood-simple.rds" else "grandparenthood.rds")
    d <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) {
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " read_sample_project: ", conditionMessage(e))
      NULL
    }) else NULL
    if (is.null(d)) return(NULL)
    d$project_name <- if (simple) "grandparenthood-simple" else "grandparenthood"
    d$session_name <- ""
    d
  }

  open_sample_here <- function(simple = FALSE) {
    d <- read_sample_project(simple)
    if (is.null(d)) {
      showNotification(
        paste0("Could not open the sample project: ",
          if (simple) "grandparenthood-simple.rds" else "grandparenthood.rds",
          " is missing or unreadable in the sample folder."),
        type = "error", duration = 8)
      return(invisible(FALSE))
    }
    do_restore(d, from_sample = TRUE)
    rv$sample_simple <- simple
    invisible(TRUE)
  }

  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search %||% "")
    if (identical(q$sample, "1")) open_sample_here()
    if (identical(q$sample, "simple")) open_sample_here(simple = TRUE)
  }, once = TRUE)

  count_word <- function(n, one, many = paste0(one, "s")) paste0(n, " ", if (n == 1) one else many)
  levels_stay_text <- function(first) {
    n <- length(rv$wh_assignments)
    paste0(first, if (n) paste0(" and ", count_word(n, "WH link")) else "", " stay as they are.")
  }
  levels_buttons <- function(label) tagList(
    actionButton("levels_cancel", "Cancel"),
    actionButton("levels_confirm", label, class = "btn-primary"))
  two_levels_modal <- function(title = "Use two levels?") {
    n_memo <- sum(vapply(rv$ac, function(a) nchar(trimws(a$memo %||% "")) > 0, logical(1)))
    n_pin <- sum(vapply(rv$ac, function(a) length(code_examples(a)), integer(1)))
    m <- mirror_axial_codes(rv$ic, rv$ac, rv$fc)
    n_out <- length(setdiff(names(rv$ic), unlist(lapply(m$fc, function(f) f$axials))))
    kept <- c(if (n_memo) count_word(n_memo, "memo"), if (n_pin) count_word(n_pin, "pinned example"))
    w <- level_label_words(rv$pending_labels %||% "open_selective")
    modalDialog(title = title,
      p(paste0(w[1], " codes will sit directly under ", w[2], " codes, and axial codes leave the screens and exports.")),
      tags$ul(
        tags$li(paste0(count_word(length(rv$ac), "axial code"),
          if (length(kept)) paste0(", with ", paste(kept, collapse = " and "), ","),
          if (length(rv$ac) == 1) " is" else " are", " set aside in this project.")),
        tags$li(levels_stay_text(paste(w[1], "codes and excerpts"))),
        if (n_out) tags$li(paste0(count_word(n_out, paste(tolower(w[1]), "code")), " will have no ", w[2], " code yet, as ",
          if (n_out == 1) "it has" else "they have", " none now."))),
      p("If you switch back, you can bring these axial codes back."),
      footer = levels_buttons("Use two levels"), easyClose = FALSE)
  }
  three_levels_modal <- function(title = "Use three levels?") {
    arch <- rv$axial_archive
    if (is.null(arch))
      return(modalDialog(title = title,
        p(paste0("Each ", lv("ic"), " code gets an axial code of the same name. You can then merge them or drag them into groups.")),
        p(levels_stay_text(paste(Lv("ic"), "codes and excerpts"))),
        footer = levels_buttons("Use three levels"), easyClose = FALSE))
    res <- restore_axial_archive(rv$ic, rv$ac, rv$fc, arch)
    modalDialog(title = title,
      radioButtons("levels_restore", NULL, selected = "restore", width = "100%",
        choiceNames = list(
          tagList(tags$b(paste0("Bring back your ", count_word(res$n_axial, "earlier axial code"))),
            tags$div(style = "font-size:12px;color:#666;margin:3px 0 8px;",
              paste0("Set aside ", day_text(arch$time), ". ", count_word(res$n_back, paste(lv("ic"), "code")),
                if (res$n_back == 1) " returns" else " return", " to them.",
                if (res$n_own) paste0(" ", count_word(res$n_own, paste(lv("ic"), "code")),
                  " moved or added since will have an axial code of ", if (res$n_own == 1) "its" else "their", " own.")))),
          tagList(tags$b(paste("One axial code per", lv("ic"), "code")),
            tags$div(style = "font-size:12px;color:#666;margin:3px 0 8px;",
              paste0("Each ", lv("ic"), " code gets an axial code of the same name. Your earlier axial codes are not kept.")))),
        choiceValues = list("restore", "fresh")),
      p(levels_stay_text("Excerpts")),
      footer = levels_buttons("Use three levels"), easyClose = FALSE)
  }
  add_levels_log <- function(text) {
    rv$log[[length(rv$log)+1]] <- list(time = Sys.time(), action = text)
    rv$dirty <- TRUE
  }
  level_label_words <- function(l) if (identical(l, "initial_focused")) c("Initial", "focused") else c("Open", "selective")
  levels_radio_back <- function() updateRadioButtons(session, "coding_levels_in",
    selected = if (nchar(rv$levels_ui %||% "")) rv$levels_ui else character(0))
  finish_setup <- function() {
    if (!isTRUE(rv$setup_nav)) return()
    a <- rv$analysis_approach %||% ""
    if (!nchar(a) || !nchar(rv$levels_ui %||% "")) return()
    rv$setup_nav <- FALSE
    updateTabsetPanel(session, "tabs", if (identical(a, "inductive")) "t3" else "t2")
  }
  apply_labels <- function(l) {
    if (identical(l, rv$level_labels)) return()
    rv$level_labels <- l
    w <- level_label_words(l)
    add_levels_log(paste0("Named the two levels ", tolower(w[1]), " and ", w[2], " codes."))
    push_state(session, rv)
  }
  level_applied <- function(target) {
    if (identical(target, 2L) && !is.null(rv$pending_labels)) apply_labels(rv$pending_labels)
    rv$pending_labels <- NULL
    rv$levels_ui <- as.character(target)
    finish_setup()
  }
  go_levels <- function(target) {
    if (identical(target, rv$coding_levels)) return(level_applied(target))
    if (!length(rv$ic) && !length(rv$ac)) {
      rv$coding_levels <- target
      rv$axial_archive <- NULL
      add_levels_log(if (target == 2L) "Changed coding levels to two (open, selective)."
        else "Changed coding levels to three (open, axial, selective).")
      return(level_applied(target))
    }
    rv$pending_levels <- target
    showModal(if (target == 2L) two_levels_modal() else three_levels_modal())
  }
  chosen_labels <- function() {
    l <- input$level_labels_in %||% ""
    if (l %in% c("open_selective", "initial_focused")) l else if (isTRUE(rv$setup_nav)) "" else rv$level_labels %||% "open_selective"
  }
  observeEvent(input$coding_levels_in, {
    if (identical(input$coding_levels_in, rv$levels_ui)) return()
    target <- as.integer(input$coding_levels_in)
    if (identical(target, 2L)) {
      l <- chosen_labels()
      rv$pending_labels <- if (nzchar(l)) l
      if (!nzchar(l)) return()
    }
    go_levels(target)
  }, ignoreInit = TRUE)
  observeEvent(input$level_labels_in, {
    if (isTRUE(rv$restoring)) return()
    l <- input$level_labels_in %||% ""
    if (!l %in% c("open_selective", "initial_focused") || !identical(input$coding_levels_in, "2")) return()
    if (identical(rv$levels_ui, "2")) return(apply_labels(l))
    rv$pending_labels <- l
    if (is.null(rv$pending_levels)) go_levels(2L)
  }, ignoreInit = TRUE)
  observeEvent(input$levels_cancel, {
    rv$pending_levels <- NULL
    rv$pending_labels <- NULL
    removeModal()
    levels_radio_back()
  }, ignoreInit = TRUE)
  observeEvent(input$levels_confirm, {
    target <- rv$pending_levels
    if (is.null(target)) return()
    rv$pending_levels <- NULL
    removeModal()
    push_history()
    if (target == 2L) {
      n_ax <- length(rv$ac)
      m <- mirror_axial_codes(rv$ic, rv$ac, rv$fc)
      rv$axial_archive <- make_axial_archive(rv$ac, rv$fc)
      rv$ac <- m$ac; rv$fc <- m$fc
      rv$coding_levels <- 2L
      add_levels_log(paste0("Changed coding levels to two (open, selective). Set aside ",
        count_word(n_ax, "axial code"), "."))
    } else if (!is.null(rv$axial_archive) && identical(input$levels_restore, "restore")) {
      res <- restore_axial_archive(rv$ic, rv$ac, rv$fc, rv$axial_archive)
      rv$ac <- res$ac; rv$fc <- res$fc
      rv$axial_archive <- NULL
      rv$coding_levels <- 3L
      add_levels_log(paste0("Changed coding levels to three (open, axial, selective). Brought back ",
        count_word(res$n_axial, "axial code"), "; ", count_word(res$n_own, "open code"),
        " got an axial code of the same name."))
    } else {
      rv$axial_archive <- NULL
      rv$coding_levels <- 3L
      add_levels_log("Changed coding levels to three (open, axial, selective). Each open code has an axial code of the same name.")
    }
    level_applied(rv$coding_levels)
    push_state(session, rv)
  }, ignoreInit = TRUE)

  observeEvent(input$analysis_approach, {
    if (isTRUE(rv$restoring)) return()
    if (is.null(input$analysis_approach) || !nchar(input$analysis_approach %||% "")) return()
    rv$analysis_approach <- input$analysis_approach
    rv$setup_locked <- FALSE
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
      action=paste0("Analysis approach set: ", APPROACH_WORDS[[input$analysis_approach]] %||% input$analysis_approach))
    rv$dirty <- TRUE
    if (isTRUE(rv$setup_nav)) finish_setup()
    else updateTabsetPanel(session, "tabs",
      if (identical(input$analysis_approach, "inductive")) "t3" else "t2")
  }, ignoreInit=TRUE)

  observe({
    if (isTRUE(rv$setup_locked)) {
      for (i in 2:7) runjs(sprintf(
        "$('.nav-tabs a[data-value=\"t%d\"]').parent().addClass('disabled').css('pointer-events','none');", i))
    } else {
      for (i in 2:7) runjs(sprintf(
        "$('.nav-tabs a[data-value=\"t%d\"]').parent().removeClass('disabled').css('pointer-events','');", i))
    }
  })

  observeEvent(input$new_proj_btn, {
    confirm_before_replacing("Starting a new project", function() {
      rv$is_sample <- FALSE
      rv$sample_simple <- FALSE
      rv$agreement <- NULL
      updateSelectInput(session, "agree_target_in", selected = "0.7")
      updateSelectInput(session, "auto_save_interval", selected = "5")
      shinyjs::show("auto_save_block")
      rv$setup_locked <- TRUE
      shinyjs::hide("existing_proj_display")
      shinyjs::hide("rtype_section")
      shinyjs::show("approach_star")
      shinyjs::show("levels_star")
      shinyjs::show("new_proj_form")
    })
  }, ignoreInit=TRUE)

  observeEvent(input$browse_save_dir, {
    if (!requireNamespace("rstudioapi", quietly = TRUE) ||
        !tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE)) {
      showNotification("Browse is only available in the RStudio IDE.", type="warning")
      return()
    }
    path <- rstudioapi::selectDirectory(caption = "Choose folder for Qualia saves")
    if (!is.null(path) && nzchar(path))
      updateTextInput(session, "save_dir_in", value = resolve_save_dir(path))
  }, ignoreInit = TRUE)

  observeEvent(input$save_new_proj, {
    pn <- trimws(input$project_name_in %||% "")
    if (!nchar(pn)) {
      showNotification("Please enter a project name.", type="warning")
      return()
    }
    save_dir <- DEFAULT_SAVE_ROOT
    if (POSIT_CLOUD) {
      save_dir <- DEFAULT_SAVE_ROOT
    } else {
      res <- ensure_save_dir(input$save_dir_in %||% "")
      if (!res$ok) {
        showNotification(res$msg, type="error")
        return()
      }
      save_dir <- res$dir
    }
    reset_project_state_for_new_project(pn, save_dir)
    do_save(sync_inputs = FALSE)
    shinyjs::show("rtype_section")
    updateRadioButtons(session, "analysis_approach", selected=character(0))
    updateRadioButtons(session, "coding_levels_in", selected=character(0))
    updateRadioButtons(session, "level_labels_in", selected=character(0))
    rv$setup_nav <- TRUE
    shinyjs::runjs("$('input[name=\"analysis_approach\"], input[name=\"coding_levels_in\"], input[name=\"level_labels_in\"]').prop('checked', false);")
  }, ignoreInit=TRUE)

  observeEvent(input$open_proj_btn, {
    updateTabsetPanel(session, "tabs", "t7")
    updateTabsetPanel(session, "t7_sub", "saves")
  }, ignoreInit=TRUE)

  observe({
    req(!isTRUE(rv$restoring))
    pn <- trimws(input$project_name_in %||% "")
    if (!identical(pn, isolate(rv$project_name))) {
      rv$project_name <- pn
      rv$dirty <- TRUE
    }
  })

  observeEvent(input$confirm_rename, {
    fp     <- isolate(rv$renaming_path)
    new_nm <- trimws(input$rename_modal_input %||% "")
    if (!is.null(fp) && nchar(fp)) {
      d <- tryCatch(readRDS(fp), error=function(e) NULL)
      if (!is.null(d)) {
        d$session_name <- new_nm
        d <- strip_machine_paths(d)
        ok <- tryCatch({ saveRDS(d, fp); TRUE }, error=function(e) {
          showNotification("Could not save the label.", type="error"); FALSE })
        if (ok) {
          when <- tryCatch(as.POSIXct(d$save_time), error = function(e) NULL) %||% file.mtime(fp)
          to <- labelled_rds_path(fp, d$project_name %||% "", when, new_nm)
          if (!identical(normalizePath(to, mustWork = FALSE), normalizePath(fp)) && !file.rename(fp, to)) {
            message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " confirm_rename: could not rename ", fp, " to ", to)
            showNotification("Label saved, but the file could not be renamed.", type="warning")
          } else showNotification(paste0("Label saved: ", basename(to)), type="message", duration=3)
        }
        rv$history_refresh <- isolate(rv$history_refresh) + 1L
      }
    }
    rv$renaming_path <- NULL
    removeModal()
  }, ignoreInit=TRUE)

  output$outcome_inputs <- renderUI({
    rv$outc_reload
    lapply(seq_len(rv$n_outc), function(i) {
      id <- if (i == 1) "outc" else paste0("outc", i)
      div(class="var-row", `data-var-id`=isolate(rv$outc_ids[i]) %||% "",
        div(style="display:flex;justify-content:space-between;align-items:center;margin-bottom:4px;",
          tags$label(paste0("Outcome variable ", i, ":"), class="control-label",
                     style="margin-bottom:0;font-weight:bold;"),
          div(style="display:flex;align-items:center;gap:6px;",
            var_origin_toggle(isolate(rv$outc_ids[i])),
            if (i > 1) actionButton(paste0("del_outc_", i), "\u2212",
              class="btn-xs btn-default",
              style="padding:1px 7px;font-size:13px;line-height:1.4;color:#6b6b6b;border-color:#ccc;",
              title="Delete this outcome variable") else NULL)
        ),
        tagAppendAttributes(textInput(id, label=NULL,
          value=isolate(rv$outc_vals[i]) %||% "",
          width="100%", placeholder=paste0("e.g. outcome ", i)), .cssSelector = "input", `aria-label` = paste("Outcome variable", i))
      )
    })
  })
  observeEvent(input$add_outc, {
    sync_variable_state()
    ensure_var_slots("outc", rv$n_outc + 1L)
    rv$n_outc <- rv$n_outc + 1L
    rv$outc_reload <- isolate(rv$outc_reload) + 1L
    rv$dirty <- TRUE
  }, ignoreInit=TRUE)
  slot_buttons_seen <- new.env()
  observe_slot_buttons <- function(prefix, n, handler, from = 1L) {
    for (i in seq_len(n)) {
      key <- paste0(prefix, i)
      if (i < from || exists(key, envir = slot_buttons_seen, inherits = FALSE)) next
      assign(key, TRUE, envir = slot_buttons_seen)
      local({ ii <- i; kk <- key; observeEvent(input[[kk]], handler(ii), ignoreInit = TRUE) })
    }
  }
  delete_outcome <- function(i) {
      n <- isolate(rv$n_outc)
      if (i > n) return()
      if (n <= 1) { showNotification("Need at least one outcome variable.", type="warning"); return() }
      vals <- sapply(seq_len(n), outc_box_name)
      deleted_id <- rv$outc_ids[i] %||% ""
      vals <- vals[-i]
      slots <- length(rv$outc_ids)
      ids <- rv$outc_ids[seq_len(n)]
      ids <- ids[-i]
      rv$outc_vals <- pad_slots(vals, slots)
      rv$outc_ids <- c(ids, fresh_slot_ids("outc", ids, slots - length(ids)))
      rv$var_links <- Filter(function(x) !((x$from_id %||% "") == deleted_id || (x$to_id %||% "") == deleted_id), rv$var_links)
      rv$n_outc <- n - 1L
      rv$outc_reload <- isolate(rv$outc_reload) + 1L
      rv$link_reload <- isolate(rv$link_reload) + 1L
      rv$link_inputs_pending <- TRUE
      rv$variable_inputs_pending <- TRUE
      reconcile_working_hypotheses()
      rv$dirty <- TRUE
  }
  observe(observe_slot_buttons("del_outc_", rv$n_outc, delete_outcome, from = 2L))

  output$factor_inputs <- renderUI({
    rv$fac_reload
    lapply(seq_len(rv$n_fac), function(i)
      div(class="var-row", `data-var-id`=isolate(rv$fac_ids[i]) %||% "",
        div(style="display:flex;justify-content:space-between;align-items:center;margin-bottom:4px;",
          tags$label(paste0("Factor variable ",i,":"), class="control-label",
                     style="margin-bottom:0;font-weight:bold;"),
          div(style="display:flex;align-items:center;gap:6px;",
            var_origin_toggle(isolate(rv$fac_ids[i])),
            actionButton(paste0("del_fac_",i), "\u2212",
                         class="btn-xs btn-default",
                         style="padding:1px 7px;font-size:13px;line-height:1.4;color:#6b6b6b;border-color:#ccc;",
                         title="Delete this factor variable"))
        ),
        tagAppendAttributes(textInput(paste0("f",i), label=NULL,
                  value=isolate(rv$fac_vals[i]) %||% "",
                  width="100%",
                  placeholder=paste0("e.g. factor ",i)), .cssSelector = "input", `aria-label` = paste("Factor variable", i))
      )
    )
  })
  observeEvent(input$add_fac, {
    sync_variable_state()
    ensure_var_slots("fac", rv$n_fac + 1L)
    rv$n_fac <- rv$n_fac + 1
    rv$dirty <- TRUE
  })

  factor_delete_impact <- function(i) {
    nm <- fac_box_name(i)
    id <- rv$fac_ids[i] %||% ""
    whs <- Filter(function(w) id %in% c(w$from_id %||% "", w$to_id %||% ""), rv$working_hypotheses)
    wh_keys <- vapply(whs, function(w) w$key %||% "", character(1))
    fc_after <- rv$fc
    if (nchar(nm)) fc_after[[nm]] <- NULL
    idx_after <- build_code_index(rv$segs, rv$ac, fc_after)
    list(name=nm, whs=whs,
      axials=if (nchar(nm)) rv$fc[[nm]]$axials %||% character(0) else character(0),
      own=Filter(function(a) (a$wh_key %||% "") %in% wh_keys, rv$wh_assignments),
      other=Filter(function(a) {
        sid <- a$seg_id %||% ""
        !(a$wh_key %||% "") %in% wh_keys && seg_has_full_wh_chain(sid) &&
          !seg_has_full_wh_chain(sid, idx_after)
      }, rv$wh_assignments))
  }
  factor_delete_modal <- function(imp) {
    n_ev <- function(k) paste0(k, if (k == 1) " excerpt" else " excerpts")
    items <- list(
      if (length(imp$axials))
        tags$li(paste0("its ", lv("fc"), " code. Its ", length(imp$axials),
          if (two_level()) { if (length(imp$axials) == 1) paste0(" ", lv("ic"), " code stays") else paste0(" ", lv("ic"), " codes stay") }
          else if (length(imp$axials) == 1) " axial code stays" else " axial codes stay",
          " but will no longer be in a ", lv("fc"), " code.")),
      lapply(imp$whs, function(w) {
        k <- sum(vapply(imp$own, function(a) identical(a$wh_key %||% "", w$key), logical(1)))
        tags$li(tags$b(paste0(w$id, ":")), paste0(" ", wh_full_text(w), " (", n_ev(k), " of evidence)"))
      }),
      if (length(imp$other)) {
        by_wh <- table(vapply(imp$other, function(a) a$wh_id %||% "", character(1)))
        tags$li(paste0(n_ev(length(imp$other)), " of evidence for other hypotheses (",
          paste0(names(by_wh), ": ", as.integer(by_wh), collapse=", "),
          "), because their ", if (two_level()) lv("ic") else "axial", " codes are only in this ", lv("fc"), " code."))
      })
    modalDialog(
      title = paste0("Delete factor variable \u201C", imp$name, "\u201D?"),
      p("This also removes:"),
      tags$ul(items),
      p("Coded text is kept. This cannot be undone."),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_del_fac", "Delete", class="btn-danger")),
      easyClose = TRUE
    )
  }
  delete_factor <- function(i) {
      n <- isolate(rv$n_fac)
      unchained <- vapply(factor_delete_impact(i)$other, function(a) a$seg_id %||% "", character(1))
      fv  <- sapply(seq_len(n), fac_box_name)
      deleted_id <- rv$fac_ids[i] %||% ""
      fv <- fv[-i]
      slots <- length(rv$fac_ids)
      ids <- rv$fac_ids[seq_len(n)]
      ids <- ids[-i]
      rv$fac_vals  <- pad_slots(fv, slots)
      rv$fac_ids   <- c(ids, fresh_slot_ids("fac", ids, slots - length(ids)))
      rv$fac_names <- fv[nchar(fv) > 0]
      rv$var_links <- Filter(function(x) !((x$from_id %||% "") == deleted_id || (x$to_id %||% "") == deleted_id), rv$var_links)
      rv$n_fac     <- n - 1L
      rv$fac_reload <- isolate(rv$fac_reload) + 1L
      rv$link_reload <- isolate(rv$link_reload) + 1L
      rv$link_inputs_pending <- TRUE
      rv$variable_inputs_pending <- TRUE
      reconcile_working_hypotheses()
      rv$wh_assignments <- Filter(function(a) !(a$seg_id %||% "") %in% unchained, rv$wh_assignments)
      rv$dirty     <- TRUE
  }
  ask_delete_factor <- function(i) {
      n <- isolate(rv$n_fac)
      if (i > n) return()
      if (n <= 1) { showNotification("Need at least one factor variable.", type="warning"); return() }
      imp <- factor_delete_impact(i)
      if (!length(imp$axials) && !length(imp$own) && !length(imp$other)) { delete_factor(i); return() }
      rv$pending_del_fac <- i
      showModal(factor_delete_modal(imp))
  }
  observe(observe_slot_buttons("del_fac_", rv$n_fac, ask_delete_factor))
  observeEvent(input$confirm_del_fac, {
    i <- rv$pending_del_fac
    rv$pending_del_fac <- 0L
    removeModal()
    if (i < 1L || i > rv$n_fac || rv$n_fac <= 1) return()
    delete_factor(i)
  }, ignoreInit=TRUE)

  observe({ req(!isTRUE(rv$restoring)); if (!is.null(input$outc)  && nchar(input$outc))  rv$outc  <- input$outc  })
  observe({ req(!isTRUE(rv$restoring)); if (!is.null(input$analysis_approach) && nchar(input$analysis_approach)) rv$analysis_approach <- input$analysis_approach })

  variable_choices <- function() {
    records <- current_variable_records()
    records <- c(Filter(function(x) !identical(x$role, "outcome"), records),
                 Filter(function(x) identical(x$role, "outcome"), records))
    choices <- vapply(records, function(x) x$id %||% "", character(1))
    names(choices) <- vapply(records, function(x) x$name %||% "", character(1))
    choices[nchar(choices) > 0]
  }
  link_key <- function(x) paste(x$from_id %||% x$from %||% "", x$direction %||% "", x$to_id %||% x$to %||% "", sep="\r")
  normalize_link_key <- function(key, records = current_variable_records()) {
    key <- key %||% ""
    if (length(key) == 0L || is.na(key)) return("")
    if (!nchar(key)) return("")
    if (grepl("||", key, fixed=TRUE)) {
      parts <- strsplit(key, "||", fixed=TRUE)[[1]]
      if (length(parts) == 3L) key <- paste(parts, collapse="\r")
    }
    parts <- strsplit(key, "\r", fixed=TRUE)[[1]]
    if (length(parts) == 3L) {
      ids <- vapply(records, function(x) x$id %||% "", character(1))
      id_by_name <- variable_id_by_name(records)
      from_id <- if (parts[1] %in% ids) parts[1] else named_lookup(id_by_name, tolower(trimws(parts[1])), parts[1])
      to_id <- if (parts[3] %in% ids) parts[3] else named_lookup(id_by_name, tolower(trimws(parts[3])), parts[3])
      return(paste(from_id, parts[2], to_id, sep="\r"))
    }
    key
  }
  normalize_link_keys <- function(keys) {
    if (is.null(keys) || !length(keys)) return(character(0))
    out <- vapply(keys, normalize_link_key, character(1), USE.NAMES=FALSE)
    unique(out[nchar(out) > 0])
  }

  output$link_inputs <- renderUI({
    rv$link_reload
    choices <- variable_choices()
    if (!length(choices)) return(NULL)
    header <- div(class="link-row link-row-head",
      div(class="link-col-label", "From variable"),
      div(class="link-col-label", "Relationship direction"),
      div(class="link-col-label", "To variable"),
      div(class="link-col-label", ""))
    rows <- lapply(seq_len(rv$n_links), function(i) {
      dir_val <- isolate(rv$link_dir_vals[i]) %||% ""
      div(class="link-row",
        tagAppendAttributes(selectInput(paste0("link_from_", i), NULL,
          choices=c("-- select --"="", choices),
          selected=isolate(rv$link_from_vals[i]) %||% "", selectize=FALSE), .cssSelector = "select", `aria-label` = paste0("Relationship ", i, ": from variable")),
        tagAppendAttributes(selectizeInput(paste0("link_dir_", i), NULL,
          choices=unique(c(setNames("", ""), LINK_DIRS, dir_val)),
          selected=dir_val,
          options=list(create=TRUE, placeholder="Select or type a relationship...")), .cssSelector = "select", `aria-label` = paste0("Relationship ", i, ": direction")),
        tagAppendAttributes(selectInput(paste0("link_to_", i), NULL,
          choices=c("-- select --"="", choices),
          selected=isolate(rv$link_to_vals[i]) %||% "", selectize=FALSE), .cssSelector = "select", `aria-label` = paste0("Relationship ", i, ": to variable")),
        actionButton(paste0("del_link_", i), "\u00D7",
          class="btn-xs btn-default link-delete",
          title="Delete this relationship row")
      )
    })
    tagList(header, rows)
  })
  observeEvent(input$add_link, {
    push_history()
    sync_variable_state()
    ensure_link_slots(rv$n_links + 1L)
    rv$n_links <- rv$n_links + 1L
    rv$link_reload <- isolate(rv$link_reload) + 1L
    rv$link_inputs_pending <- TRUE
    rv$dirty <- TRUE
  }, ignoreInit=TRUE)
  delete_link_row <- function(i) {
      if (i > isolate(rv$n_links)) return()
      push_history()
      links <- link_rows()[-i]
      last <- isolate(rv$link_row_last)
      if (i <= length(last)) last <- last[-i]
      res <- resolve_link_rows(links, last)
      rv$n_links <- length(links)
      rv$link_from_vals <- pad_links(vapply(links, function(x) x$from_id %||% "", character(1)))
      rv$link_dir_vals <- pad_links(vapply(links, function(x) x$direction %||% "", character(1)))
      rv$link_to_vals <- pad_links(vapply(links, function(x) x$to_id %||% "", character(1)))
      rv$var_links <- res$links
      rv$link_row_last <- res$last
      rv$link_inputs_pending <- TRUE
      rv$link_reload <- isolate(rv$link_reload) + 1L
      reconcile_working_hypotheses(res$key_map)
      rv$dirty <- TRUE
      push_state(session, rv)
  }
  observe(observe_slot_buttons("del_link_", rv$n_links, delete_link_row))

  show_flip_modal <- function(f) {
    old_txt <- wh_sentence(f$old$from, f$old$direction, f$old$to)
    new_txt <- wh_sentence(f$new$from, f$new$direction, f$new$to)
    has_verdict <- nchar(rv$wh_verdicts[[f$old_key]]$verdict %||% "") > 0
    is_dir <- !identical(f$kind, "variable")
    showModal(modalDialog(
      title = if (is_dir) paste0("Change the direction of ", f$wh_id, "?") else paste0("Change ", f$wh_id, "?"),
      p(tags$b(paste0(f$wh_id, ": ")), old_txt),
      p(paste0(f$n, if (f$n == 1) " excerpt is" else " excerpts are", " linked to ", f$wh_id,
        ". Their supports, contradicts, refines and expands were judged against this ", if (is_dir) "direction" else "WH",
        " and do not carry over to \u201C",
        sub("\\.$", "", new_txt), "\u201D.")),
      tags$ul(
        tags$li(tags$b(paste0("Keep ", f$wh_id, " and add a new WH"), .noWS = "after"), paste0(": ", f$wh_id,
          " stays with its evidence and becomes Contradicted. The new ", if (is_dir) "direction" else "relationship",
          " becomes a new WH expanded from it.")),
        tags$li(tags$b(paste0("Change ", f$wh_id), .noWS = "after"), paste0(": the ", if (is_dir) "direction" else "relationship",
          " changes and its excerpts are unlinked",
          if (has_verdict) ", and its verdict is cleared", ", so you can judge them again."))),
      footer = tagList(modalButton("Cancel"),
        actionButton("flip_change", paste0("Change ", f$wh_id), class = "btn-default"),
        actionButton("flip_keep", paste0("Keep ", f$wh_id, " and add a new WH"), class = "btn-primary")),
      easyClose = FALSE))
  }
  link_rows_from_rv <- function() lapply(seq_len(rv$n_links), function(i)
    list(from_id = rv$link_from_vals[i] %||% "", direction = rv$link_dir_vals[i] %||% "",
      to_id = rv$link_to_vals[i] %||% ""))
  apply_link_rows <- function(rows) {
    res <- resolve_link_rows(rows)
    rv$n_links <- length(rows)
    rv$link_from_vals <- pad_links(vapply(rows, function(x) x$from_id %||% "", character(1)))
    rv$link_dir_vals <- pad_links(vapply(rows, function(x) x$direction %||% "", character(1)))
    rv$link_to_vals <- pad_links(vapply(rows, function(x) x$to_id %||% "", character(1)))
    rv$var_links <- res$links
    rv$link_row_last <- res$last
    rv$link_inputs_pending <- TRUE
    rv$link_reload <- rv$link_reload + 1L
    reconcile_working_hypotheses(res$key_map)
  }
  observeEvent(input$flip_keep, {
    f <- rv$pending_flip
    if (is.null(f)) return()
    rv$pending_flip <- NULL
    removeModal()
    new_key <- link_key(f$new)
    if (new_key %in% vapply(rv$var_links, link_key, "")) {
      showNotification("That relationship is already in the model.", type = "warning")
      return()
    }
    push_history()
    rv$hidden_wh_keys <- setdiff(normalize_link_keys(rv$hidden_wh_keys), normalize_link_key(new_key))
    apply_link_rows(c(link_rows_from_rv(),
      list(list(from_id = f$new$from_id, direction = f$new$direction, to_id = f$new$to_id))))
    v <- rv$wh_verdicts[[new_key]] %||% list()
    v$from <- f$old_key
    v$verdict <- "expanded"
    rv$wh_verdicts[[new_key]] <- v
    nw <- Find(function(w) identical(w$key %||% "", new_key), rv$working_hypotheses)
    mark_wh_contradicted(f$old_key, nw$id %||% "the new WH")
    add_log(paste0("Kept ", f$wh_id, " and added ", nw$id %||% "a WH", " (",
      if (identical(f$kind, "variable")) sub("\\.$", "", wh_sentence(f$new$from, f$new$direction, f$new$to)) else f$new$direction,
      "), expanded from it."))
    rv$dirty <- TRUE
    push_state(session, rv)
  }, ignoreInit = TRUE)
  observeEvent(input$flip_change, {
    f <- rv$pending_flip
    if (is.null(f)) return()
    rv$pending_flip <- NULL
    removeModal()
    push_history()
    if (is.null(rv$model_record) && is_deductive() && length(provisional_links())) do_record_model()
    rows <- link_rows_from_rv()
    rows[[f$row]]$from_id <- f$new$from_id
    rows[[f$row]]$direction <- f$new$direction
    rows[[f$row]]$to_id <- f$new$to_id
    rv$wh_assignments <- Filter(function(a) !identical(a$wh_id %||% "", f$wh_id), rv$wh_assignments)
    apply_link_rows(rows)
    new_key <- link_key(f$new)
    was <- rv$wh_verdicts[[new_key]]$verdict %||% ""
    if (nchar(was)) rv$wh_verdicts[[new_key]]$verdict <- ""
    add_log(paste0(if (identical(f$kind, "variable"))
        paste0("Changed ", f$wh_id, " to \u201C", wh_sentence(f$new$from, f$new$direction, f$new$to), "\u201D")
      else paste0("Changed the direction of ", f$wh_id, " from ", f$old$direction, " to ", f$new$direction),
      " and unlinked its ", f$n, if (f$n == 1) " excerpt" else " excerpts",
      if (nchar(was)) paste0("; cleared its verdict (was ", WH_VERDICTS[[was]], ")"), "."))
    rv$dirty <- TRUE
    push_state(session, rv)
  }, ignoreInit = TRUE)

  wh_sentence <- function(from, direction, to) {
    from <- trimws(from %||% ""); to <- trimws(to %||% "")
    from <- paste0(toupper(substr(from, 1, 1)), substring(from, 2))
    if (!grepl("^[A-Z]{2,}\\b", to)) to <- paste0(tolower(substr(to, 1, 1)), substring(to, 2))
    paste0(from, " ", direction, " ", to, ".")
  }

  make_working_hypotheses <- function(links) {
    out <- lapply(links, function(x) {
      txt <- wh_sentence(x$from, x$direction, x$to)
      list(from_id=x$from_id %||% "", from=x$from, direction=x$direction,
           to_id=x$to_id %||% "", to=x$to, text=txt, key=link_key(x))
    })
    hidden_keys <- normalize_link_keys(rv$hidden_wh_keys)
    out <- Filter(function(x) !x$key %in% hidden_keys, out)
    if (!length(out)) return(list())
    keys <- vapply(out, `[[`, character(1), "key")
    order_keys <- normalize_link_keys(rv$wh_order_keys)
    ordered_keys <- unique(c(order_keys[order_keys %in% keys], keys[!keys %in% order_keys]))
    out <- out[match(ordered_keys, keys)]
    lapply(seq_along(out), function(i) {
      x <- out[[i]]
      x$id <- paste0("WH", i)
      x
    })
  }
  sync_wh_justifications <- function() {
    tryCatch({
      if (!length(rv$working_hypotheses)) return()
      keys <- vapply(rv$working_hypotheses, `[[`, character(1), "key")
      changed <- FALSE
      for (k in keys) {
        safe_key <- gsub("[^A-Za-z0-9]", "_", k)
        new_val <- isolate(input[[paste0("wh_just_", safe_key)]])
        if (!is.null(new_val)) {
          old_val <- rv$wh_justifications[[k]] %||% ""
          if (!identical(old_val, new_val)) {
            rv$wh_justifications[[k]] <- new_val
            changed <- TRUE
          }
        }
      }
      if (changed) rv$dirty <- TRUE
    }, error = function(e) {
      warning("Error in sync_wh_justifications: ", e$message)
    })
  }
  link_model <- function() {
    last <- rv$link_row_last
    rows <- lapply(seq_len(rv$n_links), function(i) {
      x <- if (i <= length(last)) last[[i]] else NULL
      if (is.null(x)) x <- list(from_id=rv$link_from_vals[i], direction=rv$link_dir_vals[i], to_id=rv$link_to_vals[i])
      list(from_id=x$from_id %||% "", direction=x$direction %||% "", to_id=x$to_id %||% "")
    })
    list(rows=rows, order=normalize_link_keys(rv$wh_order_keys), hidden=rv$hidden_wh_keys)
  }
  restore_link_model <- function(m) {
    if (is.null(m) || identical(m, link_model())) return()
    cur <- link_model()$rows
    ids <- vapply(current_variable_records(), function(x) x$id %||% "", character(1))
    rows <- Filter(function(x) all(c(x$from_id, x$to_id) %in% c("", ids)), m$rows)
    row_key <- function(x) if (nchar(x$from_id) && nchar(x$direction) && nchar(x$to_id)) link_key(x) else ""
    key_map <- character(0)
    if (length(rows) == length(cur)) for (i in seq_along(rows)) {
      a <- row_key(cur[[i]]); b <- row_key(rows[[i]])
      if (nchar(a) && nchar(b) && a != b) key_map[a] <- b
    }
    rv$n_links <- length(rows)
    rv$link_from_vals <- pad_links(vapply(rows, `[[`, character(1), "from_id"))
    rv$link_dir_vals <- pad_links(vapply(rows, `[[`, character(1), "direction"))
    rv$link_to_vals <- pad_links(vapply(rows, `[[`, character(1), "to_id"))
    res <- resolve_link_rows(rows, rows)
    rv$var_links <- res$links
    rv$link_row_last <- res$last
    rv$hidden_wh_keys <- m$hidden
    rv$wh_order_keys <- m$order
    rv$link_inputs_pending <- TRUE
    rv$link_reload <- isolate(rv$link_reload) + 1L
    reconcile_working_hypotheses(key_map)
    rv$wh_order_rev <- isolate(rv$wh_order_rev %||% 0L) + 1L
  }
  reconcile_working_hypotheses <- function(key_map = character(0)) {
    sync_wh_justifications()
    records <- current_variable_records()
    follow <- function(k) if (nchar(k) && k %in% names(key_map)) unname(key_map[[k]]) else k
    old_key_by_id <- if (length(rv$working_hypotheses)) {
      setNames(vapply(rv$working_hypotheses, function(x) follow(normalize_link_key(x$key %||% "", records)), character(1)),
               vapply(rv$working_hypotheses, `[[`, character(1), "id"))
    } else character(0)
    selected_key <- unname(old_key_by_id[rv$selected_wh %||% ""] %||% "")
    if (length(key_map)) {
      rv$wh_order_keys <- vapply(normalize_link_keys(rv$wh_order_keys), follow, character(1), USE.NAMES=FALSE)
      just <- rv$wh_justifications
      if (length(just)) {
        hit <- names(just) %in% names(key_map)
        names(just)[hit] <- unname(key_map[names(just)[hit]])
        rv$wh_justifications <- just
      }
      verd <- rv$wh_verdicts
      if (length(verd)) {
        hit <- names(verd) %in% names(key_map)
        names(verd)[hit] <- unname(key_map[names(verd)[hit]])
        verd <- lapply(verd, function(v) {
          if (nchar(v$from %||% "") && v$from %in% names(key_map)) v$from <- unname(key_map[[v$from]])
          if (nchar(v$rival %||% "") && v$rival %in% names(key_map)) v$rival <- unname(key_map[[v$rival]])
          v
        })
        rv$wh_verdicts <- verd
      }
      if (length(rv$memos)) {
        rv$memos <- lapply(rv$memos, function(m) {
          m$wh_keys <- vapply(m$wh_keys, follow, character(1), USE.NAMES = FALSE)
          m
        })
      }
      neg <- rv$negative_cases
      rv$wh_diagram_keys <- vapply(rv$wh_diagram_keys, follow, character(1), USE.NAMES = FALSE)
      if (length(rv$wh_diagram_sets)) rv$wh_diagram_sets <- lapply(rv$wh_diagram_sets, function(x) {
        x$keys <- vapply(x$keys, follow, character(1), USE.NAMES = FALSE)
        x
      })
      if (length(neg)) {
        hit <- names(neg) %in% names(key_map)
        names(neg)[hit] <- unname(key_map[names(neg)[hit]])
        rv$negative_cases <- neg
      }
      hid <- rv$wh_diagram_hidden_edges
      if (length(hid)) {
        hit <- names(hid) %in% names(key_map)
        names(hid)[hit] <- unname(key_map[names(hid)[hit]])
        rv$wh_diagram_hidden_edges <- hid
      }
      rec <- rv$model_record
      if (!is.null(rec) && length(rec$whs)) {
        rec$whs <- lapply(rec$whs, function(r) { r$now_key <- follow(r$now_key %||% r$key %||% ""); r })
        rv$model_record <- rec
      }
    }
    rv$working_hypotheses <- make_working_hypotheses(rv$var_links)
    keys <- vapply(rv$working_hypotheses, `[[`, character(1), "key")
    rv$wh_order_keys <- keys
    id_by_key <- setNames(vapply(rv$working_hypotheses, `[[`, character(1), "id"), keys)
    key_by_id <- setNames(keys, vapply(rv$working_hypotheses, `[[`, character(1), "id"))
    updated_assignments <- lapply(rv$wh_assignments, function(x) {
      wid <- x$wh_id %||% ""
      key <- follow(normalize_link_key(x$wh_key %||% "", records))
      if (!nchar(key)) {
        key <- normalize_link_key(unname(old_key_by_id[wid] %||% ""), records)
        if ((!nchar(key) || is.na(id_by_key[key])) && wid %in% names(key_by_id))
          key <- unname(key_by_id[wid])
      }
      if (!nchar(key) || is.na(id_by_key[key])) return(NULL)
      x$wh_key <- key
      x$wh_id <- unname(id_by_key[key])
      x
    })
    rv$wh_assignments <- Filter(Negate(is.null), updated_assignments)
    if (nchar(selected_key) && !is.na(id_by_key[selected_key])) {
      rv$selected_wh <- unname(id_by_key[selected_key])
    } else {
      rv$selected_wh <- if (length(rv$working_hypotheses)) rv$working_hypotheses[[1]]$id else ""
    }
  }
  apply_working_hypothesis_order <- function(new_keys) {
    current_keys <- normalize_link_keys(vapply(rv$working_hypotheses, `[[`, character(1), "key"))
    new_keys <- normalize_link_keys(new_keys)
    if (!length(new_keys) || !setequal(new_keys, current_keys)) return(FALSE)
    push_history()
    selected_key <- ""
    if (nchar(rv$selected_wh %||% "")) {
      hit <- Find(function(w) identical(w$id %||% "", rv$selected_wh), rv$working_hypotheses)
      if (!is.null(hit)) selected_key <- normalize_link_key(hit$key %||% "")
    }
    rv$wh_order_keys <- new_keys
    reconcile_working_hypotheses()
    if (nchar(selected_key)) {
      hit <- Find(function(w) identical(normalize_link_key(w$key %||% ""), selected_key), rv$working_hypotheses)
      if (!is.null(hit)) rv$selected_wh <- hit$id %||% rv$selected_wh
    }
    rv$wh_order_rev <- isolate(rv$wh_order_rev %||% 0L) + 1L
    rv$dirty <- TRUE
    push_state(session, rv)
    TRUE
  }
  observe({
    if (isTRUE(rv$restoring)) return()
    if (!restore_inputs_ready()) return()
    link_inputs_ready <- all(vapply(seq_len(rv$n_links), function(i) {
      !is.null(input[[paste0("link_from_", i)]]) &&
        !is.null(input[[paste0("link_dir_", i)]]) &&
        !is.null(input[[paste0("link_to_", i)]])
    }, logical(1)))
    if (!link_inputs_ready) return()
    if (isTRUE(rv$link_inputs_pending)) {
      if (!link_inputs_match_state()) return()
      rv$link_inputs_pending <- FALSE
    }
    rows <- link_rows()
    res <- resolve_link_rows(rows)
    flip <- isolate(link_flip(rv$link_row_last, res$last))
    if (!is.null(flip)) {
      isolate({
        rv$pending_flip <- flip
        rv$link_from_vals[flip$row] <- flip$old$from_id
        rv$link_dir_vals[flip$row] <- flip$old$direction
        rv$link_to_vals[flip$row] <- flip$old$to_id
        rv$link_inputs_pending <- TRUE
        rv$link_reload <- rv$link_reload + 1L
        show_flip_modal(flip)
      })
      return()
    }
    keys_of <- function(l) vapply(l, function(x) if (is.null(x)) "" else link_key(x), character(1))
    if (!identical(keys_of(res$last), keys_of(isolate(rv$link_row_last)))) isolate({ push_history(); rv$dirty <- TRUE })
    rv$link_from_vals <- pad_links(vapply(rows, `[[`, character(1), "from_id"))
    rv$link_dir_vals <- pad_links(vapply(rows, `[[`, character(1), "direction"))
    rv$link_to_vals <- pad_links(vapply(rows, `[[`, character(1), "to_id"))
    rv$link_row_last <- res$last
    rv$var_links <- res$links
    isolate({ reconcile_working_hypotheses(res$key_map); push_state(session, rv) })
  })
  observe({
    if (isTRUE(rv$restoring)) return()
    if (!restore_inputs_ready()) return()
    out_sig <- vapply(seq_len(rv$n_outc), function(i) {
      id <- if (i == 1) "outc" else paste0("outc", i)
      paste(rv$outc_ids[i] %||% paste0("outc_", i), trimws(input[[id]] %||% rv$outc_vals[i] %||% ""), sep="=")
    }, character(1))
    fac_sig <- vapply(seq_len(rv$n_fac), function(i) {
      paste(rv$fac_ids[i] %||% paste0("fac_", i), trimws(input[[paste0("f", i)]] %||% rv$fac_vals[i] %||% ""), sep="=")
    }, character(1))
    sig <- paste(c(out_sig, fac_sig), collapse="|")
    if (identical(sig, isolate(rv$var_label_sig))) return()
    rv$var_label_sig <- sig
    sync_variable_state()
    choices <- variable_choices()
    for (i in seq_len(isolate(rv$n_links))) {
      updateSelectInput(session, paste0("link_from_", i),
        choices=c("-- select --"="", choices),
        selected=rv$link_from_vals[i] %||% "")
      updateSelectInput(session, paste0("link_to_", i),
        choices=c("-- select --"="", choices),
        selected=rv$link_to_vals[i] %||% "")
    }
    isolate({ reconcile_working_hypotheses(); push_state(session, rv) })
  })

  diagram_download_menu_ui <- function() {
    div(class = "btn-group diagram-download-menu",
      tags$button(class = "btn btn-default btn-xs dropdown-toggle", type = "button",
        `data-toggle` = "dropdown",
        tagList(icon("download"), " Download ", tags$span(class = "caret", style = "margin-left:4px;"))),
      tags$ul(class = "dropdown-menu dropdown-menu-right",
        tags$li(tags$a(href = "#",
          onclick = "downloadDiagram(this.closest('.concept-diagram, .wh-diagram-panel'), 'png'); return false;",
          "PNG")),
        tags$li(tags$a(href = "#",
          onclick = "downloadDiagram(this.closest('.concept-diagram, .wh-diagram-panel'), 'svg'); return false;",
          "SVG"))))
  }

  wh_in_revised_model <- function(wh) !is.null(wh) && !wh_contradicted(wh)
  provisional_links <- function() {
    Filter(function(l) {
      ends <- c(l$from_id %||% l$from %||% "", l$to_id %||% l$to %||% "")
      if (any(vapply(ends, function(v) identical(var_origin(v), "emergent"), TRUE))) return(FALSE)
      wh <- Find(function(w) identical(w$key %||% "", link_key(l)), rv$working_hypotheses)
      is.null(wh) || !((rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% "") %in% c("refined", "expanded"))
    }, rv$var_links)
  }
  provisional_snapshot <- function() {
    links <- provisional_links()
    keys <- vapply(links, link_key, "")
    list(variables = Filter(function(x) !identical(var_origin(x$id %||% ""), "emergent"), current_variable_records()),
      links = links,
      whs = lapply(Filter(function(w) (w$key %||% "") %in% keys, rv$working_hypotheses), function(w)
        list(id = w$id %||% "", key = w$key %||% "", now_key = w$key %||% "", text = w$text %||% "")))
  }
  provisional_source <- function() rv$model_record %||% provisional_snapshot()
  record_wh_of_link <- function(l, whs) {
    rw <- Find(function(w) identical(w$key %||% "", link_key(l)), whs)
    if (is.null(rw)) return(NULL)
    cur <- Find(function(w) identical(w$key %||% "", rw$now_key %||% rw$key), rv$working_hypotheses)
    list(id = cur$id %||% "removed", key = rw$now_key %||% rw$key, live = !is.null(cur))
  }
  provisional_current_whs <- function() {
    src <- provisional_source()$whs
    now <- vapply(src, function(w) w$now_key %||% w$key %||% "", "")
    lapply(Filter(function(w) (w$key %||% "") %in% now, rv$working_hypotheses), function(w) {
      w$text <- src[[match(w$key, now)]]$text
      w
    })
  }
  model_has_revisions <- reactive({
    rv$fac_vals; rv$outc_vals; rv$n_fac; rv$n_outc; rv$var_origin; rv$wh_verdicts
    records <- current_variable_records()
    if (any(vapply(records, function(x) identical(var_origin(x$id %||% ""), "emergent"), TRUE))) return(TRUE)
    if (any(vapply(rv$working_hypotheses, function(w)
      (rv$wh_verdicts[[w$key %||% ""]]$verdict %||% "") %in% c("refined", "expanded"), TRUE))) return(TRUE)
    rec <- rv$model_record
    if (is.null(rec)) return(FALSE)
    var_sig <- function(v) vapply(v, function(x) paste(x$id %||% "", x$name %||% ""), "")
    !setequal(var_sig(records), var_sig(rec$variables)) ||
      !setequal(vapply(rv$var_links, link_key, ""), vapply(rec$links, link_key, ""))
  })
  diagram_spread_port_ys <- function(node, target_ys, min_sep, passes) {
    n_ports <- length(target_ys)
    if (!n_ports) return(numeric(0))
    y_min <- node$y - node$h / 2 + 10
    y_max <- node$y + node$h / 2 - 10
    if (n_ports == 1L) return(pmax(y_min, pmin(y_max, target_ys[[1]])))
    ports <- pmax(y_min, pmin(y_max, target_ys))
    for (iter in seq_len(passes)) {
      moved <- FALSE
      for (i in 2:n_ports) {
        if (ports[[i]] - ports[[i - 1L]] < min_sep) {
          shift <- (min_sep - (ports[[i]] - ports[[i - 1L]])) / 2
          ports[[i - 1L]] <- max(y_min, ports[[i - 1L]] - shift)
          ports[[i]] <- min(y_max, ports[[i]] + shift)
          moved <- TRUE
        }
      }
      if (!moved) break
    }
    ports
  }

  diagram_ui <- function(diagram_id="main", hide_header=FALSE, provisional=FALSE, selected_whs=NULL, renumber=FALSE, plain=FALSE) {
    bare <- provisional || plain
    rv$wh_order_rev
    prov <- if (provisional) provisional_source()
    records <- if (provisional) prov$variables else current_variable_records()
    links <- if (provisional) prov$links else rv$var_links
    whs <- if (is.null(selected_whs)) rv$working_hypotheses else selected_whs
    selected_keys <- if (!is.null(selected_whs)) vapply(selected_whs, `[[`, "", "key") else character(0)
    if (!is.null(selected_whs)) {
      links <- Filter(function(l) {
        k <- if (provisional) (record_wh_of_link(l, prov$whs) %||% list(key = ""))$key else link_key(l)
        k %in% selected_keys
      }, links)
      connected <- unique(unlist(lapply(links, function(l) c(l$from_id, l$to_id)), use.names=FALSE))
      records <- Filter(function(v) v$id %in% connected, records)
    }
    display_ids <- setNames(if (renumber) paste0("WH", seq_along(whs)) else
      vapply(whs, `[[`, "", "id"), vapply(whs, `[[`, "", "key"))
    display_id <- function(w) if (is.null(w)) "" else if ((w$key %||% "") %in% names(display_ids)) display_ids[[w$key]] else w$id
    var_labels <- variable_name_by_id(records)
    outs <- vapply(Filter(function(x) identical(x$role %||% "", "outcome"), records),
                   function(x) x$id %||% "", character(1))
    facs <- vapply(Filter(function(x) identical(x$role %||% "", "factor"), records),
                   function(x) x$id %||% "", character(1))
    outs <- outs[nchar(outs) > 0]
    facs <- facs[nchar(facs) > 0]
    vars <- unique(c(outs, facs))
    if (!length(vars))
      return(p(em("Enter variables to build the model."), style="color:#6b6b6b;"))
    canvas_w_base <- 1200
    margin_x <- 48
    margin_y <- 46
    min_x_gap <- 50
    min_y_gap <- 42
    min_node_gap <- 36
    label_lines <- function(txt) {
      lines <- strwrap(txt, width=19)
      if (!length(lines)) lines <- txt
      if (length(lines) > 3) lines <- c(lines[1], lines[2], paste(lines[-(1:2)], collapse=" "))
      lines
    }
    diagram_node_label <- function(nm) named_lookup(var_labels, nm, nm)
    node_make <- function(name, x, y, role) {
      lines <- label_lines(name)
      w <- min(190, max(118, max(nchar(lines)) * 7.4 + 28))
      h <- 32 + (length(lines) - 1) * 15
      list(name=name, x=x, y=y, role=role, w=w, h=h, lines=lines)
    }
    box_for <- function(x, y, w, h, pad=4) {
      list(x1=x - w / 2 - pad, x2=x + w / 2 + pad,
           y1=y - h / 2 - pad, y2=y + h / 2 + pad)
    }
    overlaps <- function(a, b) !(a$x2 < b$x1 || a$x1 > b$x2 || a$y2 < b$y1 || a$y1 > b$y2)
    link_from_id <- function(l) l$from_id %||% l$from %||% ""
    link_to_id <- function(l) l$to_id %||% l$to %||% ""
    edge_from <- vapply(links, link_from_id, character(1))
    edge_to <- vapply(links, link_to_id, character(1))
    valid_edges <- which(edge_from %in% vars & edge_to %in% vars)
    in_deg <- setNames(tabulate(match(edge_to[valid_edges], vars), length(vars)), vars)
    out_deg <- setNames(tabulate(match(edge_from[valid_edges], vars), length(vars)), vars)
    pair_key <- vapply(links, function(x)
      paste(sort(c(link_from_id(x), link_to_id(x))), collapse="\r"), "")
    assign_node_ranks <- function(nodes) {
      ranks <- setNames(rep(2L, length(nodes)), nodes)
      outgoing <- split(edge_to[valid_edges], edge_from[valid_edges])
      has_path <- function(start, target) {
        seen <- character(0)
        frontier <- start
        while (length(frontier)) {
          cur <- frontier[[1]]
          frontier <- frontier[-1]
          if (cur %in% seen) next
          seen <- c(seen, cur)
          next_nodes <- outgoing[[cur]]
          if (target %in% next_nodes) return(TRUE)
          frontier <- c(frontier, setdiff(next_nodes, seen))
        }
        FALSE
      }
      ranks[in_deg == 0L] <- 1L
      ranks[out_deg == 0L & in_deg > 0L | nodes %in% outs] <- 3L
      forward <- Filter(function(i) !has_path(edge_to[[i]], edge_from[[i]]), valid_edges)
      for (iter in seq_along(nodes)) {
        changed <- FALSE
        for (i in forward) {
          from <- edge_from[[i]]
          to <- edge_to[[i]]
          if (ranks[[to]] <= ranks[[from]]) {
            ranks[[to]] <- ranks[[from]] + 1L
            changed <- TRUE
          }
        }
        if (!changed) break
      }
      rank_levels <- sort(unique(as.integer(ranks)))
      setNames(match(as.integer(ranks), rank_levels), names(ranks))
    }
    ranked_node_names <- function(nodes, ranks) {
      rank_count <- max(ranks)
      lapply(seq_len(rank_count), function(r) {
        nms <- names(ranks)[ranks == r]
        nms[order(-(out_deg[nms] + in_deg[nms]), -out_deg[nms], in_deg[nms], match(nms, nodes), na.last=TRUE)]
      })
    }
    node_count <- length(vars)
    layout_mode <- if (node_count <= 6 && length(valid_edges) <= 8) "sparse" else
      if (node_count <= 8) "simple" else if (node_count <= 14) "grid" else "complex"
    edge_label_info <- function(x) {
      wh <- if (provisional) record_wh_of_link(x, prov$whs) else Find(function(w) identical(w$key %||% "", link_key(x)), rv$working_hypotheses)
      counts <- if (!is.null(wh) && !bare) wh_total_counts(wh$id, rv$wh_assignments) else wh_zero_counts()
      show_counts <- sum(counts) > 0
      verdict <- if (!is.null(wh) && !bare) wh_verdict_label(wh) else ""
      line1 <- if (nchar(verdict)) paste(x$direction, "\u00B7", verdict) else x$direction
      line2_len <- if (!is.null(wh)) nchar(display_id(wh)) + 2 + if (show_counts) 1 + nchar(wh_counts_text(counts)) else 0 else 0
      line3 <- if (!is.null(wh) && !bare) wh_relation_text(wh) else ""
      if (!is.null(selected_whs) && !is.null(wh) && !bare) {
        r <- wh_relation(wh)
        own <- if (!is.null(r) && r$other$key %in% selected_keys) paste("expanded from", display_id(r$other))
        by <- Filter(function(b) b$other$key %in% selected_keys, wh_related_by(wh))
        line3 <- paste(c(own, vapply(by, function(b) paste("expanded by", display_id(b$other)), "")), collapse=", ")
      }
      max_len <- max(nchar(line1), line2_len, nchar(line3))
      list(wh=wh, counts=counts, show_counts=show_counts, line3=line3, verdict=verdict,
           verdict_color=if (!is.null(wh) && !bare) wh_verdict_color(wh) else "",
           w=max(40, max_len * 6.0 + 10), h=(if (!is.null(wh)) 30 else 18) + if (nchar(line3)) 11 else 0)
    }
    grid_node_ranks <- function(nodes, edges) {
      pairs <- unique(do.call(rbind, c(list(matrix(integer(0), ncol=2)), lapply(edges, function(e) {
        a <- match(e$from_id %||% e$from %||% "", nodes)
        b <- match(e$to_id %||% e$to %||% "", nodes)
        if (is.na(a) || is.na(b) || a == b) NULL else c(a, b)
      }))))
      state <- integer(length(nodes))
      keep <- rep(TRUE, nrow(pairs))
      visit <- function(v) {
        state[[v]] <<- 1L
        for (k in which(pairs[, 1] == v)) {
          w <- pairs[k, 2]
          if (state[[w]] == 1L) keep[[k]] <<- FALSE
          else if (state[[w]] == 0L) visit(w)
        }
        state[[v]] <<- 2L
      }
      for (v in order(nodes %in% outs, seq_along(nodes))) if (state[[v]] == 0L) visit(v)
      pairs <- pairs[keep, , drop=FALSE]
      rank <- rep(1L, length(nodes))
      for (iter in seq_along(nodes)) {
        if (!nrow(pairs)) break
        new_rank <- rank
        for (k in seq_len(nrow(pairs))) new_rank[[pairs[k, 2]]] <- max(new_rank[[pairs[k, 2]]], rank[[pairs[k, 1]]] + 1L)
        if (identical(new_rank, rank)) break
        rank <- new_rank
      }
      sink_out <- nodes %in% outs & !(seq_along(nodes) %in% pairs[, 1])
      rank[sink_out] <- max(rank)
      setNames(match(rank, sort(unique(rank))), nodes)
    }
    diagram_nodes <- function(nodes) setNames(lapply(nodes, function(nm) {
      node_make(diagram_node_label(nm), 0, 0, if (nm %in% outs) "outcome" else "factor")
    }), nodes)
    layout_grid_diagram <- function(nodes, edges) {
      ranks <- grid_node_ranks(nodes, edges)
      rank_count <- max(ranks)
      proto <- diagram_nodes(nodes)
      link_count <- pmax(in_deg[nodes], out_deg[nodes])
      for (nm in nodes) proto[[nm]]$h <- max(proto[[nm]]$h, 20 * link_count[[nm]] + 8)
      node_w <- vapply(proto, function(n) n$w, numeric(1))
      node_h <- vapply(proto, function(n) n$h, numeric(1))
      max_node_w <- max(node_w)
      grid_margin_x <- 44
      label_diag <- max(c(0, vapply(infos, function(li) sqrt(li$w^2 + li$h^2), numeric(1))))
      pair_w <- if (length(edges)) tapply(vapply(infos, function(li) li$w + 16, numeric(1)), pair_key, sum) else 0
      grid_x_gap <- max(132, ceiling(label_diag + 60), ceiling(max(pair_w) + 100))
      canvas_w <- max(880, ceiling(2 * grid_margin_x + rank_count * max_node_w + max(0, rank_count - 1) * grid_x_gap))
      x_positions <- if (rank_count <= 1) {
        canvas_w / 2
      } else {
        seq(grid_margin_x + max_node_w / 2, canvas_w - grid_margin_x - max_node_w / 2, length.out=rank_count)
      }
      row_h <- max(96, max(node_h) + 44)
      node_rank <- as.integer(ranks[nodes])
      node_x <- x_positions[node_rank]
      rank_sizes <- tabulate(node_rank, rank_count)
      n_rows <- max(max(rank_sizes), min(7L, max(3L, max(rank_sizes) + 2L)))
      center_row <- (n_rows - 1L) %/% 2L
      ends <- unique(do.call(rbind, c(list(matrix(integer(0), ncol=2)), lapply(edges, function(e) {
        a <- match(e$from_id %||% e$from %||% "", nodes)
        b <- match(e$to_id %||% e$to %||% "", nodes)
        if (is.na(a) || is.na(b) || a == b) NULL else sort(c(a, b))
      }))))
      ef <- ends[, 1]
      et <- ends[, 2]
      n_e <- length(ef)
      link_pairs <- vapply(edges, function(e) {
        paste(sort(c(match(e$from_id %||% e$from %||% "", nodes), match(e$to_id %||% e$to %||% "", nodes))), collapse=" ")
      }, character(1))
      seg_pad <- ifelse(as.vector(table(link_pairs)[paste(ef, et)]) > 1, 26 + 20, 26)
      shared <- outer(ef, ef, "==") | outer(ef, et, "==") | outer(et, ef, "==") | outer(et, et, "==")
      end_node <- c(ef, et)
      end_pairs <- which(outer(end_node, end_node, "==") & upper.tri(diag(2L * n_e)), arr.ind=TRUE)
      end_pairs <- end_pairs[(end_pairs[, 1] - 1L) %% n_e != (end_pairs[, 2] - 1L) %% n_e, , drop=FALSE]
      samples <- seq(0.04, 0.96, length.out=25)
      score_rows <- function(row) {
        if (!n_e) return(sum(abs(row - center_row)))
        y <- row * row_h
        x1 <- node_x[ef]; y1 <- y[ef]; x2 <- node_x[et]; y2 <- y[et]
        dx <- x2 - x1; dy <- y2 - y1
        d_start <- outer(dx, y1) - dx * y1 - outer(dy, x1) + dy * x1
        d_end <- outer(dx, y2) - dx * y1 - outer(dy, x2) + dy * x1
        straddle <- d_start * d_end < 0
        crossings <- sum((straddle & t(straddle) & !shared)[upper.tri(shared)])
        px <- outer(x1, rep(1, length(samples))) + outer(dx, samples)
        py <- outer(y1, rep(1, length(samples))) + outer(dy, samples)
        through <- 0
        for (k in seq_along(nodes)) {
          hit <- px > node_x[k] - node_w[k] / 2 - seg_pad & px < node_x[k] + node_w[k] / 2 + seg_pad &
            py > y[k] - node_h[k] / 2 - seg_pad & py < y[k] + node_h[k] / 2 + seg_pad
          hit_edges <- rowSums(hit) > 0 & ef != k & et != k
          through <- through + sum(hit_edges)
        }
        close_ends <- 0
        if (nrow(end_pairs)) {
          ang <- c(atan2(dy, dx), atan2(-dy, -dx))
          diff <- abs(ang[end_pairs[, 1]] - ang[end_pairs[, 2]])
          diff <- pmin(diff, 2 * pi - diff)
          close_ends <- sum(diff < 0.09)
        }
        through * 1000 + crossings * 300 + close_ends * 120 +
          sum(abs(dy)) / row_h * 4 + (max(row) - min(row)) * 2 + sum(abs(row - center_row)) * 0.5
      }
      ranked_names <- ranked_node_names(nodes, ranks)
      start_layered <- integer(length(nodes))
      start_flat <- integer(length(nodes))
      for (r in seq_along(ranked_names)) {
        idx <- match(ranked_names[[r]], nodes)
        n <- length(idx)
        if (!n) next
        start_layered[idx] <- center_row - (n - 1L) %/% 2L + seq_len(n) - 1L
        start_flat[idx] <- center_row + c(0L, rep(c(1L, -1L), length.out=n - 1L) * ceiling(seq_len(n - 1L) / 2))
      }
      start_layered <- pmin(n_rows - 1L, pmax(0L, start_layered))
      start_flat <- pmin(n_rows - 1L, pmax(0L, start_flat))
      start_zigzag <- start_flat
      single <- rank_sizes[node_rank] == 1L
      start_zigzag[single] <- center_row + ifelse(node_rank[single] %% 2L == 0L, 1L, 0L)
      descend <- function(row, score = score_rows) {
        best <- score(row)
        for (pass in seq_len(8L)) {
          improved <- FALSE
          for (k in seq_along(nodes)) {
            for (r in seq_len(n_rows) - 1L) {
              if (r == row[[k]]) next
              cand <- row
              other <- which(node_rank == node_rank[[k]] & row == r)
              if (length(other)) cand[other] <- row[[k]]
              cand[[k]] <- r
              s <- score(cand)
              if (s < best - 1e-9) {
                row <- cand
                best <- s
                improved <- TRUE
              }
            }
          }
          if (!improved) break
        }
        list(row=row, score=best)
      }
      turn_start <- function(base, k, rev) {
        out <- base
        for (r in seq_len(rank_count)) {
          idx <- which(node_rank == r)
          if (length(idx) < 2L) next
          rows_r <- sort(base[idx])
          ord <- idx[order(base[idx])]
          if (rev) ord <- rev(ord)
          ord <- ord[((seq_along(ord) - 1L + k) %% length(ord)) + 1L]
          out[ord] <- rows_r
        }
        out
      }
      starts <- c(list(start_layered, start_flat, start_zigzag),
        unlist(lapply(1:3, function(k) list(turn_start(start_layered, k, FALSE), turn_start(start_layered, k, TRUE))),
          recursive = FALSE))
      starts <- unique(starts)
      tries <- lapply(starts, descend)
      tries <- tries[order(vapply(tries, function(t) t$score, numeric(1)))]
      tries <- tries[!duplicated(lapply(tries, function(t) t$row - min(t$row)))]
      stay <- NULL
      kept <- NULL
      mem <- isolate(rv$diagram_rows) %||% list()
      mem_row <- vapply(nodes, function(id) {
        r <- mem[[id]]
        if (is.null(r) || !is.numeric(r)) NA_integer_ else as.integer(r)
      }, integer(1))
      has_mem <- !is.na(mem_row)
      if (sum(has_mem) >= 2L) {
        STAY_COST <- 25
        moved <- function(row) {
          off <- mem_row[has_mem] - row[has_mem]
          tab <- table(off)
          sum(off != as.integer(names(tab)[which.max(tab)]))
        }
        mem_start <- start_layered
        for (r in seq_len(rank_count)) {
          idx <- which(node_rank == r)
          if (!length(idx)) next
          free <- seq_len(n_rows) - 1L
          take <- integer(0)
          for (k in c(idx[has_mem[idx]], idx[!has_mem[idx]])) {
            want <- if (has_mem[[k]]) min(n_rows - 1L, mem_row[[k]]) else start_layered[[k]]
            avail <- setdiff(free, take)
            pick <- avail[which.min(abs(avail - want))]
            mem_start[[k]] <- pick
            take <- c(take, pick)
          }
        }
        stay <- mem_start
        kept <- descend(mem_start, function(row) score_rows(row) + moved(row) * STAY_COST)$row
      }
      place_rows <- function(row) {
        row <- row - min(row)
        margin_top <- 46
        placed <- list()
        for (i in seq_along(nodes)) {
          node <- proto[[nodes[[i]]]]
          node$x <- node_x[[i]]
          node$y <- margin_top + row[[i]] * row_h + row_h / 2
          node$rank <- node_rank[[i]]
          placed[[nodes[[i]]]] <- node
        }
        canvas_h <- max(300, ceiling(2 * margin_top + (max(row) + 1) * row_h))
        list(nodes=placed, width=canvas_w, height=canvas_h, row=row)
      }
      cand_rows <- c(list(stay, kept), lapply(head(tries, 6L), function(t) t$row))
      cand_rows <- Filter(Negate(is.null), cand_rows)
      cand_rows <- cand_rows[!duplicated(lapply(cand_rows, function(r) r - min(r)))]
      cands <- lapply(cand_rows, place_rows)
      if (!is.null(stay) && isTRUE(getOption("qualia.diagram_keep_rows"))) cands <- cands[1]
      remember <- function(row) {
        new_mem <- setNames(as.list(as.integer(row)), nodes)
        if (!identical(mem[nodes], new_mem) || !setequal(names(mem), nodes)) rv$diagram_rows <- new_mem
      }
      c(cands[[1]], list(cands=cands, remember=remember))
    }
    layout_complex_diagram <- function(nodes, ranks) {
      rank_count <- max(ranks)
      proto <- diagram_nodes(nodes)
      max_node_w <- 190
      canvas_w <- max(canvas_w_base,
        ceiling(2 * margin_x + max_node_w + max(0, rank_count - 1) * (max_node_w + min_x_gap)))
      x_positions <- if (rank_count <= 1) {
        canvas_w / 2
      } else {
        seq(margin_x + max_node_w / 2, canvas_w - margin_x - max_node_w / 2, length.out=rank_count)
      }
      ranked_names <- ranked_node_names(nodes, ranks)
      rank_heights <- vapply(ranked_names, function(nms) {
        if (!length(nms)) return(0)
        sum(vapply(nms, function(nm) proto[[nm]]$h, numeric(1))) + max(0, length(nms) - 1) * min_y_gap
      }, numeric(1))
      canvas_h <- max(600, ceiling(max(rank_heights, 0) + 2 * margin_y))
      placed <- list()
      for (r in seq_along(ranked_names)) {
        nms <- ranked_names[[r]]
        if (!length(nms)) next
        col_h <- rank_heights[[r]]
        cursor <- max(margin_y, (canvas_h - col_h) / 2)
        for (nm in nms) {
          node <- proto[[nm]]
          node$x <- x_positions[[r]]
          node$y <- cursor + node$h / 2
          node$rank <- r
          placed[[nm]] <- node
          cursor <- cursor + node$h + min_y_gap
        }
      }
      list(nodes=placed, width=canvas_w, height=canvas_h)
    }
    resolve_node_overlaps <- function(nodes, min_gap=35, canvas_height=600) {
      for (r in sort(unique(vapply(nodes, function(n) n$rank, numeric(1))))) {
        nms <- names(nodes)[vapply(nodes, function(n) n$rank == r, logical(1))]
        nms <- nms[order(vapply(nodes[nms], function(n) n$y, numeric(1)))]
        cursor <- margin_y
        for (nm in nms) {
          min_y <- cursor + nodes[[nm]]$h / 2
          if (nodes[[nm]]$y < min_y) nodes[[nm]]$y <- min_y
          cursor <- nodes[[nm]]$y + nodes[[nm]]$h / 2 + min_gap
        }
      }
      nms <- names(nodes)
      for (iter in seq_len(6)) {
        moved <- FALSE
        if (length(nms) > 1) {
          for (i in seq_len(length(nms) - 1)) {
            for (j in (i + 1):length(nms)) {
              a <- nodes[[nms[i]]]
              b <- nodes[[nms[j]]]
              if (!overlaps(box_for(a$x, a$y, a$w, a$h, min_gap / 2),
                            box_for(b$x, b$y, b$w, b$h, min_gap / 2))) next
              needed <- (a$h / 2 + b$h / 2 + min_gap) - abs(a$y - b$y)
              if (needed <= 0) next
              if (a$y <= b$y) {
                nodes[[nms[i]]]$y <- a$y - needed / 2
                nodes[[nms[j]]]$y <- b$y + needed / 2
              } else {
                nodes[[nms[i]]]$y <- a$y + needed / 2
                nodes[[nms[j]]]$y <- b$y - needed / 2
              }
              moved <- TRUE
            }
          }
        }
        if (!moved) break
      }
      top_shift <- margin_y - min(vapply(nodes, function(n) n$y - n$h / 2, numeric(1)))
      if (is.finite(top_shift) && top_shift > 0) {
        nodes <- lapply(nodes, function(n) { n$y <- n$y + top_shift; n })
      }
      needed_h <- max(vapply(nodes, function(n) n$y + n$h / 2, numeric(1))) + margin_y
      list(nodes=nodes, height=max(canvas_height, ceiling(needed_h)))
    }
    outcome_source_barycenter <- function(out_id, nodes, links, factor_ids) {
      ys <- vapply(links, function(l) {
        if (!identical(link_to_id(l), out_id)) return(NA_real_)
        from <- link_from_id(l)
        if (!(from %in% factor_ids) || is.null(nodes[[from]])) return(NA_real_)
        nodes[[from]]$y
      }, numeric(1))
      ys <- ys[is.finite(ys)]
      if (length(ys)) mean(ys) else NA_real_
    }
    factor_target_barycenter <- function(fac_id, nodes, links, outcome_ids) {
      ys <- vapply(links, function(l) {
        if (!identical(link_from_id(l), fac_id)) return(NA_real_)
        to <- link_to_id(l)
        if (!(to %in% outcome_ids) || is.null(nodes[[to]])) return(NA_real_)
        nodes[[to]]$y
      }, numeric(1))
      ys <- ys[is.finite(ys)]
      if (length(ys)) mean(ys) else NA_real_
    }
    outcome_min_wh_num <- function(out_id, whs) {
      if (!length(whs)) return(NA_integer_)
      nums <- vapply(whs, function(wh) {
        if (!identical(wh$to_id %||% "", out_id)) return(NA_integer_)
        suppressWarnings(as.integer(sub("^WH", "", wh$id %||% "")))
      }, integer(1))
      nums <- nums[is.finite(nums)]
      if (!length(nums)) NA_integer_ else min(nums)
    }
    layout_mediator_corridor <- function(nodes, links, outs, gap, whs, top_wh_count = 2L) {
      factors <- intersect(names(nodes), setdiff(vars, outs))
      max_rank <- max(vapply(nodes, function(n) n$rank, numeric(1)))
      rank1 <- intersect(factors, names(nodes)[vapply(nodes, function(n) n$rank == 1L, logical(1))])
      rank_outs <- intersect(
        names(nodes)[vapply(nodes, function(n) n$rank == max_rank, logical(1))],
        outs
      )
      stack_column <- function(nodes_in, ids, start_cursor) {
        ord <- ids[order(vapply(ids, function(id) nodes_in[[id]]$y, numeric(1)), ids)]
        place_column(nodes_in, ord, start_cursor, gap)
      }
      stack_upward <- function(nodes_in, ids, floor_y) {
        if (!length(ids)) return(list(nodes=nodes_in, top=floor_y))
        ord <- ids[order(vapply(ids, function(id) nodes_in[[id]]$y, numeric(1)), ids)]
        cursor <- floor_y
        for (nm in ord) {
          node <- nodes_in[[nm]]
          cursor <- cursor - node$h - gap
          node$y <- cursor + node$h / 2
          nodes_in[[nm]] <- node
        }
        list(nodes=nodes_in, top=cursor + gap)
      }
      factors_to_outcomes <- function(fac_ids) {
        unique(vapply(links, function(l) {
          if (link_from_id(l) %in% fac_ids && link_to_id(l) %in% outs) link_to_id(l) else NA_character_
        }, character(1)))
      }
      outcome_barycenter_factors <- function(out_ids, nodes_in, fac_ids) {
        setNames(vapply(out_ids, outcome_source_barycenter, numeric(1),
                        nodes=nodes_in, links=links, factor_ids=fac_ids), out_ids)
      }
      mediators <- character(0)
      for (id in factors) {
        fac_in <- any(vapply(links, function(l) {
          identical(link_to_id(l), id) && link_from_id(l) %in% factors
        }, logical(1)))
        out_out <- any(vapply(links, function(l) {
          identical(link_from_id(l), id) && link_to_id(l) %in% outs
        }, logical(1)))
        if (fac_in && out_out) mediators <- c(mediators, id)
      }
      mediators <- unique(mediators)
      if (!length(mediators)) return(list(nodes=nodes, height=NA_real_))
      parents <- unique(vapply(links, function(l) {
        if (link_to_id(l) %in% mediators && link_from_id(l) %in% factors) link_from_id(l) else NA_character_
      }, character(1)))
      parents <- parents[!is.na(parents)]
      corridor_outs <- unique(vapply(links, function(l) {
        if (link_from_id(l) %in% mediators && link_to_id(l) %in% outs) link_to_id(l) else NA_character_
      }, character(1)))
      corridor_outs <- corridor_outs[!is.na(corridor_outs)]
      corridor_ids <- unique(c(mediators, parents, corridor_outs))
      shared_facs <- unique(vapply(links, function(l) {
        if (link_from_id(l) %in% rank1 && link_to_id(l) %in% corridor_outs &&
            !(link_from_id(l) %in% corridor_ids)) link_from_id(l) else NA_character_
      }, character(1)))
      shared_facs <- shared_facs[!is.na(shared_facs)]
      middle_facs <- setdiff(rank1, c(corridor_ids, shared_facs))
      middle_facs <- middle_facs[vapply(middle_facs, function(f) {
        any(vapply(links, function(l) {
          identical(link_from_id(l), f) && link_to_id(l) %in% outs &&
            !(link_to_id(l) %in% corridor_outs)
        }, logical(1)))
      }, logical(1))]
      frozen_facs <- setdiff(rank1, c(corridor_ids, shared_facs, middle_facs))
      frozen_outs <- intersect(factors_to_outcomes(frozen_facs), rank_outs)
      frozen_outs <- setdiff(frozen_outs, corridor_outs)
      middle_outs <- intersect(factors_to_outcomes(middle_facs), rank_outs)
      middle_outs <- setdiff(middle_outs, corridor_outs)
      shared_outs <- intersect(factors_to_outcomes(shared_facs), rank_outs)
      shared_outs <- setdiff(shared_outs, c(corridor_outs, frozen_outs, middle_outs))
      cursor <- margin_y
      if (length(frozen_outs)) {
        wh_nums <- setNames(vapply(frozen_outs, outcome_min_wh_num, integer(1), whs=whs), frozen_outs)
        top_outs <- names(wh_nums)[is.finite(wh_nums) & wh_nums <= top_wh_count]
        mid_frozen_outs <- setdiff(frozen_outs, top_outs)
        top_ord <- top_outs[order(wh_nums[top_outs], top_outs)]
        if (length(top_ord)) {
          sc <- stack_column(nodes, top_ord, cursor)
          nodes <- sc$nodes; cursor <- sc$cursor
        }
        if (length(mid_frozen_outs)) {
          if (length(top_ord)) cursor <- cursor + gap
          bc <- outcome_barycenter_factors(mid_frozen_outs, nodes, frozen_facs)
          mid_ord <- mid_frozen_outs[order(ifelse(is.finite(bc), bc, vapply(mid_frozen_outs, function(id) nodes[[id]]$y, numeric(1))), mid_frozen_outs)]
          sc <- stack_column(nodes, mid_ord, cursor)
          nodes <- sc$nodes; cursor <- sc$cursor
        }
      }
      frozen_zone_end <- cursor
      if (length(frozen_facs)) {
        bc <- setNames(vapply(frozen_facs, function(fid) {
          factor_target_barycenter(fid, nodes, links, frozen_outs)
        }, numeric(1)), frozen_facs)
        frozen_ord <- frozen_facs[order(ifelse(is.finite(bc), bc, vapply(frozen_facs, function(id) nodes[[id]]$y, numeric(1))), frozen_facs)]
        sc <- stack_column(nodes, frozen_ord, margin_y)
        nodes <- sc$nodes
        frozen_zone_end <- max(frozen_zone_end, sc$cursor)
      }
      mid_start <- frozen_zone_end + gap * 2
      if (length(middle_outs)) {
        bc <- outcome_barycenter_factors(middle_outs, nodes, middle_facs)
        mid_out_ord <- middle_outs[order(ifelse(is.finite(bc), bc, vapply(middle_outs, function(id) nodes[[id]]$y, numeric(1))), middle_outs)]
        sc <- stack_column(nodes, mid_out_ord, mid_start)
        nodes <- sc$nodes
        mid_zone_end <- sc$cursor
        if (length(middle_facs)) {
          mid_y <- mean(vapply(middle_outs, function(id) nodes[[id]]$y, numeric(1)))
          for (fid in middle_facs) {
            node <- nodes[[fid]]
            node$y <- mid_y
            nodes[[fid]] <- node
          }
        }
      } else {
        mid_zone_end <- mid_start
      }
      floor_y <- mid_zone_end + gap * 5
      corridor_y <- floor_y
      corridor_fac_ids <- intersect(corridor_ids, factors)
      for (id in corridor_fac_ids) {
        node <- nodes[[id]]
        node$y <- corridor_y
        nodes[[id]] <- node
      }
      shared_floor <- corridor_y
      if (length(corridor_fac_ids)) {
        shared_floor <- min(vapply(corridor_fac_ids, function(id) {
          nodes[[id]]$y - nodes[[id]]$h / 2
        }, numeric(1))) - gap
      }
      if (length(shared_facs)) {
        bc <- setNames(vapply(shared_facs, function(fid) {
          factor_target_barycenter(fid, nodes, links, corridor_outs)
        }, numeric(1)), shared_facs)
        shared_facs <- shared_facs[order(ifelse(is.finite(bc), bc, Inf), shared_facs)]
        su <- stack_upward(nodes, shared_facs, shared_floor)
        nodes <- su$nodes
      }
      corridor_out_ids <- intersect(corridor_outs, rank_outs)
      if (length(corridor_out_ids) == 1L) {
        node <- nodes[[corridor_out_ids[[1]]]]
        node$y <- corridor_y
        nodes[[corridor_out_ids[[1]]]] <- node
      } else if (length(corridor_out_ids) > 1L) {
        ord <- corridor_out_ids[order(vapply(corridor_out_ids, function(id) nodes[[id]]$y, numeric(1)), corridor_out_ids)]
        total_h <- sum(vapply(ord, function(id) nodes[[id]]$h, numeric(1))) +
          max(0L, length(ord) - 1L) * gap
        top <- corridor_y - total_h / 2
        for (nm in ord) {
          node <- nodes[[nm]]
          top <- top + node$h / 2
          node$y <- top
          nodes[[nm]] <- node
          top <- top + node$h / 2 + gap
        }
        ys <- vapply(ord, function(id) nodes[[id]]$y, numeric(1))
        shift <- corridor_y - mean(ys)
        for (nm in ord) {
          node <- nodes[[nm]]
          node$y <- node$y + shift
          nodes[[nm]] <- node
        }
      }
      if (length(shared_outs)) {
        shared_out_start <- if (length(corridor_out_ids)) {
          max(vapply(corridor_out_ids, function(id) nodes[[id]]$y + nodes[[id]]$h / 2, numeric(1))) + gap
        } else corridor_y + gap
        if (length(shared_facs)) {
          shared_out_start <- max(shared_out_start,
            min(vapply(shared_facs, function(id) nodes[[id]]$y - nodes[[id]]$h / 2, numeric(1))) - gap)
        }
        bc <- outcome_barycenter_factors(shared_outs, nodes, shared_facs)
        shared_out_ord <- shared_outs[order(ifelse(is.finite(bc), bc, vapply(shared_outs, function(id) nodes[[id]]$y, numeric(1))), shared_outs)]
        sc <- stack_column(nodes, shared_out_ord, shared_out_start)
        nodes <- sc$nodes
      }
      needed_h <- max(vapply(nodes, function(n) n$y + n$h / 2, numeric(1))) + margin_y
      list(nodes=nodes, height=ceiling(needed_h))
    }
    place_column <- function(nodes, ord, cursor, gap) {
      for (nm in ord) {
        node <- nodes[[nm]]
        node$y <- cursor + node$h / 2
        nodes[[nm]] <- node
        cursor <- cursor + node$h + gap
      }
      list(nodes=nodes, cursor=cursor)
    }
    pin_wh_outcomes_at_top <- function(nodes, out_ids, gap, whs, top_wh_count = 2L) {
      if (length(out_ids) < 2L || top_wh_count < 1L) return(nodes)
      ranks <- sort(unique(vapply(out_ids, function(id) nodes[[id]]$rank, numeric(1))))
      for (r in ranks) {
        rank_outs <- out_ids[vapply(out_ids, function(id) nodes[[id]]$rank == r, logical(1))]
        if (length(rank_outs) < 2L) next
        wh_nums <- setNames(vapply(rank_outs, outcome_min_wh_num, integer(1), whs=whs), rank_outs)
        priority_ids <- names(wh_nums)[is.finite(wh_nums) & wh_nums <= top_wh_count]
        if (!length(priority_ids)) next
        other_ids <- setdiff(rank_outs, priority_ids)
        priority_ord <- priority_ids[order(wh_nums[priority_ids], priority_ids)]
        other_ord <- other_ids[order(vapply(other_ids, function(id) nodes[[id]]$y, numeric(1)), other_ids)]
        tops <- vapply(rank_outs, function(id) nodes[[id]]$y - nodes[[id]]$h / 2, numeric(1))
        nodes <- place_column(nodes, c(priority_ord, other_ord), min(tops), gap)$nodes
      }
      nodes
    }
    layer_barycenter_y <- function(node_id, nodes, links, outs, rank, max_rank) {
      if (rank >= max_rank && node_id %in% outs) {
        factor_ids <- intersect(names(nodes), setdiff(vars, outs))
        return(outcome_source_barycenter(node_id, nodes, links, factor_ids))
      }
      if (rank <= 1L) {
        outcome_ids <- intersect(names(nodes), outs)
        return(factor_target_barycenter(node_id, nodes, links, outcome_ids))
      }
      up_ys <- vapply(links, function(l) {
        if (!identical(link_to_id(l), node_id)) return(NA_real_)
        from <- link_from_id(l)
        if (is.null(nodes[[from]])) return(NA_real_)
        nodes[[from]]$y
      }, numeric(1))
      down_ys <- vapply(links, function(l) {
        if (!identical(link_from_id(l), node_id)) return(NA_real_)
        to <- link_to_id(l)
        if (is.null(nodes[[to]])) return(NA_real_)
        nodes[[to]]$y
      }, numeric(1))
      ys <- c(up_ys, down_ys)
      ys <- ys[is.finite(ys)]
      if (length(ys)) mean(ys) else NA_real_
    }
    reflow_column_nodes <- function(nodes, links, outs, gap, rank, max_rank) {
      rank_ids <- names(nodes)[vapply(nodes, function(n) n$rank == rank, logical(1))]
      if (length(rank_ids) < 2L) return(nodes)
      bc <- setNames(
        vapply(rank_ids, layer_barycenter_y, numeric(1),
               nodes=nodes, links=links, outs=outs, rank=rank, max_rank=max_rank),
        rank_ids
      )
      fallback_y <- vapply(rank_ids, function(id) nodes[[id]]$y, numeric(1))
      ord <- rank_ids[order(ifelse(is.finite(bc), bc, fallback_y), fallback_y, rank_ids)]
      tops <- vapply(rank_ids, function(id) nodes[[id]]$y - nodes[[id]]$h / 2, numeric(1))
      place_column(nodes, ord, min(tops), gap)$nodes
    }
    reflow_layered_diagram <- function(nodes, links, outs, gap, whs, passes = 5L) {
      max_rank <- max(vapply(nodes, function(n) n$rank, numeric(1)))
      out_ids <- intersect(names(nodes), outs)
      for (pass in seq_len(passes)) {
        for (r in c(rev(seq_len(max_rank)), seq_len(max_rank)))
          nodes <- reflow_column_nodes(nodes, links, outs, gap, r, max_rank)
      }
      nodes <- pin_wh_outcomes_at_top(nodes, out_ids, gap, whs)
      for (r in seq_len(max_rank - 1L))
        nodes <- reflow_column_nodes(nodes, links, outs, gap, r, max_rank)
      nodes
    }
    infos <- lapply(links, edge_label_info)
    minimize_layer_crossings <- function(nodes, links, gap, passes = 5L) {
      if (!length(nodes) || !length(links)) return(nodes)
      from_ids <- vapply(links, link_from_id, character(1))
      to_ids <- vapply(links, link_to_id, character(1))
      ranks <- sort(unique(vapply(nodes, function(n) n$rank, numeric(1))))
      for (pass in seq_len(passes)) {
        for (r in ranks) {
          rank_ids <- names(nodes)[vapply(nodes, function(n) n$rank == r, logical(1))]
          if (length(rank_ids) < 2L) next
          scores <- setNames(vapply(rank_ids, function(id) {
            ys <- c(
              vapply(seq_along(from_ids), function(k) {
                if (identical(to_ids[[k]], id) && from_ids[[k]] %in% names(nodes))
                  nodes[[from_ids[[k]]]]$y else NA_real_
              }, numeric(1)),
              vapply(seq_along(from_ids), function(k) {
                if (identical(from_ids[[k]], id) && to_ids[[k]] %in% names(nodes))
                  nodes[[to_ids[[k]]]]$y else NA_real_
              }, numeric(1))
            )
            ys <- ys[is.finite(ys)]
            if (length(ys)) mean(ys) else nodes[[id]]$y
          }, numeric(1)), rank_ids)
          ord <- rank_ids[order(scores, vapply(rank_ids, function(id) nodes[[id]]$y, numeric(1)), rank_ids)]
          cursor <- min(vapply(ord, function(id) nodes[[id]]$y - nodes[[id]]$h / 2, numeric(1)))
          nodes <- place_column(nodes, ord, cursor, gap)$nodes
        }
      }
      nodes
    }
    grid_layout <- NULL
    if (layout_mode %in% c("sparse", "simple", "grid")) {
      grid_layout <- layout_grid_diagram(vars, links)
      node_pos <- grid_layout$nodes
      canvas_w <- grid_layout$width
      canvas_h <- grid_layout$height
    } else {
      node_ranks <- assign_node_ranks(vars)
      ranked_layout <- layout_complex_diagram(vars, node_ranks)
      layout_gap <- min_node_gap
      ranked_layout$nodes <- reflow_layered_diagram(
        ranked_layout$nodes, links, outs, layout_gap, whs %||% list(), passes = 5L
      )
      ranked_layout$height <- max(
        ranked_layout$height,
        ceiling(max(vapply(ranked_layout$nodes, function(n) n$y + n$h / 2, numeric(1)), 0) + margin_y)
      )
      resolved_layout <- resolve_node_overlaps(
        ranked_layout$nodes,
        layout_gap,
        ranked_layout$height
      )
      corridor_layout <- layout_mediator_corridor(
        resolved_layout$nodes, links, outs, layout_gap,
        whs %||% list()
      )
      final_layout <- resolve_node_overlaps(
        corridor_layout$nodes,
        layout_gap,
        if (is.finite(corridor_layout$height)) corridor_layout$height else resolved_layout$height
      )
      final_layout$nodes <- minimize_layer_crossings(final_layout$nodes, links, layout_gap)
      node_pos <- final_layout$nodes
      canvas_w <- ranked_layout$width
      canvas_h <- max(
        resolved_layout$height,
        if (is.finite(corridor_layout$height)) corridor_layout$height else 0,
        final_layout$height
      )
    }
    edge_points <- function(p1, p2, port_y1=NULL, port_y2=NULL) {
      if (!is.null(port_y1) && !is.null(port_y2) && is.finite(port_y1) && is.finite(port_y2)) {
        return(list(
          x1=p1$x + p1$w / 2 + 6, y1=port_y1,
          x2=p2$x - p2$w / 2 - 8, y2=port_y2
        ))
      }
      dx <- p2$x - p1$x
      dy <- p2$y - p1$y
      len <- sqrt(dx^2 + dy^2)
      if (!len) return(list(x1=p1$x, y1=p1$y, x2=p2$x, y2=p2$y))
      t1x <- if (abs(dx) > 0) (p1$w / 2) / abs(dx) else Inf
      t1y <- if (abs(dy) > 0) (p1$h / 2) / abs(dy) else Inf
      t2x <- if (abs(dx) > 0) (p2$w / 2) / abs(dx) else Inf
      t2y <- if (abs(dy) > 0) (p2$h / 2) / abs(dy) else Inf
      t1 <- min(t1x, t1y)
      t2 <- min(t2x, t2y)
      ux <- dx / len; uy <- dy / len
      list(x1=p1$x + dx * t1 + ux * 6, y1=p1$y + dy * t1 + uy * 6,
           x2=p2$x - dx * t2 - ux * 8, y2=p2$y - dy * t2 - uy * 8)
    }
    assign_diagram_edge_ports <- function(node_pos, links) {
      n <- length(links)
      y1 <- rep(NA_real_, n)
      y2 <- rep(NA_real_, n)
      from_ids <- vapply(links, link_from_id, character(1))
      to_ids <- vapply(links, link_to_id, character(1))
      by_from <- split(seq_len(n), from_ids)
      for (from_id in names(by_from)) {
        idxs <- by_from[[from_id]]
        p1 <- node_pos[[from_id]]
        if (is.null(p1)) next
        ord <- idxs[order(vapply(idxs, function(i) {
          p2 <- node_pos[[to_ids[[i]]]]
          if (is.null(p2)) 0 else p2$y
        }, numeric(1)), idxs)]
        target_ys <- vapply(ord, function(i) {
          p2 <- node_pos[[to_ids[[i]]]]
          if (is.null(p2)) p1$y else p2$y
        }, numeric(1))
        y1[ord] <- diagram_spread_port_ys(p1, target_ys, min_sep = 12, passes = 12L)
      }
      by_to <- split(seq_len(n), to_ids)
      for (to_id in names(by_to)) {
        idxs <- by_to[[to_id]]
        p2 <- node_pos[[to_id]]
        if (is.null(p2)) next
        ord <- idxs[order(vapply(idxs, function(i) {
          if (is.finite(y1[[i]])) y1[[i]] else {
            p1 <- node_pos[[from_ids[[i]]]]
            if (is.null(p1)) 0 else p1$y
          }
        }, numeric(1)), idxs)]
        source_ys <- vapply(ord, function(i) {
          if (is.finite(y1[[i]])) y1[[i]] else {
            p1 <- node_pos[[from_ids[[i]]]]
            if (is.null(p1)) p2$y else p1$y
          }
        }, numeric(1))
        y2[ord] <- diagram_spread_port_ys(p2, source_ys, min_sep = 12, passes = 12L)
      }
      list(y1=y1, y2=y2)
    }
    use_diagram_ports <- identical(layout_mode, "complex")
    edge_port_ys <- if (use_diagram_ports) assign_diagram_edge_ports(node_pos, links) else list(y1=numeric(0), y2=numeric(0))
    line_clips_box <- function(x1, y1, x2, y2, bx, by, bw, bh, pad=15) {
      rx1 <- bx - bw/2 - pad
      rx2 <- bx + bw/2 + pad
      ry1 <- by - bh/2 - pad
      ry2 <- by + bh/2 + pad
      if (min(x1, x2) > rx2 || max(x1, x2) < rx1 || min(y1, y2) > ry2 || max(y1, y2) < ry1) return(FALSE)
      t <- seq(0, 1, by=0.05)
      px <- x1 + t * (x2 - x1)
      py <- y1 + t * (y2 - y1)
      any(px > rx1 & px < rx2 & py > ry1 & py < ry2)
    }
    bezier_points <- function(x1, y1, qx, qy, x2, y2, n=24) {
      t <- seq(0, 1, length.out=n)
      cbind((1 - t)^2 * x1 + 2 * (1 - t) * t * qx + t^2 * x2,
            (1 - t)^2 * y1 + 2 * (1 - t) * t * qy + t^2 * y2)
    }
    box_exit <- function(p, tx, ty, gap) {
      dx <- tx - p$x
      dy <- ty - p$y
      len <- sqrt(dx^2 + dy^2)
      if (!len) return(c(p$x, p$y))
      t <- min(if (dx != 0) (p$w / 2) / abs(dx) else Inf, if (dy != 0) (p$h / 2) / abs(dy) else Inf)
      c(p$x + dx * t + dx / len * gap, p$y + dy * t + dy / len * gap)
    }
    curve_clip_count <- function(pts, from_id, to_id) {
      seg_t <- seq(0, 1, length.out=8)
      px <- as.vector(outer(seg_t, diff(pts[, 1])) + rep(pts[-nrow(pts), 1], each=length(seg_t)))
      py <- as.vector(outer(seg_t, diff(pts[, 2])) + rep(pts[-nrow(pts), 2], each=length(seg_t)))
      sum(vapply(names(node_pos), function(nm) {
        if (nm %in% c(from_id, to_id)) return(FALSE)
        p <- node_pos[[nm]]
        any(px > p$x - p$w / 2 - 24 & px < p$x + p$w / 2 + 24 &
            py > p$y - p$h / 2 - 24 & py < p$y + p$h / 2 + 24)
      }, logical(1)))
    }
    polyline_lengths <- function(pts) {
      seg_len <- sqrt(diff(pts[, 1])^2 + diff(pts[, 2])^2)
      list(seg_len=seg_len, total=sum(seg_len), cum=c(0, cumsum(seg_len)))
    }
    polyline_point <- function(pts, t, lengths=polyline_lengths(pts)) {
      seg_len <- lengths$seg_len
      total <- lengths$total
      if (!total) return(list(x=pts[1, 1], y=pts[1, 2], nx=0, ny=1))
      cum <- lengths$cum
      k <- min(length(seg_len), max(1L, findInterval(t * total, cum, rightmost.closed=TRUE)))
      f <- if (seg_len[[k]] > 0) (t * total - cum[[k]]) / seg_len[[k]] else 0
      ux <- (pts[k + 1, 1] - pts[k, 1]) / max(seg_len[[k]], 1e-9)
      uy <- (pts[k + 1, 2] - pts[k, 2]) / max(seg_len[[k]], 1e-9)
      list(x=pts[k, 1] + f * (pts[k + 1, 1] - pts[k, 1]),
           y=pts[k, 2] + f * (pts[k + 1, 2] - pts[k, 2]), nx=-uy, ny=ux)
    }
    by_pair <- split(seq_along(links), pair_key)
    pair_lane_shift <- function(i) {
      group <- by_pair[[pair_key[i]]] %||% i
      if (length(group) < 2) return(0)
      from_id <- link_from_id(links[[i]])
      same_dir_indices <- which(vapply(links[group], function(l) link_from_id(l) == from_id, logical(1)))
      lane <- match(i, group[same_dir_indices]) - (length(same_dir_indices) + 1) / 2
      if (length(same_dir_indices) == length(group)) lane * 20 else if (lane == 0) 14 else (lane * 20 + 14)
    }
    spread_grid_ends <- function() {
      n <- length(links)
      ends <- list()
      for (i in seq_len(n)) {
        p1 <- node_pos[[link_from_id(links[[i]])]]
        p2 <- node_pos[[link_to_id(links[[i]])]]
        if (is.null(p1) || is.null(p2)) next
        lane <- pair_lane_shift(i)
        llen <- max(1e-9, sqrt((p2$x - p1$x)^2 + (p2$y - p1$y)^2))
        lnx <- -(p2$y - p1$y) / llen
        lny <- (p2$x - p1$x) / llen
        for (k in 1:2) {
          p <- if (k == 1L) p1 else p2
          o <- if (k == 1L) p2 else p1
          pt <- box_exit(p, o$x, o$y, 0)
          side <- if (abs(pt[[1]] - (p$x - p$w / 2)) < 0.5) "l" else if (abs(pt[[1]] - (p$x + p$w / 2)) < 0.5) "r"
            else if (pt[[2]] < p$y) "t" else "b"
          if (side %in% c("l", "r")) pt[[2]] <- pt[[2]] + lny * lane else pt[[1]] <- pt[[1]] + lnx * lane
          ends[[length(ends) + 1L]] <- list(i=i, k=k, node=if (k == 1L) link_from_id(links[[i]]) else link_to_id(links[[i]]),
            side=side, x=pt[[1]], y=pt[[2]])
        }
      }
      out <- lapply(seq_len(n), function(i) list())
      for (e in ends) out[[e$i]][[e$k]] <- c(e$x, e$y)
      groups <- split(seq_along(ends), vapply(ends, function(e) paste(e$node, e$side), character(1)))
      for (g in groups) {
        if (length(g) < 2L) next
        e1 <- ends[[g[[1]]]]
        p <- node_pos[[e1$node]]
        along_y <- e1$side %in% c("l", "r")
        vals <- vapply(g, function(j) if (along_y) ends[[j]]$y else ends[[j]]$x, numeric(1))
        lo <- if (along_y) p$y - p$h / 2 + 7 else p$x - p$w / 2 + 10
        hi <- if (along_y) p$y + p$h / 2 - 7 else p$x + p$w / 2 - 10
        ord <- order(vapply(g, function(j) {
          e <- ends[[j]]
          other <- node_pos[[if (e$k == 1L) link_to_id(links[[e$i]]) else link_from_id(links[[e$i]])]]
          if (along_y) other$y else other$x
        }, numeric(1)), vals)
        g <- g[ord]
        vals <- pmin(hi, pmax(lo, vals[ord]))
        min_sep <- min(20, (hi - lo) / max(1L, length(g) - 1L))
        for (iter in seq_len(20L)) {
          moved <- FALSE
          for (m in 2:length(vals)) {
            if (vals[[m]] - vals[[m - 1L]] < min_sep - 1e-6) {
              shift <- (min_sep - (vals[[m]] - vals[[m - 1L]])) / 2
              vals[[m - 1L]] <- max(lo, vals[[m - 1L]] - shift)
              vals[[m]] <- min(hi, vals[[m]] + shift)
              moved <- TRUE
            }
          }
          if (!moved) break
        }
        for (m in seq_along(g)) {
          e <- ends[[g[[m]]]]
          out[[e$i]][[e$k]] <- if (along_y) c(e$x, vals[[m]]) else c(vals[[m]], e$y)
        }
      }
      for (a in seq_along(ends)) for (b in seq_along(ends)) {
        ea <- ends[[a]]; eb <- ends[[b]]
        if (ea$node != eb$node || !(ea$side %in% c("t", "b")) || !(eb$side %in% c("l", "r"))) next
        pa <- out[[ea$i]][[ea$k]]; pb <- out[[eb$i]][[eb$k]]
        if (sqrt(sum((pa - pb)^2)) >= 20) next
        p <- node_pos[[ea$node]]
        dx_need <- sqrt(max(0, 400 - (pa[[2]] - pb[[2]])^2))
        nx_end <- pb[[1]] + (if (eb$side == "r") -1 else 1) * dx_need
        out[[ea$i]][[ea$k]][[1]] <- min(p$x + p$w / 2 - 10, max(p$x - p$w / 2 + 10, nx_end))
      }
      out
    }
    draw_edges <- function() {
    grid_ends <- if (use_diagram_ports) NULL else spread_grid_ends()
    edge_meta <- lapply(seq_along(links), function(i) {
      x <- links[[i]]
      from_id <- x$from_id %||% x$from %||% ""
      to_id <- x$to_id %||% x$to %||% ""
      p1 <- node_pos[[from_id]]
      p2 <- node_pos[[to_id]]
      if (is.null(p1) || is.null(p2)) return(NULL)
      ep <- edge_points(p1, p2,
                        if (use_diagram_ports) edge_port_ys$y1[[i]] else NULL,
                        if (use_diagram_ports) edge_port_ys$y2[[i]] else NULL)
      if (!is.null(grid_ends) && length(grid_ends[[i]]) == 2L) {
        a <- grid_ends[[i]][[1]]
        b <- grid_ends[[i]][[2]]
        glen <- sqrt(sum((b - a)^2))
        if (glen > 0) {
          gu <- (b - a) / glen
          ep <- list(x1=a[[1]] + gu[[1]] * 6, y1=a[[2]] + gu[[2]] * 6,
                     x2=b[[1]] - gu[[1]] * 8, y2=b[[2]] - gu[[2]] * 8)
        }
      }
      dx <- ep$x2 - ep$x1
      dy <- ep$y2 - ep$y1
      len <- sqrt(dx^2 + dy^2)
      if (!len) len <- 1
      ux <- dx / len
      uy <- dy / len
      nx <- -uy
      ny <- ux
      
      group <- by_pair[[pair_key[i]]] %||% i
      shift_amount <- if (!is.null(grid_ends) && length(grid_ends[[i]]) == 2L) 0 else pair_lane_shift(i)
      if (use_diagram_ports) {
        clip_count <- function(extra_shift) {
          tx1 <- ep$x1 + nx * (shift_amount + extra_shift)
          ty1 <- ep$y1 + ny * (shift_amount + extra_shift)
          tx2 <- ep$x2 + nx * (shift_amount + extra_shift)
          ty2 <- ep$y2 + ny * (shift_amount + extra_shift)
          sum(vapply(names(node_pos), function(nm) {
            if (nm %in% c(from_id, to_id)) return(FALSE)
            p <- node_pos[[nm]]
            line_clips_box(tx1, ty1, tx2, ty2, p$x, p$y, p$w, p$h, pad = 24)
          }, logical(1)))
        }
        shifts <- c(0, -32, 32, -56, 56, -80, 80, -104, 104)
        shift_scores <- vapply(shifts, function(s) {
          clip_count(s) * 1000 + abs(s) * 3
        }, numeric(1))
        best_shift <- shifts[which.min(shift_scores)]
        if (clip_count(0) > 0) shift_amount <- shift_amount + best_shift
      }
      x1 <- ep$x1 + nx * shift_amount
      y1 <- ep$y1 + ny * shift_amount
      x2 <- ep$x2 + nx * shift_amount
      y2 <- ep$y2 + ny * shift_amount
      pts <- rbind(c(x1, y1), c(x2, y2))
      q <- NULL
      d <- paste0("M ", round(x1, 2), " ", round(y1, 2), " L ", round(x2, 2), " ", round(y2, 2))
      if (!use_diagram_ports && curve_clip_count(pts, from_id, to_id) > 0) {
        mx <- (p1$x + p2$x) / 2
        my <- (p1$y + p2$y) / 2
        cnx <- -(p2$y - p1$y)
        cny <- p2$x - p1$x
        clen <- sqrt(cnx^2 + cny^2)
        if (!clen) clen <- 1
        cnx <- cnx / clen
        cny <- cny / clen
        best <- NULL
        bends <- c(36, -36, 60, -60, 90, -90, 125, -125, 165, -165, 210, -210)
        if (length(group) > 1) bends <- c(bends[bends > 0], bends[bends < 0])
        for (b in bends) {
          bend <- b + shift_amount
          qx <- mx + 2 * bend * cnx
          qy <- my + 2 * bend * cny
          s1 <- box_exit(p1, qx, qy, 6)
          s2 <- box_exit(p2, qx, qy, 8)
          cpts <- bezier_points(s1[[1]], s1[[2]], qx, qy, s2[[1]], s2[[2]])
          off_canvas <- any(cpts[, 2] < 8 | cpts[, 2] > canvas_h - 8 | cpts[, 1] < 8 | cpts[, 1] > canvas_w - 8)
          score <- curve_clip_count(cpts, from_id, to_id) * 1000 + off_canvas * 500 + abs(b) +
            if (length(group) > 1 && b < 0) 300 else 0
          if (is.null(best) || score < best$score)
            best <- list(score=score, pts=cpts, q=c(qx, qy), s1=s1, s2=s2)
          if (score < 1000 && !off_canvas) break
        }
        pts <- best$pts
        q <- best$q
        x1 <- best$s1[[1]]; y1 <- best$s1[[2]]
        x2 <- best$s2[[1]]; y2 <- best$s2[[2]]
        d <- paste0("M ", round(x1, 2), " ", round(y1, 2),
          " Q ", round(best$q[[1]], 2), " ", round(best$q[[2]], 2),
          " ", round(x2, 2), " ", round(y2, 2))
      }
      label_pt <- polyline_point(pts, 0.55)
      li <- infos[[i]]
      list(d=d, pts=pts, q=q, from_id=from_id, to_id=to_id, x=label_pt$x, y=label_pt$y,
           direction=x$direction, wh=li$wh, counts=li$counts, show_counts=li$show_counts,
           line3=li$line3, verdict=li$verdict, verdict_color=li$verdict_color,
           label_w=li$w, label_h=li$h, x1=x1, y1=y1, x2=x2, y2=y2)
    })
    Filter(Negate(is.null), edge_meta)
    }
    drawn_cost <- function(em) {
      dense <- lapply(em, function(e) {
        p <- e$pts
        t <- seq(0, 1, length.out=8)
        cbind(as.vector(outer(t, diff(p[, 1])) + rep(p[-nrow(p), 1], each=8)),
              as.vector(outer(t, diff(p[, 2])) + rep(p[-nrow(p), 2], each=8)))
      })
      through <- sum(vapply(seq_along(em), function(i) {
        sum(vapply(names(node_pos), function(nm) {
          if (nm %in% c(em[[i]]$from_id, em[[i]]$to_id)) return(FALSE)
          p <- node_pos[[nm]]
          any(dense[[i]][, 1] > p$x - p$w / 2 - 2 & dense[[i]][, 1] < p$x + p$w / 2 + 2 &
              dense[[i]][, 2] > p$y - p$h / 2 - 2 & dense[[i]][, 2] < p$y + p$h / 2 + 2)
        }, logical(1)))
      }, numeric(1)))
      crossings <- 0
      if (length(em) > 1L) for (i in seq_len(length(em) - 1L)) for (j in (i + 1L):length(em)) {
        a <- em[[i]]$pts; b <- em[[j]]$pts
        ax1 <- a[-nrow(a), 1]; ay1 <- a[-nrow(a), 2]; adx <- diff(a[, 1]); ady <- diff(a[, 2])
        bx1 <- b[-nrow(b), 1]; by1 <- b[-nrow(b), 2]; bdx <- diff(b[, 1]); bdy <- diff(b[, 2])
        na <- length(ax1)
        side_a <- function(px, py) outer(adx, py) - adx * ay1 - outer(ady, px) + ady * ax1
        side_b <- function(px, py) outer(py, bdx) - rep(bdx * by1, each=na) - outer(px, bdy) + rep(bdy * bx1, each=na)
        o1 <- sign(side_a(bx1, by1)); o2 <- sign(side_a(bx1 + bdx, by1 + bdy))
        o3 <- sign(side_b(ax1, ay1)); o4 <- sign(side_b(ax1 + adx, ay1 + ady))
        crossings <- crossings + sum(o1 * o2 < 0 & o3 * o4 < 0)
      }
      close_ends <- 0
      if (length(em) > 1L) {
        endp <- do.call(rbind, lapply(em, function(e) rbind(c(e$x1, e$y1), c(e$x2, e$y2))))
        dd <- as.matrix(dist(endp))
        same <- outer(rep(seq_along(em), each=2), rep(seq_along(em), each=2), "==")
        close_ends <- sum((dd < 15 & !same)[upper.tri(dd)])
      }
      through * 1000 + crossings * 300 + close_ends * 120
    }
    edge_meta <- draw_edges()
    if (!is.null(grid_layout)) {
      pick <- 1L
      best_cost <- if (length(grid_layout$cands) > 1L) drawn_cost(edge_meta) else 0
      if (best_cost > 0) {
        first <- list(nodes=node_pos, w=canvas_w, h=canvas_h, em=edge_meta)
        for (k in seq_along(grid_layout$cands)[-1]) {
          cand <- grid_layout$cands[[k]]
          node_pos <- cand$nodes; canvas_w <- cand$width; canvas_h <- cand$height
          em <- draw_edges()
          cost <- drawn_cost(em)
          if (cost < best_cost) {
            pick <- k; best_cost <- cost
            first <- list(nodes=node_pos, w=canvas_w, h=canvas_h, em=em)
            if (!cost) break
          }
        }
        node_pos <- first$nodes; canvas_w <- first$w; canvas_h <- first$h; edge_meta <- first$em
      }
      if (is.null(selected_whs) && (!provisional || !model_has_revisions())) grid_layout$remember(grid_layout$cands[[pick]]$row)
    }
    for (i in seq_along(edge_meta)) {
      e <- edge_meta[[i]]
      if (is.null(e$q)) next
      for (k in 1:2) {
        node_id <- if (k == 1L) e$from_id else e$to_id
        p <- node_pos[[node_id]]
        others <- do.call(rbind, lapply(edge_meta[-i], function(o) {
          rbind(if (identical(o$from_id, node_id)) c(o$x1, o$y1), if (identical(o$to_id, node_id)) c(o$x2, o$y2))
        }))
        if (is.null(others)) next
        pt <- box_exit(p, e$q[[1]], e$q[[2]], 0)
        near <- sqrt((others[, 1] - pt[[1]])^2 + (others[, 2] - pt[[2]])^2)
        if (min(near) >= 20) next
        j <- which.min(near)
        if (abs(pt[[1]] - (p$x - p$w / 2)) < 0.5 || abs(pt[[1]] - (p$x + p$w / 2)) < 0.5) {
          away <- if (pt[[2]] >= others[j, 2]) 1 else -1
          pt[[2]] <- min(p$y + p$h / 2 - 4, max(p$y - p$h / 2 + 4, others[j, 2] + away * 20))
        } else {
          away <- if (pt[[1]] >= others[j, 1]) 1 else -1
          pt[[1]] <- min(p$x + p$w / 2 - 6, max(p$x - p$w / 2 + 6, others[j, 1] + away * 20))
        }
        toward_q <- c(e$q[[1]] - pt[[1]], e$q[[2]] - pt[[2]])
        pt <- pt + toward_q / max(1e-9, sqrt(sum(toward_q^2))) * (if (k == 1L) 6 else 8)
        if (k == 1L) { e$x1 <- pt[[1]]; e$y1 <- pt[[2]] } else { e$x2 <- pt[[1]]; e$y2 <- pt[[2]] }
      }
      e$pts <- bezier_points(e$x1, e$y1, e$q[[1]], e$q[[2]], e$x2, e$y2)
      e$d <- paste0("M ", round(e$x1, 2), " ", round(e$y1, 2),
        " Q ", round(e$q[[1]], 2), " ", round(e$q[[2]], 2),
        " ", round(e$x2, 2), " ", round(e$y2, 2))
      edge_meta[[i]] <- e
    }
    if (length(edge_meta)) {
      box_list <- function(lst) list(
        x1 = vapply(lst, function(o) o$x1, numeric(1)), x2 = vapply(lst, function(o) o$x2, numeric(1)),
        y1 = vapply(lst, function(o) o$y1, numeric(1)), y2 = vapply(lst, function(o) o$y2, numeric(1)))
      boxes_hit <- function(b, bx) !(b$x2 < bx$x1 | b$x1 > bx$x2 | b$y2 < bx$y1 | b$y1 > bx$y2)
      boxes_area <- function(b, bx) {
        w <- pmax(0, pmin(b$x2, bx$x2) - pmax(b$x1, bx$x1))
        h <- pmax(0, pmin(b$y2, bx$y2) - pmax(b$y1, bx$y1))
        w * h
      }
      seg_rows <- function(pts) {
        n <- nrow(pts)
        if (n < 2L) return(matrix(numeric(0), 0, 8))
        x1 <- pts[-n, 1]; y1 <- pts[-n, 2]; x2 <- pts[-1, 1]; y2 <- pts[-1, 2]
        cbind(x1, y1, x2, y2, pmin(x1, x2), pmax(x1, x2), pmin(y1, y2), pmax(y1, y2))
      }
      segs_hit_box <- function(s, b) {
        res <- logical(nrow(s))
        near <- which(!(s[, 5] > b$x2 | s[, 6] < b$x1 | s[, 7] > b$y2 | s[, 8] < b$y1))
        if (!length(near)) return(res)
        x1 <- s[near, 1]; y1 <- s[near, 2]; x2 <- s[near, 3]; y2 <- s[near, 4]
        inside <- (x1 >= b$x1 & x1 <= b$x2 & y1 >= b$y1 & y1 <= b$y2) |
          (x2 >= b$x1 & x2 <= b$x2 & y2 >= b$y1 & y2 <= b$y2)
        dx <- x2 - x1; dy <- y2 - y1
        tl <- (b$x1 - x1) / dx; yl <- y1 + tl * dy
        tr <- (b$x2 - x1) / dx; yr <- y1 + tr * dy
        tt <- (b$y1 - y1) / dy; xt <- x1 + tt * dx
        tb <- (b$y2 - y1) / dy; xb <- x1 + tb * dx
        side <- (dx != 0 & ((tl >= 0 & tl <= 1 & yl >= b$y1 & yl <= b$y2) | (tr >= 0 & tr <= 1 & yr >= b$y1 & yr <= b$y2))) |
          (dy != 0 & ((tt >= 0 & tt <= 1 & xt >= b$x1 & xt <= b$x2) | (tb >= 0 & tb <= 1 & xb >= b$x1 & xb <= b$x2)))
        res[near] <- inside | (!is.na(side) & side)
        res
      }
      segs_dist <- function(s, px, py) {
        x1 <- s[, 1]; y1 <- s[, 2]; x2 <- s[, 3]; y2 <- s[, 4]
        dx <- x2 - x1; dy <- y2 - y1
        len_sq <- dx^2 + dy^2
        t <- pmin(1, pmax(0, ((px - x1) * dx + (py - y1) * dy) / len_sq))
        d <- sqrt((px - (x1 + t * (x2 - x1)))^2 + (py - (y1 + t * (y2 - y1)))^2)
        ifelse(len_sq == 0, sqrt((px - x1)^2 + (py - y1)^2), d)
      }
      edge_label_candidates <- function() {
        cands <- expand.grid(
          t=c(0.50, 0.46, 0.54, 0.42, 0.58, 0.38, 0.62, 0.34, 0.66, 0.30, 0.70, 0.26, 0.74,
              0.22, 0.78, 0.18, 0.82, 0.14, 0.86, 0.10, 0.90),
          norm=c(18, -18, 30, -30, 44, -44, 0, 58, -58, 72, -72, 86, -86),
          KEEP.OUT.ATTRS=FALSE
        )
        cands$base_score <- abs(cands$t - 0.50) * 160 +
          abs(cands$norm) * 3 +
          ifelse(abs(cands$norm) > 58, (abs(cands$norm) - 58)^2 * 10, 0) +
          ifelse(abs(cands$norm) > 72, (abs(cands$norm) - 72)^2 * 40, 0)
        cands[order(cands$base_score), ]
      }
      cands <- edge_label_candidates()
      cand_t <- cands$t
      cand_norm <- cands$norm
      cand_base <- cands$base_score
      edge_segs <- lapply(edge_meta, function(e) seg_rows(e$pts))
      seg_all <- do.call(rbind, edge_segs)
      seg_edge <- rep(seq_along(edge_segs), vapply(edge_segs, nrow, integer(1)))
      edge_lens <- lapply(edge_meta, function(e) polyline_lengths(e$pts))
      score_label_candidate <- function(e, j, idx, occ, placed_bx) {
        w_half <- e$label_w / 2
        h_half <- e$label_h / 2
        pt <- polyline_point(e$pts, cand_t[j], edge_lens[[idx]])
        cx <- pt$x + cand_norm[j] * pt$nx
        cy <- pt$y + cand_norm[j] * pt$ny
        cx_cl <- min(max(cx, w_half + 8), canvas_w - w_half - 8)
        cy_cl <- min(max(cy, h_half + 8), canvas_h - h_half - 8)
        bounds_shift <- sqrt((cx - cx_cl)^2 + (cy - cy_cl)^2)
        b <- box_for(cx_cl, cy_cl, e$label_w, e$label_h, pad=3)
        own <- edge_segs[[idx]]
        on_line <- any(segs_hit_box(own, box_for(cx_cl, cy_cl, e$label_w, e$label_h, pad=-4)))
        node_hits <- boxes_hit(b, occ)
        node_area <- sum(boxes_area(b, occ))
        label_hits <- boxes_hit(b, placed_bx)
        label_area <- if (length(placed_bx$x1)) sum(boxes_area(b, placed_bx)) else 0
        arrowhead_hit <- overlaps(b, box_for(e$x2, e$y2, 34, 34, pad=0))
        target_dist <- sqrt((cx_cl - e$x2)^2 + (cy_cl - e$y2)^2)
        target_clearance <- sqrt((e$label_w / 2)^2 + (e$label_h / 2)^2) + 22
        target_pen <- if (target_dist < target_clearance) {
          120000 + (target_clearance - target_dist)^2 * 250
        } else 0
        hit <- segs_hit_box(seg_all, b)
        unrelated_edge_hits <- length(unique(seg_edge[hit & seg_edge != idx]))
        own_dist <- min(segs_dist(own, cx_cl, cy_cl))
        own_line_cover <- any(segs_hit_box(own, b)) && abs(cand_norm[j]) < 12
        detached_pen <- if (own_dist > 72) {
          (own_dist - 72)^2 * 220
        } else if (own_dist > 58) {
          (own_dist - 58)^2 * 30
        } else 0
        score <- cand_base[j] +
          sum(node_hits) * 10000000 + node_area * 1600 +
          sum(label_hits) * 350000 + label_area * 1800 +
          unrelated_edge_hits * 120000 +
          (if (arrowhead_hit) 350000 else 0) +
          target_pen +
          (if (own_line_cover) 1200 else 0) +
          detached_pen +
          (if (on_line) 0 else 3000000) +
          bounds_shift * 12000
        list(x=cx_cl, y=cy_cl - (e$label_h / 2 - 15), b=b, score=score, on_line=on_line,
             node_overlap=sum(node_hits), label_overlap=sum(label_hits),
             edge_overlap=unrelated_edge_hits, arrowhead_hit=arrowhead_hit,
             target_dist=target_dist, target_clearance=target_clearance,
             own_dist=own_dist)
      }

      occupied <- box_list(lapply(node_pos, function(p) box_for(p$x, p$y, p$w, p$h, pad=6)))
      placed <- list()
      ord <- order(vapply(edge_meta, function(e) e$y, numeric(1)),
                   vapply(edge_meta, function(e) e$x, numeric(1)))

      for (idx in ord) {
        e <- edge_meta[[idx]]
        placed_bx <- box_list(placed)
        best <- list(x=e$x, y=e$y, b=box_for(e$x, e$y + e$label_h / 2 - 15, e$label_w, e$label_h, pad=3), score=Inf)
        for (j in seq_along(cand_t)) {
          scored <- score_label_candidate(e, j, idx, occupied, placed_bx)
          if (scored$score < best$score) best <- scored
          if (scored$node_overlap == 0 && scored$label_overlap == 0 &&
              scored$edge_overlap == 0 && !scored$arrowhead_hit &&
              scored$target_dist >= scored$target_clearance &&
              scored$own_dist <= 58 && scored$on_line) break
        }

        placed[[length(placed) + 1L]] <- best$b
        edge_meta[[idx]]$x <- best$x
        edge_meta[[idx]]$y <- best$y
        edge_meta[[idx]]$label_box <- best$b
        edge_meta[[idx]]$label_on_line <- isTRUE(best$on_line)
      }
      for (pass in 1:3) {
        label_ok <- vapply(seq_along(edge_meta), function(i) {
          e <- edge_meta[[i]]
          isTRUE(e$label_on_line) && !any(vapply(edge_meta[-i], function(o) overlaps(e$label_box, o$label_box), logical(1)))
        }, logical(1))
        redo <- which(!label_ok)
        if (!length(redo)) break
        for (idx in redo) {
          e <- edge_meta[[idx]]
          others <- box_list(lapply(edge_meta[-idx], function(o) o$label_box))
          best <- list(score=Inf)
          for (j in seq_along(cand_t)) {
            scored <- score_label_candidate(e, j, idx, occupied, others)
            if (scored$score < best$score) best <- scored
          }
          if (is.finite(best$score)) {
            edge_meta[[idx]]$x <- best$x
            edge_meta[[idx]]$y <- best$y
            edge_meta[[idx]]$label_box <- best$b
            edge_meta[[idx]]$label_on_line <- isTRUE(best$on_line)
          }
        }
      }
    }
    marker_id <- paste0("arrowhead_", gsub("[^A-Za-z0-9_-]+", "_", diagram_id))
    arrow_lines <- lapply(edge_meta, function(e) {
      colored <- nchar(e$verdict_color %||% "") > 0
      tags$path(d=e$d, fill="none", stroke=if (colored) e$verdict_color else "#4d5766",
        `stroke-width`=if (colored) "2" else "1.3",
        `stroke-linecap`="round", `stroke-linejoin`="round",
        `marker-end`=paste0("url(#", marker_id, if (colored) paste0("_", sub("#", "", e$verdict_color)), ")"))
    })
    arrow_labels <- lapply(edge_meta, function(e) {
      wh_counts_tspan <- if (e$show_counts) wh_counts_tspans(e$counts) else NULL
      clickable <- !plain && !is.null(e$wh) && nchar(e$wh$id %||% "") && !identical(e$wh$live, FALSE)
      just_link <- plain && !is.null(e$wh) && nchar(e$wh$id %||% "") && !identical(e$wh$live, FALSE)
      tags$g(class=paste("diagram-arrow-label", if (plain) "plain", if (just_link) "just-link"),
        `data-wh-id`=if (!plain && !is.null(e$wh) && !identical(e$wh$live, FALSE)) e$wh$id else NULL,
        `data-just-wh-id`=if (just_link) display_id(e$wh) else NULL,
        tabindex=if (clickable || just_link) "0" else NULL, role=if (clickable || just_link) "button" else NULL,
        `aria-label`=if (clickable) paste0(display_id(e$wh), ", ", e$direction %||% "",
          if (nchar(e$verdict %||% "")) paste0(", ", e$verdict) else "",
          if (e$show_counts) paste0(": ", wh_counts_tooltip(e$counts)) else "")
          else if (just_link) paste0("Show the justification of ", display_id(e$wh)) else NULL,
        if (!is.null(e$wh) && e$show_counts)
          tags$title(paste0(display_id(e$wh), ": ", wh_counts_tooltip(e$counts))) else NULL,
        transform=paste0("translate(", round(e$x, 2), " ", round(e$y, 2), ")"),
        tags$rect(x=-round(e$label_w / 2, 1), y=-15, width=round(e$label_w, 1), height=e$label_h,
          onclick=if (clickable) paste0("whPathwayLabelClick(event,this,", js_quote(e$wh$id), ",'','','');return false;") else NULL),
        tags$text(
          verdict_label_tspan(e$direction, e$verdict, e$verdict_color, x=0, dy="-4"),
          if (!is.null(e$wh)) {
            tags$tspan(x=0, dy="11",
              paste0("(", display_id(e$wh), ")"),
              wh_counts_tspan
            )
          } else NULL,
          if (nchar(e$line3 %||% "")) tags$tspan(x=0, dy="11", fill="#6b6b6b", `font-style`="italic", e$line3) else NULL
        )
      )
    })
    nodes <- lapply(vars, function(v) {
      p <- node_pos[[v]]
      fill <- if (identical(p$role, "factor")) "#eef7ff" else "#eeeeee"
      stroke <- if (identical(p$role, "factor")) "#7db7e8" else "#bdbdbd"
      txt_col <- if (identical(p$role, "factor")) "#174b74" else "#444"
      text_lines <- lapply(seq_along(p$lines), function(i) {
        dy <- if (length(p$lines) == 1) 0 else if (length(p$lines) == 2) -7.5 else -15
        tags$tspan(x=p$x, dy=if (i == 1) dy else 15, p$lines[i])
      })
      tags$g(class=paste("diagram-node map-node", p$role),
        tags$rect(x=round(p$x - p$w / 2, 1), y=round(p$y - p$h / 2, 1),
          width=round(p$w, 1), height=round(p$h, 1), rx=5,
          fill=fill, stroke=stroke, `stroke-width`=1.5,
          `stroke-dasharray`=if (!provisional && identical(var_origin(v), "emergent")) "5,3" else NULL),
        do.call(tags$text, c(list(x=p$x, y=p$y, class="diagram-node-text", fill=txt_col), text_lines)))
    })
    canvas_h <- canvas_h + 24
    viewbox_str <- paste("0 0", canvas_w, canvas_h)
    svg_style <- if (layout_mode %in% c("sparse", "simple")) "min-width:0;" else NULL

    div(class="concept-diagram",
      `data-diagram-name`=if (!is.null(selected_whs)) paste0("conceptual_diagram_", paste(vapply(whs, `[[`, "", "id"), collapse="_")) else NULL,
      if (!hide_header) div(style="display:flex; justify-content:space-between; align-items:center; margin-bottom: 8px;",
        h5(class="code-panel-head", title="Click to fold or unfold", style="margin:0;",
          fold_btn(tags$span(class="code-panel-arrow"), "Conceptual diagram")),
        diagram_download_menu_ui()
      ) else div(style="display:flex; justify-content:flex-end; margin-bottom:8px;",
        diagram_download_menu_ui()),
      div(class="code-panel-body", div(class="concept-map-canvas",
        tags$svg(class=paste("diagram-arrow-svg", paste0("diagram-layout-", layout_mode)),
          viewBox=viewbox_str, width=canvas_w, height=canvas_h, style=svg_style,
          preserveAspectRatio="xMinYMin meet",
          tags$defs(lapply(c("#4d5766", setdiff(unlist(lapply(edge_meta, function(e) e$verdict_color)), "")), function(col)
            tags$marker(id=paste0(marker_id, if (col != "#4d5766") paste0("_", sub("#", "", col))),
              markerWidth="8", markerHeight="8",
              refX="7", refY="4", orient="auto", markerUnits="userSpaceOnUse",
              tags$path(d="M 0 0 L 8 4 L 0 8 z", fill=col)))),
          arrow_lines,
          nodes,
          arrow_labels,
          if (!bare) wh_legend_svg(canvas_h - 10, keys = c(
            if (any(vapply(vars, function(v) identical(var_origin(v), "emergent"), logical(1))))
              list(list(kind = "border", label = "emergent variable")))))),
      if (!length(links)) p(em("Add relationships to draw arrows."), style="color:#6b6b6b;") else NULL)
    )
  }

  wh_hidden_edges <- function(wh) {
    rv$wh_diagram_hidden_edges[[wh$key %||% ""]] %||% character(0)
  }

  wh_visible_edges <- function(wh) {
    edges <- wh_diagram_edges(wh, wh$id %||% "", rv$segs, rv$ac, rv$fc, rv$wh_assignments)
    hidden <- wh_hidden_edges(wh)
    if (!length(hidden)) return(edges)
    edges <- edges[!vapply(edges, function(e) e$key %in% hidden, logical(1))]
    wh_diagram_visible_ax_out(edges, hidden)
  }

  wh_diagram_wrap_label <- function(txt, width = 18) {
    lines <- strwrap(txt %||% "", width = width)
    if (!length(lines)) lines <- txt
    if (length(lines) > 3) lines <- c(lines[1], lines[2], paste(lines[-(1:2)], collapse = " "))
    lines
  }

  wh_diagram_make_node <- function(label, x, y, role, min_h = NULL, min_w = NULL) {
    lines <- wh_diagram_wrap_label(label)
    w <- min(200, max(100, max(nchar(lines)) * 7.2 + 24))
    h <- 28 + (length(lines) - 1) * 14
    if (!is.null(min_w) && min_w > w) w <- min_w
    if (!is.null(min_h) && min_h > h) h <- min_h
    list(label = label, x = x, y = y, w = w, h = h, lines = lines, role = role)
  }


  wh_diagram_edge_counts <- function(wh_id, edge, wh = NULL) {
    if (is.null(wh)) wh <- wh_by_id(wh_id)
    if (identical(edge$type, "fc_out"))
      return(wh_total_counts(wh_id, rv$wh_assignments))
    fc <- if (identical(edge$type, "ax_out")) edge$fc %||% "" else edge$to %||% ""
    wh_axial_counts(wh_id, edge$from, fc, rv$segs, rv$ac, rv$fc, rv$wh_assignments)
  }

  wh_diagram_sort_ax_edges <- function(ax_edges, wh_id, wh) {
    if (!length(ax_edges)) return(ax_edges)
    scored <- lapply(ax_edges, function(e) {
      counts <- wh_diagram_edge_counts(wh_id, e, wh)
      list(edge = e, total = sum(counts),
        supports = counts[["supports"]])
    })
    ord <- order(
      -vapply(scored, function(x) x$total, numeric(1)),
      -vapply(scored, function(x) x$supports, numeric(1)),
      vapply(scored, function(x) x$edge$from, character(1)))
    lapply(scored[ord], function(x) x$edge)
  }

  wh_diagram_visible_ax_out <- function(edges, hidden) {
    ax_fc_keys <- vapply(Filter(function(e) identical(e$type, "ax_fc"), edges),
      function(e) e$key, character(1))
    hidden_ax_fc <- hidden[hidden %in% ax_fc_keys]
    hidden_ax <- character(0)
    if (length(hidden_ax_fc)) {
      hidden_ax <- vapply(hidden_ax_fc, function(k) {
        sub("^ax_fc:", "", k)
      }, character(1), USE.NAMES = FALSE)
    }
    Filter(function(e) {
      if (!identical(e$type, "ax_out")) return(TRUE)
      fc <- e$fc %||% ""
      pair_key <- paste0(e$from, "|", fc)
      !e$key %in% hidden && !pair_key %in% hidden_ax
    }, edges)
  }

  wh_diagram_svg_ui <- function(wh_id, show_other = FALSE, pathway_filter = NULL, display_id = NULL,
                                allowed_fcs = NULL, marker_prefix = "") {
    wh <- wh_by_id(wh_id)
    if (is.null(wh)) return(NULL)
    display_id <- display_id %||% wh$id
    edges <- wh_visible_edges(wh)
    if (!length(edges)) {
      return(p(em("No coded evidence for this working hypothesis yet."),
        style = "color:#6b6b6b;font-size:12px;"))
    }
    wh_from <- wh$from %||% ""
    fc_key <- wh_fc_key_for(wh_from, rv$fc)
    outcomes <- isolate(rv$outcomes %||% character(0))
    fac_names <- isolate(rv$fac_names %||% character(0))
    is_ff <- wh_target_is_factor(wh, outcomes, fac_names)
    all_ax <- wh_diagram_sort_ax_edges(
      Filter(function(e) identical(e$type, "ax_fc"), edges), wh_id, wh)
    primary_ax <- wh_diagram_sort_ax_edges(
      wh_diagram_primary_ax_edges(
        all_ax, wh_from, rv$fc, is_ff, wh_id, rv$segs, rv$ac, rv$wh_assignments),
      wh_id, wh)
    secondary_ax <- if (isTRUE(show_other))
      wh_diagram_secondary_ax_edges(all_ax, primary_ax, fc_key, rv$fc) else list()
    if (!is.null(allowed_fcs)) secondary_ax <- Filter(function(e)
      wh_fc_key_for(e$to %||% "", rv$fc) %in% allowed_fcs, secondary_ax)
    ax_edges <- c(primary_ax, secondary_ax)
    ax_out_edges <- Filter(function(e) identical(e$type, "ax_out"), edges)
    fc_out_edges <- Filter(function(e) {
      identical(e$type, "fc_out") &&
        identical(wh_fc_key_for(e$from %||% "", rv$fc), fc_key)
    }, edges)
    connected_fcs <- wh_diagram_connected_fcs(ax_edges, fc_out_edges)
    fc_order <- if (isTRUE(show_other)) {
      wh_diagram_fc_order(wh, connected_fcs)
    } else {
      fc <- fc_key
      if (nchar(fc) && (fc %in% connected_fcs || is_ff)) fc else character(0)
    }
    n_primary <- length(primary_ax)
    n_secondary <- length(secondary_ax)
    n_ax <- length(ax_edges)
    ax_spacing <- 62
    gap_from_line <- 36
    n_above <- floor(n_primary / 2)
    n_below <- n_primary - n_above
    content_above <- if (n_above > 0L) gap_from_line + n_above * ax_spacing else 0
    content_below <- if (n_below > 0L) gap_from_line + n_below * ax_spacing else 0
    top_pad <- 50L
    y_main <- top_pad + content_above + 34
    primary_ys <- c(
      if (n_above > 0L) y_main - gap_from_line - ((n_above:1) - 0.5) * ax_spacing else numeric(0),
      if (n_below > 0L) y_main + gap_from_line + ((1:n_below) - 0.5) * ax_spacing else numeric(0)
    )
    bottom_primary_y <- if (n_primary > 0L) max(primary_ys) else y_main
    secondary_base <- bottom_primary_y + gap_from_line + ax_spacing * 0.5
    secondary_ys <- if (n_secondary > 0L)
      secondary_base + ((1:n_secondary) - 0.5) * ax_spacing else numeric(0)
    axial_ys <- c(primary_ys, secondary_ys)
    canvas_w <- 960L
    canvas_h <- max(220L, as.integer(y_main + content_below + 50))
    if (n_secondary > 0L)
      canvas_h <- max(canvas_h, as.integer(max(secondary_ys) + 90))
    col_sel_x <- 150
    col_ax_x <- 500
    col_out_x <- 820
    axial_nodes <- lapply(seq_along(ax_edges), function(i) {
      wh_diagram_make_node(ax_edges[[i]]$from, col_ax_x, axial_ys[[i]], "axial")
    })
    outcome_nm <- if (length(fc_out_edges)) fc_out_edges[[1]]$to %||% "" else wh$to %||% ""
    to_role <- if (nchar(outcome_nm) && outcome_nm %in% outcomes) "outcome"
      else if (nchar(outcome_nm) && outcome_nm %in% fac_names) "factor" else "outcome"
    default_out_h <- 44
    out_min_h <- if (n_ax > 0L) {
      min(default_out_h * 2, max(default_out_h, n_ax * 13 + 18))
    } else default_out_h
    out_node <- if (nchar(outcome_nm))
      wh_diagram_make_node(outcome_nm, col_out_x, y_main, to_role, min_h = out_min_h) else NULL
    if (!is.null(out_node))
      canvas_h <- max(canvas_h, as.integer(out_node$y + out_node$h / 2 + 50))
    fc_nodes <- setNames(vector("list", length(fc_order)), fc_order)
    if (length(fc_order)) {
      if (nchar(fc_key) && fc_key %in% fc_order)
        fc_nodes[[fc_key]] <- wh_diagram_make_node(fc_key, col_sel_x, y_main, "factor")
      if (isTRUE(show_other)) {
        others <- setdiff(fc_order, fc_key)
        for (fc in others) {
          idx <- which(vapply(ax_edges, function(e) identical(e$to %||% "", fc), logical(1)))
          if (!length(idx)) next
          fc_y <- mean(vapply(idx, function(i) axial_ys[[i]], numeric(1)))
          fc_nodes[[fc]] <- wh_diagram_make_node(fc, col_sel_x, fc_y, "factor")
        }
        drawn <- names(Filter(Negate(is.null), fc_nodes))
        ys <- vapply(fc_nodes[drawn], function(n) n$y, numeric(1))
        new_ys <- spread_boxes_y(ys, vapply(fc_nodes[drawn], function(n) n$h, numeric(1)))
        if (fc_key %in% drawn) new_ys <- new_ys + ys[[fc_key]] - new_ys[[fc_key]]
        for (fc in drawn) {
          fc_nodes[[fc]]$y <- new_ys[[fc]]
          canvas_h <- max(canvas_h, as.integer(new_ys[[fc]] + fc_nodes[[fc]]$h / 2 + 50))
        }
      }
    }
    port_right <- function(n) list(x = n$x + n$w / 2, y = n$y)
    port_left <- function(n) list(x = n$x - n$w / 2, y = n$y)
    port_left_at <- function(n, y) {
      y_min <- n$y - n$h / 2 + 8
      y_max <- n$y + n$h / 2 - 8
      list(x = n$x - n$w / 2, y = max(y_min, min(y_max, y)))
    }
    marker_thin <- paste0(marker_prefix, "wh_arrow_thin_", gsub("[^A-Za-z0-9_-]+", "_", wh_id))
    marker_thick <- paste0(marker_prefix, "wh_arrow_thick_", gsub("[^A-Za-z0-9_-]+", "_", wh_id))
    edge_dirs <- rv$wh_diagram_edge_dirs
    wh_default_dir <- wh$direction %||% ""
    build_label_g <- function(meta, counts, direction, thick = FALSE,
                              path_ax = "", path_fc = "", path_to = "", active = FALSE,
                              verdict = "", verdict_color = "") {
      show_counts <- sum(counts) > 0
      direction <- trimws(direction %||% "")
      line1 <- direction
      if (nchar(verdict)) line1 <- paste(line1, "\u00B7", verdict)
      line2_len <- nchar(display_id) + 2L + if (show_counts) 1L + nchar(wh_counts_text(counts)) else 0L
      max_len <- max(if (nchar(line1)) nchar(line1) else 0L, line2_len)
      label_w <- max(44, max_len * 6.2 + 12)
      label_h <- if (nchar(line1)) 30 else 18
      wh_counts_tspan <- if (show_counts) wh_counts_tspans(counts) else NULL
      lbl_class <- paste("diagram-arrow-label",
        if (thick) "wh-thick-label" else "wh-pathway-label",
        if (active) "wh-pathway-active" else "")
      onclick_js <- paste0(
        "whPathwayLabelClick(event,this,",
        js_quote(wh$id), ",", js_quote(path_ax), ",",
        js_quote(path_fc), ",", js_quote(path_to), ");return false;")
      tags$g(class = lbl_class,
        `data-wh-id` = wh$id,
        tabindex = "0", role = "button",
        `aria-label` = paste0(display_id, ", ", direction, if (nchar(verdict)) paste0(", ", verdict) else "",
          if (nchar(path_ax)) paste0(", through ", path_ax) else "",
          if (show_counts) paste0(": ", wh_counts_tooltip(counts)) else ""),
        if (show_counts) tags$title(paste0(display_id, ": ", wh_counts_tooltip(counts))) else NULL,
        `data-wh-path-ax` = if (nchar(path_ax)) path_ax else NULL,
        `data-wh-path-fc` = if (nchar(path_fc)) path_fc else NULL,
        `data-wh-path-to` = if (nchar(path_to)) path_to else NULL,
        transform = paste0("translate(", round(meta$lx, 2), " ", round(meta$ly, 2), ")"),
        tags$rect(x = -round(label_w / 2, 1), y = -round(label_h / 2, 1),
          width = round(label_w, 1), height = label_h,
          onclick = onclick_js,
          `data-wh-path-ax` = if (nchar(path_ax)) path_ax else NULL,
          `data-wh-path-fc` = if (nchar(path_fc)) path_fc else NULL,
          `data-wh-path-to` = if (nchar(path_to)) path_to else NULL),
        tags$text(
          if (nchar(line1)) verdict_label_tspan(direction, verdict, verdict_color,
            x = 0, dy = if (show_counts || nchar(display_id)) -4 else 0) else NULL,
          tags$tspan(x = 0, dy = if (nchar(line1)) 11 else 0,
            paste0("(", display_id, ")"), wh_counts_tspan)
        ))
    }
    path_active <- function(path_ax, path_fc, thick = FALSE) {
      if (is.null(pathway_filter)) return(isTRUE(thick))
      if (!identical(pathway_filter$wh_id %||% "", wh_id)) return(FALSE)
      if (isTRUE(thick)) {
        return(!nchar(pathway_filter$axial %||% "") &&
          identical(pathway_filter$fc %||% "", path_fc %||% ""))
      }
      identical(pathway_filter$axial %||% "", path_ax %||% "") &&
        identical(pathway_filter$fc %||% "", path_fc %||% "")
    }
    dashed_lines <- list()
    thin_meta <- list()
    thick_meta <- NULL
    for (i in seq_along(ax_edges)) {
      e <- ax_edges[[i]]
      src_fc <- wh_fc_key_for(e$to %||% "", rv$fc)
      fc_node <- fc_nodes[[src_fc]]
      ax_node <- axial_nodes[[i]]
      if (is.null(fc_node) || is.null(ax_node)) next
      p1 <- port_right(fc_node)
      p2 <- port_left(ax_node)
      dashed_lines[[length(dashed_lines) + 1L]] <- list(
        d = paste0("M ", round(p1$x, 1), " ", round(p1$y, 1),
          " L ", round(p2$x, 1), " ", round(p2$y, 1)))
    }
    ax_out_by_pair <- setNames(ax_out_edges, vapply(ax_out_edges, function(e) {
      paste0(e$from, "\x1e", e$fc %||% "")
    }, character(1)))
    out_port_ys <- if (!is.null(out_node) && n_ax > 0L)
      diagram_spread_port_ys(out_node, vapply(axial_nodes, function(n) n$y, numeric(1)),
                             min_sep = 14, passes = 10L) else numeric(0)
    for (i in seq_along(ax_edges)) {
      e <- ax_edges[[i]]
      ax_node <- axial_nodes[[i]]
      out_e <- ax_out_by_pair[[paste0(e$from, "\x1e", e$to)]]
      if (is.null(out_e) && is_ff) {
        for (fc_try in unique(c(fc_key, e$to, wh_from))) {
          hit <- ax_out_by_pair[[paste0(e$from, "\x1e", fc_try)]]
          if (!is.null(hit)) { out_e <- hit; break }
        }
      }
      if (is.null(ax_node) || is.null(out_e) || is.null(out_node)) next
      p1 <- port_right(ax_node)
      p2 <- port_left_at(out_node, out_port_ys[[i]])
      counts <- wh_diagram_edge_counts(wh_id, out_e, wh)
      direction <- wh_diagram_edge_dir(edge_dirs, out_e$key, wh_default_dir)
      thin_meta[[length(thin_meta) + 1L]] <- list(
        d = paste0("M ", round(p1$x, 1), " ", round(p1$y, 1),
          " L ", round(p2$x, 1), " ", round(p2$y, 1)),
        lx = (p1$x + p2$x) / 2, ly = (p1$y + p2$y) / 2 - 8,
        counts = counts, direction = direction,
        path_ax = e$from, path_fc = wh_fc_key_for(e$to %||% "", rv$fc), path_to = out_e$to)
    }
    if (!is.null(out_node) && length(fc_out_edges)) {
      e <- fc_out_edges[[1L]]
      fc_node <- fc_nodes[[e$from]]
      if (!is.null(fc_node)) {
        counts <- wh_total_counts(wh_id, rv$wh_assignments)
        direction <- wh_diagram_edge_dir(edge_dirs, e$key, wh_default_dir)
        p1 <- port_right(fc_node)
        p2 <- port_left(out_node)
        thick_meta <- list(
          d = paste0("M ", round(p1$x, 1), " ", round(p1$y, 1),
            " L ", round(p2$x, 1), " ", round(p2$y, 1)),
          lx = (p1$x + p2$x) / 2, ly = y_main,
          counts = counts, direction = direction, edge = e)
      }
    }
    dashed_svg <- lapply(dashed_lines, function(e) {
      tags$path(d = e$d, fill = "none", stroke = "#9aa5b5", `stroke-width` = "1.2",
        `stroke-linecap` = "round", `stroke-dasharray` = "5,4")
    })
    thin_svg <- lapply(thin_meta, function(e) {
      tags$path(d = e$d, fill = "none", stroke = "#4d5766", `stroke-width` = "1.3",
        `stroke-linecap` = "round", `marker-end` = paste0("url(#", marker_thin, ")"))
    })
    thick_color <- if (nchar(wh_verdict_color(wh))) wh_verdict_color(wh) else "#2c5282"
    thick_svg <- if (!is.null(thick_meta)) {
      tags$path(d = thick_meta$d, fill = "none", stroke = thick_color, `stroke-width` = "3.2",
        `stroke-linecap` = "round", `stroke-linejoin` = "round",
        `marker-end` = paste0("url(#", marker_thick, ")"))
    } else NULL
    thin_labels <- lapply(thin_meta, function(e) {
      build_label_g(e, e$counts, e$direction, thick = FALSE,
        path_ax = e$path_ax %||% "", path_fc = e$path_fc %||% "", path_to = e$path_to %||% "",
        active = path_active(e$path_ax, e$path_fc, thick = FALSE))
    })
    thick_label <- if (!is.null(thick_meta)) {
      e <- thick_meta$edge
      build_label_g(thick_meta, thick_meta$counts, thick_meta$direction, thick = TRUE,
        path_ax = "", path_fc = e$from %||% "", path_to = e$to %||% "",
        active = path_active("", e$from %||% "", thick = TRUE),
        verdict = wh_verdict_label(wh), verdict_color = wh_verdict_color(wh))
    } else NULL
    node_svg <- function(n) {
      fill <- switch(n$role,
        axial = "#e8f4fc", factor = "#eef7ff", outcome = "#eeeeee", "#f2f2f2")
      stroke <- switch(n$role,
        axial = "#90caf9", factor = "#7db7e8", outcome = "#bdbdbd", "#bbb")
      txt_col <- switch(n$role,
        axial = "#1565c0", factor = "#174b74", outcome = "#444", "#333")
      text_lines <- lapply(seq_along(n$lines), function(i) {
        dy <- if (length(n$lines) == 1) 0 else if (length(n$lines) == 2) -7 else -14
        tags$tspan(x = n$x, dy = if (i == 1) dy else 14, n$lines[i])
      })
      tags$g(class = paste("diagram-node map-node", n$role),
        tags$rect(x = round(n$x - n$w / 2, 1), y = round(n$y - n$h / 2, 1),
          width = round(n$w, 1), height = round(n$h, 1), rx = 5,
          fill = fill, stroke = stroke, `stroke-width` = 1.5),
        do.call(tags$text, c(list(x = n$x, y = n$y, class = "diagram-node-text", fill = txt_col), text_lines)))
    }
    nodes <- c(
      lapply(Filter(Negate(is.null), fc_nodes), node_svg),
      lapply(axial_nodes, node_svg),
      if (!is.null(out_node)) list(node_svg(out_node)) else list()
    )
    canvas_h <- canvas_h + 24
    viewbox_str <- paste("0 0", canvas_w, canvas_h)
    svg_el <- tags$svg(class = "diagram-arrow-svg diagram-layout-wh",
      viewBox = viewbox_str, width = canvas_w, height = canvas_h,
      style = "min-width:0;", preserveAspectRatio = "xMinYMin meet",
      tags$defs(
        tags$marker(id = marker_thin, markerWidth = "8", markerHeight = "8",
          refX = "7", refY = "4", orient = "auto", markerUnits = "userSpaceOnUse",
          tags$path(d = "M 0 0 L 8 4 L 0 8 z", fill = "#4d5766")),
        tags$marker(id = marker_thick, markerWidth = "10", markerHeight = "10",
          refX = "9", refY = "5", orient = "auto", markerUnits = "userSpaceOnUse",
          tags$path(d = "M 0 0 L 10 5 L 0 10 z", fill = thick_color))),
      dashed_svg, thin_svg, thick_svg, nodes, thin_labels, thick_label,
      wh_legend_svg(canvas_h - 10, keys = if (length(dashed_svg))
        list(list(kind = "line", label = paste(if (two_level()) lv("ic") else "axial", "code under its", lv("fc"), "code"), stroke = "#9aa5b5", dash = "5,4"))))
    tags$div(class = "concept-map-canvas wh-diagram-canvas",
      style = sprintf("min-height:%dpx;", max(360L, as.integer(canvas_h + 16L))),
      svg_el)
  }

  wh_diagram_link_rows_ui <- function(wh_id, show_other = FALSE, allowed_fcs = NULL, id_prefix = "") {
    wh <- wh_by_id(wh_id)
    if (is.null(wh)) return(NULL)
    edges <- wh_visible_edges(wh)
    if (!length(edges)) return(NULL)
    wh_from <- wh$from %||% ""
    fc_key <- wh_fc_key_for(wh_from, rv$fc)
    outcomes <- isolate(rv$outcomes %||% character(0))
    fac_names <- isolate(rv$fac_names %||% character(0))
    is_ff <- wh_target_is_factor(wh, outcomes, fac_names)
    ax_fc_edges <- Filter(function(e) identical(e$type, "ax_fc"), edges)
    if (!isTRUE(show_other)) {
      all_ax <- wh_diagram_sort_ax_edges(ax_fc_edges, wh_id, wh)
      ax_fc_edges <- wh_diagram_primary_ax_edges(
        all_ax, wh_from, rv$fc, is_ff, wh_id, rv$segs, rv$ac, rv$wh_assignments)
    } else if (!is.null(allowed_fcs)) {
      primary_keys <- vapply(wh_diagram_primary_ax_edges(wh_diagram_sort_ax_edges(ax_fc_edges, wh_id, wh),
        wh_from, rv$fc, is_ff, wh_id, rv$segs, rv$ac, rv$wh_assignments), function(e) e$key %||% "", "")
      ax_fc_edges <- Filter(function(e) (e$key %||% "") %in% primary_keys ||
        wh_fc_key_for(e$to %||% "", rv$fc) %in% allowed_fcs, ax_fc_edges)
    }
    ax_out_edges <- Filter(function(e) identical(e$type, "ax_out"), edges)
    fc_out_edges <- Filter(function(e) {
      identical(e$type, "fc_out") &&
        identical(wh_fc_key_for(e$from %||% "", rv$fc), fc_key)
    }, edges)
    ax_fc_sorted <- wh_diagram_sort_ax_edges(ax_fc_edges, wh_id, wh)
    outcome <- wh$to %||% ""
    ax_out_by_key <- setNames(ax_out_edges, vapply(ax_out_edges, function(e) e$key, character(1)))
    link_edges <- list()
    for (e in ax_fc_sorted) {
      fc_for_out <- if (is_ff) fc_key else e$to
      k <- paste0("ax_out:", e$from, "|", fc_for_out, "|", outcome)
      if (!is.null(ax_out_by_key[[k]])) {
        link_edges[[length(link_edges) + 1L]] <- ax_out_by_key[[k]]
      } else if (is_ff) {
        k2 <- paste0("ax_out:", e$from, "|", e$to, "|", outcome)
        if (!is.null(ax_out_by_key[[k2]])) link_edges[[length(link_edges) + 1L]] <- ax_out_by_key[[k2]]
      }
    }
    link_edges <- c(link_edges, fc_out_edges)
    edge_dirs <- rv$wh_diagram_edge_dirs
    wh_default_dir <- wh$direction %||% ""
    header <- div(class = "link-row link-row-head",
      div(class = "link-col-label", "From variable"),
      div(class = "link-col-label", "Relationship direction"),
      div(class = "link-col-label", "To variable"),
      div(class = "link-col-label", ""))
    rows <- lapply(link_edges, function(e) {
      dir <- wh_diagram_edge_dir(edge_dirs, e$key, wh_default_dir)
      del_btn <- tags$button(class = "btn btn-xs btn-default link-delete wh-diagram-link-del",
        title = if (identical(e$type, "ax_out"))
          paste0("Hide this ", if (two_level()) paste(lv("ic"), "code") else "axial", " pathway from the diagram")
        else "Hide this link from the diagram",
        `data-wh-id` = wh_id, `data-edge-key` = e$key, HTML("&times;"))
      dir_opts <- LINK_DIRS
      if (nchar(dir) && !dir %in% dir_opts) dir_opts <- c(dir_opts, dir)
      dir_select <- div(
        class = "wh-diagram-dir-wrap",
        `data-wh-id` = wh_id,
        `data-edge-key` = e$key,
        selectizeInput(
          paste0(id_prefix, wh_diag_dir_input_id(wh_id, e$key)), NULL,
          choices = c(setNames("", ""), setNames(dir_opts, dir_opts)),
          selected = dir,
          options = list(create = TRUE, placeholder = "Select or type a relationship..."),
          width = "100%"
        )
      )
      div(class = "link-row",
        div(class = "wh-diagram-link-label", e$from),
        dir_select,
        div(class = "wh-diagram-link-label", e$to),
        del_btn)
    })
    div(class = "wh-diagram-links",
      h6("Relationships"),
      header, rows)
  }

  wh_diagram_panel_ui <- function(wh_id, show_other = FALSE, pathway_filter = NULL, display_id = NULL) {
    div(class = "wh-diagram-panel concept-diagram", `data-wh-id` = wh_id,
      div(class = "wh-diagram-dl", style = "display:flex; justify-content:flex-end; margin-bottom:8px;",
        diagram_download_menu_ui()),
      wh_diagram_svg_ui(wh_id, show_other, pathway_filter, display_id),
      wh_diagram_link_rows_ui(wh_id, show_other))
  }

  wh_diagram_selected_whs <- function(whs = t6_whs()) {
    Filter(function(w) w$key %in% rv$wh_diagram_keys, whs)
  }

  sel_wh_pick_ui <- function(whs, renumber) {
    ids <- vapply(whs, `[[`, "", "id")
    pick <- rv$sel_wh_pick
    if (!pick %in% ids) pick <- ids[[1]]
    i <- match(pick, ids)
    did <- if (renumber) paste0("WH", i) else pick
    allowed <- unique(unlist(lapply(whs, function(w) c(wh_fc_key_for(w$from %||% "", rv$fc), wh_fc_key_for(w$to %||% "", rv$fc)))))
    allowed <- allowed[nzchar(allowed)]
    hide <- isTRUE(input$sel_wh_hide_other)
    chips <- lapply(seq_along(whs), function(k) {
      on <- identical(ids[[k]], pick)
      tags$button(type = "button", class = paste("wh-diagram-chip sel-wh-pick-chip", if (on) "active"),
        `aria-pressed` = tolower(as.character(on)), `data-wh-id` = ids[[k]], if (renumber) paste0("WH", k) else ids[[k]])
    })
    div(class = "wh-diagram-panel concept-diagram sel-wh-diagram", `data-wh-id` = pick,
      `data-diagram-name` = paste0("wh_diagram_", did),
      div(class = "sel-wh-pick-row",
        div(class = "wh-diagram-chips", chips),
        div(class = "sel-wh-pick-tools",
          tags$label(class = "checkbox-inline sel-wh-hide-label",
            tags$input(type = "checkbox", class = "data-view-cb sel-wh-hide-other", checked = if (hide) "checked"),
            tags$span("Hide other linked codes")),
          div(class = "wh-diagram-dl", diagram_download_menu_ui()))),
      wh_diagram_svg_ui(pick, !hide, rv$wh_pathway_filter, did, allowed_fcs = allowed, marker_prefix = "sel_"),
      wh_diagram_link_rows_ui(pick, !hide, allowed_fcs = allowed, id_prefix = "sel_"))
  }

  wh_diagram_multiple_ui <- function(whs) {
    wh_view <- identical(input$sel_wh_view, "wh")
    matrix_view <- identical(input$sel_wh_view, "matrix")
    if (!length(whs)) return(p(if (wh_view) "Select WHs above to draw their WH diagram." else
      if (matrix_view) "Select WHs above to see their attributes table and negative cases." else
      "Select WHs above to draw their conceptual diagram."))
    renumber <- isTRUE(input$wh_diagram_renumber)
    if (wh_view) return(sel_wh_pick_ui(whs, renumber))
    dids <- setNames(if (renumber) paste0("WH", seq_along(whs)) else vapply(whs, `[[`, "", "id"), vapply(whs, `[[`, "", "key"))
    if (matrix_view) return(evidence_matrix_view(whs, dids, "sel_matrix_attr"))
    div(class = "wh-diagram-panel",
      h5("Conceptual diagram for selected WHs"),
      diagram_ui("selected_whs", hide_header = TRUE, provisional = t6_provisional(), selected_whs = whs, renumber = renumber),
      if (!t6_provisional()) revisions_table_ui(whs, dids))
  }

  wh_set_current <- function(whs = t6_whs()) {
    sel <- vapply(wh_diagram_selected_whs(whs), `[[`, "", "key")
    if (!length(sel)) return(NULL)
    all_keys <- vapply(whs, `[[`, "", "key")
    renumber <- isTRUE(input$wh_diagram_renumber)
    Find(function(x) setequal(intersect(x$keys, all_keys), sel) && identical(isTRUE(x$renumber), renumber), rv$wh_diagram_sets)
  }

  wh_sets_bar <- function(whs) {
    sets <- rv$wh_diagram_sets
    hit <- wh_set_current(whs)
    div(class = "wh-set-bar",
      tags$select(class = "wh-set-select", `aria-label` = "Saved WH sets",
        onchange = "if (this.value) Shiny.setInputValue('wh_set_load', this.value, {priority: 'event'})",
        tags$option(value = "", if (length(sets)) "Saved WH sets" else "No saved WH sets"),
        lapply(sets, function(x) tags$option(value = x$name,
          selected = if (identical(x$name, hit$name)) "selected", x$name))),
      tags$button(type = "button", class = "btn btn-default btn-sm",
        disabled = if (!length(wh_diagram_selected_whs(whs))) "disabled",
        onclick = "Shiny.setInputValue('wh_set_save', Date.now(), {priority: 'event'})", "Save set\u2026"),
      if (!is.null(hit)) tags$button(type = "button", class = "btn btn-default btn-sm", `data-name` = hit$name,
        onclick = "Shiny.setInputValue('wh_set_delete', this.dataset.name, {priority: 'event'})", "Delete set"))
  }

  SEL_WH_VIEWS <- c("Conceptual diagram" = "conceptual", "WH diagram" = "wh", "Attributes table and negative cases" = "matrix")
  selected_conceptual_section_ui <- function(whs = t6_whs()) {
    if (!length(whs)) return(p(em("Add relationships in Conceptual model to choose working hypotheses.")))
    chips <- lapply(whs, function(wh) {
      active <- wh$key %in% rv$wh_diagram_keys
      tags$button(`aria-pressed` = tolower(as.character(active)),
        class = if (active) "wh-diagram-chip active" else "wh-diagram-chip", type = "button",
        `data-wh-id` = wh$id, wh$id)
    })
    div(class = "wh-diagram-section new-conceptual-section",
      wh_sets_bar(whs),
      div(class = "wh-diagram-chips", chips),
      tags$ul(class = "nav nav-tabs sel-wh-view-tabs", role = "tablist",
        lapply(SEL_WH_VIEWS, function(v) {
          on <- identical(input$sel_wh_view %||% "conceptual", v)
          tags$li(class = if (on) "active", role = "presentation",
            tags$a(href = "#", role = "tab", `data-sel-view` = v, `aria-selected` = tolower(as.character(on)),
              names(which(SEL_WH_VIEWS == v))))
        })),
      wh_diagram_multiple_ui(wh_diagram_selected_whs(whs)))
  }

  wh_diagram_section_ui <- function(show_other = FALSE, pathway_filter = NULL, whs = rv$working_hypotheses) {
    rv$wh_order_rev
    rv$wh_diagram_edge_dirs
    rv$wh_diagram_hidden_edges
    if (!length(whs)) {
      return(p(em("Add relationships in Conceptual model to create working hypotheses and their diagrams."),
        style = "color:#6b6b6b;font-size:12px;"))
    }
    wh_id <- rv$wh_diagram_sel %||% ""
    if (!wh_id %in% vapply(whs, function(w) w$id %||% "", "")) wh_id <- whs[[1]]$id %||% ""
    chips <- lapply(whs, function(wh) {
      active <- identical(wh_id, wh$id)
      cls <- if (active) "wh-diagram-chip active" else "wh-diagram-chip"
      tags$button(`aria-pressed` = tolower(as.character(active)), class = cls, type = "button", `data-wh-id` = wh$id, wh$id)
    })
    div(class = "wh-diagram-section",
      div(class = "wh-diagram-chips", chips),
      if (nchar(wh_id)) wh_diagram_panel_ui(wh_id, show_other, pathway_filter) else NULL)
  }

  output$conceptual_diagram_ui <- renderUI(diagram_ui("setup", hide_header = TRUE, plain = TRUE))
  output$setup_provisional_ui <- renderUI(diagram_ui("setup_provisional", hide_header = TRUE, provisional = TRUE, plain = TRUE))
  is_deductive <- function() identical(rv$analysis_approach %||% "", "deductive")
  t6_provisional <- function() is_deductive() && identical(input$t6_model_tab, "provisional")
  t6_whs <- function() if (t6_provisional()) provisional_current_whs() else rv$working_hypotheses
  t2_provisional_only <- function() is_deductive() && identical(input$t2_model_tab, "provisional") && isTRUE(model_has_revisions())
  t2_whs <- function() if (t2_provisional_only()) provisional_current_whs() else rv$working_hypotheses
  model_tabs_state <- NULL
  observe({
    deductive <- is_deductive()
    revised <- deductive && isTRUE(model_has_revisions())
    state <- paste(deductive, revised, rv$project_name %||% "")
    if (identical(state, model_tabs_state)) return()
    model_tabs_state <<- state
    shinyjs::runjs(paste0("$('body').toggleClass('show-model-tabs', ", tolower(revised), ");"))
    updateTabsetPanel(session, "t2_model_tab", selected = if (deductive && !revised) "provisional" else "revised")
    updateTabsetPanel(session, "t6_model_tab", selected = "revised")
  })
  observe({
    ids <- if (t2_provisional_only()) Filter(function(id) identical(var_origin(id), "emergent"),
      c(rv$fac_ids[seq_len(rv$n_fac)], rv$outc_ids[seq_len(rv$n_outc)])) else character(0)
    keys <- if (t2_provisional_only()) vapply(provisional_source()$whs, function(w) w$now_key %||% w$key %||% "", "") else character(0)
    session$sendCustomMessage("prov_hide_vars", list(ids = as.list(ids), on = t2_provisional_only(), keys = as.list(keys)))
  })
  output$model_record_ui <- renderUI({
    if (!is_deductive()) return(NULL)
    rec <- rv$model_record
    if (is.null(rec)) return(div(class="model-record-bar",
      actionButton("record_model", tagList(icon("camera"), " Record provisional model"), class="btn-model-record"),
      tags$span(class="model-record-status", "Not recorded yet")))
    n_v <- length(rec$variables); n_w <- length(rec$whs)
    div(class="model-record-bar",
      tags$span(class="model-record-status done", icon("circle-check"), paste0(" Provisional model recorded ", log_time_text(rec$time), ": ",
        n_v, " variable", if (n_v == 1L) "" else "s", ", ", n_w, " WH", if (n_w == 1L) "" else "s")),
      actionButton("record_model", tagList(icon("camera"), " Record again"), class="btn-model-record again"))
  })
  do_record_model <- function() {
    if (!length(provisional_links())) {
      showNotification("Add a relationship between provisional variables before recording.", type = "warning", duration = 4)
      return(invisible(FALSE))
    }
    again <- !is.null(rv$model_record)
    rv$model_record <- c(list(time = Sys.time()), provisional_snapshot())
    add_log(paste0("Recorded the provisional model", if (again) " again" else "", " (", length(rv$model_record$variables),
      " variables, ", length(rv$model_record$whs), " WHs)."))
    rv$dirty <- TRUE
    invisible(TRUE)
  }
  observeEvent(input$record_model, {
    rec <- rv$model_record
    if (is.null(rec)) { do_record_model(); return() }
    showModal(modalDialog(title = "Record the provisional model again?",
      p(paste0("This replaces the copy recorded ", log_time_text(rec$time), ".")),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_record_model", "Record again", class = "btn-primary")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_record_model, {
    if (isTRUE(do_record_model())) removeModal()
  }, ignoreInit = TRUE)

  output$working_hypotheses_ui <- renderUI({
    rv$wh_order_rev
    whs <- t2_whs()
    if (!length(whs)) return(NULL)
    filtered <- t2_provisional_only()
    div(class="wh-list",
      h5(class="code-panel-head", title="Click to fold or unfold", fold_btn(tags$span(class="code-panel-arrow"), "Working hypotheses")),
      div(class="code-panel-body", lapply(whs, function(wh) {
        key_token <- URLencode(wh$key %||% "", reserved=TRUE)
        if (filtered) return(div(class="wh-row",
          tags$span(class="wh-text", tags$span(class="wh-id", paste0(wh$id, ":")), " ", wh$text)))
        div(class="wh-row", `data-wh-reorder-key`=key_token,
          tags$span(class="wh-drag-handle", title="Drag to reorder", "\u22ee\u22ee"),
          tags$button(class="wh-remove", title="Remove this working hypothesis",
            onclick=paste0("Shiny.setInputValue('delete_wh','", he(wh$id), "',{priority:'event'});"),
            HTML("&times;")),
          tags$span(class="wh-text", tags$span(class="wh-id", paste0(wh$id, ":")), " ", wh_full_text(wh),
            wh_model_tags(wh)))
      }))
    )
  })
  wh_model_tags <- function(wh) {
    tags$span(class="wh-model-tags",
      if (wh_is_expanded(wh)) tags$span(class="wh-verdict-tag expanded", "Expanded"),
      wh_relation_tag(wh))
  }
  log_time_text <- function(t) tryCatch(paste(day_text(t), format(as.POSIXct(t), "%H:%M")), error = function(e) as.character(t))
  log_day_text <- function(t) tryCatch(day_text(t), error = function(e) "Undated")
  log_clock_text <- function(t) tryCatch(format(as.POSIXct(t), "%H:%M"), error = function(e) as.character(t))
  log_wh_link <- function(sid, wid, status, old) {
    what <- excerpt_log_label(code_index()$seg_by_id[[sid]], rv$intv)
    add_log_merged(paste0("link:", sid, ":", wid), function(last) {
      was <- if (is.null(last)) old else last$was
      if (identical(was, status)) return(NULL)
      list(was = was, action = if (!nzchar(status)) paste0("Unlinked ", what, " from ", wid, ".")
        else if (!nzchar(was)) paste0("Linked ", what, " to ", wid, ": ", status, ".")
        else paste0("Changed ", what, " on ", wid, ": ", was, " to ", status, "."))
    })
  }
  log_wh_memo <- function(sid, wid, memo, old) {
    what <- excerpt_log_label(code_index()$seg_by_id[[sid]], rv$intv)
    add_log_merged(paste0("memo:", sid, ":", wid), function(last) {
      was <- if (is.null(last)) old else last$was
      if (identical(was, memo)) return(NULL)
      list(was = was, action = paste0(if (!nzchar(memo)) "Removed the WH memo on "
        else if (!nzchar(was)) "Added a WH memo on " else "Edited the WH memo on ", what, ", ", wid, "."))
    })
  }
  wh_log_prev <- NULL
  observe({
    whs <- rv$working_hypotheses
    cur <- setNames(vapply(whs, function(w) w$text %||% "", ""), vapply(whs, function(w) w$id %||% "", ""))
    if (is.null(wh_log_prev) || isTRUE(isolate(rv$restoring)) || isTRUE(isolate(rv$setup_locked))) {
      wh_log_prev <<- cur
      return()
    }
    added <- cur[!cur %in% wh_log_prev]; removed <- wh_log_prev[!wh_log_prev %in% cur]
    isolate({
      if (length(added) == 1 && length(removed) == 1)
        add_log_merged(paste0("wh:", names(added)), function(last) {
          was <- if (is.null(last)) unname(removed) else last$was
          if (identical(was, unname(added))) return(NULL)
          list(was = was, action = paste0("Changed ", names(added), ": \u201C", was, "\u201D to \u201C", unname(added), "\u201D"))
        })
      else {
        for (i in seq_along(removed)) add_log(paste0("Removed a working hypothesis: \u201C", removed[[i]], "\u201D"))
        for (i in seq_along(added)) add_log(paste0("Added ", names(added)[i], ": \u201C", added[[i]], "\u201D"))
      }
    })
    wh_log_prev <<- cur
  })
  AUDIT_SHOWN <- 200L
  audit_pick <- function(cur, prev) {
    cur <- cur %||% character(0)
    if (!length(cur)) return("all")
    if ("all" %in% cur && length(cur) > 1) return(if ("all" %in% prev) setdiff(cur, "all") else "all")
    cur
  }
  audit_prev <- "all"
  observeEvent(input$audit_type, {
    want <- audit_pick(input$audit_type, audit_prev)
    audit_prev <<- want
    if (!setequal(want, input$audit_type %||% character(0)))
      updateCheckboxGroupInput(session, "audit_type", selected = want)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  output$audit_trail_ui <- renderUI({
    lg <- rv$log
    n <- length(lg)
    idx <- rev(seq_len(n))
    types <- vapply(lg, audit_category, "")
    is_dec <- types == "decision"
    pick <- input$audit_type %||% "all"
    if (!"all" %in% pick) idx <- idx[types[idx] %in% pick]
    m <- length(idx)
    idx <- idx[seq_len(min(m, AUDIT_SHOWN))]
    type_count <- function(ty, one, many = one) {
      k <- sum(types == ty)
      if (k) paste0(k, " ", if (k == 1) one else many)
    }
    parts <- c(type_count("decision", "decision", "decisions"), type_count("model", "verdicts and model"),
      type_count("evidence", "evidence"), type_count("codes", "codes"), type_count("data", "data"))
    days <- vapply(idx, function(i) log_day_text(lg[[i]]$time), "")
    audit_row <- function(i) {
      e <- lg[[i]]; dec <- is_dec[i]
      div(class=paste("audit-row", if (dec) "decision"),
        tags$span(class="audit-time", log_clock_text(e$time)),
        tags$span(class="audit-action", if (dec) tags$b("Decision: "), e$action %||% ""),
        if (dec && !is.null(e$edited)) tags$span(class="audit-edited", paste0("(edited ", log_time_text(e$edited), ")")),
        if (dec) tags$button(type="button", class="audit-edit", `data-index`=i, "Edit"),
        if (nchar(e$why %||% "")) div(class="audit-why", paste0("Why: ", e$why)))
    }
    tagList(
      p(class="audit-count", paste0(n, if (n == 1) " entry" else " entries",
        if (length(parts)) paste0(": ", paste(parts, collapse = ", ")))),
      if (!m) p(em(if (n) "Nothing here yet." else "Nothing logged yet."), style="color:#6b6b6b;") else
        div(class="audit-list", lapply(unique(days), function(dy) tagList(
          div(class="audit-day", dy), lapply(idx[days == dy], audit_row)))),
      if (m > AUDIT_SHOWN) p(style="color:#6b6b6b;font-size:12px;",
        paste0("Showing the latest ", AUDIT_SHOWN, " of ", m, ". The Word export lists all ", n, ".")))
  })
  pending_decision_edit <- NULL
  observeEvent(input$audit_edit, {
    i <- suppressWarnings(as.integer(input$audit_edit$index %||% NA))
    if (is.na(i) || i < 1L || i > length(rv$log) || !identical(rv$log[[i]]$kind, "decision")) return()
    pending_decision_edit <<- i
    showModal(modalDialog(title = paste0("Edit decision (", log_time_text(rv$log[[i]]$time), ")"),
      textAreaInput("decision_edit_text", "What you decided", value = rv$log[[i]]$action %||% "", rows = 3, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_decision_edit", "Save", class = "btn-primary")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_decision_edit, {
    i <- pending_decision_edit
    if (is.null(i) || i > length(rv$log) || !identical(rv$log[[i]]$kind, "decision")) { removeModal(); return() }
    what <- trimws(input$decision_edit_text %||% "")
    if (!nchar(what)) { showNotification("Write the decision, or press Cancel.", type = "warning"); return() }
    if (!identical(what, rv$log[[i]]$action %||% "")) {
      lg <- rv$log
      lg[[i]]$action <- what
      lg[[i]]$edited <- Sys.time()
      rv$log <- lg
      rv$dirty <- TRUE
    }
    pending_decision_edit <<- NULL
    removeModal()
  }, ignoreInit = TRUE)
  observeEvent(input$add_decision, {
    showModal(modalDialog(title = "Add a decision",
      textAreaInput("decision_what", "What you decided", rows = 3, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_decision", "Add", class = "btn-primary")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_decision, {
    what <- trimws(input$decision_what %||% "")
    if (!nchar(what)) { showNotification("Write what you decided first.", type = "warning"); return() }
    add_log(what, why = "")
    rv$dirty <- TRUE
    removeModal()
  }, ignoreInit = TRUE)
  observeEvent(input$delete_wh, {
    id <- input$delete_wh %||% ""
    if (!nchar(id)) return()
    wh <- Find(function(w) identical(w$id %||% "", id), rv$working_hypotheses)
    if (is.null(wh)) return()
    push_history()
    target <- link_key(wh)
    keep <- Filter(function(x) !identical(link_key(x), target), current_links())
    rv$n_links <- length(keep)
    rv$link_from_vals <- pad_links(vapply(keep, function(x) x$from_id %||% "", character(1)))
    rv$link_dir_vals  <- pad_links(vapply(keep, function(x) x$direction %||% "", character(1)))
    rv$link_to_vals   <- pad_links(vapply(keep, function(x) x$to_id %||% "", character(1)))
    for (i in seq_len(length(rv$link_from_vals))) {
      updateSelectInput(session, paste0("link_from_", i), selected=rv$link_from_vals[i] %||% "")
      updateSelectInput(session, paste0("link_dir_", i),  selected=rv$link_dir_vals[i] %||% "")
      updateSelectInput(session, paste0("link_to_", i),   selected=rv$link_to_vals[i] %||% "")
    }
    rv$hidden_wh_keys <- setdiff(rv$hidden_wh_keys, target)
    rv$wh_order_keys <- setdiff(rv$wh_order_keys, target)
    rv$var_links <- keep
    rv$link_row_last <- keep
    rv$link_inputs_pending <- TRUE
    rv$link_reload <- isolate(rv$link_reload) + 1L
    reconcile_working_hypotheses()
    rv$dirty <- TRUE
    push_state(session, rv)
  }, ignoreInit=TRUE)
  observeEvent(input$wh_reorder, {
    keys <- vapply(rv$working_hypotheses, `[[`, character(1), "key")
    ids <- vapply(rv$working_hypotheses, `[[`, character(1), "id")
    key_by_id <- setNames(keys, ids)
    lookup_key <- function(id) {
      out <- key_by_id[id]
      if (!length(out) || is.na(out)) "" else unname(out)
    }
    lookup_token <- function(x) {
      x <- x %||% ""
      if (!nchar(x)) return("")
      URLdecode(x)
    }
    payload_vec <- function(x) {
      if (is.null(x) || !length(x)) return(character(0))
      out <- unlist(x, use.names=FALSE)
      out <- as.character(out)
      out[!is.na(out) & nchar(out) > 0]
    }
    just <- input$wh_reorder$justifications %||% list()
    if (length(just)) {
      for (token in names(just)) {
        k <- lookup_token(token)
        if (nchar(k)) rv$wh_justifications[[k]] <- just[[token]] %||% ""
      }
    }
    order_text <- input$wh_reorder$order_text %||% ""
    order_tokens <- if (nchar(order_text)) {
      strsplit(order_text, "\n", fixed=TRUE)[[1]]
    } else {
      payload_vec(input$wh_reorder$order_tokens)
    }
    if (length(order_tokens)) {
      new_keys <- vapply(order_tokens, lookup_token, character(1), USE.NAMES=FALSE)
      new_keys <- new_keys[!is.na(new_keys) & nchar(new_keys) > 0]
      apply_working_hypothesis_order(new_keys)
      return()
    }
    drag_key <- input$wh_reorder$drag_key %||% ""
    drop_key <- input$wh_reorder$drop_key %||% ""
    if (!nchar(drag_key)) drag_key <- lookup_token(input$wh_reorder$drag_key_token %||% "")
    if (!nchar(drop_key)) drop_key <- lookup_token(input$wh_reorder$drop_key_token %||% "")
    if (!nchar(drag_key)) drag_key <- lookup_key(input$wh_reorder$drag_id %||% "")
    if (!nchar(drop_key)) drop_key <- lookup_key(input$wh_reorder$drop_id %||% "")
    if (!nchar(drag_key) || !nchar(drop_key) || identical(drag_key, drop_key) ||
        !drag_key %in% keys || !drop_key %in% keys) return()
    ordered <- keys[keys != drag_key]
    drop_pos <- match(drop_key, ordered)
    after_pos <- if (identical(input$wh_reorder$drop_position %||% "before", "after")) drop_pos else drop_pos - 1L
    apply_working_hypothesis_order(append(ordered, drag_key, after=after_pos))
  }, ignoreInit=TRUE)


  facs_r <- reactive(sapply(seq_len(rv$n_fac), function(i) input[[paste0("f",i)]] %||% ""))

  held_rename_notice <- ""
  sync_selective_codes <- function(facs) {
    if (all(!nchar(trimws(facs))) && length(isolate(rv$fac_names))) return(invisible(NULL))
    ids <- isolate(rv$fac_ids)
    known <- isolate(rv$fc_by_fac)
    facs <- vapply(seq_along(facs), function(i) held_name(facs[i], isolate(rv$fac_vals[i]), ids[i]), "")
    has_content <- function(nm) {
      rec <- isolate(rv$fc[[nm]])
      length(rec$axials) > 0 || nchar(trimws(rec$memo %||% "")) > 0
    }
    for (i in seq_along(facs)) {
      id <- ids[i]
      new_nm <- trimws(facs[i])
      old_nm <- known[[id]] %||% ""
      if (!nchar(new_nm)) {
        if (nchar(old_nm) && !has_content(old_nm)) known[[id]] <- NULL
        next
      }
      if (nchar(old_nm) && old_nm != new_nm && !is.null(isolate(rv$fc[[old_nm]]))) {
        if (is.null(isolate(rv$fc[[new_nm]]))) {
          fc_now <- isolate(rv$fc)
          names(fc_now)[names(fc_now) == old_nm] <- new_nm
          rv$fc <- fc_now
          rv$axial_archive <- archive_rename_selective(isolate(rv$axial_archive), old_nm, new_nm)
        memo_rename_code("fc", old_nm, new_nm)
        } else if (has_content(old_nm)) {
          notice <- paste0(old_nm, "\035", new_nm)
          if (!identical(held_rename_notice, notice)) {
            held_rename_notice <<- notice
            showNotification(paste0("A ", lv("fc"), " code named \u201C", new_nm, "\u201D already exists. \u201C", old_nm,
              "\u201D keeps its codes until this variable has a different name."), type = "warning", duration = 6)
          }
          next
        }
      } else if (is.null(isolate(rv$fc[[new_nm]]))) {
        rv$fc[[new_nm]] <- list(axials=character(0))
      }
      known[[id]] <- new_nm
    }
    new_nms   <- trimws(facs)
    valid_nms <- new_nms[nchar(new_nms) > 0]
    keep_nms  <- unique(c(valid_nms, unlist(known[ids[seq_along(facs)]], use.names = FALSE)))
    for (n in names(rv$fc)) {
      if (!n %in% keep_nms) rv$fc[[n]] <- NULL
    }
    rv$fc_by_fac <- known
    rv$fac_names <- valid_nms
    invisible(NULL)
  }
  facs_delayed <- debounce(facs_r, 800)
  observe({
    if (isTRUE(rv$restoring)) return()
    if (!restore_inputs_ready()) return()
    facs     <- facs_delayed()
    if (!identical(facs, facs_r())) return()
    if (all(!nchar(trimws(facs))) && length(isolate(rv$fac_names))) return()
    sync_selective_codes(facs)
    push_state(session, rv)
  })

  output$wh_justifications_ui <- renderUI({
    rv$wh_order_rev
    whs <- t2_whs()
    if (!length(whs)) return(NULL)
    just_rows <- function(x) {
      x <- x %||% ""
      max(2L, length(strsplit(x, "\n", fixed=TRUE)[[1]]))
    }
    div(class="wh-just-container",
      h5(class="code-panel-head", title="Click to fold or unfold", fold_btn(tags$span(class="code-panel-arrow"), "Working hypothesis justifications")),
      div(class="code-panel-body", lapply(whs, function(wh) {
        safe_key <- gsub("[^A-Za-z0-9]", "_", wh$key)
        key_token <- URLencode(wh$key %||% "", reserved=TRUE)
        val <- isolate(rv$wh_justifications[[wh$key]]) %||% ""
        input_id <- paste0("wh_just_", safe_key)
        wh_text <- trimws(sub("[.]+$", "", wh_full_text(wh)))
        div(class="wh-just-item", `data-just-wh-id`=wh$id,
          tags$label(class="wh-just-label", `for`=input_id,
            tags$b(paste0(wh$id, ":")), paste0(" ", wh_text)),
          tags$textarea(id=input_id, class="form-control wh-just-textarea",
            rows=just_rows(val), `data-wh-just-key`=key_token,
            placeholder=if (wh_from_coding(wh)) "Which excerpts and comparisons led to this WH; literature you found afterwards."
              else "Why you expect this, with sources. Optional: a rival explanation; what you bring to it.",
            val),
          div(class="wh-just-relations", wh_relation_controls(wh), wh_rival_controls(wh))
        )
      }))
    )
  })

  observe({
    req(rv$working_hypotheses)
    keys <- vapply(rv$working_hypotheses, `[[`, character(1), "key")
    changed <- FALSE
    for (k in keys) {
      safe_key <- gsub("[^A-Za-z0-9]", "_", k)
      new_val <- input[[paste0("wh_just_", safe_key)]]
      if (!is.null(new_val)) {
        old_val <- isolate(rv$wh_justifications[[k]]) %||% ""
        if (!identical(old_val, new_val)) {
          isolate(push_history(paste0("just:", k)))
          rv$wh_justifications[[k]] <- new_val
          changed <- TRUE
        }
      }
    }
    if (changed) rv$dirty <- TRUE
  })

  observeEvent(input$ufiles, {
    req(input$ufiles)
    showNotification("Set optional name/folder, then click Add uploaded file(s).", type="message", duration=2)
  }, ignoreInit=TRUE)
  observeEvent(input$data_attrs_open, {
    rv$attr_panel <- ""
    showModal(modalDialog(title = tagList(icon("tags"), " Data attributes"),
      p(class="attr-help", "Attributes describe each data item, such as age group or site. ",
        "They group the rows of the Attributes table (Evidence tab) and go to the CSV and Word exports."),
      div(class="attr-layout",
        div(class="attr-main", uiOutput("data_attrs_table"), uiOutput("data_attrs_missing")),
        uiOutput("data_attrs_body")),
      footer = modalButton("Done"), easyClose = TRUE, size = "l"))
  }, ignoreInit = TRUE)
  attr_counts <- function(attr) {
    v <- vapply(names(rv$intv), function(nm) item_attr(nm, attr), "")
    table(factor(v[nchar(v) > 0]))
  }
  output$data_attrs_table <- renderUI({
    defs <- rv$attr_defs
    items <- unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names = FALSE)
    add_btn <- tags$button(type="button", class="attr-add-col", "+ Add attribute")
    if (!length(items)) return(tagList(p(class="attr-help", em("Add data first; each data item gets a row here.")), add_btn))
    div(class="attr-grid-wrap", tags$table(class="attr-grid",
      tags$thead(tags$tr(tags$th("Data item"),
        lapply(seq_along(defs), function(i) tags$th(
          tags$button(type="button", class="attr-col-btn", `data-index`=i, `data-attr`=defs[[i]]$name,
            `data-values`=as.character(jsonlite::toJSON(as.character(defs[[i]]$values))), `aria-haspopup`="menu", `aria-label`=paste0(defs[[i]]$name, ": categories, rename or delete"),
            title="Categories, rename or delete", defs[[i]]$name, tags$span(class="attr-col-caret", `aria-hidden`="true", "\u25BE")))),
        tags$th(class="attr-add-th", add_btn))),
      tags$tbody(lapply(items, function(nm) tags$tr(tags$th(nm), lapply(defs, function(d) {
        v <- isolate(item_attr(nm, d$name))
        tags$td(class=paste("attr-td", if (!nchar(v)) "attr-missing"),
          tags$input(type="text", class="attr-cell form-control input-sm", autocomplete="off", spellcheck="false",
            `data-item`=nm, `data-attr`=d$name, `data-prev`=v, value=v, placeholder="missing",
            `aria-label`=paste0(d$name, " of ", nm), `aria-autocomplete`="list"))
      }), tags$td(class="attr-add-td"))))))
  })
  output$data_attrs_missing <- renderUI({
    defs <- rv$attr_defs
    items <- names(rv$intv)
    if (!length(defs) || !length(items)) return(NULL)
    lines <- unlist(lapply(defs, function(d) {
      n <- sum(!nzchar(vapply(items, function(nm) item_attr(nm, d$name), "")))
      if (n) paste0(n, if (n == 1) " data item has" else " data items have", " no ", d$name, ".")
    }))
    if (length(lines)) div(class="attr-missing-note", lapply(lines, div))
  })
  output$data_attrs_body <- renderUI({
    i <- attr_def_index(rv$attr_panel %||% "")
    if (is.na(i)) return(NULL)
    d <- rv$attr_defs[[i]]
    n <- attr_counts(d$name)
    div(class="attr-cat-panel", `data-attr`=d$name,
      div(class="attr-cat-head", tags$b(paste0("Categories of ", d$name)),
        tags$button(type="button", class="attr-cat-close", `aria-label`="Close the categories", "\u00D7")),
      div(class="attr-cat-list", `data-attr`=d$name, lapply(d$values, function(v) {
        k <- if (v %in% names(n)) as.integer(n[[v]]) else 0L
        div(class="attr-cat-row", `data-value`=v, `data-n`=k,
          tags$span(class="attr-cat-handle", draggable="true", `aria-hidden`="true", title="Drag to change the order", "\u22EE\u22EE"),
          tags$input(type="text", class="attr-cat-name form-control input-sm", value=v, autocomplete="off", `aria-label`=paste0("Category ", v)),
          tags$span(class="attr-cat-n", title=paste0(k, if (k == 1) " data item has it" else " data items have it"), k),
          tags$button(type="button", class="attr-cat-del", `aria-label`=paste0("Delete the category ", v), title="Delete this category", "\u00D7"))
      })),
      tags$button(type="button", class="attr-cat-add", "+ Add category"))
  })
  observeEvent(input$attr_panel, {
    rv$attr_panel <- if (is.na(attr_def_index(input$attr_panel %||% ""))) "" else input$attr_panel
  }, ignoreInit = TRUE)
  attr_def_index <- function(attr) {
    i <- which(vapply(rv$attr_defs, function(d) identical(d$name, attr), TRUE))
    if (length(i)) i[[1]] else NA_integer_
  }
  attr_add_values <- function(i, vals) {
    vals <- trimws(vals)
    vals <- vals[nchar(vals) > 0]
    have <- rv$attr_defs[[i]]$values
    added <- character(0)
    for (v in vals) if (!tolower(v) %in% tolower(c(have, added))) added <- c(added, v)
    if (!length(added)) return(character(0))
    rv$attr_defs[[i]]$values <- c(have, added)
    add_log(paste0("Changed the data attribute \u201C", rv$attr_defs[[i]]$name, "\u201D: added the ",
      if (length(added) == 1) "category " else "categories ", paste0("\u201C", added, "\u201D", collapse = ", "), "."))
    rv$dirty <- TRUE
    added
  }
  attr_set_items <- function(attr, from, to) {
    n <- 0L
    for (nm in names(rv$intv_attrs)) {
      a <- rv$intv_attrs[[nm]]
      if (attr %in% names(a) && identical(a[[attr]], from)) {
        if (nchar(to)) a[[attr]] <- to else a <- a[names(a) != attr]
        rv$intv_attrs[[nm]] <- if (length(a)) a else NULL
        n <- n + 1L
      }
    }
    n
  }
  observeEvent(input$attr_new, {
    nm <- trimws(input$attr_new$name %||% "")
    vals <- trimws(as.character(unlist(input$attr_new$values %||% list())))
    vals <- unique(vals[nchar(vals) > 0])
    if (!nchar(nm)) return()
    if (tolower(nm) %in% tolower(vapply(rv$attr_defs, function(d) d$name, ""))) {
      showNotification(paste0("There is already an attribute called \u201C", nm, "\u201D."), type = "warning"); return()
    }
    rv$attr_defs[[length(rv$attr_defs) + 1]] <- list(name = nm, values = vals)
    add_log(paste0("Added the data attribute \u201C", nm, "\u201D", if (length(vals)) paste0(": ", paste(vals, collapse = ", ")), "."))
    rv$dirty <- TRUE
    rv$attr_panel <- nm
    session$sendCustomMessage("attr_cell_focus", list(attr = nm))
  }, ignoreInit = TRUE)
  observeEvent(input$attr_def_action, {
    x <- input$attr_def_action
    i <- suppressWarnings(as.integer(x$index %||% NA))
    if (is.na(i) || i < 1 || i > length(rv$attr_defs)) return()
    old <- rv$attr_defs[[i]]$name
    if (identical(x$type, "rename")) {
      nm <- trimws(x$name %||% "")
      if (!nchar(nm) || identical(nm, old)) return()
      if (tolower(nm) %in% tolower(vapply(rv$attr_defs[-i], function(d) d$name, ""))) {
        showNotification(paste0("There is already an attribute called \u201C", nm, "\u201D."), type = "warning"); return()
      }
      rv$intv_attrs <- lapply(rv$intv_attrs, function(a) { names(a)[names(a) == old] <- nm; a })
      rv$attr_defs[[i]]$name <- nm
      if (identical(rv$attr_panel, old)) rv$attr_panel <- nm
      add_log(paste0("Changed the data attribute \u201C", old, "\u201D to \u201C", nm, "\u201D."))
      rv$dirty <- TRUE
      return()
    }
    if (!identical(x$type, "remove")) return()
    rv$intv_attrs <- Filter(length, lapply(rv$intv_attrs, function(a) a[names(a) != old]))
    rv$attr_defs <- rv$attr_defs[-i]
    if (identical(rv$attr_panel, old)) rv$attr_panel <- ""
    add_log(paste0("Removed the data attribute \u201C", old, "\u201D."))
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)
  observeEvent(input$attr_cat, {
    x <- input$attr_cat
    attr <- x$attr %||% ""
    i <- attr_def_index(attr)
    if (is.na(i)) return()
    vals <- rv$attr_defs[[i]]$values
    tp <- x$type %||% ""
    if (tp == "add") {
      attr_add_values(i, as.character(unlist(x$values %||% list())))
      return()
    }
    v <- x$value %||% ""
    if (tp == "reorder") {
      nv <- as.character(unlist(x$values %||% list()))
      if (length(nv) != length(vals) || !setequal(nv, vals) || identical(nv, vals)) return()
      rv$attr_defs[[i]]$values <- nv
      add_log_merged(paste0("attrorder:", attr), function(last) list(action = paste0("Changed the data attribute \u201C", attr,
        "\u201D: categories in the order ", paste(nv, collapse = ", "), ".")))
      rv$dirty <- TRUE
      return()
    }
    if (!v %in% vals) return()
    if (tp == "rename") {
      nw <- trimws(x$new %||% "")
      if (!nchar(nw) || identical(nw, v)) return()
      hit <- vals[tolower(vals) == tolower(nw) & vals != v]
      if (length(hit)) {
        attr_set_items(attr, v, hit[[1]])
        rv$attr_defs[[i]]$values <- setdiff(vals, v)
        add_log(paste0("Changed the data attribute \u201C", attr, "\u201D: merged the category \u201C", v, "\u201D into \u201C", hit[[1]], "\u201D."))
      } else {
        attr_set_items(attr, v, nw)
        vals[vals == v] <- nw
        rv$attr_defs[[i]]$values <- vals
        add_log(paste0("Changed the data attribute \u201C", attr, "\u201D: renamed the category \u201C", v, "\u201D to \u201C", nw, "\u201D."))
      }
      rv$dirty <- TRUE
      return()
    }
    if (tp == "delete") {
      n <- attr_set_items(attr, v, "")
      rv$attr_defs[[i]]$values <- setdiff(vals, v)
      add_log(paste0("Changed the data attribute \u201C", attr, "\u201D: deleted the category \u201C", v, "\u201D",
        if (n) paste0(" (", n, if (n == 1) " data item" else " data items", " lost it)"), "."))
      rv$dirty <- TRUE
    }
  }, ignoreInit = TRUE)
  observeEvent(input$attr_cell_set, {
    x <- input$attr_cell_set
    nm <- x$item %||% ""; attr <- x$attr %||% ""; val <- trimws(x$value %||% "")
    i <- attr_def_index(attr)
    if (!nm %in% names(rv$intv) || is.na(i)) return()
    if (isTRUE(x$add) && nchar(val)) {
      same <- rv$attr_defs[[i]]$values[tolower(rv$attr_defs[[i]]$values) == tolower(val)]
      if (length(same)) val <- same[[1]] else attr_add_values(i, val)
    }
    if (!(val %in% c("", rv$attr_defs[[i]]$values))) return()
    a <- rv$intv_attrs[[nm]] %||% character(0)
    a <- a[names(a) != attr]
    if (nchar(val)) a[[attr]] <- val
    set_item_attrs(nm, a[intersect(data_attr_names(), names(a))])
  }, ignoreInit = TRUE)

  observeEvent(input$add_uploads, {
    req(input$ufiles); df <- input$ufiles
    if (any(df$size > 2e6)) {
      showNotification("Each file must be under 2 MB.", type="warning"); return()
    }
    base_name <- trimws(input$upload_name %||% "")
    folder <- trimws(input$upload_folder %||% "")
    added <- 0L
    first_added <- ""
    for (i in seq_len(nrow(df))) {
      default_nm <- tools::file_path_sans_ext(df$name[i])
      nm_base <- if (!nchar(base_name)) {
        default_nm
      } else if (nrow(df) == 1L) {
        base_name
      } else {
        paste0(base_name, "-", i)
      }
      nm <- make_unique_data_name(nm_base, names(rv$intv))
      txt <- tryCatch(
        read_upload_text(df$datapath[i], df$name[i]),
        error = function(e) {
          showNotification(paste("Could not read", df$name[i], ":", e$message), type="error")
          NULL
        }
      )
      if (is.null(txt)) next
      rv$intv[[nm]] <- txt
      rv$intv_folder[[nm]] <- folder
      added <- added + 1L
      if (!nchar(first_added)) first_added <- nm
    }
    rv$intv_folder <- sync_intv_folders(rv$intv, rv$intv_folder)
    if (added > 0L) {
      rv$active_intv <- first_added
      rv$dirty <- TRUE
      rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Added ", added, " uploaded data item(s)."))
      updateTextInput(session, "upload_name", value = "")
      push_state(session, rv)
    }
  })
  observeEvent(input$addpaste, {
    txt <- trimws(input$ptxt); if (!nchar(txt)) return()
    nm_raw <- trimws(input$upload_name %||% "")
    nm <- if (nchar(nm_raw)) nm_raw else paste0("Data ", length(rv$intv)+1)
    nm <- make_unique_data_name(nm, names(rv$intv))
    folder <- trimws(input$upload_folder %||% "")
    rv$intv[[nm]] <- txt
    rv$intv_folder[[nm]] <- folder
    rv$intv_folder <- sync_intv_folders(rv$intv, rv$intv_folder)
    rv$active_intv <- nm
    rv$dirty <- TRUE
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Added pasted data: ", nm))
    updateTextAreaInput(session, "ptxt", value="")
    updateTextInput(session, "upload_name", value="")
    push_state(session, rv)
  })

  data_folder_badge <- function(nm) {
    f <- data_item_folder(nm, rv$intv_folder)
    if (!nchar(f)) return(NULL)
    tags$span(class = "data-folder-badge", icon("folder"), " ", f)
  }

  folder_choices_for <- function(current = "") {
    existing <- folder_names_from_intv(rv$intv, rv$intv_folder)
    if (nchar(current) && !current %in% existing) existing <- c(existing, current)
    c("Ungrouped" = "", stats::setNames(existing, existing))
  }


  rename_data_folder <- function(old_folder, new_folder) {
    old_folder <- trimws(old_folder %||% "")
    new_folder <- trimws(new_folder %||% "")
    if (!nchar(old_folder)) {
      showNotification("Choose an existing folder before renaming it.", type = "warning")
      return(FALSE)
    }
    if (!nchar(new_folder)) {
      showNotification("Folder name cannot be empty.", type = "warning")
      return(FALSE)
    }
    existing <- folder_names_from_intv(rv$intv, rv$intv_folder)
    if (!old_folder %in% existing) {
      showNotification("That folder no longer exists.", type = "warning")
      return(FALSE)
    }
    if (!identical(old_folder, new_folder) && new_folder %in% existing) {
      showNotification("That folder name is already in use.", type = "warning")
      return(FALSE)
    }
    for (nm in names(rv$intv_folder)) {
      if (identical(rv$intv_folder[[nm]], old_folder)) rv$intv_folder[[nm]] <- new_folder
    }
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
      action=paste0("Renamed folder: '", old_folder, "' \u2192 '", new_folder, "'"))
    rv$dirty <- TRUE
    TRUE
  }

  data_attr_names <- function() vapply(rv$attr_defs, function(a) a$name %||% "", "")
  item_attr <- function(nm, attr) {
    a <- rv$intv_attrs[[nm]]
    if (length(a) && attr %in% names(a)) a[[attr]] else ""
  }
  attr_select_choices <- function(def) c("\u2014" = "", setNames(def$values, def$values))
  attr_values_from_inputs <- function(prefix) {
    defs <- rv$attr_defs
    a <- vapply(seq_along(defs), function(i) {
      v <- input[[paste0(prefix, i)]] %||% ""
      if (v %in% defs[[i]]$values) v else ""
    }, "")
    names(a) <- data_attr_names()
    a[nchar(a) > 0]
  }
  same_attrs <- function(a, b) setequal(paste(names(a), a, sep = "\r"), paste(names(b), b, sep = "\r"))
  set_item_attrs <- function(nm, attrs) {
    if (same_attrs(attrs, rv$intv_attrs[[nm]] %||% character(0))) return(invisible(FALSE))
    rv$intv_attrs[[nm]] <- if (length(attrs)) attrs else NULL
    txt <- if (length(attrs)) paste(names(attrs), attrs, sep = " = ", collapse = "; ") else "none"
    add_log_merged("attrs", function(last) {
      items <- if (is.null(last)) list() else last$items
      items[[nm]] <- txt
      list(items = items, action = if (length(items) == 1) paste0("Attributes of ", nm, ": ", txt, ".")
        else paste0("Attributes of ", length(items), " data items: ",
          paste0(names(items), " (", unlist(items), ")", collapse = "; "), "."))
    })
    rv$dirty <- TRUE
    invisible(TRUE)
  }
  update_data_item_meta <- function(old, new_name, new_folder) {
    new_name <- trimws(new_name)
    new_folder <- trimws(new_folder %||% "")
    old_folder <- data_item_folder(old, rv$intv_folder)
    if (!nchar(new_name)) {
      showNotification("Data name cannot be empty.", type = "warning")
      return(FALSE)
    }
    if (!identical(old, new_name) && new_name %in% setdiff(names(rv$intv), old)) {
      showNotification("That name is already in use.", type = "warning")
      return(FALSE)
    }
    if (identical(old, new_name) && identical(old_folder, new_folder)) return(TRUE)
    key <- old
    if (!identical(old, new_name)) {
      names(rv$intv)[names(rv$intv) == old] <- new_name
      if (!is.null(rv$intv_folder[[old]])) {
        rv$intv_folder[[new_name]] <- rv$intv_folder[[old]]
        rv$intv_folder[[old]] <- NULL
      }
      rv$segs <- lapply(rv$segs, function(s) { if (s$intv_id == old) s$intv_id <- new_name; s })
      rv$ann  <- lapply(rv$ann,  function(a) { if (a$intv_id == old) a$intv_id <- new_name; a })
      if (!is.null(rv$intv_attrs[[old]])) {
        rv$intv_attrs[[new_name]] <- rv$intv_attrs[[old]]
        rv$intv_attrs[[old]] <- NULL
      }
      rv$negative_cases <- lapply(rv$negative_cases, function(nc) {
        if (old %in% names(nc)) names(nc)[names(nc) == old] <- new_name
        nc
      })
      if (identical(rv$active_intv, old)) rv$active_intv <- new_name
      key <- new_name
    }
    rv$intv_folder[[key]] <- new_folder
    rv$intv_folder <- sync_intv_folders(rv$intv, rv$intv_folder)
    log_parts <- character(0)
    if (!identical(old, new_name))
      log_parts <- c(log_parts, paste0("name: '", old, "' \u2192 '", new_name, "'"))
    if (!identical(old_folder, new_folder))
      log_parts <- c(log_parts, paste0("folder: ", if (nchar(new_folder)) new_folder else "Ungrouped"))
    if (length(log_parts))
      rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste(log_parts, collapse = "; "))
    rv$dirty <- TRUE
    TRUE
  }


  reorder_data_item <- function(drag, target="", folder=NULL) {
    nms <- names(rv$intv)
    if (!length(nms) || !drag %in% nms) return(FALSE)
    if (nchar(target) && !target %in% nms) return(FALSE)
    target_folder <- if (!is.null(folder)) trimws(folder %||% "")
      else if (nchar(target)) data_item_folder(target, rv$intv_folder)
      else data_item_folder(drag, rv$intv_folder)
    nms <- nms[nms != drag]
    if (nchar(target)) {
      pos <- match(target, nms)
      nms <- append(nms, drag, after=pos - 1L)
    } else {
      same_folder <- nms[vapply(nms, function(nm)
        identical(data_item_folder(nm, rv$intv_folder), target_folder), logical(1))]
      if (length(same_folder)) {
        pos <- match(tail(same_folder, 1), nms)
        nms <- append(nms, drag, after=pos)
      } else {
        nms <- c(drag, nms)
      }
    }
    rv$intv <- rv$intv[nms]
    rv$intv_folder[[drag]] <- target_folder
    rv$intv_folder <- sync_intv_folders(rv$intv, rv$intv_folder)
    rv$active_intv <- drag
    rv$dirty <- TRUE
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
      action=paste0("Reordered data: ", drag))
    push_state(session, rv)
    TRUE
  }

  observeEvent(input$data_reorder, {
    a <- input$data_reorder
    reorder_data_item(a$drag %||% "", a$target %||% "", a$folder)
  }, ignoreInit=TRUE)

  reorder_folder <- function(drag_folder, target_folder) {
    drag_folder <- trimws(drag_folder %||% "")
    target_folder <- trimws(target_folder %||% "")
    if (identical(drag_folder, target_folder)) return(FALSE)
    nms <- names(rv$intv)
    if (!length(nms)) return(FALSE)
    folder_for <- function(nm) data_item_folder(nm, rv$intv_folder)
    drag_items <- nms[vapply(nms, function(nm) identical(folder_for(nm), drag_folder), logical(1))]
    target_items <- nms[vapply(nms, function(nm) identical(folder_for(nm), target_folder), logical(1))]
    if (!length(drag_items) || !length(target_items)) return(FALSE)
    rest <- setdiff(nms, drag_items)
    pos <- match(target_items[1], rest)
    if (is.na(pos)) return(FALSE)
    new_order <- append(rest, drag_items, after=pos - 1L)
    rv$intv <- rv$intv[new_order]
    rv$intv_folder <- sync_intv_folders(rv$intv, rv$intv_folder)
    rv$active_intv <- drag_items[1]
    rv$dirty <- TRUE
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
      action=paste0("Reordered folder: ", if (nchar(drag_folder)) drag_folder else "Ungrouped"))
    push_state(session, rv)
    TRUE
  }

  observeEvent(input$folder_reorder, {
    a <- input$folder_reorder
    reorder_folder(a$drag %||% "", a$target %||% "")
  }, ignoreInit=TRUE)

  observeEvent(input$select_data_item, {
    nm <- input$select_data_item %||% ""
    if (nchar(nm) && nm %in% names(rv$intv))
      rv$active_intv <- nm
  }, ignoreInit=TRUE)

  observe({
    nms <- names(rv$intv)
    if (!length(nms)) {
      rv$active_intv <- ""
    } else if (!nchar(rv$active_intv) || !rv$active_intv %in% nms) {
      rv$active_intv <- nms[1]
    }
  })

  observeEvent(input$confirm_rename_data, {
    old <- isolate(rv$renaming_data)
    if (is.null(old)) return()
    new <- trimws(input$rename_data_input %||% "")
    selected_folder <- trimws(input$rename_folder_input %||% "")
    new_folder <- trimws(input$rename_new_folder_input %||% "")
    folder_rename <- trimws(input$rename_folder_rename_input %||% "")
    if (nchar(new_folder) && nchar(folder_rename)) {
      showNotification("Use either New folder or Rename selected folder, not both.", type = "warning")
      return()
    }
    if (nchar(folder_rename)) {
      if (!rename_data_folder(selected_folder, folder_rename)) return()
      selected_folder <- folder_rename
    }
    folder <- if (nchar(new_folder)) new_folder else selected_folder
    if (update_data_item_meta(old, new, folder)) {
      if (length(rv$attr_defs)) set_item_attrs(new, attr_values_from_inputs("rename_attr_"))
      removeModal()
    }
    rv$renaming_data <- NULL
  })

  observeEvent(input$delete_data_item, {
    nm <- input$delete_data_item
    if (is.null(nm) || !nchar(nm) || !nm %in% names(rv$intv)) return()
    rv$intv[[nm]] <- NULL
    rv$intv_folder[[nm]] <- NULL
    rv$intv_attrs[[nm]] <- NULL
    rv$negative_cases <- lapply(rv$negative_cases, function(nc) nc[setdiff(names(nc), nm)])
    rv$segs <- Filter(function(s) !identical(s$intv_id, nm), rv$segs)
    rv$ann <- Filter(function(a) !identical(a$intv_id, nm), rv$ann)
    if (identical(rv$active_intv, nm)) {
      nms <- names(rv$intv)
      rv$active_intv <- if (length(nms)) nms[1] else ""
    }
    rv$dirty <- TRUE
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Deleted data item: ", nm))
    push_state(session, rv)
  }, ignoreInit = TRUE)

  data_view_pills <- function() {
    span(class="data-view-pills",
      tags$label(class="show-all-data-toggle",
        tags$input(type="checkbox", class="data-view-cb show-lbl-cb",
          checked=if (!isFALSE(input$show_lbl)) NA),
        tags$span("Show code & WH badges")),
      tags$label(class="show-all-data-toggle",
        tags$input(type="checkbox", class="data-view-cb show-all-data-cb",
          checked=if (!isFALSE(input$show_all_data)) NA),
        tags$span("Show all data")))
  }

  make_data_block <- function(nm, show_hr) {
    bid_all <- paste0("edit_all_", make.names(nm))
    rbid_all <- paste0("rename_all_", make.names(nm))
    tagList(
      if (show_hr) tags$hr() else NULL,
      div(class="data-item-head",
        h4(style="margin:0;", nm),
        actionButton(bid_all, tagList(icon("pencil"), " Edit text"),
          class="btn-xs btn-default", title="Edit the raw text of this data item"),
        actionButton(rbid_all, tagList(icon("tag"), " Edit data name and folder"),
          class="btn-xs btn-default", title="Rename or assign folder"),
        tags$button(type="button", class="btn-xs btn-default",
          `data-delete-item`=nm,
          icon("trash"), " Delete"),
        data_folder_badge(nm),
        data_view_pills()
      ),
      HTML(paste0('<div data-interview-id="',he(nm),'" class="interview-text" tabindex="0" role="region" aria-label="Data text: ',he(nm),'. Press Enter to select words by sentence.">',
        build_html(rv$intv[[nm]], idx_intv_segs(code_index(), nm),
                   rv$ic,rv$ac,rv$fc, Filter(function(a)a$intv_id==nm,rv$ann),
                   !isFALSE(input$show_lbl), rv$wh_assignments, lv_letters()),
        '</div>'))
    )
  }


  make_data_browser_nav <- function(groups, active) {
    sections <- lapply(names(groups), function(gn) {
      label <- if (identical(gn, "__ungrouped__")) "Ungrouped" else gn
      nms <- groups[[gn]]
      is_open <- active %in% nms
      tags$details(open=if (is_open) "open" else NULL,
        tags$summary(`data-drag-target-folder`=if (identical(gn, "__ungrouped__")) "" else gn,
          draggable="true",
          `data-drag-type`="folder",
          `data-drag-name`=if (identical(gn, "__ungrouped__")) "" else gn,
          icon(if (identical(gn, "__ungrouped__")) "folder-open" else "folder"),
          " ", label, tags$span(class="data-file-meta", paste0("(", length(nms), ")"))),
        lapply(nms, function(nm) {
          seg_n <- idx_intv_seg_count(code_index(), nm)
          div(class="data-file-row", `data-drag-target-data`=nm,
            tags$button(type="button", class="data-file-drag", title="Drag to reorder",
              draggable="true", `data-drag-type`="data", `data-drag-name`=nm, "\u22ee"),
            tags$button(type="button",
              class=paste("data-file-btn", if (identical(nm, active)) "active" else ""),
              title=nm,
              `data-data-name`=nm,
              onclick="Shiny.setInputValue('select_data_item',this.getAttribute('data-data-name'),{priority:'event'});",
              nm, tags$span(class="data-file-meta", paste0(seg_n))))
        }))
    })
    div(class="data-browser-nav", sections)
  }

  output$upload_folder_ui <- renderUI({
    folders <- setdiff(unique(unlist(rv$intv_folder)), "")
    chs <- c("", folders)
    names(chs) <- c("", folders)
    selectizeInput("upload_folder", "Folder (optional)", choices = chs, selected = isolate(input$upload_folder) %||% "",
                   options = list(create = TRUE, placeholder = "Leave blank for Ungrouped"))
  })

  output$data_files_ui <- renderUI({
    nms <- names(rv$intv)
    if (!length(nms)) return(NULL)
    groups <- group_data_for_all(rv$intv, rv$intv_folder)
    active <- rv$active_intv
    if (!nchar(active) || !active %in% nms) active <- nms[1]
    div(class="data-browser data-files-menu nav-collapsed",
      tags$button(type="button", class="data-nav-toggle",
        title="Show the folders and files; drag them to change the order",
        icon("folder-open"), paste0(" Data files (", length(nms), ") "), tags$span(class="data-nav-caret", "\u25BE")),
      make_data_browser_nav(groups, active))
  })

  output$intv_panel <- renderUI({
    if (!length(names(rv$intv))) return(p(em("No textual data loaded yet.")))
    div(class="data-browser-main",
      if (!isFALSE(input$show_all_data)) uiOutput("itv_all") else uiOutput("itv_selected"))
  })

  data_pager <- function(pg, pages) {
    n_items <- sum(lengths(pages))
    first_idx <- sum(lengths(pages[seq_len(pg - 1L)])) + 1L
    last_idx <- first_idx + length(pages[[pg]]) - 1L
    page_btn <- function(label, to) {
      ok <- to >= 1L && to <= length(pages)
      tags$button(type="button", class="btn btn-xs btn-default data-page-btn",
        disabled=if (ok) NULL else NA,
        `data-first`=if (ok) pages[[to]][1] else "", label)
    }
    div(class="data-pager",
      title=paste0("Large projects are split into pages of about ",
        format(DATA_PAGE_CHARS, big.mark=","), " characters so coding stays fast."),
      page_btn("\u2039 Previous", pg - 1L),
      tags$span(sprintf("Page %d of %d \u00b7 data %d\u2013%d of %d",
        pg, length(pages), first_idx, last_idx, n_items)),
      page_btn("Next \u203a", pg + 1L))
  }

  output$itv_all <- renderUI({
    nms <- unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names=FALSE)
    if (!length(nms)) return(NULL)
    pages <- paginate_data_items(nms, nchar(unlist(rv$intv[nms])))
    pg <- Position(function(p) rv$active_intv %in% p, pages, nomatch=1L)
    items <- pages[[pg]]
    pager <- if (length(pages) > 1L) data_pager(pg, pages) else NULL
    tagList(pager,
      lapply(seq_along(items), function(i) make_data_block(items[i], i > 1L)),
      pager)
  })

  output$itv_selected <- renderUI({
    nms <- names(rv$intv)
    if (!length(nms)) return(NULL)
    active <- rv$active_intv
    if (!nchar(active) || !active %in% nms) active <- nms[1]
    make_data_block(active, FALSE)
  })

  apply_text_edit <- function(n, new_txt) {
    old_txt <- rv$intv[[n]] %||% ""
    if (identical(old_txt, new_txt)) return(invisible(FALSE))
    push_history()
    in_item <- function(x) identical(x$intv_id %||% "", n)
    segs <- rv$segs; anns <- rv$ann
    seg_i <- which(vapply(segs, in_item, TRUE))
    ann_i <- which(vapply(anns, in_item, TRUE))
    pos <- function(recs, field) vapply(recs, function(x) as.integer(x[[field]] %||% NA), 1L)
    m <- remap_spans(old_txt, new_txt,
      c(pos(segs[seg_i], "start"), pos(anns[ann_i], "start")),
      c(pos(segs[seg_i], "end"), pos(anns[ann_i], "end")))
    n_seg <- length(seg_i)
    for (k in seq_len(n_seg)) if (!is.na(m$start[k])) {
      i <- seg_i[k]
      segs[[i]]$start <- m$start[k]; segs[[i]]$end <- m$end[k]
      segs[[i]]$snippet <- substr(new_txt, m$start[k], m$end[k])
    }
    for (k in seq_along(ann_i)) if (!is.na(m$start[n_seg + k])) {
      i <- ann_i[k]; st <- m$start[n_seg + k]; en <- m$end[n_seg + k]
      anns[[i]]$start <- st; anns[[i]]$end <- en
      anns[[i]]$snippet <- substr(new_txt, st, min(en, st + 79L))
    }
    drop_ids <- vapply(segs[seg_i[is.na(m$start[seq_len(n_seg)])]], function(x) x$id %||% "", "")
    drop_ann <- ann_i[is.na(m$start[n_seg + seq_along(ann_i)])]
    if (length(drop_ids)) {
      segs <- Filter(function(x) !(x$id %||% "") %in% drop_ids, segs)
      for (ic_nm in names(rv$ic))
        rv$ic[[ic_nm]]$segs <- setdiff(rv$ic[[ic_nm]]$segs %||% character(0), drop_ids)
      rv$wh_assignments <- Filter(function(x) !(x$seg_id %||% "") %in% drop_ids,
                                  rv$wh_assignments %||% list())
    }
    if (length(drop_ann)) anns <- anns[-drop_ann]
    rv$segs <- segs; rv$ann <- anns
    rv$intv[[n]] <- new_txt
    lost <- c(
      if (length(drop_ids)) paste(length(drop_ids), if (length(drop_ids) == 1L) "coded excerpt" else "coded excerpts"),
      if (length(drop_ann)) paste(length(drop_ann), if (length(drop_ann) == 1L) "note" else "notes"))
    action <- paste0("Edited text of data item: ", n)
    if (length(lost)) {
      lost <- paste(lost, collapse = " and ")
      action <- paste0(action, " (", lost, " removed with the deleted text)")
      showNotification(paste0(lost, " removed with the deleted text. Undo brings ",
        if (grepl("^1 ", lost) && !grepl(" and ", lost)) "it" else "them", " back."),
        type = "warning", duration = 6)
    }
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=action)
    rv$dirty <- TRUE
    push_state(session, rv, code_index())
    invisible(TRUE)
  }

  itv_observed <- character(0)
  observe({
    new_items <- setdiff(names(rv$intv), itv_observed)
    itv_observed <<- c(itv_observed, new_items)
    lapply(new_items, function(nm) { local({
      n <- nm
      open_edit_modal <- function() {
        showModal(modalDialog(
          title = tagList(icon("pencil"), " Edit: ", n),
          textAreaInput(paste0("edit_ta_", make.names(n)), NULL,
            value = isolate(rv$intv[[n]]), rows = 18, width = "100%"),
          footer = tagList(
            modalButton("Cancel"),
            actionButton(paste0("save_edit_", make.names(n)), "Save",
              class = "btn-primary")
          ),
          size = "l", easyClose = FALSE
        ))
      }
      open_rename_modal <- function() {
        rv$renaming_data <- n
        current_folder <- data_item_folder(n, isolate(rv$intv_folder))
        showModal(modalDialog(
          title = tagList(icon("tag"), " Edit data name and folder"),
          div(class = "data-meta-grid",
            textInput("rename_data_input", "Data name:", value = n, width = "100%"),
            selectInput("rename_folder_input", "Folder:",
              choices = folder_choices_for(current_folder),
              selected = current_folder, width = "100%", selectize = FALSE),
            textInput("rename_new_folder_input", "New folder:",
              placeholder = "Move this data item to a new folder", width = "100%"),
            textInput("rename_folder_rename_input", "Rename selected folder:",
              placeholder = "Change the selected folder name for all data in it", width = "100%"),
            if (length(isolate(rv$attr_defs))) div(class = "data-meta-attrs",
              lapply(seq_along(isolate(rv$attr_defs)), function(i) {
                def <- isolate(rv$attr_defs)[[i]]
                selectInput(paste0("rename_attr_", i), def$name, choices = attr_select_choices(def),
                  selected = isolate(item_attr(n, def$name)), width = "100%", selectize = FALSE)
              }))
            else tags$p(class = "data-meta-help",
              "To describe data items by attributes such as age group, use + Data attributes above the data.")
          ),
          footer = tagList(
            modalButton("Cancel"),
            actionButton("confirm_rename_data", "Save", class = "btn-primary")
          ),
          easyClose = TRUE, size = "m"
        ))
      }
      observeEvent(input[[paste0("rename_all_", make.names(n))]], {
        open_rename_modal()
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("edit_all_", make.names(n))]], {
        open_edit_modal()
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("save_edit_", make.names(n))]], {
        new_txt <- trimws(input[[paste0("edit_ta_", make.names(n))]])
        if (!nchar(new_txt)) { showNotification("Text cannot be empty.", type="warning"); return() }
        apply_text_edit(n, new_txt)
        removeModal()
      }, ignoreInit = TRUE)
    }) })
  })

  code_panel_heading <- function(lbl) h6(class="code-panel-head", title="Click to fold or unfold",
    fold_btn(tags$span(class="code-panel-arrow"), lbl))
  note_used_btn <- function(id, used) tags$button(type = "button",
    class = paste("note-used-btn", if (used) "on"), `data-ann-id` = id, `aria-pressed` = if (used) "true" else "false",
    `aria-label` = if (used) "Addressed" else "Mark as addressed",
    "\u2713")
  notes_side_items <- function(item) {
    notes <- Filter(function(a) identical(a$intv_id %||% "", item) && nzchar(trimws(a$note %||% "")), rv$ann)
    if (!length(notes)) return(list())
    nn <- note_numbers(Filter(function(a) identical(a$intv_id %||% "", item), rv$ann))
    notes <- notes[order(vapply(notes, function(a) nn[[as.character(a$id)]], 0L))]
    lapply(notes, function(a) list(id = as.character(a$id), n = nn[[as.character(a$id)]], note = trimws(a$note), used = isTRUE(a$used)))
  }
  notes_side_groups <- function() {
    all <- !isFALSE(input$show_all_data)
    items <- if (all) unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names = FALSE) else rv$active_intv %||% ""
    groups <- lapply(items, function(item) list(item = item, rows = notes_side_items(item)))
    list(all = all, groups = Filter(function(g) length(g$rows) > 0, groups))
  }
  output$notes_heading_ui <- renderUI({
    rows <- unlist(lapply(notes_side_groups()$groups, function(g) g$rows), recursive = FALSE)
    n <- length(rows)
    n_open <- sum(!vapply(rows, function(x) isTRUE(x$used), TRUE))
    code_panel_heading(tagList("Excerpt notes",
      if (n > 0) tags$span(class = "notes-n-all", paste0(" (", n, ")")),
      if (n_open > 0) tags$span(class = "notes-n-open", paste0(" (", n_open, ")"))))
  })
  output$notes_side_ui <- renderUI({
    sg <- notes_side_groups()
    if (!length(sg$groups))
      return(div(class = "note-side-empty", if (sg$all) "No excerpt notes yet." else "No excerpt notes in this data item yet."))
    lapply(sg$groups, function(g) div(
      class = paste("note-side-group", if (all(vapply(g$rows, function(x) x$used, TRUE))) "all-used"),
      if (sg$all) div(class = "note-side-item", g$item),
      lapply(g$rows, function(x) div(class = paste("note-side-row", if (x$used) "used"), tabindex = "0", role = "button",
        `data-ann-id` = x$id, `data-intv-id` = g$item, title = "Show this excerpt note in the data",
        tags$span(class = "note-side-body memo-two-lines",
          tags$span(class = paste("code-token code-token--note", if (x$used) "used"), tags$span(class = "code-token__name", paste0("n", x$n))),
          " ", tags$span(class = "note-side-text", x$note)),
        note_used_btn(x$id, x$used)))))
  })
  ic_placed <- function(nm) nzchar(if (two_level()) ax_parent_fc(nm) else ic_parent_ax(nm))
  code_counts <- reactive(list(ic = length(rv$ic), ax = length(rv$ac), fc = length(rv$fc)))
  observe(session$sendCustomMessage("code_counts", code_counts()))

  count_scope_iid <- function() {
    if (!isTRUE(input$cycle_current_data)) return("")
    input$current_cycle_iid %||% ""
  }
  code_chip_text <- function(name, count, memo, role) {
    letters <- lv_letters()
    tags$span(class=paste("code-token", paste0("code-token--", role)),
      if (!is.na(letters[role])) tagList(tags$span(class="code-token__role", `aria-hidden`="true", letters[[role]]),
        tags$span(class="sr-only", paste0(Lv(role), " code: "))) else NULL,
      if (nchar(trimws(memo %||% ""))) tags$span(class="code-memo-fold"),
      tags$span(class="code-token__name", name),
      tags$span(class="code-count", count))
  }
  ic_parent_ax <- function(nm)
    Find(function(an) nm %in% (rv$ac[[an]]$initials %||% character(0)), names(rv$ac)) %||% ""
  ax_parent_fc <- function(nm)
    Find(function(fn) nm %in% (rv$fc[[fn]]$axials %||% character(0)), names(rv$fc)) %||% ""
  wh_assigns_by_seg <- reactive({
    a <- rv$wh_assignments
    if (!length(a)) return(list())
    lapply(split(a, vapply(a, function(x) x$seg_id %||% "", character(1))), by_wh_num)
  })
  wh_assigns_by_wh <- reactive({
    a <- rv$wh_assignments
    if (!length(a)) return(list())
    split(a, vapply(a, function(x) x$wh_id %||% "", character(1)))
  })
  wh_assignments_for <- function(wh_id=NULL, seg_id=NULL) {
    if (is.null(wh_id) && length(seg_id) == 1L) return(unname(wh_assigns_by_seg()[[seg_id]]) %||% list())
    if (is.null(seg_id) && length(wh_id) == 1L) return(unname(wh_assigns_by_wh()[[wh_id]]) %||% list())
    out <- rv$wh_assignments
    if (!is.null(wh_id)) out <- Filter(function(x) identical(x$wh_id %||% "", wh_id), out)
    if (!is.null(seg_id)) out <- Filter(function(x) identical(x$seg_id %||% "", seg_id), out)
    out
  }
  wh_by_id <- function(wh_id) {
    hits <- Filter(function(x) identical(x$id %||% "", wh_id), rv$working_hypotheses)
    if (length(hits)) hits[[1]] else NULL
  }
  wh_count_line <- function(counts, margin_top="6px") {
    div(style=paste0("font-size:12px;color:#555;margin-top:", margin_top, ";"),
      if (sum(counts) > 0) wh_counts_spans(counts) else tags$span(style="color:#6b6b6b;", "No evidence yet"))
  }
  wh_count_line_ui <- function(counts, pathway = NULL, margin_top = "6px", no_wh = 0L, other_wh = 0L, n_items = 0L) {
    div(style = paste0("font-size:12px;color:#555;margin-top:", margin_top, ";"),
      if (sum(counts) > 0) wh_counts_spans(counts) else tags$span(style = "color:#6b6b6b;", "No evidence yet"),
      if (n_items > 0) tags$span(style = "color:#6b6b6b;", paste0(" \u00B7 ", n_items, " data item", if (n_items == 1) "" else "s")) else NULL,
      if (no_wh + other_wh > 0) tags$span(style = "color:#6b6b6b;",
        paste0(" \u00B7 ", no_wh, " with no WH \u00B7 ", other_wh, " on other WHs")) else NULL,
      if (!is.null(pathway) && nchar(pathway$axial %||% ""))
        tags$span(style = "color:#6b6b6b;",
          " (", tags$span(style = "font-style:italic;color:#555;",
            paste0(pathway$axial, " \u2192 ", pathway$to)), ")")
      else NULL)
  }
  parse_wh_pathway_input <- function() {
    raw <- input$wh_pathway_evt %||% ""
    if (!nchar(raw)) return(NULL)
    parts <- strsplit(raw, "\x1f", fixed = TRUE)[[1]]
    if (length(parts) < 4L) return(NULL)
    wh_id <- parts[[1L]] %||% ""
    axial <- parts[[2L]] %||% ""
    fc <- parts[[3L]] %||% ""
    to <- parts[[4L]] %||% ""
    if (!nchar(wh_id)) return(NULL)
    list(wh_id = wh_id, axial = axial, fc = fc, to = to)
  }
  wh_pathway_assignments <- function(wh_id, axial, fc) {
    assigns <- wh_assignments_for(wh_id = wh_id)
    if (!nchar(axial %||% "") && !nchar(fc %||% "")) return(assigns)
    seg_by_id <- code_index()$seg_by_id
    Filter(function(a) {
      seg <- seg_by_id[[a$seg_id %||% ""]]
      if (is.null(seg)) return(FALSE)
      if (nchar(axial %||% "") && nchar(fc %||% ""))
        return(wh_seg_under_axial(seg, axial, rv$ac) &&
          wh_seg_under_fc(seg, fc, rv$ac, rv$fc))
      if (nchar(fc %||% "")) return(wh_seg_under_fc(seg, fc, rv$ac, rv$fc))
      if (nchar(axial %||% "")) return(wh_seg_under_axial(seg, axial, rv$ac))
      TRUE
    }, assigns)
  }
  wh_assignments_for_hypothesis <- function(wh_id, pathway = NULL) {
    if (!is.null(pathway) && (nchar(pathway$axial %||% "") || nchar(pathway$fc %||% "")))
      return(wh_pathway_assignments(wh_id, pathway$axial %||% "", pathway$fc %||% ""))
    wh_assignments_for(wh_id = wh_id)
  }

  observeEvent(input$new_fc_btn, {
    show_new_fc_modal()
  }, ignoreInit=TRUE)
  show_new_fc_modal <- function() {
    showModal(modalDialog(
      title = paste("Create", lv("fc"), "code"),
      textInput("new_fc_modal_name", paste0(Lv("fc"), " code:"), width="100%"),
      helpText(paste0("This will also add the ", lv("fc"), " code as a factor variable in Conceptual model.")),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_new_fc", "Create", class="btn-primary")),
      easyClose = TRUE
    ))
  }

  observeEvent(input$confirm_new_fc, {
    typed <- trimws(input$new_fc_modal_name %||% "")
    if (!nchar(typed)) return()
    ensure_selective_code(typed)
    if (is.null(rv$fc[[selective_code_name(typed)]])) return()
    rv$dirty <- TRUE
    removeModal()
    push_state(session, rv)
    session$sendCustomMessage("tree_focus_code", list(type = "fc", name = selective_code_name(typed)))
  }, ignoreInit=TRUE)

  observeEvent(input$new_note_nosel, {
    showNotification("Select the words for the excerpt note in the data text first.", type = "message")
  })
  observeEvent(input$new_ic_empty, {
    nm <- trimws(input$new_ic_empty$name %||% "")
    if (!nchar(nm)) return()
    same <- names(rv$ic)[tolower(names(rv$ic)) == tolower(nm)]
    if (length(same)) {
      showNotification(paste0("There is already an ", lv("ic"), " code \u201C", same[1], "\u201D."), type = "warning", duration = 5)
      return()
    }
    push_history()
    idx <- length(rv$ic) + 1
    rv$ic[[nm]] <- list(color = IC_COLORS[((idx - 1) %% length(IC_COLORS)) + 1], idx = idx, segs = character(0))
    add_log(paste0("Open code created: '", nm, "'"))
    rv$dirty <- TRUE
    push_state(session, rv, code_index())
    session$sendCustomMessage("tree_focus_code", list(type = "ic", name = nm))
  }, ignoreInit = TRUE)

  new_ac_sel <- NULL
  pending_sel_move <- NULL
  sel_excerpt <- function(iid, st, en) {
    over <- vapply(rv$segs, function(s) if (identical(s$intv_id %||% "", iid))
      max(0L, min(en, as.integer(s$end)) - max(st, as.integer(s$start)) + 1L) else 0L, 0L)
    if (!length(over) || max(over) == 0L) return(NULL)
    rv$segs[[which.max(over)]]
  }
  observeEvent(input$new_ac_open, {
    a <- input$new_ac_open
    st <- suppressWarnings(as.integer(a$start %||% NA)); en <- suppressWarnings(as.integer(a$end %||% NA))
    new_ac_sel <<- if (is.na(st) || is.na(en)) NULL else list(iid = a$interview_id %||% "", st = st, en = en)
    showModal(modalDialog(
      title = "Create axial code",
      textInput("new_ac_modal_name", "Axial code:", width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_new_ac", "Create", class = "btn-primary")),
      easyClose = TRUE
    ))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_new_ac, {
    nm <- trimws(input$new_ac_modal_name %||% "")
    if (!nchar(nm)) return()
    same <- names(rv$ac)[tolower(names(rv$ac)) == tolower(nm)]
    if (length(same)) {
      showNotification(paste0("There is already an axial code \u201C", same[1], "\u201D."), type = "warning", duration = 5)
      return()
    }
    push_history()
    idx <- length(rv$ac) + 1
    rv$ac[[nm]] <- list(initials = character(0), color = AC_COLORS[((idx - 1) %% length(AC_COLORS)) + 1], memo = "")
    add_log(paste0("Axial code created: '", nm, "'"))
    rv$dirty <- TRUE
    removeModal()
    sel <- new_ac_sel
    new_ac_sel <<- NULL
    session$sendCustomMessage("tree_focus_code", list(type = "ax", name = nm))
    seg <- if (is.null(sel)) NULL else sel_excerpt(sel$iid, sel$st, sel$en)
    ic <- seg$initial_code %||% ""
    if (!nchar(ic)) {
      if (!is.null(sel)) showNotification(paste0("The selected words are not in a coded excerpt, so \u201C", nm, "\u201D has no ", lv("ic"), " code yet."), type = "message", duration = 5)
      push_state(session, rv, code_index())
      return()
    }
    from <- names(Filter(function(x) ic %in% (x$initials %||% character(0)), rv$ac))
    if (!length(from)) {
      sel_set_parent("ax", ic, nm)
      return()
    }
    push_state(session, rv, code_index())
    pending_sel_move <<- list(level = "ax", code = ic, to = nm)
    n <- length(Filter(function(s) identical(s$initial_code, ic), rv$segs))
    showModal(modalDialog(
      title = paste0("Move \u201C", ic, "\u201D from \u201C", paste(from, collapse = "\u201D, \u201C"), "\u201D to \u201C", nm, "\u201D?"),
      p(paste0("The ", lv("ic"), " code moves with all its ", n, if (n == 1) " excerpt." else " excerpts.")),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_sel_move", "Move", class = "btn-primary")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)

  sel_set_parent <- function(level, code, to) {
    if (level == "ax") {
      from <- names(Filter(function(x) code %in% (x$initials %||% character(0)), rv$ac))
      for (n in from) rv$ac[[n]]$initials <- setdiff(rv$ac[[n]]$initials, code)
      rv$ac[[to]]$initials <- unique(c(rv$ac[[to]]$initials, code))
      add_log(if (length(from)) paste0("Moved open code '", code, "' from axial '", paste(from, collapse = "', '"), "' \u2192 '", to, "'")
        else paste0("Added open code '", code, "' to axial code '", to, "'"))
    } else {
      from <- names(Filter(function(x) code %in% (x$axials %||% character(0)), rv$fc))
      for (n in from) rv$fc[[n]]$axials <- setdiff(rv$fc[[n]]$axials, code)
      rv$fc[[to]]$axials <- unique(c(rv$fc[[to]]$axials, code))
      what <- if (two_level()) "open" else "axial"
      add_log(if (length(from)) paste0("Moved ", what, " code '", code, "' from selective '", paste(from, collapse = "', '"), "' \u2192 '", to, "'")
        else paste0("Added ", what, " code '", code, "' to selective code '", to, "'"))
    }
    rv$dirty <- TRUE
    push_state(session, rv, code_index())
  }

  observeEvent(input$sel_code_assign, {
    a <- input$sel_code_assign
    level <- a$level %||% ""; to <- a$code_name %||% ""
    iid <- a$interview_id %||% ""
    st <- suppressWarnings(as.integer(a$start)); en <- suppressWarnings(as.integer(a$end))
    if (!level %in% c("ax", "fc") || is.na(st) || is.na(en)) return()
    if (level == "ax" && (two_level() || is.null(rv$ac[[to]]))) return()
    if (level == "fc" && is.null(rv$fc[[to]])) return()
    seg <- sel_excerpt(iid, st, en)
    if (is.null(seg)) {
      showNotification(paste0("Select words in an excerpt that has an ", lv("ic"), " code first."), type = "warning", duration = 5)
      return()
    }
    ic <- seg$initial_code %||% ""
    if (!nchar(ic)) return()
    if (level == "ax") {
      code <- ic
      from <- names(Filter(function(x) ic %in% (x$initials %||% character(0)), rv$ac))
    } else {
      if (two_level()) code <- ic else {
        axs <- names(Filter(function(x) ic %in% (x$initials %||% character(0)), rv$ac))
        if (!length(axs)) {
          showNotification(paste0("\u201C", ic, "\u201D has no axial code yet. Give it an axial code first."), type = "warning", duration = 5)
          return()
        }
        code <- axs[1]
      }
      from <- names(Filter(function(x) code %in% (x$axials %||% character(0)), rv$fc))
    }
    role <- if (level == "fc" && !two_level()) "axial" else lv("ic")
    parent <- if (level == "ax") "axial" else lv("fc")
    if (identical(from, to)) {
      showNotification(paste0("\u201C", code, "\u201D is already in ", parent, " code \u201C", to, "\u201D."), type = "message", duration = 4)
      return()
    }
    if (length(from)) {
      pending_sel_move <<- list(level = level, code = code, to = to)
      n <- if (level == "ax" || two_level()) length(Filter(function(s) identical(s$initial_code, code), rv$segs)) else NA
      showModal(modalDialog(
        title = paste0("Move \u201C", code, "\u201D from \u201C", paste(from, collapse = "\u201D, \u201C"), "\u201D to \u201C", to, "\u201D?"),
        p(if (!is.na(n)) paste0("The ", role, " code moves with all its ", n, if (n == 1) " excerpt." else " excerpts.")
          else paste0("The axial code moves with all its open codes and excerpts.")),
        footer = tagList(modalButton("Cancel"), actionButton("confirm_sel_move", "Move", class = "btn-primary")),
        easyClose = TRUE))
      return()
    }
    push_history()
    sel_set_parent(level, code, to)
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_sel_move, {
    pm <- pending_sel_move
    pending_sel_move <<- NULL
    removeModal()
    if (is.null(pm)) return()
    if (pm$level == "ax" && is.null(rv$ac[[pm$to]])) return()
    if (pm$level == "fc" && is.null(rv$fc[[pm$to]])) return()
    push_history()
    sel_set_parent(pm$level, pm$code, pm$to)
  }, ignoreInit = TRUE)

  observeEvent(input$wh_ev_memo_open, {
    x <- input$wh_ev_memo_open
    a <- Find(function(z) identical(z$seg_id %||% "", x$seg_id %||% "") && identical(z$wh_id %||% "", x$wh_id %||% ""),
      rv$wh_assignments)
    if (is.null(a)) {
      if (!is.null(code_index()$seg_by_id[[x$seg_id %||% ""]]) && !is.null(wh_by_id(x$wh_id %||% "")))
        showNotification("Choose supports, contradicts, refines or expands first.", type = "warning", duration = 4)
      return()
    }
    memo_open_at("wh_memo", paste0(a$seg_id, "|", a$wh_id))
  }, ignoreInit = TRUE)

  output$wh_heading_ui <- renderUI({
    n <- length(rv$working_hypotheses)
    code_panel_heading(if (n > 0) paste0("Working hypotheses pane (", n, ")") else "Working hypotheses pane")
  })
  output$wh_panel_ui <- renderUI({
    rv$wh_order_rev
    if (!length(rv$working_hypotheses))
      return(p(em("Add relationships in Conceptual model to create working hypotheses."), style="font-size:12px;color:#6b6b6b;margin:0;"))
    selected <- rv$selected_wh %||% ""
    if (!nchar(selected)) selected <- rv$working_hypotheses[[1]]$id
    items <- lapply(rv$working_hypotheses, function(wh) {
      assigns <- wh_assignments_for_hypothesis(wh$id)
      cnt <- length(assigns)
      counts <- wh_counts_for_assigns(assigns)
      is_open <- identical(selected, wh$id)
      evidence <- if (!length(assigns)) {
        p(em("No excerpts assigned yet."), style="font-size:12px;color:#6b6b6b;margin:6px 0 0;")
      } else if (is_open) {
        lapply(assigns_in_data_order(assigns), function(a) wh_pane_card(code_index()$seg_by_id[[a$seg_id %||% ""]]))
      }
      tag_args <- list(
        class="wh-accordion-details",
        style="margin-bottom:8px; border:1px solid #d9d5ce; border-radius:6px; background:#fff;",
        tags$summary(
          class=paste("wh-card", if (is_open) "active" else ""),
          `data-wh-id`=wh$id,
          style="border:none; margin:0; outline:none; border-radius:6px; cursor:pointer;",
          div(style="display:flex; justify-content:space-between; align-items:center; gap:8px;",
            span(tags$span(class="wh-id", paste0(wh$id, ":")), " ", wh_full_text(wh)),
            div(class="wh-count", style="margin-top:0; flex:0 0 auto;", paste0(cnt, " excerpt", if (cnt == 1) "" else "s"))
          ),
          wh_count_line(counts, "6px")
        ),
        div(style="padding:10px 8px; border-top:1px solid #d9d5ce; background:#fafafa; border-radius:0 0 6px 6px;", evidence)
      )
      if (is_open) tag_args$open <- "open"
      do.call(tags$details, tag_args)
    })
    tagList(items)
  })

  observeEvent(input$selected_wh, {
    rv$selected_wh <- input$selected_wh %||% ""
    rv$wh_cards_closed <- FALSE
  }, ignoreInit=TRUE)
  observeEvent(input$wh_card_closed, {
    rv$wh_cards_closed <- TRUE
  }, ignoreInit=TRUE)

  observeEvent(input$wh_pathway_evt, {
    pathway <- parse_wh_pathway_input()
    rv$wh_pathway_filter <- pathway
    rv$wh_pathway_rev <- isolate(rv$wh_pathway_rev) + 1L
    parts <- strsplit(input$wh_pathway_evt %||% "", "\x1f", fixed = TRUE)[[1]]
    wh_id <- if (length(parts)) parts[[1L]] %||% "" else ""
    if (nchar(wh_id)) rv$selected_wh <- wh_id
    rv$wh_cards_closed <- FALSE
  }, ignoreInit = TRUE)

  observeEvent(input$conceptual_wh_sel, {
    wh_id <- input$conceptual_wh_sel %||% ""
    wh <- Find(function(w) identical(w$id, wh_id), t6_whs())
    if (is.null(wh)) return()
    keys <- rv$wh_diagram_keys
    if (isTRUE(input$wh_diagram_multi) && wh$key %in% keys) {
      rv$wh_diagram_keys <- setdiff(keys, wh$key)
    } else {
      rv$wh_diagram_keys <- if (isTRUE(input$wh_diagram_multi)) c(keys, wh$key) else wh$key
      rv$selected_wh <- wh_id
      rv$wh_cards_closed <- FALSE
      if (!identical(rv$wh_pathway_filter$wh_id %||% "", wh_id)) rv$wh_pathway_filter <- NULL
    }
  }, ignoreInit = TRUE)

  observeEvent(input$wh_diagram_sel, {
    wh_id <- input$wh_diagram_sel %||% ""
    prev_id <- isolate(rv$wh_diagram_sel %||% "")
    rv$wh_diagram_sel <- wh_id
    if (nchar(wh_id)) {
      rv$selected_wh <- wh_id
      if (!identical(prev_id, wh_id)) {
        rv$wh_pathway_filter <- NULL
        rv$wh_pathway_rev <- isolate(rv$wh_pathway_rev %||% 0L) + 1L
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$wh_set_load, {
    s <- Find(function(x) identical(x$name, input$wh_set_load %||% ""), rv$wh_diagram_sets)
    if (is.null(s)) return()
    rv$wh_diagram_keys <- intersect(s$keys, vapply(rv$working_hypotheses, `[[`, "", "key"))
    updateCheckboxInput(session, "wh_diagram_multi", value = TRUE)
    updateCheckboxInput(session, "wh_diagram_renumber", value = isTRUE(s$renumber))
  }, ignoreInit = TRUE)

  observeEvent(input$wh_set_save, {
    sel <- wh_diagram_selected_whs()
    if (!length(sel)) return()
    hit <- wh_set_current()
    showModal(modalDialog(title = "Save this WH set",
      p(paste(vapply(sel, `[[`, "", "id"), collapse = ", "),
        if (isTRUE(input$wh_diagram_renumber)) " (renumbered for the diagram)"),
      textInput("wh_set_name", "Name", value = hit$name %||% "", placeholder = "e.g. Paper 1", width = "100%"),
      p(class = "help-block", "A set with the same name is replaced."),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_wh_set", "Save", class = "btn-primary")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_wh_set, {
    nm <- trimws(input$wh_set_name %||% "")
    if (!nchar(nm)) { showNotification("Give the set a name.", type = "warning"); return() }
    keys <- vapply(wh_diagram_selected_whs(), `[[`, "", "key")
    if (!length(keys)) { removeModal(); return() }
    sets <- rv$wh_diagram_sets
    i <- Position(function(x) identical(tolower(x$name), tolower(nm)), sets)
    sets[[if (is.na(i)) length(sets) + 1L else i]] <- list(name = nm, keys = keys, renumber = isTRUE(input$wh_diagram_renumber))
    rv$wh_diagram_sets <- sets
    rv$dirty <- TRUE
    removeModal()
    showNotification(paste0(if (is.na(i)) "Saved" else "Replaced", " the WH set \u201c", nm, "\u201d."), type = "message")
  }, ignoreInit = TRUE)

  observeEvent(input$wh_set_delete, {
    nm <- input$wh_set_delete %||% ""
    if (is.null(Find(function(x) identical(x$name, nm), rv$wh_diagram_sets))) return()
    rv$wh_diagram_sets <- Filter(function(x) !identical(x$name, nm), rv$wh_diagram_sets)
    rv$dirty <- TRUE
    showNotification(paste0("Deleted the WH set \u201c", nm, "\u201d. Its WHs stay selected."), type = "message")
  }, ignoreInit = TRUE)

  observeEvent(input$wh_diagram_multi, {
    if (!isTRUE(input$wh_diagram_multi) && length(rv$wh_diagram_keys) > 1L)
      rv$wh_diagram_keys <- rv$wh_diagram_keys[[1L]]
  }, ignoreInit = TRUE)

  observeEvent(input$t6_diagram_tab, {
    if (!identical(input$t6_diagram_tab %||% "", "hypotheses")) return()
    if (!length(rv$working_hypotheses)) return()
    wh1 <- rv$working_hypotheses[[1]]$id %||% ""
    if (!nchar(rv$wh_diagram_sel %||% "")) rv$wh_diagram_sel <- wh1
    if (!nchar(rv$selected_wh %||% "")) rv$selected_wh <- wh1
  }, ignoreInit = TRUE)

  observeEvent(input$wh_diag_dir_evt, {
    evt <- input$wh_diag_dir_evt
    if (is.null(evt)) return()
    key <- evt$edge_key %||% ""
    if (!nchar(key)) return()
    rv$wh_diagram_edge_dirs[[key]] <- trimws(evt$direction %||% "")
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)

  observeEvent(input$wh_diag_hide_evt, {
    evt <- input$wh_diag_hide_evt
    if (is.null(evt)) return()
    wh_id <- evt$wh_id %||% ""
    key <- evt$edge_key %||% ""
    if (!nchar(wh_id) || !nchar(key)) return()
    wh <- wh_by_id(wh_id)
    keys_to_hide <- key
    if (grepl("^ax_fc:", key)) {
      parts <- strsplit(sub("^ax_fc:", "", key), "\\|", fixed = FALSE)[[1]]
      if (length(parts) >= 2L && !is.null(wh) && nchar(wh$to %||% ""))
        keys_to_hide <- c(keys_to_hide, paste0("ax_out:", parts[[1]], "|", parts[[2]], "|", wh$to))
    } else if (grepl("^ax_out:", key)) {
      parts <- strsplit(sub("^ax_out:", "", key), "\\|", fixed = FALSE)[[1]]
      if (length(parts) >= 2L)
        keys_to_hide <- c(keys_to_hide, paste0("ax_fc:", parts[[1]], "|", parts[[2]]))
    }
    if (is.null(wh)) return()
    hidden <- wh_hidden_edges(wh)
    new_keys <- setdiff(unique(keys_to_hide), hidden)
    if (length(new_keys)) {
      rv$wh_diagram_hidden_edges[[wh$key]] <- c(hidden, new_keys)
      rv$dirty <- TRUE
    }
  }, ignoreInit = TRUE)

  output$evidence_conceptual_ui <- renderUI({
    rv$wh_order_rev
    if (t6_provisional()) return(diagram_ui("evidence_provisional", hide_header = TRUE, provisional = TRUE))
    revised_model_ui()
  })
  revised_model_parts <- function() {
    whs <- rv$working_hypotheses
    list(kept = Filter(wh_in_revised_model, whs))
  }
  sel_relation_text <- function(wh, dids) {
    did <- function(w) dids[[w$key %||% ""]]
    keep <- function(ws) Filter(function(w) (w$key %||% "") %in% names(dids), ws)
    r <- wh_relation(wh)
    own <- if (!is.null(r) && (r$other$key %||% "") %in% names(dids)) paste("expanded from", did(r$other))
    by <- vapply(keep(lapply(wh_related_by(wh), `[[`, "other")), function(w) paste("expanded by", did(w)), "")
    rivals <- keep(wh_rivals(wh))
    riv <- if (length(rivals)) paste("rival of", paste(vapply(rivals, did, ""), collapse = ", "))
    paste(c(own, by, riv), collapse = ", ")
  }
  revisions_rows <- function(whs = rv$working_hypotheses, dids = NULL) lapply(whs, function(wh) {
    v <- rv$wh_verdicts[[wh$key %||% ""]] %||% list()
    list(wh = wh, id = if (is.null(dids)) wh$id else dids[[wh$key]],
      relation = if (is.null(dids)) paste(Filter(nchar, c(wh_relation_text(wh), wh_rival_text(wh))), collapse = ", ")
        else sel_relation_text(wh, dids),
      counts = wh_total_counts(wh$id, rv$wh_assignments), why = trimws(v$why %||% ""))
  })
  revisions_table_ui <- function(whs = rv$working_hypotheses, dids = NULL) {
    rows <- revisions_rows(whs, dids)
    if (!length(rows)) return(NULL)
    div(class="revised-statements",
      h6("Verdicts table"),
      tags$table(class="revisions-table",
        tags$thead(tags$tr(tags$th("Working hypothesis"), tags$th("Evidence and verdict"), tags$th(wh_reason_heading()))),
        tags$tbody(lapply(rows, function(r) tags$tr(
          tags$td(tags$b(paste0(r$id, ":")), " ", wh_full_text(r$wh),
            if (nchar(r$relation)) tags$span(class="revised-why", paste0(" (", r$relation, ")"))),
          tags$td(wh_counts_spans(r$counts), " ", wh_verdict_tag(r$wh)), tags$td(r$why))))))
  }
  revised_model_ui <- function() {
    tagList(
      diagram_ui("evidence", hide_header = TRUE),
      revisions_table_ui())
  }

  assign_items <- function(assigns) {
    item_of <- setNames(vapply(rv$segs, function(s) s$intv_id %||% "", ""), vapply(rv$segs, function(s) s$id %||% "", ""))
    unname(item_of[vapply(assigns, function(a) a$seg_id %||% "", "")])
  }
  wh_item_counts <- function(assigns) {
    items <- assign_items(assigns)
    vapply(names(WH_STATUS_LETTERS), function(st)
      length(unique(items[vapply(assigns, function(a) (a$status %||% "supports") == st, TRUE)])), integer(1))
  }
  wh_negative_cases <- function(wh) {
    nc <- rv$negative_cases[[wh$key %||% ""]] %||% list()
    nc[intersect(names(nc), names(rv$intv))]
  }
  wh_negative_cases_ui <- function(wh) {
    nc <- wh_negative_cases(wh)
    if (!length(nc)) return(NULL)
    div(class="wh-negative-cases",
      div(class="wh-verdict-label", paste0("Negative cases (", length(nc), ")")),
      lapply(names(nc), function(nm) div(class="wh-nc-row", HTML(paste0("<b>", htmltools::htmlEscape(nm), "</b>: ",
        if (nchar(nc[[nm]])) htmltools::htmlEscape(nc[[nm]]) else "<span style=\"color:#6b6b6b;\">no note yet</span>")))))
  }
  output$evidence_matrix_ui <- renderUI(evidence_matrix_view(t6_whs()))
  evidence_matrix_view <- function(whs, dids = NULL, attr_id = "matrix_attr") {
    did <- function(wh) if (!is.null(dids) && (wh$key %||% "") %in% names(dids)) dids[[wh$key]] else wh$id
    items <- unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names = FALSE)
    if (!length(whs) || !length(items))
      return(p(em("Add working hypotheses and data to see evidence by data item."), style="color:#6b6b6b;"))
    by_wh <- lapply(whs, function(wh) {
      a <- wh_assignments_for(wh_id = wh$id)
      split(a, factor(assign_items(a), levels = items))
    })
    attrs <- data_attr_names()
    grp <- input[[attr_id]] %||% ""
    if (!grp %in% attrs) grp <- ""
    gval <- function(nm) { v <- item_attr(nm, grp); if (nchar(v)) v else "(not set)" }
    if (nchar(grp)) {
      vals <- vapply(items, gval, "")
      def_vals <- Find(function(d) identical(d$name, grp), rv$attr_defs)$values
      lv <- c(intersect(def_vals, vals), sort(setdiff(unique(vals), c(def_vals, "(not set)"))),
              if ("(not set)" %in% vals) "(not set)")
      items <- items[order(match(vals, lv))]
    }
    cell <- function(i, nm) {
      wh <- whs[[i]]
      counts <- wh_counts_for_assigns(by_wh[[i]][[nm]] %||% list())
      nc <- !is.null(rv$negative_cases[[wh$key]][[nm]])
      tags$td(class=paste("matrix-cell", if (nc) "nc"), `data-wh-key`=wh$key, `data-wh-id`=wh$id, `data-wh-label`=did(wh), `data-item`=nm, tabindex="0",
        title=paste0(did(wh), " \u00B7 ", nm, if (nc) ": click to open this negative case in the Memobook" else ": click to mark as a negative case"),
        if (sum(counts) > 0) wh_counts_spans(counts) else tags$span(class="matrix-none", "\u00B7"),
        if (nc) tags$span(class="sr-only", "Negative case"))
    }
    group_row <- function(val, its) tags$tr(class="matrix-group",
      tags$td(paste0(grp, ": ", val, " (", length(its), ")")),
      lapply(seq_along(whs), function(i) {
        a <- unlist(by_wh[[i]][its], recursive = FALSE) %||% list()
        ex <- wh_counts_for_assigns(a)
        tags$td(title = paste0("Data items in this group with evidence: ", wh_counts_text(wh_item_counts(a))),
          if (sum(ex) > 0) wh_counts_spans(ex) else "")
      }))
    rows <- list(); last <- NULL
    for (nm in items) {
      if (nchar(grp) && !identical(gval(nm), last)) {
        last <- gval(nm)
        rows[[length(rows)+1]] <- group_row(last, items[vapply(items, gval, "") == last])
      }
      rows[[length(rows)+1]] <- tags$tr(tags$th(class=paste("matrix-item", if (nchar(grp)) "matrix-item-grouped"), nm),
        lapply(seq_along(whs), cell, nm = nm))
    }
    n <- length(items)
    div(class="evidence-matrix",
      div(class="matrix-toolbar",
        if (length(attrs)) selectInput(attr_id, "Group by attribute:", choices = c("None" = "", attrs),
          selected = grp, width = "220px", selectize = FALSE)
        else tags$span(class="matrix-hint", "To group rows, define attributes such as age group with + Data attributes in Data and coding.")),
      div(class="matrix-scroll", tags$table(class="matrix-table",
        tags$thead(tags$tr(tags$th("Data item"), lapply(whs, function(wh) tags$th(title = wh_full_text(wh),
          did(wh), if (nchar(wh_verdict_label(wh))) div(class="matrix-verdict", wh_verdict_label(wh)))))),
        tags$tbody(rows),
        tags$tfoot(
          tags$tr(tags$th("Excerpts"), lapply(whs, function(wh) {
            ct <- wh_counts_for_assigns(wh_assignments_for(wh_id = wh$id))
            tags$td(if (sum(ct) > 0) wh_counts_spans(ct) else "")
          })),
          tags$tr(tags$th(paste0("Data items with evidence (of ", n, ")")), lapply(seq_along(whs), function(i) {
            ic <- wh_item_counts(wh_assignments_for(wh_id = whs[[i]]$id))
            tags$td(if (sum(ic) > 0) wh_counts_spans(ic) else "")
          })),
          tags$tr(tags$th("Negative cases"), lapply(whs, function(wh) tags$td(length(wh_negative_cases(wh)))))))),
      p(class="matrix-hint", "Cells count excerpts; the \u201CData items with evidence\u201D row counts data items. A red outline marks a negative case; click a cell to mark or open one."))
  }
  output$evidence_hypotheses_ui <- renderUI({
    rv$wh_diagram_sel
    rv$wh_diagram_edge_dirs
    rv$wh_diagram_hidden_edges
    rv$wh_assignments
    rv$wh_pathway_filter
    rv$fc
    rv$segs
    show_other <- !isTRUE(input$wh_diagram_hide_other)
    wh_diagram_section_ui(show_other, pathway_filter = rv$wh_pathway_filter, whs = t6_whs())
  })

  output$selected_conceptual_ui <- renderUI(selected_conceptual_section_ui())
  observeEvent(input$sel_wh_pick, rv$sel_wh_pick <- input$sel_wh_pick %||% "", ignoreInit = TRUE)

  wh_verdict_tag <- function(wh) {
    lbl <- wh_verdict_label(wh)
    if (!nchar(lbl)) return(NULL)
    tags$span(class=paste("wh-verdict-tag", gsub(" ", "_", lbl, fixed=TRUE)),
      paste0(toupper(substr(lbl, 1, 1)), substring(lbl, 2)))
  }
  wh_relation_tag <- function(wh) {
    cap <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
    txt <- wh_relation_text(wh)
    rival <- wh_rival_text(wh)
    if (!nchar(txt) && !nchar(rival)) return(NULL)
    tagList(if (nchar(txt)) tags$span(class="wh-relation-tag", cap(txt)),
      if (nchar(rival)) tags$span(class="wh-relation-tag rival", cap(rival)))
  }
  wh_rival_controls <- function(wh) {
    key <- wh$key %||% ""
    others <- Filter(function(w) !identical(w$key %||% "", key), rv$working_hypotheses)
    if (!length(others)) return(NULL)
    rival <- rv$wh_verdicts[[key]]$rival %||% ""
    div(class="wh-relation-row rel-rival",
      tags$span("Rival of"),
      tags$select(class="wh-rival-of", `data-wh-key`=key, `aria-label`=paste(wh$id, "rival of"),
        tags$option(value="", "\u2014"),
        lapply(others, function(w) tags$option(value=w$key %||% "",
          selected=if (identical(w$key %||% "", rival)) NA else NULL,
          paste0(w$id, ": ", wh_full_text(w))))))
  }
  mark_wh_contradicted <- function(key, by_id) {
    o <- Find(function(w) identical(w$key %||% "", key), rv$working_hypotheses)
    v <- rv$wh_verdicts[[key]] %||% list()
    was <- v$verdict %||% ""
    if (is.null(o) || identical(was, "contradicted")) return(invisible(NULL))
    v$verdict <- "contradicted"
    rv$wh_verdicts[[key]] <- v
    add_log(paste0("Verdict for ", o$id, ": Contradicted",
      if (nchar(was)) paste0(" (was ", WH_VERDICTS[[was]], ")") else "", ", when ", by_id, " was added."))
    if (identical(was, "supported"))
      showNotification(paste0(o$id, " was Supported and is now Contradicted. Say why in its card."),
        type = "warning", duration = 8)
    invisible(NULL)
  }
  wh_relation_controls <- function(wh) {
    key <- wh$key %||% ""
    loop <- wh_grown_from_keys(key)
    others <- Filter(function(w) !(w$key %||% "") %in% c(key, loop), rv$working_hypotheses)
    if (!length(others)) return(NULL)
    v <- rv$wh_verdicts[[key]] %||% list()
    from <- v$from %||% ""
    if (!nchar(from) && !wh_from_coding(wh)) return(NULL)
    div(class="wh-relation-row rel-from",
      tags$span("Expanded from"),
      tags$select(class="wh-relation-from", `data-wh-key`=key, `aria-label`=paste(wh$id, "expanded from"),
        tags$option(value="", "\u2014"),
        lapply(others, function(w) tags$option(value=w$key %||% "",
          selected=if (identical(w$key %||% "", from)) NA else NULL,
          paste0(w$id, ": ", wh_full_text(w))))))
  }
  wh_unlinked_segs <- function(wh, pathway = NULL) {
    fcs <- intersect(c(wh$from %||% "", wh$to %||% ""), names(rv$fc))
    if (!length(fcs)) return(list())
    linked <- vapply(wh_assignments_for(wh_id = wh$id), function(a) a$seg_id %||% "", character(1))
    idx <- code_index()
    under <- unique(unlist(lapply(fcs, function(f) idx$seg_ids_by_fc[[wh_fc_key_for(f, rv$fc)]])))
    ac_all <- rv$ac
    Filter(function(seg) {
      id <- seg$id %||% ""
      if (id %in% linked || !(id %in% under)) return(FALSE)
      if (!is.null(pathway) && nchar(pathway$axial %||% "") && !wh_seg_under_axial(seg, pathway$axial, ac_all))
        return(FALSE)
      TRUE
    }, rv$segs)
  }
  nc_mark <- function(wh_ids = character(0), item = "", labels = wh_ids) tags$span(class="nc-mark",
    title="This data item is flagged as a negative case (Evidence, Attributes table and negative cases)",
    "Negative case", if (length(wh_ids)) tagList(" \u00B7 ", lapply(seq_along(wh_ids), function(i) tagList(if (i > 1) ", ",
      if (nzchar(item)) tags$span(class="nc-link", `data-nc-key`=paste0(wh_ids[[i]], "|", item), tabindex="0", role="button",
        title=paste("Show the negative case for", labels[[i]], "in the Memobook"), labels[[i]], .noWS = "outside") else labels[[i]]))),
    .noWS = c("after-begin", "before-end"))
  nc_keys_for <- function(item, wh_ids) {
    ids <- intersect(unique(wh_ids), item_nc_wh_ids(item %||% ""))
    if (!length(ids)) return(character(0))
    stats::setNames(paste0(ids, "|", item), ids)
  }
  item_nc_wh_ids <- function(item) {
    ids <- vapply(rv$working_hypotheses, function(w)
      if (!is.null(rv$negative_cases[[w$key %||% ""]][[item]])) w$id else "", character(1))
    ids[nchar(ids) > 0]
  }
  wh_verdict_block <- function(wh) {
    key <- wh$key %||% ""
    v <- rv$wh_verdicts[[key]] %||% list()
    text_box <- function(field, heading, rows = 2L, placeholder = NULL) tagList(
      tags$label(class="wh-verdict-label", heading),
      tags$textarea(class="wh-verdict-text form-control", `data-wh-key`=key, `data-field`=field,
        `aria-label`=paste(wh$id, tolower(heading)), rows=rows, placeholder=placeholder, v[[field]] %||% ""))
    cur <- v$verdict %||% ""
    expanded <- identical(cur, "expanded")
    div(class="wh-verdict-block",
      tags$label(class="wh-verdict-label", "Verdict"),
      div(class="wh-verdict-row",
        lapply(names(WH_VERDICTS), function(k)
          tags$button(type="button", class=paste("wh-verdict-btn", k, if (identical(cur, k)) "on"),
            `aria-pressed`=if (identical(cur, k)) "true" else "false",
            `data-wh-key`=key, `data-verdict`=k, WH_VERDICTS[[k]])),
        if (!nchar(cur)) tags$span(class="wh-verdict-hint", "Not decided yet")),
      if (expanded) wh_relation_controls(wh),
      div(class="wh-condition-head",
        tags$label(class="wh-verdict-label", "Condition"),
        tags$select(class="wh-condition-connector", `data-wh-key`=key, `data-field`="connector", `aria-label`=paste(wh$id, "condition connector"),
          lapply(seq_along(CONDITION_CHOICES), function(i) {
            val <- if (nzchar(names(CONDITION_CHOICES)[i])) names(CONDITION_CHOICES)[i] else CONDITION_CHOICES[[i]]
            tags$option(value=val, selected=if (identical(val, wh_condition_parts(wh)$choice)) NA else NULL, CONDITION_CHOICES[[i]])
          }))),
      tags$textarea(class="wh-verdict-text form-control", `data-wh-key`=key, `data-field`="condition",
        rows=1L, `aria-label`=paste(wh$id, "condition"), placeholder = "When does this WH hold? Leave blank if always.", v$condition %||% ""),
      wh_rival_controls(wh),
      text_box("why", wh_reason_heading()))
  }
  emergent_unlinked_ui <- function() {
    rv$fac_names
    linked <- unlist(lapply(rv$var_links, function(l) c(l$from_id %||% "", l$to_id %||% "")))
    recs <- Filter(function(r) identical(var_origin(r$id), "emergent") && !(r$id %in% linked),
      current_variable_records())
    if (!length(recs)) return(NULL)
    div(class="emergent-list",
      h6("Emergent variables not in a relationship yet"),
      lapply(recs, function(r) div(class="emergent-row",
        tags$span(r$name), tags$span(class="var-origin-tag", "Emergent"),
        tags$button(type="button", class="btn btn-xs btn-default emergent-add-link",
          `data-var-id`=r$id, "Add relationship"))))
  }
  show_emergent_wizard <- function(name = "", from_key = "", dir = "", to = "") {
    whs <- rv$working_hypotheses
    wh_choices <- c(setNames("", "\u2014 none \u2014"),
      setNames(vapply(whs, function(w) w$key %||% "", ""),
        vapply(whs, function(w) paste0(w$id, ": ", trimws(sub("[.]+$", "", wh_full_text(w)))), "")))
    showModal(modalDialog(
      title = "Add emergent variable",
      p(class="ew-hint", "A construct you found while coding that the model does not have yet.",
        "It becomes a factor variable and a selective code."),
      textInput("ew_name", "New variable", value = name, width = "100%", placeholder = "e.g. Grandchildren's age"),
      div(class="ew-row",
        selectizeInput("ew_dir", "Relationship", choices = c(setNames("", ""), LINK_DIRS), selected = dir,
          options = list(create = TRUE, placeholder = "Select or type...")),
        selectInput("ew_to", "To variable", choices = c("-- select --" = "", variable_choices()),
          selected = to, selectize = FALSE)),
      selectInput("ew_from", "Expanded from (optional)", choices = wh_choices, selected = from_key,
        selectize = FALSE, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_emergent_wizard", "Add", class = "btn-primary")),
      easyClose = FALSE))
  }
  observeEvent(input$confirm_emergent_wizard, {
    nm <- trimws(input$ew_name %||% "")
    dir <- trimws(input$ew_dir %||% "")
    to <- input$ew_to %||% ""
    from_key <- input$ew_from %||% ""
    if (!nchar(nm) || !nchar(dir) || !nchar(to)) {
      showNotification("Name the new variable and choose its relationship and the variable it affects.", type = "warning")
      return()
    }
    sync_variable_state()
    same <- Find(function(r) identical(tolower(r$name), tolower(nm)), current_variable_records())
    if (!is.null(same) && !identical(var_origin(same$id), "emergent")) {
      showNotification(paste0("\u201C", nm, "\u201D is already a variable in the model. Use another name, ",
        "or mark that variable Emergent in Conceptual model."), type = "warning", duration = 6)
      return()
    }
    if (!is.null(same) && identical(same$id, to)) {
      showNotification("Choose another variable for it to affect.", type = "warning")
      return()
    }
    push_history()
    if (is.null(same)) {
      ensure_selective_code(nm, notify = FALSE)
      slot <- which(trimws(rv$fac_vals) == nm)[1]
      if (is.na(slot)) return()
      var_id <- rv$fac_ids[slot]
      rv$variable_inputs_pending <- TRUE
    } else {
      var_id <- same$id
      ensure_selective_code(nm, notify = FALSE)
    }
    new_link <- list(from_id = var_id, direction = dir, to_id = to)
    if (link_key(new_link) %in% vapply(rv$var_links, link_key, "")) {
      showNotification("That relationship is already in the model.", type = "warning")
      return()
    }
    rv$hidden_wh_keys <- setdiff(normalize_link_keys(rv$hidden_wh_keys), normalize_link_key(link_key(new_link)))
    apply_link_rows(c(link_rows_from_rv(), list(new_link)))
    nw <- Find(function(w) identical(w$from_id %||% "", var_id) && identical(w$to_id %||% "", to) &&
      identical(w$direction %||% "", dir), rv$working_hypotheses)
    if (is.null(nw)) {
      showNotification("The relationship could not be added.", type = "error")
      return()
    }
    v <- rv$wh_verdicts[[nw$key]] %||% list()
    if (nchar(from_key)) { v$from <- from_key; v$verdict <- "expanded" }
    rv$wh_verdicts[[nw$key]] <- v
    other <- Find(function(w) identical(w$key %||% "", from_key), rv$working_hypotheses)
    add_log(paste0("Added the emergent variable \u201C", nm, "\u201D and ", nw$id, " (",
      sub("[.]+$", "", nw$text %||% ""), ")",
      if (!is.null(other)) paste0(", expanded from ", other$id) else "", "."))
    rv$selected_wh <- nw$id
    rv$wh_cards_closed <- FALSE
    rv$dirty <- TRUE
    removeModal()
    push_state(session, rv)
    showNotification(paste0(nw$id, " added, Expanded. Its card is open in Evidence; link excerpts to it as evidence."),
      type = "message", duration = 6)
  }, ignoreInit = TRUE)
  observeEvent(input$var_rename_check, {
    x <- input$var_rename_check
    iid <- x$input_id %||% ""
    old <- trimws(x$old %||% "")
    new <- trimws(x$new %||% "")
    if (!nchar(new) && nchar(old)) {
      held <- if (grepl("^f[0-9]+$", iid)) fac_box_name(as.integer(sub("^f", "", iid)))
        else if (identical(iid, "outc")) outc_box_name(1L)
        else if (grepl("^outc[0-9]+$", iid)) outc_box_name(as.integer(sub("^outc", "", iid)))
        else ""
      if (nchar(held)) {
        updateTextInput(session, iid, value = held)
        showNotification(paste0("\u201C", held, "\u201D has relationships or codes, so it keeps its name until you type a new one."),
          type = "message")
      } else {
        rv$dirty <- TRUE
      }
      return()
    }
    rv$dirty <- TRUE
    if (!nchar(old) || !nchar(new) || identical(tolower(old), tolower(new))) return()
    var_id <- if (grepl("^f[0-9]+$", iid)) rv$fac_ids[as.integer(sub("^f", "", iid))]
      else if (identical(iid, "outc")) rv$outc_ids[1]
      else if (grepl("^outc[0-9]+$", iid)) rv$outc_ids[as.integer(sub("^outc", "", iid))]
      else NA_character_
    if (is.na(var_id %||% NA_character_)) return()
    whs <- Filter(function(w) var_id %in% c(w$from_id %||% "", w$to_id %||% ""), rv$working_hypotheses)
    n_ev <- vapply(whs, function(w) length(wh_assignments_for_hypothesis(w$id)), integer(1))
    if (!sum(n_ev)) return()
    rv$pending_rename <- list(input_id = iid, var_id = var_id, old = old, new = new,
      wh_key = whs[[which.max(n_ev)]]$key)
    ids <- vapply(whs[n_ev > 0], function(w) w$id, "")
    showModal(modalDialog(
      title = "Same idea or a different construct?",
      p(paste0("You renamed \u201C", old, "\u201D to \u201C", new, "\u201D. ",
        paste(ids, collapse = " and "), if (length(ids) > 1) " use" else " uses", " this variable, with ",
        sum(n_ev), " linked excerpt", if (sum(n_ev) != 1) "s", " judged against \u201C", old, "\u201D.")),
      tags$ul(
        tags$li(tags$b("Same idea, better wording:"), " the WHs keep their excerpts, verdicts and counts."),
        tags$li(tags$b("A different construct:"), paste0(" the name goes back to \u201C", old,
          "\u201D, and you add \u201C", new, "\u201D as an emergent variable, with its own WH and evidence."))),
      footer = tagList(actionButton("rename_cancel", "Cancel"), actionButton("rename_same", "Same idea, better wording"),
        actionButton("rename_new", "A different construct", class = "btn-primary")),
      easyClose = FALSE))
  }, ignoreInit = TRUE)
  observeEvent(input$rename_same, {
    pr <- rv$pending_rename
    rv$pending_rename <- NULL
    removeModal()
    if (!is.null(pr)) add_log(paste0("Renamed the variable \u201C", pr$old, "\u201D to \u201C", pr$new,
      "\u201D (same idea, better wording)."))
  }, ignoreInit = TRUE)
  rename_put_back <- function(pr) {
    if (grepl("^f[0-9]+$", pr$input_id)) {
      rv$fac_vals[as.integer(sub("^f", "", pr$input_id))] <- pr$old
    } else {
      rv$outc_vals[if (identical(pr$input_id, "outc")) 1L else as.integer(sub("^outc", "", pr$input_id))] <- pr$old
    }
    updateTextInput(session, pr$input_id, value = pr$old)
  }
  observeEvent(input$rename_cancel, {
    pr <- rv$pending_rename
    rv$pending_rename <- NULL
    removeModal()
    if (!is.null(pr)) rename_put_back(pr)
  }, ignoreInit = TRUE)
  observeEvent(input$rename_new, {
    pr <- rv$pending_rename
    rv$pending_rename <- NULL
    removeModal()
    if (is.null(pr)) return()
    rename_put_back(pr)
    wh <- Find(function(w) identical(w$key %||% "", pr$wh_key), rv$working_hypotheses)
    from_end <- !is.null(wh) && identical(wh$from_id %||% "", pr$var_id)
    shinyjs::delay(1200, show_emergent_wizard(name = pr$new, from_key = pr$wh_key,
      dir = if (from_end) wh$direction %||% "" else "", to = if (from_end) wh$to_id %||% "" else ""))
  }, ignoreInit = TRUE)
  observeEvent(input$var_origin_set, {
    x <- input$var_origin_set
    id <- x$id %||% ""
    if (!nchar(id) || !(x$origin %||% "") %in% c("provisional", "emergent")) return()
    was <- rv$var_origin[[id]] %||% "provisional"
    rv$var_origin[[id]] <- x$origin
    if (!identical(was, x$origin)) {
      ch <- variable_choices()
      nm <- names(ch)[ch == id][1]
      if (!is.na(nm)) add_log(paste0("Marked the variable \u201C", nm, "\u201D as ", x$origin, "."))
    }
    rv$dirty <- TRUE
  }, ignoreInit=TRUE)
  observeEvent(input$wh_verdict_set, {
    x <- input$wh_verdict_set
    key <- x$key %||% ""
    field <- x$field %||% ""
    val <- x$value %||% ""
    if (!nchar(key) || !field %in% c("verdict", "why", "from", "condition", "rival", "connector")) return()
    if (identical(field, "connector") && !val %in% c(CONDITION_CONNECTORS, "own")) return()
    if (identical(field, "rival") && nchar(val) && (identical(val, key) ||
      !val %in% vapply(rv$working_hypotheses, function(w) w$key %||% "", ""))) return()
    if (identical(field, "verdict") && nchar(val) && !val %in% names(WH_VERDICTS)) return()
    if (identical(field, "from") && val %in% c(key, wh_grown_from_keys(key))) {
      showNotification("That WH is already expanded from this one.", type="warning")
      return()
    }
    v <- rv$wh_verdicts[[key]] %||% list()
    old <- v
    if (identical(old[[field]] %||% "", val)) return()
    push_history()
    v[[field]] <- val
    rv$wh_verdicts[[key]] <- v
    rv$dirty <- TRUE
    wh <- Find(function(w) identical(w$key %||% "", key), rv$working_hypotheses)
    wid <- if (is.null(wh)) "a WH" else wh$id
    other_id <- function(k) { o <- Find(function(w) identical(w$key %||% "", k), rv$working_hypotheses)
      if (is.null(o)) "none" else o$id }
    if (identical(field, "verdict") && !identical(old$verdict %||% "", val))
      add_log_merged(paste0("verdict:", key), function(last) {
        was <- if (is.null(last)) old$verdict %||% "" else last$was
        if (identical(was, val)) return(NULL)
        list(was = was, action = paste0("Verdict for ", wid, ": ", if (nchar(val)) WH_VERDICTS[[val]] else "cleared",
          if (nchar(was)) paste0(" (was ", WH_VERDICTS[[was]], ")") else "", "."))
      })
    if (identical(field, "from") && !identical(old$from %||% "", val))
      add_log(paste0(wid, " expanded from: ", if (nchar(val)) other_id(val) else "none", "."))
    if (identical(field, "rival") && !identical(old$rival %||% "", val)) {
      was <- old$rival %||% ""
      if (nchar(was) && identical(rv$wh_verdicts[[was]]$rival %||% "", key)) rv$wh_verdicts[[was]]$rival <- ""
      if (nchar(val) && !nchar(rv$wh_verdicts[[val]]$rival %||% "")) {
        o <- rv$wh_verdicts[[val]] %||% list()
        o$rival <- key
        rv$wh_verdicts[[val]] <- o
      }
      add_log(paste0(wid, " rival of: ", if (nchar(val)) other_id(val) else "none", "."))
    }
  }, ignoreInit=TRUE)
  observeEvent(input$emergent_add_link, {
    id <- input$emergent_add_link %||% ""
    choices <- variable_choices()
    nm <- names(choices)[match(id, choices)]
    if (!nchar(id) || is.na(nm)) return()
    rv$pending_emergent_from <- id
    showModal(modalDialog(
      title = paste0("Add a relationship from “", nm, "”"),
      selectizeInput("emergent_link_dir", "Relationship direction",
        choices=c(setNames("", ""), LINK_DIRS),
        options=list(create=TRUE, placeholder="Select or type a relationship...")),
      selectInput("emergent_link_to", "To variable",
        choices=c("-- select --"="", choices[choices != id]), selectize=FALSE),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_emergent_link", "Add", class="btn-primary")),
      easyClose = TRUE))
  }, ignoreInit=TRUE)
  observeEvent(input$confirm_emergent_link, {
    from <- rv$pending_emergent_from %||% ""
    dir <- trimws(input$emergent_link_dir %||% "")
    to <- input$emergent_link_to %||% ""
    if (!nchar(from) || !nchar(dir) || !nchar(to)) {
      showNotification("Choose a direction and a variable.", type="warning")
      return()
    }
    push_history()
    sync_variable_state()
    n <- rv$n_links + 1L
    rv$link_from_vals[n] <- from
    rv$link_dir_vals[n] <- dir
    rv$link_to_vals[n] <- to
    rows <- c(link_rows(), list(list(from_id=from, direction=dir, to_id=to)))
    rv$n_links <- n
    res <- resolve_link_rows(rows)
    rv$var_links <- res$links
    rv$link_row_last <- res$last
    rv$link_reload <- isolate(rv$link_reload) + 1L
    rv$link_inputs_pending <- TRUE
    reconcile_working_hypotheses(res$key_map)
    rv$pending_emergent_from <- ""
    rv$dirty <- TRUE
    removeModal()
    push_state(session, rv)
  }, ignoreInit=TRUE)

  diagram_png <- function(ui, max_w = 6.5, max_h = 8.5) {
    if (!requireNamespace("rsvg", quietly = TRUE)) return(NULL)
    html <- as.character(ui)
    svg <- regmatches(html, regexpr("<svg[\\s\\S]*</svg>", html, perl = TRUE))
    vb <- regmatches(svg, regexpr('viewBox="[^"]+"', svg))
    if (!length(svg) || !length(vb)) return(NULL)
    vb <- as.numeric(strsplit(gsub('viewBox=|"', "", vb), " ")[[1]])
    if (!grepl('^<svg[^>]*xmlns=', svg)) svg <- sub("<svg", '<svg xmlns="http://www.w3.org/2000/svg"', svg, fixed = TRUE)
    svg <- sub("(<svg[^>]*>)", paste0("\\1<style>", DIAGRAM_EXPORT_CSS, "</style>"), svg)
    f <- tempfile(fileext = ".png")
    ok <- tryCatch({ rsvg::rsvg_png(charToRaw(enc2utf8(svg)), f, width = round(vb[3] * 2)); TRUE },
      error = function(e) { message("[DEBUG] ", format(Sys.time()), " diagram_png: ", conditionMessage(e)); FALSE })
    if (!ok) return(NULL)
    w <- min(max_w, vb[3] / 110, max_h * vb[3] / vb[4])
    list(file = f, w = w, h = w * vb[4] / vb[3])
  }
  provisional_word_section <- function(doc, add) {
    rec <- rv$model_record
    if (!is_deductive() || (is.null(rec) && !isTRUE(model_has_revisions()))) return(doc)
    rec_whs <- provisional_source()$whs
    if (!is.null(word_scope)) {
      rec_whs <- Filter(function(w) (w$now_key %||% w$key %||% "") %in% word_scope$keys, rec_whs)
      if (!length(rec_whs)) return(doc)
    }
    doc <- add(doc, "Provisional model", "heading 2")
    if (!is.null(rec)) doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0("Recorded ", log_time_text(rec$time), ".")),
      fp_p = officer::fp_par(padding.bottom = 6, keep_with_next = TRUE)))
    png <- diagram_png(diagram_ui("provisional_word", hide_header = TRUE, provisional = TRUE,
      selected_whs = word_scope$whs, renumber = isTRUE(word_scope$renumber)))
    if (!is.null(png)) doc <- officer::body_add_img(doc, png$file, width = png$w, height = png$h)
    for (w in rec_whs) {
      cur <- Find(function(z) identical(z$key %||% "", w$now_key %||% w$key), rv$working_hypotheses)
      doc <- add(doc, paste0(if (is.null(cur)) "Removed since" else ws_id(cur$id), ": ", w$text))
    }
    add(doc, " ")
  }
  add_word_revised_model <- function(doc, add) {
    if (!length(rv$working_hypotheses)) return(doc)
    parts <- revised_model_parts()
    doc <- add(doc, "Revised model", "heading 2")
    png <- diagram_png(diagram_ui("revised", hide_header = TRUE, selected_whs = word_scope$whs, renumber = isTRUE(word_scope$renumber)))
    if (!is.null(png)) doc <- officer::body_add_img(doc, png$file, width = png$w, height = png$h)
    else for (wh in Filter(ws_has, parts$kept)) doc <- add(doc, paste0(ws_id(wh$id), ": ", wh_full_text(wh)))
    add(doc, " ")
  }
  docx_kids <- function(node, name, ns) {
    k <- xml2::xml_children(node)
    k[xml2::xml_name(k, ns) == name]
  }
  docx_first_text <- function(p, ns) {
    for (r in docx_kids(p, "w:r", ns)) {
      t <- docx_kids(r, "w:t", ns)
      if (length(t)) return(t[[1]])
    }
    NULL
  }
  docx_heading_paras <- function(x, ns, ids) {
    pred <- paste(sprintf("@w:val='%s'", ids[!is.na(ids)]), collapse = " or ")
    list(heads = xml2::xml_find_all(x, sprintf("//w:body/w:p[w:pPr/w:pStyle[%s]]", pred), ns),
      lvl = match(xml2::xml_attr(xml2::xml_find_all(x, sprintf("//w:body/w:p/w:pPr/w:pStyle[%s]", pred), ns), "val"), ids))
  }
  docx_number_headings <- function(doc) {
    x <- doc$doc_obj$get()
    ns <- xml2::xml_ns(x)
    si <- officer::styles_info(doc)
    ids <- vapply(paste("heading", 1:3), function(nm) si$style_id[si$style_type == "paragraph" & si$style_name == nm][1], "")
    n <- c(0L, 0L, 0L)
    if (all(is.na(ids))) return(invisible(doc))
    hp <- docx_heading_paras(x, ns, ids)
    for (k in seq_along(hp$heads)) {
      lvl <- hp$lvl[k]
      t <- docx_first_text(hp$heads[[k]], ns)
      if (is.na(lvl) || is.null(t) || !nchar(trimws(xml2::xml_text(t)))) next
      n[lvl] <- n[lvl] + 1L
      if (lvl < 3L) n[(lvl + 1L):3L] <- 0L
      tn <- xml2::xml_contents(t)[[1]]
      xml2::xml_text(tn) <- paste0(if (lvl == 1L) paste0(n[1], ". ") else paste0(paste(n[seq_len(lvl)], collapse = "."), " "),
        xml2::xml_text(t))
    }
    invisible(doc)
  }
  docx_fill_toc <- function(doc) {
    x <- doc$doc_obj$get()
    ns <- xml2::xml_ns(x)
    toc_p <- xml2::xml_find_first(x, "//w:body/w:p[w:r/w:instrText[starts-with(normalize-space(.), 'TOC')]]", ns)
    if (inherits(toc_p, "xml_missing")) return(invisible(doc))
    si <- officer::styles_info(doc)
    sid <- function(nm) si$style_id[si$style_type == "paragraph" & si$style_name == nm][1]
    head_ids <- vapply(paste("heading", 1:3), sid, "")
    toc_ids <- vapply(paste("toc", 1:3), function(nm) sid(nm) %||% NA_character_, "")
    for (k in 2:3) if (is.na(toc_ids[k])) toc_ids[k] <- toc_ids[k - 1]
    if (all(is.na(head_ids))) return(invisible(doc))
    hp <- docx_heading_paras(x, ns, head_ids)
    heads <- hp$heads
    esc <- function(t) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", t, fixed = TRUE), fixed = TRUE), fixed = TRUE)
    txts <- vapply(seq_along(heads), function(i) trimws(xml2::xml_text(heads[[i]])), "")
    use <- which(nchar(txts) > 0)
    if (!length(use)) return(invisible(doc))
    marks <- xml2::xml_children(xml2::read_xml(paste0('<w:body xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
      paste0('<w:bookmarkStart w:id="', 90000 + use, '" w:name="_TocQ', use, '"/><w:bookmarkEnd w:id="', 90000 + use, '"/>', collapse = ""),
      '</w:body>')))
    entries <- character(0)
    for (k in seq_along(use)) {
      i <- use[k]
      h <- heads[[i]]
      lvl <- hp$lvl[i]
      txt <- txts[i]
      bm <- paste0("_TocQ", i)
      xml2::xml_add_sibling(docx_kids(h, "w:pPr", ns)[[1]], marks[[2L * k - 1L]], .where = "after")
      xml2::xml_add_child(h, marks[[2L * k]])
      field_start <- if (!length(entries)) paste0('<w:r><w:fldChar w:fldCharType="begin"/></w:r>',
        '<w:r><w:instrText xml:space="preserve"> TOC \\o "1-3" \\h \\z \\u </w:instrText></w:r>',
        '<w:r><w:fldChar w:fldCharType="separate"/></w:r>') else ""
      entries <- c(entries, paste0('<w:p><w:pPr><w:pStyle w:val="', toc_ids[lvl], '"/><w:spacing w:after="40"/><w:ind w:left="', (lvl - 1) * 440, '"/></w:pPr>',
        field_start, '<w:hyperlink w:anchor="', bm, '" w:history="1"><w:r><w:rPr><w:sz w:val="22"/><w:szCs w:val="22"/></w:rPr><w:t xml:space="preserve">', esc(txt),
        '</w:t></w:r></w:hyperlink></w:p>'))
    }
    if (!length(entries)) return(invisible(doc))
    entries <- c(entries, paste0('<w:p><w:r><w:rPr><w:i/><w:color w:val="666666"/><w:sz w:val="18"/></w:rPr>',
      '<w:t xml:space="preserve">To add page numbers, right-click this list and choose Update Field.</w:t></w:r>',
      '<w:r><w:fldChar w:fldCharType="end"/></w:r></w:p>'))
    frag <- xml2::read_xml(paste0('<w:body xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
      paste(entries, collapse = ""), '</w:body>'))
    for (node in xml2::xml_children(frag)) xml2::xml_add_sibling(toc_p, node, .where = "before")
    xml2::xml_remove(toc_p)
    invisible(doc)
  }
  docx_page_footer <- function() officer::block_list(officer::fpar(officer::run_word_field("PAGE"),
    fp_p = officer::fp_par(text.align = "center")))
  docx_fix_styles <- function(dir) {
    wns <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
    frag <- function(x) xml2::xml_children(xml2::read_xml(paste0('<w:x xmlns:w="', wns, '">', x, '</w:x>')))
    sf <- file.path(dir, "word", "styles.xml")
    st <- xml2::read_xml(sf)
    ns <- c(w = wns)
    xml2::xml_remove(xml2::xml_find_all(st, "//w:style[starts-with(w:name/@w:val, 'heading ')]/w:pPr/w:numPr", ns))
    for (k in 1:3) {
      old <- xml2::xml_find_first(st, sprintf("//w:style[w:name/@w:val='toc %d']", k), ns)
      id <- if (inherits(old, "xml_missing")) paste0("QualiaToc", k) else xml2::xml_attr(old, "styleId")
      new <- frag(sprintf(paste0('<w:style w:type="paragraph" w:styleId="%s"><w:name w:val="toc %d"/><w:basedOn w:val="Normal"/>',
        '<w:next w:val="Normal"/><w:uiPriority w:val="39"/><w:unhideWhenUsed/><w:pPr><w:spacing w:before="0" w:after="40"/>',
        '<w:ind w:left="%d"/></w:pPr><w:rPr><w:sz w:val="22"/><w:szCs w:val="22"/></w:rPr></w:style>'), id, k, (k - 1L) * 440L))[[1]]
      if (inherits(old, "xml_missing")) xml2::xml_add_child(st, new) else xml2::xml_replace(old, new)
    }
    xml2::write_xml(st, sf)
    df <- file.path(dir, "word", "document.xml")
    dx <- xml2::read_xml(df)
    brk <- xml2::xml_find_all(dx, "//w:body/w:p[w:pPr/w:sectPr][not(w:r)]/w:pPr/w:sectPr", ns)
    if (length(brk)) {
      for (s in brk) {
        pp <- xml2::xml_parent(s)
        for (k in xml2::xml_children(pp)) if (xml2::xml_name(k, ns) %in% c("w:spacing", "w:rPr")) xml2::xml_remove(k)
        tiny <- frag('<w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/><w:rPr><w:sz w:val="2"/><w:szCs w:val="2"/></w:rPr>')
        xml2::xml_add_sibling(s, tiny[[1]], .where = "before")
        xml2::xml_add_sibling(s, tiny[[2]], .where = "before")
      }
      xml2::write_xml(dx, df)
    }
    invisible(dir)
  }
  docx_finish <- function(f) {
    tryCatch({
      tmp <- tempfile("qualia_docx_")
      on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
      officer::unpack_folder(f, tmp)
      docx_fix_styles(tmp)
      font <- sprintf('<w:rFonts w:ascii="%1$s" w:hAnsi="%1$s" w:eastAsia="%1$s" w:cs="%1$s"/>', WORD_FONT)
      for (x in list.files(file.path(tmp, "word"), pattern = "\\.xml$", full.names = TRUE)) {
        txt <- readLines(x, warn = FALSE, encoding = "UTF-8")
        if (grepl("^footer[0-9]*\\.xml$", basename(x))) txt <- gsub(' w:dirty="true"', "", txt, fixed = TRUE)
        writeLines(gsub("<w:rFonts[^>]*/>", font, txt), x, useBytes = TRUE)
      }
      officer::pack_folder(tmp, f)
    }, error = function(e) message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      " docx_finish: ", conditionMessage(e)))
    invisible(f)
  }
  WORD_FONT <- "Times New Roman"
  word_par <- function(doc, ..., top = 0, bottom = 6) officer::body_add_fpar(doc, officer::fpar(...,
    fp_p = officer::fp_par(padding.top = top, padding.bottom = bottom)))
  word_li <- function(..., level = 1L, top = 0) officer::list_item(officer::fpar(...,
    fp_p = officer::fp_par(padding.top = top)), level = level)
  WORD_ROLE_FILL <- c(ic = "#C18434", ax = "#3C7CB5", fc = "#714CA6")
  WORD_GRAY <- "#6b6b6b"
  word_bold <- function() officer::fp_text_lite(bold = TRUE)
  word_counts_runs <- function(counts) {
    keep <- names(WH_STATUS_LETTERS)[counts[names(WH_STATUS_LETTERS)] > 0]
    lapply(keep, function(s) officer::ftext(paste0(WH_STATUS_LETTERS[[s]], counts[[s]], " "),
      officer::fp_text_lite(bold = TRUE, color = WH_STATUS_COLORS[[s]])))
  }
  word_counts_chunks <- function(counts) {
    keep <- names(WH_STATUS_LETTERS)[counts[names(WH_STATUS_LETTERS)] > 0]
    lapply(keep, function(s) flextable::as_chunk(paste0(WH_STATUS_LETTERS[[s]], counts[[s]], " "),
      props = officer::fp_text(font.size = 9, font.family = WORD_FONT, bold = TRUE, color = WH_STATUS_COLORS[[s]])))
  }
  word_chip <- function(text, fill, color) officer::ftext(paste0("\u00a0", text, "\u00a0"),
    officer::fp_text_lite(bold = TRUE, color = color, shading.color = fill))
  word_verdict_chip <- function(v) word_chip(WH_VERDICTS[[v]], WH_VERDICT_CHIP_COLORS[[v]][["fill"]],
    WH_VERDICT_CHIP_COLORS[[v]][["text"]])
  word_legend <- function(doc, lead = "") {
    runs <- unlist(lapply(seq_along(WH_STATUS_LETTERS), function(i) { s <- names(WH_STATUS_LETTERS)[i]; list(
      officer::ftext(WH_STATUS_LETTERS[[s]], officer::fp_text_lite(bold = TRUE, color = WH_STATUS_COLORS[[s]])),
      officer::ftext(paste0(" ", WH_STATUS_WORDS[[s]], if (i < length(WH_STATUS_LETTERS)) " \u00b7 " else ""))) }), recursive = FALSE)
    do.call(word_par, c(list(doc), if (nchar(lead)) list(officer::ftext(lead)), runs, list(top = 6)))
  }
  word_table_style <- function(ft) {
    ft <- flextable::fontsize(ft, size = 9, part = "all")
    ft <- flextable::font(ft, fontname = WORD_FONT, part = "all")
    bdr <- officer::fp_border(color = "black", width = 0.5)
    ft <- flextable::border_outer(ft, border = bdr, part = "all")
    flextable::border_inner(ft, border = bdr, part = "all")
  }
  add_word_overview <- function(doc) {
    two <- two_level()
    approach <- rv$analysis_approach %||% ""
    cds <- ws_codes()
    n_codes <- c(length(cds$ic), if (!two) length(cds$ac), length(cds$fc))
    code_words <- c(lv("ic"), if (!two) "axial", lv("fc"))
    whs <- ws_whs()
    df <- data.frame(Item = c("Analysis approach", "Coding levels", "Data items", "Excerpts", "Codes", "Working hypotheses"),
      Value = c(if (approach %in% names(APPROACH_WORDS)) sub("^(.)", "\\U\\1", APPROACH_WORDS[[approach]], perl = TRUE) else "(Not selected)",
        paste0(if (two) "Two: " else "Three: ", paste(code_words, collapse = ", ")),
        length(rv$intv), length(cds$segs), paste(paste(n_codes, code_words), collapse = ", "), length(whs)),
      stringsAsFactors = FALSE)
    if (length(whs)) df <- rbind(df, data.frame(Item = "Verdicts", Value = "", stringsAsFactors = FALSE))
    ft <- flextable::delete_part(flextable::flextable(df), part = "header")
    ft <- word_table_style(ft)
    ft <- flextable::bold(ft, j = "Item", part = "body")
    if (length(whs)) {
      vs <- vapply(whs, function(w) rv$wh_verdicts[[w$key %||% ""]]$verdict %||% "", "")
      props <- function(...) officer::fp_text(font.size = 9, font.family = WORD_FONT, ...)
      chunks <- unlist(lapply(names(WH_VERDICTS), function(v) if (sum(vs == v)) list(
        flextable::as_chunk(paste0("\u00a0", WH_VERDICTS[[v]], " ", sum(vs == v), "\u00a0"), props = props(bold = TRUE,
          color = WH_VERDICT_CHIP_COLORS[[v]][["text"]], shading.color = WH_VERDICT_CHIP_COLORS[[v]][["fill"]])),
        flextable::as_chunk("  ", props = props()))), recursive = FALSE)
      undecided <- sum(!vs %in% names(WH_VERDICTS))
      if (undecided) chunks <- c(chunks, list(flextable::as_chunk(paste("Not decided", undecided), props = props())))
      ft <- flextable::compose(ft, i = nrow(df), j = "Value", value = do.call(flextable::as_paragraph, chunks))
    }
    ft <- flextable::width(ft, j = c("Item", "Value"), width = c(1.7, 4.8))
    flextable::body_add_flextable(doc, ft, align = "left")
  }
  add_word_variables <- function(doc, add) {
    recs <- current_variable_records()
    links <- rv$var_links
    if (!is.null(word_scope)) {
      links <- Filter(function(l) link_key(l) %in% word_scope$keys, links)
      ends <- unique(unlist(lapply(links, function(l) c(l$from_id, l$to_id)), use.names = FALSE))
      recs <- Filter(function(r) r$id %in% ends, recs)
    }
    recs <- c(Filter(function(r) identical(r$role, "factor"), recs), Filter(function(r) !identical(r$role, "factor"), recs))
    if (!length(recs)) return(add(doc, "(No variables defined yet.)"))
    cap <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
    from_ids <- vapply(links, function(l) l$from_id %||% "", "")
    to_ids <- vapply(links, function(l) l$to_id %||% "", "")
    role <- function(r) if (r$id %in% from_ids && r$id %in% to_ids) "Factor and outcome" else
      if (r$id %in% to_ids) "Outcome" else if (r$id %in% from_ids) "Factor" else cap(r$role)
    df <- data.frame(Variable = vapply(recs, function(r) r$name, ""), Role = vapply(recs, role, ""),
      Origin = vapply(recs, function(r) cap(var_origin(r$id)), ""), stringsAsFactors = FALSE)
    ft <- word_table_style(flextable::flextable(df))
    ft <- flextable::bold(ft, part = "header")
    ft <- flextable::width(ft, j = c("Variable", "Role", "Origin"), width = c(3.7, 1.6, 1.2))
    flextable::body_add_flextable(doc, ft, align = "left")
  }
  word_wh_items <- function(wh) {
    labelled <- function(label, rest, level, top = 6) word_li(officer::ftext(label, word_bold()),
      officer::ftext(if (nchar(rest)) paste0(" ", rest) else ""), level = level, top = top)
    paras <- function(text) { x <- unlist(strsplit(text[nchar(text) > 0], "\\s*\n\\s*")); x[nchar(x) > 0] }
    sub_items <- function(texts) lapply(seq_along(texts), function(i)
      word_li(officer::ftext(texts[i]), level = 2L, top = if (i == 1L) 0 else 6))
    out <- list()
    just <- wh_justification_word_item(wh)
    if (!is.null(just)) out <- c(out, list(labelled(just$label, "", 1L)), sub_items(paras(just$text)))
    v <- rv$wh_verdicts[[wh$key %||% ""]]$verdict %||% ""
    for (it in wh_verdict_word_items(wh)) {
      chip <- identical(it$label, "Verdict:") && v %in% names(WH_VERDICTS)
      out <- c(out, list(if (chip) word_li(officer::ftext(it$label, word_bold()), officer::ftext(" "),
        word_verdict_chip(v), officer::ftext(sub("^[A-Za-z]+\\.", "", it$value)), level = 1L, top = 6)
        else labelled(it$label, it$value, 1L)), sub_items(paras(it$text)))
    }
    out
  }
  add_word_whs <- function(doc, add) {
    whs <- ws_whs()
    if (!length(whs)) return(add(doc, "(No working hypotheses yet.)"))
    for (wh in whs) {
      doc <- add(doc, paste0(ws_id(wh$id), ": ", wh_full_text(wh)), "heading 2")
      runs <- word_counts_runs(wh_total_counts(wh$id, rv$wh_assignments))
      if (length(runs)) doc <- do.call(word_par, c(list(doc), runs, list(bottom = 0)))
      items <- word_wh_items(wh)
      if (length(items))
        doc <- officer::body_add_list(doc, do.call(officer::block_list_items, c(items, list(list_type = "bullet"))))
    }
    word_legend(doc, "Evidence: ")
  }
  add_word_codes_outline <- function(doc, add) {
    cds <- ws_codes()
    fc_all <- cds$fc; ac_all <- cds$ac; segs_all <- cds$segs
    if (!length(fc_all)) return(add(add(doc, paste0("(No ", lv("fc"), " codes assigned yet.)")), " "))
    letters_now <- lv_letters()
    item <- function(role, name, level) word_li(
      officer::ftext(paste0("\u00a0", letters_now[[role]], "\u00a0"),
        officer::fp_text_lite(bold = TRUE, color = "white", shading.color = WORD_ROLE_FILL[[role]])),
      officer::ftext(paste0(" ", name), officer::fp_text_lite(bold = identical(role, "fc"))),
      officer::ftext(paste0(" (", code_seg_count(role, name, segs_all, ac_all, fc_all), ")"),
        officer::fp_text_lite(color = WORD_GRAY)), level = level, top = if (identical(role, "fc")) 6 else 0)
    two <- two_level()
    items <- list()
    for (fn in names(fc_all)) {
      items <- c(items, list(item("fc", fn, 1L)))
      for (an in (fc_all[[fn]]$axials %||% character(0))) {
        if (two) { items <- c(items, list(item("ic", an, 2L))); next }
        items <- c(items, list(item("ax", an, 2L)))
        for (ic in (ac_all[[an]]$initials %||% character(0))) items <- c(items, list(item("ic", ic, 3L)))
      }
    }
    doc <- officer::body_add_list(doc, do.call(officer::block_list_items, c(items, list(list_type = "bullet"))))
    word_par(doc, officer::ftext("Numbers in brackets count excerpts."), top = 6)
  }
  add_word_examples <- function(doc, add) {
    defs <- list()
    cds <- ws_codes()
    for (tp in c("ac", "ic")) for (nm in names(cds[[tp]])) {
      exs <- Filter(Negate(is.null), lapply(code_examples(rv[[tp]][[nm]]), function(id)
        Find(function(sg) identical(sg$id %||% "", id), rv$segs)))
      if (length(exs)) defs[[length(defs) + 1]] <- list(tp = tp, nm = nm, exs = exs)
    }
    if (!length(defs)) return(doc)
    doc <- add(doc, "Example excerpts", "heading 2")
    role <- c(ac = "Axial", ic = Lv("ic"))
    for (d in defs) {
      doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0(role[[d$tp]], " code: ", d$nm),
        word_bold()), fp_p = officer::fp_par(padding.top = 6)), style = "Normal")
      for (ex in d$exs)
        doc <- add(doc, paste0("Example (", ex$intv_id, "): \u201C", seg_coded_text(ex, rv$intv), "\u201D"))
    }
    add(doc, " ")
  }
  word_has_evidence <- function() length(rv$working_hypotheses) && length(rv$intv) && length(rv$wh_assignments)
  word_memos <- function() {
    memos <- Filter(function(m) nchar(trimws(paste0(m$title, m$text))) > 0 ||
      length(m$codes) + length(m$wh_keys) + length(m$seg_ids) > 0, rv$memos)
    if (is.null(word_scope)) return(memos)
    Filter(function(m) { ln <- word_memo_links(m); length(ln$codes) + length(ln$whs) + length(ln$segs) > 0 }, memos)
  }
  word_memo_links <- function(m) {
    ln <- memo_links(m)
    if (is.null(word_scope)) return(ln)
    keep <- c(ic = "ic", ax = "ax", fc = "fc")
    list(codes = Filter(function(x) x$name %in% word_scope[[keep[[x$role]]]], ln$codes),
      whs = Filter(ws_has, ln$whs),
      segs = Filter(function(sg) (sg$id %||% "") %in% word_scope$segs, ln$segs))
  }
  add_word_evidence_table <- function(doc, add) {
    if (!word_has_evidence()) return(doc)
    whs <- ws_whs()
    items <- unlist(group_data_for_all(rv$intv, rv$intv_folder), use.names = FALSE)
    doc <- add(doc, "Attributes table and negative cases", "heading 1")
    cells <- lapply(whs, function(wh) {
      a <- wh_assignments_for(wh_id = wh$id)
      by <- split(a, factor(assign_items(a), levels = items))
      c(lapply(items, function(nm) list(counts = wh_counts_for_assigns(by[[nm]] %||% list()))),
        list(list(counts = wh_item_counts(a))))
    })
    cell_text <- function(x) wh_counts_text(x$counts)
    df <- data.frame(Item = c(items, "Data items with evidence"), stringsAsFactors = FALSE)
    anames <- data_attr_names()
    for (j in seq_along(anames)) df[[paste0("A", j)]] <- c(vapply(items, item_attr, "", attr = anames[j]), "")
    for (i in seq_along(whs)) df[[paste0("W", i)]] <- vapply(cells[[i]], cell_text, "")
    ft <- flextable::flextable(df)
    ft <- do.call(flextable::set_header_labels, c(list(ft), list(Item = "Data item"),
      if (length(anames)) setNames(as.list(anames), paste0("A", seq_along(anames))),
      setNames(as.list(vapply(whs, function(w) ws_id(w$id), "")), paste0("W", seq_along(whs)))))
    ft <- word_table_style(ft)
    ft <- flextable::bold(ft, part = "header")
    ft <- flextable::bold(ft, i = nrow(df), part = "body")
    for (i in seq_along(whs)) for (r in seq_len(nrow(df))) {
      x <- cells[[i]][[r]]
      chunks <- word_counts_chunks(x$counts)
      if (length(chunks))
        ft <- flextable::compose(ft, i = r, j = paste0("W", i), value = do.call(flextable::as_paragraph, chunks))
    }
    nc_border <- officer::fp_border(color = "#c8324b", width = 2)
    cols <- names(df)
    for (i in seq_along(whs)) for (r in which(items %in% names(wh_negative_cases(whs[[i]])))) {
      j <- match(paste0("W", i), cols)
      ft <- flextable::border(ft, i = r, j = j, border = nc_border)
      ft <- if (r == 1L) flextable::border(ft, i = 1, j = j, border.bottom = nc_border, part = "header")
        else flextable::border(ft, i = r - 1L, j = j, border.bottom = nc_border)
      ft <- flextable::border(ft, i = r + 1L, j = j, border.top = nc_border)
      ft <- flextable::border(ft, i = r, j = j - 1L, border.right = nc_border)
      if (j < length(cols)) ft <- flextable::border(ft, i = r, j = j + 1L, border.left = nc_border)
    }
    doc <- flextable::body_add_flextable(doc, ft)
    doc <- word_par(doc, officer::ftext("Cells count excerpts; the last row counts data items. A red outline marks a negative case."),
      top = 6, bottom = 0)
    doc <- word_legend(doc)
    nc_items <- unlist(lapply(whs, function(wh) {
      nc <- wh_negative_cases(wh)
      nc <- nc[order(match(names(nc), items))]
      lapply(names(nc), function(nm) word_li(officer::ftext(paste0(ws_id(wh$id), ", ", nm, ":"), word_bold()),
        officer::ftext(if (nchar(trimws(nc[[nm]] %||% ""))) paste0(" ", trimws(nc[[nm]])) else ""), top = 6))
    }), recursive = FALSE)
    if (!length(nc_items)) return(doc)
    doc <- word_par(doc, officer::ftext("Negative cases", word_bold()), top = 12, bottom = 0)
    officer::body_add_list(doc, do.call(officer::block_list_items, c(nc_items, list(list_type = "bullet"))))
  }
  word_notes <- function() {
    whs <- ws_whs()
    wh_ids <- vapply(whs, function(w) w$id %||% "", "")
    out <- list()
    for (a in rv$ann) {
      if (!nchar(trimws(a$note %||% ""))) next
      st <- suppressWarnings(as.integer(a$start %||% NA)); en <- suppressWarnings(as.integer(a$end %||% NA))
      segs <- if (is.na(st) || is.na(en)) list() else Filter(function(sg) identical(sg$intv_id %||% "", a$intv_id %||% "") &&
        as.integer(sg$start %||% 0) <= en && as.integer(sg$end %||% 0) >= st, rv$segs)
      seg_ids <- vapply(segs, function(sg) sg$id %||% "", "")
      linked <- unique(vapply(Filter(function(x) (x$seg_id %||% "") %in% seg_ids, rv$wh_assignments), function(x) x$wh_id %||% "", ""))
      ids <- wh_ids[wh_ids %in% linked]
      if (!is.null(word_scope) && !length(ids)) next
      out <- c(out, list(list(ann = a, wh_ids = ids)))
    }
    out
  }
  add_word_notes <- function(doc, add, notes) {
    doc <- add(doc, "Excerpt notes", "heading 2")
    by_item <- split(notes, factor(vapply(notes, function(n) n$ann$intv_id %||% "", ""), levels = data_order()))
    for (item in names(by_item)) {
      ns_item <- by_item[[item]]
      if (!length(ns_item)) next
      doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(item, word_bold()),
        fp_p = officer::fp_par(padding.top = 12, padding.bottom = 0, keep_with_next = TRUE)))
      nums <- note_numbers(Filter(function(a) identical(a$intv_id %||% "", item), rv$ann))
      ns_item <- ns_item[order(vapply(ns_item, function(n) as.integer(nums[[n$ann$id]] %||% 0L), 0L))]
      raw <- rv$intv[[item]] %||% ""
      items <- list()
      for (n in ns_item) {
        a <- n$ann
        st <- suppressWarnings(as.integer(a$start %||% NA)); en <- suppressWarnings(as.integer(a$end %||% NA))
        words <- if (!is.na(st) && !is.na(en) && en >= st && en <= nchar(raw)) substr(raw, st, en) else a$snippet %||% ""
        runs <- list(officer::ftext(paste0("n", nums[[a$id]]), word_bold()))
        if (isTRUE(a$used)) runs <- c(runs, list(officer::ftext(" Addressed", officer::fp_text_lite(color = WORD_GRAY))))
        runs <- c(runs, list(officer::ftext(paste0(" \u201C", trimws(words), "\u201D"))))
        items <- c(items, list(do.call(word_li, c(runs, list(level = 1L, top = 6))),
          word_li(officer::ftext(gsub("\\s*\n\\s*", " ", trimws(a$note))), level = 2L, top = 3)))
        if (length(n$wh_ids))
          items <- c(items, list(word_li(officer::ftext("WHs:", word_bold()),
            officer::ftext(paste0(" ", paste(vapply(n$wh_ids, ws_id, ""), collapse = ", "))), level = 3L, top = 3)))
      }
      doc <- officer::body_add_list(doc, do.call(officer::block_list_items, c(items, list(list_type = "bullet"))))
    }
    doc
  }
  add_word_memos <- function(doc, add) {
    memos <- word_memos()
    notes <- word_notes()
    if (!length(memos) && !length(notes)) return(doc)
    doc <- add(doc, "Memobook", "heading 1")
    if (length(memos)) doc <- add(doc, "Analytic memos", "heading 2")
    types <- vapply(memos, function(m) m$type %||% MEMO_TYPES[1], "")
    labelled <- function(label, txt, level = 3L) word_li(officer::ftext(label, word_bold()), officer::ftext(paste0(" ", txt)), level = level, top = 6)
    for (tp in sort(unique(types))) {
      doc <- add(doc, tp, "heading 3")
      items <- list()
      for (m in memos[types == tp]) {
        ln <- word_memo_links(m)
        title <- trimws(m$title %||% "")
        head <- list(word_chip(tp, "#f6f1f8", "#5d3a6e"),
          officer::ftext(paste0("  ", log_time_text(m$created)), officer::fp_text_lite(color = WORD_GRAY)))
        if (nchar(title)) head <- c(list(officer::ftext(title, word_bold()), officer::run_linebreak()), head)
        items <- c(items, list(do.call(word_li, c(head, list(level = 1L, top = 6)))))
        for (para in Filter(function(x) nchar(trimws(x)) > 0, strsplit(m$text %||% "", "\n", fixed = TRUE)[[1]]))
          items <- c(items, list(word_li(officer::ftext(trimws(para)), level = 2L, top = 6)))
        if (length(ln$codes)) items <- c(items, list(labelled("Codes:", paste(vapply(ln$codes, function(x) x$name, ""), collapse = ", "))))
        if (length(ln$whs)) items <- c(items, list(labelled("WHs:", paste(vapply(ln$whs, function(w) ws_id(w$id), ""), collapse = ", "),
          level = if (length(ln$codes)) 4L else 3L)))
        for (sg in ln$segs)
          items <- c(items, list(labelled(paste0("Excerpt (", sg$intv_id, "):"), paste0("\u201C", seg_coded_text(sg, rv$intv), "\u201D"),
            level = if (length(ln$codes)) 4L else 3L)))
      }
      doc <- officer::body_add_list(doc, do.call(officer::block_list_items, c(items, list(list_type = "bullet"))))
    }
    if (length(notes)) doc <- add_word_notes(doc, add, notes)
    doc
  }
  add_word_agreement <- function(doc, add) {
    rec <- rv$agreement_record
    if (is.null(rec)) return(doc)
    tgt <- rv$agree_target
    doc <- add(doc, "Coder agreement", "heading 1")
    n <- length(rec$items); tot <- rec$n_items_total %||% length(rv$intv)
    who <- paste0("“", rec$file, "”", if (nzchar(rec$label %||% "")) paste0(" (", rec$label, ")"))
    doc <- add(doc, paste0("Two coders coded independent copies of this project: this project and ", who, ". The coding was compared on ",
      log_time_text(rec$time), " on ", n, " of ", tot, " data items (", round(100 * n / max(1, tot)), "%): ",
      paste(rec$items, collapse = ", "), "."))
    doc <- add(doc, paste0("The unit is the character. For each code, each coder's excerpts are joined and compared character by character, ",
      "after spaces and punctuation at the edges of each excerpt are trimmed. Agreement on each code is Cohen's κ over the characters ",
      "of the compared data items. Excerpt agreement is the number of excerpts both coders gave the code, divided by the number either gave it; ",
      "two excerpts count as the same excerpt when they overlap by at least half of the longer one. Excerpts with the same codes ",
      "but a different start or end lower κ and are not listed as disagreements. The target was κ ", fmt_target(tgt), "."))
    if (!is.null(rec$wh) && rec$wh$n > 0)
      doc <- add(doc, paste0("Agreement on WH evidence is Cohen's κ over the same pairs of excerpts and each working hypothesis in both files, ",
        "with supports, contradicts, refines, expands and not linked as the categories, counted when at least one coder linked the excerpt."))
    ov <- agree_overview(rec, tgt)
    if (nrow(ov)) {
      ft <- flextable::flextable(ov)
      ft <- flextable::set_header_labels(ft, Measure = "Measure", Compared = "Compared",
        At = paste0("At or above κ ", fmt_target(tgt)), Range = "κ range", Median = "Median κ")
      ft <- word_table_style(ft)
      ft <- flextable::bold(ft, part = "header")
      ft <- flextable::width(ft, j = names(ov), width = c(1.2, 0.9, 1.3, 0.9, 1.9))
      doc <- flextable::body_add_flextable(doc, ft)
    }
    if (nrow(rec$skipped))
      doc <- word_par(doc, officer::ftext("Not compared: ", word_bold()),
        officer::ftext(paste(paste0(rec$skipped$item, " (", rec$skipped$reason, ")"), collapse = "; ")))
    for (role in names(rec$levels)) {
      sc <- rec$levels[[role]]
      doc <- add(doc, paste0(Lv(role), " codes"), "heading 2")
      doc <- add(doc, paste0(sub("^(.)", "\\U\\1", level_target_line(sc$table, tgt), perl = TRUE), "."))
      if (nrow(sc$table)) {
        df <- data.frame(Code = sc$table$code, K = vapply(sc$table$kappa, fmt_kappa, ""),
          EA = vapply(sc$table$ex_agree, fmt_pct, ""), A = sc$table$n_mine, B = sc$table$n_other,
          OA = sc$table$only_mine, OB = sc$table$only_other, stringsAsFactors = FALSE)
        ft <- flextable::flextable(df)
        ft <- flextable::set_header_labels(ft, Code = "Code", K = "κ", EA = "Excerpt agreement", A = "Excerpts, this project",
          B = "Excerpts, other file", OA = "Only this project", OB = "Only other file")
        ft <- word_table_style(ft)
        ft <- flextable::bold(ft, part = "header")
        ft <- flextable::width(ft, j = names(df), width = c(1.9, 0.5, 0.8, 0.8, 0.8, 0.8, 0.8))
        low <- which(!is.finite(sc$table$kappa) | sc$table$kappa < tgt - 1e-9)
        if (length(low)) ft <- flextable::color(ft, i = low, j = "K", color = "#c25400")
        doc <- flextable::body_add_flextable(doc, ft)
      }
      if (length(sc$only_mine))
        doc <- word_par(doc, officer::ftext("Only in this project: ", word_bold()), officer::ftext(paste(sc$only_mine, collapse = "; ")), top = 6)
      if (length(sc$only_other))
        doc <- word_par(doc, officer::ftext("Only in the other file: ", word_bold()), officer::ftext(paste(sc$only_other, collapse = "; ")), top = 6)
    }
    wh <- rec$wh
    if (!is.null(wh) && wh$n > 0) {
      doc <- add(doc, "WH evidence", "heading 2")
      doc <- add(doc, paste0("κ ", fmt_kappa(wh$kappa), " over ", wh$n, if (wh$n == 1) " excerpt link" else " excerpt links",
        " (", fmt_pct(wh$agree), " the same)."))
      by_wh <- wh$by_wh
      if (!is.null(word_scope)) {
        by_wh <- by_wh[by_wh$wh %in% names(word_scope$ids), , drop = FALSE]
        by_wh$wh <- vapply(by_wh$wh, ws_id, "", USE.NAMES = FALSE)
      }
      if (nrow(by_wh)) {
        df <- data.frame(WH = by_wh$wh, K = vapply(by_wh$kappa, fmt_kappa, ""), P = vapply(by_wh$agree, fmt_pct, ""),
          N = by_wh$n, stringsAsFactors = FALSE)
        ft <- flextable::flextable(df)
        ft <- flextable::set_header_labels(ft, WH = "WH", K = "κ", P = "Same status", N = "Excerpt links")
        ft <- word_table_style(ft)
        ft <- flextable::bold(ft, part = "header")
        ft <- flextable::width(ft, j = names(df), width = c(0.8, 0.8, 1.0, 1.0))
        doc <- flextable::body_add_flextable(doc, ft)
      }
    }
    doc <- add(doc, "Disagreements", "heading 2")
    cn <- agree_res_counts(rec, rv$agree_res)
    doc <- add(doc, agree_res_sentence(cn))
    rows <- agree_rows(rec)
    done <- rows[vapply(rows$key, function(k) nzchar(rv$agree_res[[k]]$outcome %||% "") || nzchar(rv$agree_res[[k]]$note %||% ""), TRUE), , drop = FALSE]
    if (nrow(done)) {
      items <- unlist(lapply(seq_len(nrow(done)), function(i) {
        r <- done[i, ]; x <- rv$agree_res[[r$key]]
        txt <- trimws(gsub("\\s+", " ", r$text))
        if (nchar(txt) > 160) txt <- paste0(trimws(substr(txt, 1, 160)), "…")
        list(word_li(officer::ftext(paste0(r$item, ": "), word_bold()),
          officer::ftext(paste0("“", txt, "” (", AGREE_KIND_WORDS[[r$kind]], ").")), top = 6),
          word_li(officer::ftext("Decision: ", word_bold()),
            officer::ftext(if (nzchar(x$outcome %||% "")) paste0(AGREE_OUTCOMES[[x$outcome]], ".") else "Not yet discussed.", word_bold()),
            officer::ftext(if (nzchar(x$note %||% "")) paste0(" ", x$note) else ""), level = 2L, top = 6))
      }), recursive = FALSE)
      doc <- officer::body_add_list(doc, do.call(officer::block_list_items, c(items, list(list_type = "bullet"))))
    }
    doc
  }
  add_word_audit_trail <- function(doc, add) {
    if (!length(rv$log)) return(doc)
    doc <- add(doc, "Audit trail", "heading 1")
    m <- word_scope$ids
    m <- m[names(m) != m]
    if (length(m)) {
      pairs <- paste(names(m), "is", m)
      doc <- add(doc, paste0("The audit trail uses the project's WH numbers. In this report, ",
        if (length(pairs) > 1) paste(paste(head(pairs, -1), collapse = ", "), "and", tail(pairs, 1)) else pairs, "."))
    }
    doc <- add(doc, "Oldest first.")
    last_day <- ""
    for (e in rv$log) {
      day <- log_day_text(e$time)
      if (!identical(day, last_day)) {
        doc <- word_par(doc, officer::ftext(day, word_bold()), top = 6, bottom = 0)
        last_day <- day
      }
      clock <- tryCatch(format(as.POSIXct(e$time), "%H:%M"), error = function(err) "")
      doc <- do.call(word_par, c(list(doc),
        list(officer::ftext(paste0(clock, "  "), officer::fp_text_lite(color = WORD_GRAY))),
        if (identical(e$kind, "decision")) list(officer::ftext("Decision: ", word_bold())),
        list(officer::ftext(paste0(e$action %||% "",
          if (!is.null(e$edited)) paste0(" (edited ", log_time_text(e$edited), ")") else ""))), list(bottom = 0)))
      if (nchar(e$why %||% "")) doc <- word_par(doc, officer::ftext(paste0("    Why: ", e$why)), bottom = 0)
    }
    doc
  }
  docx_after_codebook <- function(doc, add) {
    landscape <- officer::prop_section(page_size = officer::page_size(orient = "landscape"), type = "nextPage",
      footer_default = docx_page_footer())
    has_mid <- isolate(word_has_evidence() || length(word_memos()) > 0 || length(word_notes()) > 0 || !is.null(rv$agreement_record))
    if (!has_mid && !length(isolate(rv$log))) return(officer::body_set_default_section(doc, landscape))
    doc <- officer::body_end_block_section(doc, officer::block_section(landscape))
    doc <- isolate(add_word_evidence_table(doc, add))
    doc <- isolate(add_word_memos(doc, add))
    doc <- isolate(add_word_audit_trail(doc, add))
    doc <- isolate(add_word_agreement(doc, add))
    officer::body_set_default_section(doc, officer::prop_section(page_size = officer::page_size(orient = "portrait"),
      type = "nextPage", footer_default = docx_page_footer()))
  }
  wh_justification_word_item <- function(wh) {
    just <- trimws(rv$wh_justifications[[wh$key %||% ""]] %||% "")
    if (nchar(just)) list(label = "Justification:", value = "", text = just)
  }
  wh_verdict_word_items <- function(wh) {
    v <- rv$wh_verdicts[[wh$key %||% ""]] %||% list()
    why <- trimws(v$why %||% "")
    item <- function(label, value, text) list(label = label, value = value, text = text)
    if (wh_is_expanded(wh)) {
      rel <- paste0(wh_relation_sentences(wh), wh_rival_sentence(wh))
      return(list(item("Verdict:", paste0("Expanded.", rel), why)))
    }
    lbl <- wh_verdict_label(wh)
    by <- paste0(wh_relation_sentences(wh), wh_rival_sentence(wh))
    if (!nchar(lbl) && !nchar(why) && !nchar(by)) return(list())
    value <- paste0(if (nchar(lbl)) paste0(toupper(substr(lbl, 1, 1)), substring(lbl, 2), ".") else "Not chosen yet.", by)
    list(item("Verdict:", value, why))
  }

  output$evidence_detail_ui <- renderUI({
    rv$wh_pathway_rev
    rv$wh_cards_closed
    rv$wh_pathway_filter
    rv$wh_order_rev
    rv$selected_wh
    if (!length(rv$working_hypotheses))
      return(div(class="var-card evidence-sidebar",
        h5("Working hypotheses pane"),
        p(em("Add relationships in Conceptual model to create working hypotheses."),
          style="color:#6b6b6b;"),
        emergent_unlinked_ui()))
    pane_whs <- rv$working_hypotheses
    dids <- NULL
    if (identical(input$t6_model_tab, "selected")) {
      sel_whs <- wh_diagram_selected_whs()
      if (length(sel_whs)) {
        pane_whs <- sel_whs
        dids <- setNames(if (isTRUE(input$wh_diagram_renumber)) paste0("WH", seq_along(sel_whs)) else vapply(sel_whs, `[[`, "", "id"),
          vapply(sel_whs, `[[`, "", "key"))
      }
    }
    did <- function(wh) if (is.null(dids)) wh$id else dids[[wh$key]]
    pane_ids <- vapply(pane_whs, `[[`, "", "id")
    pane_ids_map <- if (is.null(dids)) NULL else setNames(unname(dids[vapply(pane_whs, `[[`, "", "key")]), pane_ids)
    selected <- rv$selected_wh %||% ""
    pathway <- rv$wh_pathway_filter
    if (!is.null(pathway) && nchar(pathway$wh_id %||% ""))
      selected <- pathway$wh_id
    if (!selected %in% pane_ids) selected <- pane_ids[[1]]
    items <- lapply(pane_whs, function(wh) {
      is_open <- !isTRUE(rv$wh_cards_closed) && identical(selected, wh$id)
      pf <- if (!is.null(pathway) && identical(pathway$wh_id %||% "", wh$id)) pathway else NULL
      assigns <- wh_assignments_for_hypothesis(wh$id, pathway = pf)
      counts <- wh_counts_for_assigns(assigns)
      cnt <- length(assigns)
      unlinked <- if (is_open) in_data_order(wh_unlinked_segs(wh, pathway = pf)) else wh_unlinked_segs(wh, pathway = pf)
      on_other <- vapply(unlinked, function(s) length(wh_assignments_for(seg_id = s$id)) > 0, logical(1))
      fc_names <- paste(intersect(c(wh$from %||% "", wh$to %||% ""), names(rv$fc)), collapse = " or ")
      unlinked_list <- function(segs, what, kind) if (length(segs)) tags$details(class="wh-nowh",
        `data-nowh`=paste0(wh$id, "|", kind),
        tags$summary(paste0("Coded under ", fc_names, ", ", what, " (", length(segs), ")")),
        lapply(segs, wh_pane_card, ids = pane_ids_map))
      unlinked_ui <- if (is_open) tagList(unlinked_list(unlinked[!on_other], "with no WH", "none"),
        unlinked_list(unlinked[on_other], paste0("on other WHs, not ", did(wh)), "other"))
      evidence <- if (!length(assigns)) {
        p(em("No excerpts assigned yet."), style="font-size:12px;color:#6b6b6b;margin:6px 0 0;")
      } else if (is_open) {
        lapply(assigns_in_data_order(assigns), function(a) wh_pane_card(code_index()$seg_by_id[[a$seg_id %||% ""]], pane_ids_map))
      }
      tag_args <- list(
        class="wh-accordion-details",
        style="margin-bottom:8px; border:1px solid #d9d5ce; border-radius:6px; background:#fff;",
        tags$summary(
          class=paste("wh-card", if (is_open) "active" else ""),
          `data-wh-id`=wh$id,
          style="border:none; margin:0; list-style:none; outline:none; border-radius:6px; cursor:pointer;",
          div(style="display:flex; justify-content:space-between; align-items:center;",
            span(tags$span(class="wh-id", paste0(did(wh), ":")), " ", tags$span(class="wh-text", wh_full_text(wh))),
            div(class="wh-count", style="margin-top:0;", paste0(cnt, " excerpt", if (cnt == 1) "" else "s"))
          ),
          wh_count_line_ui(counts, pathway = pf, margin_top = "6px",
            no_wh = sum(!on_other), other_wh = sum(on_other), n_items = length(unique(assign_items(assigns)))),
          wh_verdict_tag(wh), if (is.null(dids)) wh_relation_tag(wh) else {
            rel <- sel_relation_text(wh, dids)
            if (nchar(rel)) tags$span(class="wh-relation-tag", paste0(toupper(substr(rel, 1, 1)), substring(rel, 2)))
          },
          if (nchar(wh_condition_parts(wh)$clause)) tags$span(class="wh-relation-tag conditional", "Conditional")
        ),
        div(class="wh-card-body", style="padding:10px 8px; border-top:1px solid #d9d5ce; background:#fafafa; border-radius:0 0 6px 6px;",
          wh_verdict_block(wh), wh_negative_cases_ui(wh), evidence, unlinked_ui)
      )
      if (is_open) tag_args$open <- "open"
      do.call(tags$details, tag_args)
    })
    div(class="var-card evidence-sidebar", style="overflow-y:auto; max-height:calc(100vh - 120px); padding-right:12px;",
      h5("Working hypotheses pane"),
      tagList(items),
      emergent_unlinked_ui())
  })

  observeEvent(input$text_action, {
    a <- input$text_action
    push_history()
    if (a$type %in% c("new_initial_code","assign_initial_code")) {
      nm <- trimws(a$code_name); if (!nchar(nm)) return()
      if (a$type == "new_initial_code" && length(rv$ic) > 0) {
        existing <- names(rv$ic)
        if (any(tolower(existing) == tolower(nm))) {
          showNotification(paste0("'", nm, "' already exists. Use the chip to assign it."),
            type="warning", duration=4)
          return()
        }
        dists <- adist(nm, existing, ignore.case=TRUE)[1,]
        close_nms <- existing[dists > 0 & dists <= 2]
        if (length(close_nms))
          showNotification(paste0("Similar code exists: '", paste(close_nms, collapse="', '"), "'"),
            type="warning", duration=5)
      }
      if (is.null(rv$ic[[nm]])) {
        idx <- length(rv$ic)+1
        rv$ic[[nm]] <- list(color=IC_COLORS[((idx-1)%%length(IC_COLORS))+1],idx=idx,segs=character(0))
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
          action=paste0("Open code created: '",nm,"'"))
        session$sendCustomMessage("tree_focus_code", list(type = "ic", name = nm))
      }
      new_start <- as.integer(a$start); new_end <- as.integer(a$end)
      drop_ids <- vapply(idx_intv_segs(code_index(), a$interview_id %||% ""), function(s) {
        ss <- as.integer(s$start); ee <- as.integer(s$end)
        if (ss >= new_start && ee <= new_end) s$id %||% "" else NA_character_
      }, character(1))
      drop_ids <- drop_ids[!is.na(drop_ids) & nchar(drop_ids) > 0]
      if (length(drop_ids)) {
        rv$segs <- Filter(function(s) !(s$id %||% "" %in% drop_ids), rv$segs)
        for (ic_nm in names(rv$ic))
          rv$ic[[ic_nm]]$segs <- setdiff(rv$ic[[ic_nm]]$segs %||% character(0), drop_ids)
        rv$wh_assignments <- Filter(function(x) !(x$seg_id %||% "" %in% drop_ids),
                                    rv$wh_assignments %||% list())
      }
      sid_num <- max(as.integer(rv$next_seg_id %||% 1L), next_segment_id(rv$segs), na.rm=TRUE)
      sid <- paste0("seg", sid_num); rv$next_seg_id <- sid_num + 1L
      raw_txt <- rv$intv[[a$interview_id %||% ""]] %||% ""
      st <- as.integer(a$start); en <- as.integer(a$end)
      n_raw <- nchar(raw_txt)
      if (n_raw > 0L) {
        st <- max(1L, min(st, n_raw))
        en <- max(st, min(en, n_raw))
      }
      seg_snip <- if (n_raw > 0L) substr(raw_txt, st, en) else (a$text %||% "")
      rv$segs[[length(rv$segs)+1]] <- list(
        id=sid, intv_id=a$interview_id, start=st, end=en,
        snippet=seg_snip, initial_code=nm)
      rv$ic[[nm]]$segs <- c(rv$ic[[nm]]$segs, sid)
    }
    rv$dirty <- TRUE; push_state(session, rv, code_index())
  })

  data_order <- function() unlist(group_data_for_all(isolate(rv$intv), isolate(rv$intv_folder)), use.names = FALSE)
  item_attrs_text <- function(item) isolate({
    a <- rv$intv_attrs[[item]]
    if (!length(a)) return("")
    nms <- intersect(vapply(rv$attr_defs, function(x) x$name %||% "", ""), names(a))
    nms <- nms[nzchar(a[nms])]
    if (!length(nms)) return("")
    paste(paste0(nms, ": ", a[nms]), collapse = "; ")
  })
  compare_others <- function(sid) isolate({
    s <- Find(function(z) identical(z$id %||% "", sid), rv$segs)
    if (is.null(s)) return(NULL)
    code <- s$initial_code %||% ""
    ids <- setdiff(rv$ic[[code]]$segs %||% character(0), sid)
    segs <- Filter(function(z) (z$id %||% "") %in% ids, rv$segs)
    if (length(segs) > 1L) {
      pos <- match(vapply(segs, function(z) z$intv_id %||% "", ""), data_order())
      st <- vapply(segs, function(z) as.numeric(z$start %||% 0), 0)
      segs <- segs[order(pos, st)]
    }
    list(seg = s, code = code, others = vapply(segs, function(z) z$id %||% "", ""))
  })
  compare_excerpt_ui <- function(seg, label) {
    attrs <- item_attrs_text(seg$intv_id)
    div(class = "compare-excerpt",
      div(class = "compare-label", label),
      div(class = "compare-source", tags$b(seg$intv_id), if (nzchar(attrs)) tags$span(class = "compare-attrs", paste0(" \u00B7 ", attrs))),
      div(class = "compare-text", tags$span(class = "tree-snip-coded", seg_coded_text(seg, isolate(rv$intv)), .noWS = "outside")))
  }
  observeEvent(input$compare_open, {
    cmp <- compare_others(input$compare_open$seg_id %||% "")
    if (is.null(cmp)) return()
    if (!length(cmp$others)) {
      showNotification(paste0("\u201C", cmp$code, "\u201D has no other excerpts yet."), type = "message")
      return()
    }
    rv$compare <- list(seg_id = cmp$seg$id, code = cmp$code, others = cmp$others, i = 1L)
    showModal(modalDialog(
      title = paste0("Compare excerpts of the ", lv("ic"), " code \u201C", cmp$code, "\u201D"),
      size = "l", easyClose = TRUE,
      div(class = "compare-grid", compare_excerpt_ui(cmp$seg, "This excerpt"),
        div(uiOutput("compare_other_ui"),
          if (length(cmp$others) > 1L) div(class = "compare-nav",
            actionButton("compare_prev", "\u2039 Previous", class = "btn-xs"),
            actionButton("compare_next", "Next \u203A", class = "btn-xs")))),
      footer = tagList(modalButton("Close"), actionButton("compare_memo", "Write a comparison memo", class = "btn-primary"))))
  }, ignoreInit = TRUE)
  output$compare_other_ui <- renderUI({
    cmp <- rv$compare
    if (is.null(cmp) || !length(cmp$others)) return(NULL)
    s <- Find(function(z) identical(z$id %||% "", cmp$others[[cmp$i]]), rv$segs)
    if (is.null(s)) return(NULL)
    compare_excerpt_ui(s, paste0("Other excerpt, ", cmp$i, " of ", length(cmp$others)))
  })
  observeEvent(input$compare_next, {
    cmp <- rv$compare
    if (is.null(cmp)) return()
    rv$compare$i <- (cmp$i %% length(cmp$others)) + 1L
  }, ignoreInit = TRUE)
  observeEvent(input$compare_prev, {
    cmp <- rv$compare
    if (is.null(cmp)) return()
    rv$compare$i <- ((cmp$i - 2L) %% length(cmp$others)) + 1L
  }, ignoreInit = TRUE)
  observeEvent(input$compare_memo, {
    cmp <- rv$compare
    if (is.null(cmp)) return()
    removeModal()
    session$sendCustomMessage("memo_open", list(filter = "kind:free"))
    memo_add(c(cmp$seg_id, cmp$others[[cmp$i]]), type = "Excerpt comparison")
    rv$memos[[1]]$title <- paste0("Comparing excerpts of \u201C", cmp$code, "\u201D")
    rv$memos[[1]]$codes <- paste0("ic:", cmp$code)
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)
  saturation_data <- function(fc = "") isolate({
    items <- data_order()
    segs <- rv$segs
    code_of <- vapply(segs, function(z) z$initial_code %||% "", "")
    item_of <- vapply(segs, function(z) z$intv_id %||% "", "")
    keep <- if (nzchar(fc) && !is.null(rv$fc[[fc]]))
      unique(unlist(lapply(rv$fc[[fc]]$axials, function(x) rv$ac[[x]]$initials))) else NULL
    seen <- character(0)
    new <- integer(length(items)); total <- integer(length(items))
    for (i in seq_along(items)) {
      cs <- unique(code_of[item_of == items[i]])
      cs <- cs[nzchar(cs)]
      if (!is.null(keep)) cs <- intersect(cs, keep)
      fresh <- setdiff(cs, seen)
      seen <- c(seen, fresh)
      new[i] <- length(fresh); total[i] <- length(seen)
    }
    data.frame(item = items, new = new, total = total, stringsAsFactors = FALSE)
  })
  saturation_svg <- function(sd, unit) {
    n <- nrow(sd)
    W <- 640; H <- 210; L <- 40; R <- 24; Tp <- 24; B <- 40
    pw <- W - L - R; ph <- H - Tp - B
    ymax <- max(1, sd$total)
    step <- pw / max(1, n)
    xs <- L + step * (seq_len(n) - 0.5)
    ys <- Tp + ph * (1 - sd$total / ymax)
    every <- max(1L, ceiling(n / 12))
    short <- function(x) if (nchar(x) > 11) paste0(substr(x, 1, 10), "\u2026") else x
    he <- function(x) htmltools::htmlEscape(x)
    parts <- c(
      sprintf('<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" class="sat-grid"/>', L, Tp, W - R, Tp),
      sprintf('<line x1="%d" y1="%.1f" x2="%d" y2="%.1f" class="sat-axis"/>', L, Tp + ph, W - R, Tp + ph),
      sprintf('<text x="%d" y="%.1f" class="sat-tick" text-anchor="end">0</text>', L - 6, Tp + ph + 4),
      sprintf('<polyline class="sat-line" points="%s"/>', paste(sprintf("%.1f,%.1f", xs, ys), collapse = " ")),
      vapply(seq_len(n), function(i) sprintf('<circle class="sat-dot" cx="%.1f" cy="%.1f" r="4"/>', xs[i], ys[i]), ""),
      vapply(seq_len(n), function(i) if ((i - 1L) %% every == 0L || i == n)
        sprintf('<text x="%.1f" y="%.1f" class="sat-tick" text-anchor="middle">%s</text>', xs[i], Tp + ph + 16, he(short(sd$item[i]))) else "", ""),
      vapply(seq_len(n), function(i) if (n <= 20L || (i - 1L) %% ceiling(n / 20) == 0L || i == n)
        sprintf('<text x="%.1f" y="%.1f" class="sat-value" text-anchor="middle">%d</text>', xs[i], ys[i] - 9, sd$total[i]) else "", ""),
      vapply(seq_len(n), function(i) sprintf('<rect class="sat-hit" x="%.1f" y="%d" width="%.1f" height="%.1f"><title>%s: %d %s first used here, %d so far</title></rect>',
        xs[i] - step / 2, Tp, step, ph + 22, he(sd$item[i]), sd$new[i], unit, sd$total[i]), ""))
    HTML(paste0('<svg class="saturation-chart" viewBox="0 0 ', W, ' ', H, '" role="img" aria-label="',
      he(paste0(unit, " so far after each data item")), '">', paste(parts, collapse = ""), '</svg>'))
  }
  output$saturation_ui <- renderUI({
    rv$segs; rv$intv; rv$intv_folder; rv$ac; rv$fc
    fc <- input$saturation_fc %||% ""
    if (nzchar(fc) && is.null(rv$fc[[fc]])) fc <- ""
    unit <- paste(lv("ic"), "codes")
    choices <- c(setNames("", paste("All", unit)), setNames(names(rv$fc), paste0("Only ", unit, " under \u201C", names(rv$fc), "\u201D")))
    sel <- tagAppendAttributes(selectInput("saturation_fc", NULL, choices = choices, selected = fc, width = "280px", selectize = FALSE),
      .cssSelector = "select", `aria-label` = paste0(toupper(substr(unit, 1, 1)), substring(unit, 2), " counted"))
    if (!length(rv$intv) || !length(rv$segs)) return(tagList(sel, p(class = "sat-empty", paste0("No coded excerpts yet."))))
    sd <- saturation_data(fc)
    last <- tail(sd$new, 3)
    tagList(sel,
      saturation_svg(sd, unit),
      if (nrow(sd) > 3L) p(class = "sat-readout", paste0("Open codes first used in the last three data items: ", sum(last), ".")),
      tags$details(class = "sat-table", tags$summary(class = "sat-table-summary", icon("table"), "Show as table"),
        tags$table(class = "table table-condensed",
          tags$thead(tags$tr(tags$th("Data item"), tags$th(paste(Lv("ic"), "codes first used here")), tags$th(paste(Lv("ic"), "codes so far")))),
          tags$tbody(lapply(seq_len(nrow(sd)), function(i)
            tags$tr(tags$td(sd$item[i]), tags$td(sd$new[i]), tags$td(sd$total[i])))))))
  })
  drop_open_code_if_empty <- function(ic) {
    if (!nchar(ic %||% "") || is.null(rv$ic[[ic]])) return(invisible(FALSE))
    if (any(vapply(rv$segs, function(s) identical(s$initial_code, ic), TRUE))) return(invisible(FALSE))
    for (n in names(rv$ac)) rv$ac[[n]]$initials <- setdiff(rv$ac[[n]]$initials, ic)
    rv$ic[[ic]] <- NULL
    rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
      action=paste0("Deleted open code '", ic, "', which had no excerpts left"))
    showNotification(paste0("Deleted ", lv("ic"), " code “", ic, "”, which had no excerpts left. Undo brings it back."),
      type="message", duration=6)
    invisible(TRUE)
  }

  observeEvent(input$code_action, {
    a <- input$code_action
    if (a$type == "pin_example") {
      ct <- a$code_type %||% ""; cn <- a$code_name %||% ""
      slot <- unname(c(ic="ic", ax="ac")[ct])
      if (is.na(slot) || is.null(rv[[slot]][[cn]])) return()
      rec <- rv[[slot]][[cn]]
      sid <- a$seg_id %||% ""
      if (!nchar(sid)) return()
      ids <- code_examples(rec)
      pinned <- !(sid %in% ids)
      rec$example <- if (pinned) c(ids, sid) else setdiff(ids, sid)
      add_log(paste0(if (pinned) "Pinned an example excerpt for " else "Unpinned an example excerpt of ",
        c(ic="open", ax="axial", fc="selective")[[ct]], " code '", cn, "'."))
      code_list <- rv[[slot]]; code_list[[cn]] <- rec; rv[[slot]] <- code_list
      rv$dirty <- TRUE
      push_state(session, rv)
      return()
    }
    push_history()
    if (a$type=="assign_axial") {
      an <- trimws(a$axial_name); ic <- a$initial_code; if (!nchar(an)) return()
      if (is.null(rv$ac[[an]])) {
        idx <- length(rv$ac) + 1
        rv$ac[[an]] <- list(initials=character(0), color=AC_COLORS[((idx-1)%%length(AC_COLORS))+1])
        add_log(paste0("Axial code created: '", an, "', with open code '", ic, "'"))
      } else if (!ic %in% rv$ac[[an]]$initials) add_log(paste0("Added open code '", ic, "' to axial code '", an, "'"))
      if (!ic %in% rv$ac[[an]]$initials) rv$ac[[an]]$initials <- c(rv$ac[[an]]$initials, ic)
    } else if (a$type=="assign_wh") {
      sid <- a$seg_id %||% ""
      wid <- a$wh_id %||% ""
      status <- a$status %||% "supports"
      if (!nchar(sid) || !nchar(wid)) return()
      if (!seg_has_full_wh_chain(sid)) {
        showNotification(
          chain_hint(),
          type = "warning", duration = 4)
        return()
      }
      if (!status %in% names(WH_STATUS_LETTERS)) status <- "supports"
      wh <- wh_by_id(wid)
      wh_key <- wh$key %||% ""
      found <- FALSE
      was_status <- ""
      rv$wh_assignments <- lapply(rv$wh_assignments, function(x) {
        if (identical(x$seg_id %||% "", sid) && identical(x$wh_id %||% "", wid)) {
          was_status <<- x$status %||% "supports"
          x$status <- status
          x$memo <- trimws(a$memo %||% x$memo %||% "")
          if (nchar(wh_key)) x$wh_key <- wh_key
          found <<- TRUE
        }
        x
      })
      if (!found)
        rv$wh_assignments[[length(rv$wh_assignments)+1L]] <- list(
          seg_id=sid, wh_id=wid, wh_key=wh_key, status=status, memo=trimws(a$memo %||% ""))
      log_wh_link(sid, wid, status, was_status)
    } else if (a$type=="unassign_wh") {
      sid <- a$seg_id %||% ""
      wid <- a$wh_id %||% ""
      hit <- Filter(function(x) identical(x$seg_id %||% "", sid) && identical(x$wh_id %||% "", wid), rv$wh_assignments)
      rv$wh_assignments <- Filter(function(x)
        !(identical(x$seg_id %||% "", sid) && identical(x$wh_id %||% "", wid)),
        rv$wh_assignments)
      if (length(hit)) log_wh_link(sid, wid, "", hit[[1]]$status %||% "supports")
    } else if (a$type=="assign_focused") {
      fn <- selective_code_name(a$focused_name); an <- a$axial_code
      ensure_selective_code(a$focused_name)
      if (is.null(rv$fc[[fn]])) return()
      old_fc <- Filter(function(n) an %in% rv$fc[[n]]$axials, setdiff(names(rv$fc), fn))
      for (n in old_fc) rv$fc[[n]]$axials <- setdiff(rv$fc[[n]]$axials, an)
      if (!an %in% rv$fc[[fn]]$axials) rv$fc[[fn]]$axials <- c(rv$fc[[fn]]$axials, an)
      if (length(old_fc)) rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
        action=paste0("Moved ", if (two_level()) "open" else "axial", " code '",an,"' from selective '",paste(old_fc, collapse="', '"),"' \u2192 '",fn,"'"))
    } else if (a$type=="merge_initial") {
      from <- a$from; into <- trimws(a$into %||% ""); nm <- trimws(a$new_name %||% "")
      if (!nchar(nm) || !from %in% names(rv$ic) || !into %in% names(rv$ic)) return()
      if (nm %in% names(rv$ic) && !nm %in% c(from, into)) {
        showNotification(paste0("An ", lv("ic"), " code named '", nm, "' already exists. Merge it separately."),
          type="warning", duration=5)
        return()
      }
      keep <- if (identical(nm, into)) into else from
      new_entry <- list(color=rv$ic[[keep]]$color, idx=rv$ic[[keep]]$idx %||% (length(rv$ic)+1),
        segs=unique(c(rv$ic[[from]]$segs, rv$ic[[into]]$segs)),
        memo=trimws(a$memo %||% ""))
      new_entry <- c(new_entry, rv$ic[[keep]][intersect(CODEBOOK_FIELDS, names(rv$ic[[keep]]))])
      new_entry$example <- unique(c(code_examples(rv$ic[[from]]), code_examples(rv$ic[[into]])))
      for (i in seq_along(rv$segs))
        if (rv$segs[[i]]$initial_code %in% c(from,into)) rv$segs[[i]]$initial_code <- nm
      for (n in names(rv$ac)) {
        old <- rv$ac[[n]]$initials
        if (any(c(from,into) %in% old))
          rv$ac[[n]]$initials <- unique(c(setdiff(old,c(from,into)), nm))
      }
      if (from != nm) rv$ic[[from]] <- NULL
      if (into != nm) rv$ic[[into]] <- NULL
      rv$ic[[nm]] <- new_entry
      rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
        action=paste0("Merged open codes '",from,"' + '",into,"' \u2192 '",nm,"'"))
      rv$axial_archive <- archive_rename_open(archive_rename_open(rv$axial_archive, from, nm), into, nm)
      memo_rename_code("ic", from, nm)
      memo_rename_code("ic", into, nm)
    } else if (a$type=="merge_axial") {
      from <- a$from; into <- trimws(a$into %||% ""); nm <- trimws(a$new_name %||% "")
      if (!nchar(nm) || !from %in% names(rv$ac) || !into %in% names(rv$ac)) return()
      if (nm %in% names(rv$ac) && !nm %in% c(from, into)) {
        showNotification(paste0("An axial code named '", nm, "' already exists. Merge it separately."),
          type="warning", duration=5)
        return()
      }
      keep <- if (identical(nm, into)) into else from
      new_entry <- list(
        initials=unique(c(rv$ac[[from]]$initials, rv$ac[[into]]$initials)),
        color=rv$ac[[keep]]$color %||% AC_COLORS[1],
        memo=trimws(a$memo %||% ""))
      new_entry <- c(new_entry, rv$ac[[keep]][intersect(CODEBOOK_FIELDS, names(rv$ac[[keep]]))])
      new_entry$example <- unique(c(code_examples(rv$ac[[from]]), code_examples(rv$ac[[into]])))
      for (n in names(rv$fc)) {
        old <- rv$fc[[n]]$axials
        if (any(c(from,into) %in% old))
          rv$fc[[n]]$axials <- unique(c(setdiff(old,c(from,into)), nm))
      }
      if (from != nm) rv$ac[[from]] <- NULL
      if (into != nm) rv$ac[[into]] <- NULL
      rv$ac[[nm]] <- new_entry
      memo_rename_code("ax", from, nm)
      memo_rename_code("ax", into, nm)
      rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
        action=paste0("Merged axial codes '",from,"' + '",into,"' \u2192 '",nm,"'"))
    } else if (a$type=="reassign_initial") {
      sid <- a$seg_id; newc <- a$new_code
      for (i in seq_along(rv$segs)) {
        if (rv$segs[[i]]$id == sid) {
          old <- rv$segs[[i]]$initial_code
          rv$segs[[i]]$initial_code <- newc
          if (!is.null(rv$ic[[old]])) rv$ic[[old]]$segs <- setdiff(rv$ic[[old]]$segs, sid)
          if (is.null(rv$ic[[newc]])) {
            idx <- length(rv$ic)+1
            rv$ic[[newc]] <- list(color=IC_COLORS[((idx-1)%%length(IC_COLORS))+1],idx=idx,segs=character(0))
          }
          if (!sid %in% rv$ic[[newc]]$segs) rv$ic[[newc]]$segs <- c(rv$ic[[newc]]$segs, sid)
          rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
            action=paste0("Reassigned excerpt from '",old,"' \u2192 '",newc,"'"))
          drop_open_code_if_empty(old)
          break
        }
      }
    } else if (a$type=="unassign_segment") {
      sid <- a$seg_id; ic <- a$initial_code
      rv$segs <- Filter(function(s)s$id!=sid, rv$segs)
      if (!is.null(rv$ic[[ic]])) rv$ic[[ic]]$segs <- setdiff(rv$ic[[ic]]$segs, sid)
      rv$wh_assignments <- Filter(function(x) !identical(x$seg_id %||% "", sid), rv$wh_assignments)
      drop_open_code_if_empty(ic)
    } else if (a$type=="change_axial") {
      ic <- a$initial_code; old_ax <- a$old_axial; new_ax <- trimws(a$new_axial)
      if (!nchar(new_ax)) return()
      if (!is.null(rv$ac[[old_ax]])) rv$ac[[old_ax]]$initials <- setdiff(rv$ac[[old_ax]]$initials, ic)
      if (is.null(rv$ac[[new_ax]])) {
        idx <- length(rv$ac) + 1
        rv$ac[[new_ax]] <- list(color=AC_COLORS[((idx-1)%%length(AC_COLORS))+1], initials=character(0))
        add_log(paste0("Axial code created: '", new_ax, "', with open code '", ic, "'"))
      }
      rv$ac[[new_ax]]$initials <- unique(c(rv$ac[[new_ax]]$initials, ic))
      rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
        action=paste0("Moved open code '",ic,"' from axial '",old_ax,"' \u2192 '",new_ax,"'"))
    } else if (a$type=="unassign_axial") {
      ic <- a$initial_code
      clear_wh_for_seg_ids(seg_ids_for_ic(ic))
      for (n in names(rv$ac)) rv$ac[[n]]$initials <- setdiff(rv$ac[[n]]$initials, ic)
    } else if (a$type=="unassign_focused") {
      an <- a$axial_code
      clear_wh_for_seg_ids(seg_ids_for_axial(an))
      for (n in names(rv$fc)) rv$fc[[n]]$axials <- setdiff(rv$fc[[n]]$axials, an)
    } else if (a$type=="unassign_annotation") {
      sid <- a$seg_id
      rv$ann <- Filter(function(x)paste0("ann-",x$id)!=sid, rv$ann)
    } else if (a$type=="rename_code") {
      ct <- a$code_type; old <- a$old_name %||% ""; new <- trimws(a$new_name %||% "")
      if (!nchar(old) || !nchar(new) || identical(old, new)) return()
      if (ct=="ic" && !is.null(rv$ic[[old]])) {
        if (!is.null(rv$ic[[new]])) {
          showNotification(paste0(Lv("ic"), " code '", new, "' already exists. Use 'Merge into' instead."),
            type="warning", duration=5)
          return()
        }
        entry <- rv$ic[[old]]; rv$ic[[old]] <- NULL; rv$ic[[new]] <- entry
        for (i in seq_along(rv$segs))
          if (identical(rv$segs[[i]]$initial_code, old)) rv$segs[[i]]$initial_code <- new
        for (n in names(rv$ac))
          if (old %in% (rv$ac[[n]]$initials %||% character(0)))
            rv$ac[[n]]$initials <- unique(c(setdiff(rv$ac[[n]]$initials, old), new))
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
          action=paste0("Renamed open code '",old,"' \u2192 '",new,"'"))
        rv$axial_archive <- archive_rename_open(rv$axial_archive, old, new)
        memo_rename_code("ic", old, new)
      } else if (ct=="ax" && !is.null(rv$ac[[old]])) {
        if (!is.null(rv$ac[[new]])) {
          showNotification(paste0("Axial code '", new, "' already exists. Use 'Merge into' instead."),
            type="warning", duration=5)
          return()
        }
        entry <- rv$ac[[old]]; rv$ac[[old]] <- NULL; rv$ac[[new]] <- entry
        for (n in names(rv$fc))
          if (old %in% (rv$fc[[n]]$axials %||% character(0)))
            rv$fc[[n]]$axials <- unique(c(setdiff(rv$fc[[n]]$axials, old), new))
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(),
          action=paste0("Renamed axial code '",old,"' \u2192 '",new,"'"))
        memo_rename_code("ax", old, new)
      } else return()
    } else if (a$type=="delete_code") {
      ct <- a$code_type; cn <- a$code_name
      if (ct=="ic") {
        rv$segs <- Filter(function(s) s$initial_code != cn, rv$segs)
        for (n in names(rv$ac)) rv$ac[[n]]$initials <- setdiff(rv$ac[[n]]$initials, cn)
        rv$ic[[cn]] <- NULL
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Deleted open code '",cn,"'"))
      } else if (ct=="ax") {
        for (n in names(rv$fc)) rv$fc[[n]]$axials <- setdiff(rv$fc[[n]]$axials, cn)
        rv$ac[[cn]] <- NULL
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Deleted axial code '",cn,"'"))
      }
    } else if (a$type=="unassign_all") {
      ct <- a$code_type; cn <- a$code_name
      if (ct=="ic") {
        rv$segs <- Filter(function(s) s$initial_code != cn, rv$segs)
        if (!is.null(rv$ic[[cn]])) rv$ic[[cn]]$segs <- character(0)
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Unassigned all excerpts from open code '",cn,"'"))
        par <- if (two_level()) ax_parent_fc(cn) else ic_parent_ax(cn)
        if (nzchar(par)) {
          if (two_level()) for (f in names(rv$fc)) rv$fc[[f]]$axials <- setdiff(rv$fc[[f]]$axials, cn)
          else for (an in names(rv$ac)) rv$ac[[an]]$initials <- setdiff(rv$ac[[an]]$initials, cn)
          rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Removed open code '", cn, "' from ",
            if (two_level()) "selective" else "axial", " code '", par, "', as it has no excerpts left"))
        }
      } else if (ct=="ax") {
        if (!is.null(rv$ac[[cn]])) rv$ac[[cn]]$initials <- character(0)
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Unassigned all open codes from axial code '",cn,"'"))
      } else if (ct=="fc") {
        if (!is.null(rv$fc[[cn]])) rv$fc[[cn]]$axials <- character(0)
        rv$log[[length(rv$log)+1]] <- list(time=Sys.time(), action=paste0("Unassigned all ", if (two_level()) "open" else "axial", " codes from selective code '",cn,"'"))
      }
    }
    rv$dirty <- TRUE; push_state(session, rv, code_index())
  })

  observeEvent(input$nav_to_seg, {
    iid <- input$nav_to_seg$intv_id %||% ""
    if (nchar(iid) && iid %in% names(rv$intv)) rv$active_intv <- iid
    updateTabsetPanel(session, "tabs", "t3")
  })

  mine_for_agreement <- function() list(intv = rv$intv, intv_folder = rv$intv_folder, segs = rv$segs,
    ac = rv$ac, fc = rv$fc, wh_assignments = rv$wh_assignments, working_hypotheses = rv$working_hypotheses,
    coding_levels = rv$coding_levels)
  fmt_kappa <- function(x) if (length(x) && is.finite(x)) sprintf("%.2f", x) else "–"
  fmt_pct <- function(x) if (length(x) && is.finite(x)) paste0(round(100 * x), "%") else "–"
  fmt_target <- function(x) sub("^0", "", sprintf("%.2f", x))
  AGREE_OUTCOMES <- c(kept = "Kept your coding", adopted = "Adopted the other coder's coding",
    changed = "Changed the code or its definition", still = "Still disagree")
  AGREE_RESOLVABLE <- c("only_mine", "only_other", "different", "wh")
  AGREE_KIND_WORDS <- c(only_mine = "only you coded", only_other = "only the other coder coded",
    different = "coded differently", wh = "WH evidence differs")
  level_target_line <- function(tbl, target) {
    m <- nrow(tbl)
    if (!m) return("no shared codes")
    k <- tbl$kappa[is.finite(tbl$kappa)]
    paste0(sum(k >= target - 1e-9), " of ", m, if (m == 1) " code" else " codes", " at or above κ ", fmt_target(target),
      if (length(k) > 1) paste0(" (range ", fmt_kappa(min(k)), "–", fmt_kappa(max(k)), ")") else "")
  }
  agree_overview <- function(rec, tgt) {
    k_range <- function(k) { k <- k[is.finite(k)]; if (length(k) > 1) paste0(fmt_kappa(min(k)), "–", fmt_kappa(max(k))) else if (length(k)) fmt_kappa(k) else "–" }
    k_at <- function(k) as.character(sum(is.finite(k) & k >= tgt - 1e-9))
    rows <- lapply(names(rec$levels), function(role) {
      k <- rec$levels[[role]]$table$kappa
      data.frame(Measure = paste0(Lv(role), " codes"), Compared = as.character(length(k)), At = k_at(k), Range = k_range(k),
        Median = if (any(is.finite(k))) fmt_kappa(stats::median(k[is.finite(k)])) else "–", stringsAsFactors = FALSE)
    })
    wh <- rec$wh
    if (!is.null(wh) && wh$n > 0) {
      k <- wh$by_wh$kappa
      rows[[length(rows) + 1]] <- data.frame(Measure = "WH evidence", Compared = paste0(length(k), if (length(k) == 1) " WH" else " WHs"),
        At = k_at(k), Range = k_range(k),
        Median = paste0("κ ", fmt_kappa(wh$kappa), " (", wh$n, if (wh$n == 1) " excerpt link)" else " excerpt links)"),
        stringsAsFactors = FALSE)
    }
    if (length(rows)) do.call(rbind, rows) else data.frame(Measure = character(0), Compared = character(0), At = character(0),
      Range = character(0), Median = character(0))
  }
  agree_record_from <- function(res, file, label, n_total) list(file = file, label = label, time = Sys.time(),
    items = res$items, comparable = res$comparable, n_items_total = n_total, skipped = res$skipped,
    levels = res$levels, wh = res$wh, disagreements = res$disagreements)
  agree_rows <- function(rec) {
    out <- lapply(AGREE_RESOLVABLE, function(kind) {
      df <- rec$disagreements[[kind]]
      if (is.null(df) || !nrow(df)) return(NULL)
      data.frame(kind = kind, key = df$key, item = df$item, text = df$text, stringsAsFactors = FALSE)
    })
    out <- Filter(Negate(is.null), out)
    if (length(out)) do.call(rbind, out) else data.frame(kind = character(0), key = character(0), item = character(0), text = character(0))
  }
  agree_res_counts <- function(rec, res) {
    rows <- agree_rows(rec)
    oc <- vapply(rows$key, function(k) res[[k]]$outcome %||% "", "")
    list(n = nrow(rows), kept = sum(oc == "kept"), adopted = sum(oc == "adopted"), changed = sum(oc == "changed"),
      still = sum(oc == "still"), open = sum(oc == ""))
  }
  agree_res_sentence <- function(cn) {
    settled <- cn$kept + cn$adopted + cn$changed
    parts <- c(if (cn$kept) paste0("kept ", cn$kept), if (cn$adopted) paste0("adopted ", cn$adopted),
      if (cn$changed) paste0("changed ", cn$changed))
    paste0(cn$n, if (cn$n == 1) " disagreement: " else " disagreements: ", settled, " settled",
      if (length(parts)) paste0(" (", paste(parts, collapse = ", "), ")"), ", ", cn$still, " still disagree, ",
      cn$open, " not yet discussed.")
  }

  SAMPLE_COLLABORATOR <- "grandparenthood-collaborator.rds"
  load_agreement_file <- function(f) {
    d <- tryCatch(readRDS(f$datapath), error = function(e) {
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " agree_file: ", conditionMessage(e))
      NULL
    })
    if (!is.list(d) || !all(c("intv", "segs", "ic", "ac", "fc") %in% names(d))) {
      showNotification(paste0("“", f$name, "” is not a Qualia project."), type = "error", duration = 6)
      return()
    }
    res <- tryCatch(compare_coders(mine_for_agreement(), d), error = function(e) {
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " compare_coders: ", conditionMessage(e))
      NULL
    })
    if (is.null(res)) {
      showNotification("Could not compare with that file.", type = "error", duration = 6)
      return()
    }
    label <- trimws(d$session_name %||% "")
    if (!identical(rv$agreement_record$file, f$name)) rv$agree_res <- list()
    rv$agreement <- list(file = f$name, label = label, d = d)
    rv$agreement_record <- agree_record_from(res, f$name, label, length(rv$intv))
    tgt <- rv$agree_target
    lev <- res$levels$fc$table
    k <- lev$kappa[is.finite(lev$kappa)]
    add_log(paste0("Compared coding with “", f$name, "”: ", sum(k >= tgt - 1e-9), " of ", nrow(lev), " ", lv("fc"),
      " codes at or above κ ", fmt_target(tgt), "; WH evidence κ ", fmt_kappa(res$wh$kappa), "; ",
      length(res$items), " of ", length(rv$intv), " data items."))
    rv$dirty <- TRUE
  }
  observeEvent(input$agree_file, load_agreement_file(input$agree_file))
  output$agree_sample_ui <- renderUI({
    if (!isTRUE(rv$is_sample) || isTRUE(rv$sample_simple)) return(NULL)
    actionButton("agree_sample_btn", "Load the sample collaborator file", class = "btn-default btn-sm agree-sample-btn")
  })
  observeEvent(input$agree_sample_btn, {
    if (!isTRUE(rv$is_sample) || isTRUE(rv$sample_simple)) return()
    path <- file.path(getwd(), "sample", SAMPLE_COLLABORATOR)
    if (!file.exists(path)) {
      showNotification(paste0("Could not find the sample collaborator file: ", SAMPLE_COLLABORATOR, " is missing in the sample folder."),
        type = "error", duration = 8)
      return()
    }
    load_agreement_file(list(datapath = path, name = SAMPLE_COLLABORATOR))
  })

  observeEvent(input$agree_items, {
    rec <- rv$agreement_record
    if (is.null(rv$agreement) || is.null(rec)) return()
    pick <- intersect(rec$comparable, input$agree_items %||% character(0))
    if (setequal(pick, rec$items)) return()
    if (!length(pick)) { showNotification("Choose at least one data item to compare.", type = "warning"); return() }
    res <- tryCatch(compare_coders(mine_for_agreement(), rv$agreement$d, items = pick), error = function(e) {
      message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " compare_coders (items): ", conditionMessage(e))
      NULL
    })
    if (is.null(res)) return()
    rv$agreement_record <- agree_record_from(res, rec$file, rec$label, length(rv$intv))
    rv$dirty <- TRUE
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  observeEvent(input$agree_target_in, {
    v <- suppressWarnings(as.numeric(input$agree_target_in))
    if (isTRUE(rv$restoring) || !is.finite(v) || abs(v - rv$agree_target) < 1e-9) return()
    rec <- rv$agreement_record
    add_log(paste0("Coder agreement target set to κ ", fmt_target(v), " (was ", fmt_target(rv$agree_target), ")",
      if (!is.null(rec)) paste0(" after comparing with “", rec$file, "”"), "."))
    rv$agree_target <- v
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)

  observeEvent(input$agree_resolve, {
    x <- input$agree_resolve
    rec <- rv$agreement_record
    key <- x$key %||% ""; oc <- x$outcome %||% ""; note <- trimws(x$note %||% "")
    if (is.null(rec) || !(oc %in% c("", names(AGREE_OUTCOMES)))) return()
    rows <- agree_rows(rec)
    r <- match(key, rows$key)
    if (is.na(r)) return()
    old <- rv$agree_res[[key]] %||% list(outcome = "", note = "")
    if (identical(old$outcome %||% "", oc) && identical(old$note %||% "", note)) return()
    res <- rv$agree_res
    res[[key]] <- if (nzchar(oc) || nzchar(note)) list(outcome = oc, note = note) else NULL
    rv$agree_res <- res
    txt <- trimws(gsub("\\s+", " ", rows$text[r]))
    if (nchar(txt) > 60) txt <- paste0(trimws(substr(txt, 1, 60)), "…")
    add_log_merged(paste0("agree:", key), function(prev) list(action = paste0("Coder agreement with “", rec$file, "”: “",
      txt, "” (", rows$item[r], "), ", AGREE_KIND_WORDS[[rows$kind[r]]], ": ",
      if (nzchar(oc)) tolower(substr(AGREE_OUTCOMES[[oc]], 1, 1)) else "", if (nzchar(oc)) substring(AGREE_OUTCOMES[[oc]], 2) else "not yet discussed",
      ".", if (nzchar(note)) paste0(" Note: ", note) else "")))
    rv$dirty <- TRUE
  })

  output$agree_res_summary <- renderUI({
    rec <- rv$agreement_record
    if (is.null(rec)) return(NULL)
    div(class = "agree-res-summary", agree_res_sentence(agree_res_counts(rec, rv$agree_res)))
  })

  output$agree_items_ui <- renderUI({
    ag <- rv$agreement
    rec <- isolate(rv$agreement_record)
    if (is.null(ag) || is.null(rec) || length(rec$comparable) < 2) return(NULL)
    div(class = "agree-items",
      checkboxGroupInput("agree_items", "Data items compared", choices = rec$comparable, selected = rec$items, inline = TRUE))
  })

  output$agreement_ui <- renderUI({
    rec <- rv$agreement_record
    if (is.null(rec)) return(div(class = "agree-empty", "Pick a collaborator's .rds of this project to compare coding."))
    tgt <- rv$agree_target
    res_now <- isolate(rv$agree_res)
    letters_now <- lv_letters()
    token <- function(role, name) if (nzchar(name %||% ""))
      tags$span(class = paste0("code-token code-token--", role),
        tags$span(class = "code-token__role", `aria-hidden` = "true", letters_now[[role]]),
        tags$span(class = "sr-only", paste0(Lv(role), " code: ")),
        tags$span(class = "code-token__name", name))
    chain <- function(fc, ax, ic) {
      parts <- Filter(Negate(is.null), list(token("fc", fc), if ("ax" %in% names(rec$levels)) token("ax", ax), token("ic", ic)))
      if (!length(parts)) return(tags$span(class = "agree-none", "no chain"))
      tagList(lapply(seq_along(parts), function(i) tagList(if (i > 1) tags$span(class = "agree-sep", "›"), parts[[i]])))
    }
    res_ui <- function(key) {
      cur <- res_now[[key]] %||% list(outcome = "", note = "")
      oc <- cur$outcome %||% ""
      div(class = "agree-res",
        tags$select(class = "agree-res-select", `aria-label` = "How this was settled",
          lapply(c("", names(AGREE_OUTCOMES)), function(v) tags$option(value = v,
            selected = if (identical(v, oc)) NA, if (nzchar(v)) AGREE_OUTCOMES[[v]] else "Not discussed yet"))),
        tags$textarea(class = "agree-res-note", rows = "1", placeholder = "Note on what you decided", cur$note %||% ""))
    }
    row_ui <- function(df, i, who) {
      r <- df[i, ]
      oc <- res_now[[r$key]]$outcome %||% ""
      cls <- paste0("agree-row", if (oc %in% c("kept", "adopted", "changed")) " res-settled" else if (oc == "still") " res-still" else "")
      div(class = cls, `data-seg-id` = r$seg_id, `data-intv-id` = r$item, `data-agree-key` = r$key,
        tabindex = "0", role = "button",
        div(class = "agree-src", r$item),
        div(class = "memo-two-lines", tags$span(class = "tree-snip-coded", r$text)),
        if (who %in% c("mine", "diff")) div(class = "agree-chain",
          tags$span(class = "agree-who", "You"), chain(r$mine_fc, r$mine_ax, r$mine_ic)),
        if (who %in% c("other", "diff")) div(class = "agree-chain", tags$span(class = "agree-who", "Other coder"),
          chain(r$other_fc, r$other_ax, r$other_ic)),
        if (who == "wh") tagList(
          div(class = "agree-chain", tags$span(class = "agree-who", "You"), r$mine_wh),
          div(class = "agree-chain", tags$span(class = "agree-who", "Other coder"), r$other_wh)),
        res_ui(r$key))
    }
    fold_summary <- function(...) tags$summary(tags$span(class = "code-panel-arrow"), ...)
    section <- function(title, df, who) tags$details(class = "agree-section", open = NA, `data-fold` = who,
      fold_summary(paste0(title, " (", nrow(df), ")")),
      if (nrow(df)) lapply(seq_len(nrow(df)), function(i) row_ui(df, i, who)) else div(class = "agree-empty", "None."))
    below <- function(k) !is.finite(k) || k < tgt - 1e-9
    level_ui <- function(role) {
      sc <- rec$levels[[role]]
      tags$details(class = "agree-level", `data-fold` = role,
        fold_summary(tags$b(paste0(Lv(role), " codes"), .noWS = "after"), paste0(": ", level_target_line(sc$table, tgt))),
        if (nrow(sc$table)) tags$table(class = "table table-condensed agree-table",
          tags$thead(tags$tr(tags$th("Code"), tags$th("κ"), tags$th("Excerpt agreement"),
            tags$th("Your excerpts"), tags$th("Other coder's excerpts"), tags$th("Only you"), tags$th("Only other coder"))),
          tags$tbody(lapply(seq_len(nrow(sc$table)), function(i) {
            r <- sc$table[i, ]
            tags$tr(class = if (below(r$kappa)) "agree-below",
              tags$td(r$code), tags$td(class = "agree-k", fmt_kappa(r$kappa)), tags$td(fmt_pct(r$ex_agree)),
              tags$td(r$n_mine), tags$td(r$n_other), tags$td(r$only_mine), tags$td(r$only_other))
          }))),
        if (length(sc$only_mine)) div(class = "agree-note", tags$b("Only in your project: "), paste(sc$only_mine, collapse = "; ")),
        if (length(sc$only_other)) div(class = "agree-note", tags$b("Only in the other file: "), paste(sc$only_other, collapse = "; ")))
    }
    wh <- rec$wh
    dis <- rec$disagreements
    n_wh_ok <- sum(is.finite(wh$by_wh$kappa) & wh$by_wh$kappa >= tgt - 1e-9)
    tagList(
      div(class = "agree-summary",
        "Compared with ", tags$b(rec$file, .noWS = "outside"),
        paste0(if (nzchar(rec$label %||% "")) paste0(" (", rec$label, ")"), " on ", log_time_text(rec$time), ". ",
          length(rec$items), " of ", rec$n_items_total, " data items: ", paste(rec$items, collapse = ", "), ".")),
      if (nrow(rec$skipped)) div(class = "agree-note", tags$b("Not compared: "),
        paste(paste0(rec$skipped$item, " (", rec$skipped$reason, ")"), collapse = "; ")),
      {
        ov <- agree_overview(rec, tgt)
        if (nrow(ov)) tags$table(class = "table table-condensed agree-table agree-overview",
          tags$thead(tags$tr(tags$th("Measure"), tags$th("Compared"), tags$th(paste0("At or above κ ", fmt_target(tgt))),
            tags$th("κ range"), tags$th("Median κ"))),
          tags$tbody(lapply(seq_len(nrow(ov)), function(i) tags$tr(tags$td(ov$Measure[i]), tags$td(ov$Compared[i]),
            tags$td(ov$At[i]), tags$td(ov$Range[i]), tags$td(ov$Median[i])))))
      },
      lapply(names(rec$levels), level_ui),
      tags$details(class = "agree-level", `data-fold` = "wh_level",
        fold_summary(tags$b("WH evidence", .noWS = "after"),
          paste0(": κ ", fmt_kappa(wh$kappa), " over ", wh$n, if (wh$n == 1) " excerpt link" else " excerpt links",
            if (nrow(wh$by_wh)) paste0("; ", n_wh_ok, " of ", nrow(wh$by_wh), " WHs at or above κ ", fmt_target(tgt)))),
        if (nrow(wh$by_wh)) tags$table(class = "table table-condensed agree-table",
          tags$thead(tags$tr(tags$th("WH"), tags$th("κ"), tags$th("Agreement"), tags$th("Excerpt links"))),
          tags$tbody(lapply(seq_len(nrow(wh$by_wh)), function(i) {
            r <- wh$by_wh[i, ]
            tags$tr(class = if (below(r$kappa)) "agree-below",
              tags$td(tags$b(r$wh)), tags$td(class = "agree-k", fmt_kappa(r$kappa)), tags$td(fmt_pct(r$agree)), tags$td(r$n))
          })))),
      h5(class = "agree-heading", "Disagreements"),
      uiOutput("agree_res_summary"),
      section("Only you coded", dis$only_mine, "mine"),
      section("Only the other coder coded", dis$only_other, "other"),
      section("Coded differently", dis$different, "diff"),
      section("WH evidence differs", dis$wh, "wh"))
  })

  observeEvent(input$wh_excerpts_req, {
    req_in <- input$wh_excerpts_req
    nm <- req_in$name %||% ""
    if (is.null(rv$ic[[nm]])) return()
    ax <- ic_parent_ax(nm)
    full <- nchar(ax) > 0 && nchar(ax_parent_fc(ax)) > 0
    segs <- Filter(function(s) identical(s$initial_code %||% "", nm), rv$segs)
    items <- lapply(segs, function(s) {
      txt <- seg_coded_text(s, rv$intv)
      assigned <- by_wh_num(Filter(function(x) identical(x$seg_id %||% "", s$id), rv$wh_assignments %||% list()))
      list(seg_id = s$id,
        text = if (nchar(txt) > 240) paste0(substr(txt, 1, 240), "\u2026") else txt,
        wh = paste(vapply(assigned, function(x)
          paste0(x$wh_id %||% "", ":", x$status %||% "supports"), character(1)), collapse = "|"),
        wh_memo = paste(vapply(Filter(function(x) nchar(trimws(x$memo %||% "")), assigned), function(x)
          x$wh_id %||% "", character(1)), collapse = "|"))
    })
    session$sendCustomMessage("wh_excerpts", list(nonce = req_in$nonce, full = full, items = items))
  })

  observeEvent(input$tree_drag, {
    a <- input$tree_drag
    push_history()
    if (a$type == "ic") {
      ic_nm <- a$name; from_ax <- a$from %||% ""; to_ax <- a$to %||% ""
      if (!nchar(to_ax) || is.null(rv$ac[[to_ax]])) return()
      if (nchar(from_ax) && !is.null(rv$ac[[from_ax]]))
        rv$ac[[from_ax]]$initials <- setdiff(rv$ac[[from_ax]]$initials, ic_nm)
      if (!ic_nm %in% rv$ac[[to_ax]]$initials) {
        rv$ac[[to_ax]]$initials <- c(rv$ac[[to_ax]]$initials, ic_nm)
        add_log(if (nchar(from_ax) && !identical(from_ax, to_ax))
          paste0("Moved open code '", ic_nm, "' from axial '", from_ax, "' \u2192 '", to_ax, "'")
          else paste0("Added open code '", ic_nm, "' to axial code '", to_ax, "'"))
      }
    } else if (a$type == "ax") {
      ax_nm <- a$name; from_fc <- a$from %||% ""; to_fc <- a$to %||% ""
      if (!nchar(to_fc) || is.null(rv$fc[[to_fc]])) return()
      if (nchar(from_fc) && !is.null(rv$fc[[from_fc]]))
        rv$fc[[from_fc]]$axials <- setdiff(rv$fc[[from_fc]]$axials, ax_nm)
      if (!ax_nm %in% rv$fc[[to_fc]]$axials)
        rv$fc[[to_fc]]$axials <- c(rv$fc[[to_fc]]$axials, ax_nm)
    }
    rv$dirty <- TRUE; push_state(session, rv)
  }, ignoreInit=TRUE)

  make_snippet_card <- function(seg, intv, show_ic=TRUE, code_type=NULL, code_name=NULL, wh_panel=NULL, ids=NULL, card_class="tree-snippet-card") {
    raw <- intv[[seg$intv_id]] %||% ""
    ctx <- snip_ctx(raw, seg$start, seg$end)
    assigns <- wh_assignments_for(seg_id=seg$id)
    if (!is.null(ids)) assigns <- Filter(function(a) (a$wh_id %||% "") %in% names(ids), assigns)
    disp <- function(id) if (is.null(ids)) id else unname(ids[id])
    nc_ids <- intersect(item_nc_wh_ids(seg$intv_id), vapply(assigns, function(a) a$wh_id %||% "", ""))
    wh_line <- if (length(assigns) || !is.null(wh_panel)) {
      div(class="tree-wh-line",
        lapply(assigns, function(a) {
          status <- a$status %||% "supports"
          tags$span(class=paste("wh-status-pill", status),
            paste0(disp(a$wh_id %||% ""), ": ", wh_status_label(status)))
        }))
    } else NULL
    pinned <- FALSE
    if (!is.null(code_type)) {
      slot <- c(ic="ic", ax="ac", fc="fc")[[code_type]]
      pinned <- seg$id %in% code_examples(rv[[slot]][[code_name]])
    }
    div(class=card_class, `data-seg-id`=seg$id, `data-intv-id`=seg$intv_id, !!!wh_panel_attrs(seg$id, wh_panel, ids),
      if (!is.null(code_type)) tags$button(type="button", class=paste("pin-example-btn", if (pinned) "on"),
        `data-seg-id`=seg$id, `data-code-type`=code_type, `data-code-name`=code_name,
        if (pinned) "\u2605 Example" else "\u2606 Pin as example"),
      wh_line,
      div(class="tree-snip-src", seg$intv_id,
        if (length(nc_ids)) nc_mark(nc_ids, seg$intv_id, disp(nc_ids)),
        if (show_ic) paste0("\u2022 ", seg$initial_code)),
      div(class="tree-snip-text kbd-link", tabindex="0", role="link",
        if (nchar(ctx$before)) tags$span(style="color:#6b6b6b;", paste0("\u2026", ctx$before, " ")) else NULL,
        tags$span(class="tree-snip-coded", ctx$coded),
        if (nchar(ctx$after))  tags$span(style="color:#6b6b6b;", paste0(" ", ctx$after, "\u2026")) else NULL
      ),
      if (!is.null(wh_panel)) lapply(Filter(function(a) nchar(trimws(a$memo %||% "")), assigns), function(a)
        div(class="wh-ev-memo", `data-wh-id`=a$wh_id %||% "", tabindex="0", role="button", title="Open in the Memobook",
          tags$span(class="wh-ev-memo-label", paste0(disp(a$wh_id %||% ""), " memo:")), " ",
          tags$span(class="wh-ev-memo-text", trimws(a$memo)))))
  }
  seg_wh_rel <- function(seg, idx, whs) {
    if (!length(whs) || !seg_has_full_wh_chain(seg$id, idx)) return(NULL)
    fc <- idx$ax_to_fc[[idx$ic_to_ax[[seg$initial_code]]]]
    vapply(Filter(function(w) fc %in% c(w$from %||% "", w$to %||% ""), whs), function(w) w$id %||% "", "")
  }
  wh_panel_attrs <- function(seg_id, rel, ids = NULL) {
    if (is.null(rel)) return(list())
    assigns <- wh_assignments_for(seg_id=seg_id)
    if (!is.null(ids)) assigns <- Filter(function(a) (a$wh_id %||% "") %in% names(ids), assigns)
    list(`data-wh-panel`="1",
      `data-wh-ids`=if (!is.null(ids)) paste(names(ids), ids, sep="=", collapse="|"),
      `data-wh`=paste(vapply(assigns, function(a) paste0(a$wh_id %||% "", ":", a$status %||% "supports"), ""), collapse="|"),
      `data-wh-memo`=paste(vapply(Filter(function(a) nchar(trimws(a$memo %||% "")), assigns), function(a) a$wh_id %||% "", ""), collapse="|"))
  }
  wh_pane_card <- function(seg, ids = NULL) {
    if (is.null(seg)) return(NULL)
    make_snippet_card(seg, rv$intv, show_ic = FALSE, code_type = "ic", code_name = seg$initial_code %||% "",
      wh_panel = seg_wh_rel(seg, code_index(), rv$working_hypotheses %||% list()) %||% character(0), ids = ids,
      card_class = "wh-evidence-card tree-snippet-card")
  }
  make_snippet_list <- function(segs, intv, show_ic=TRUE, empty_msg="No excerpts.", code_type=NULL, code_name=NULL) {
    if (!length(segs)) return(p(em(empty_msg), style="color:#6b6b6b;font-size:11px;"))
    idx <- code_index()
    whs <- rv$working_hypotheses %||% list()
    tagList(lapply(segs, function(seg) {
      make_snippet_card(seg, intv, show_ic=show_ic, code_type=code_type, code_name=code_name, wh_panel=seg_wh_rel(seg, idx, whs))
    }))
  }
  tree_cards_ui <- function(type, name) {
    ics <- switch(type,
      fc = unlist(lapply(rv$fc[[name]]$axials, function(an) rv$ac[[an]]$initials)),
      ax = rv$ac[[name]]$initials,
      name)
    make_snippet_list(in_data_order(Filter(function(s) s$initial_code %in% ics, rv$segs)), rv$intv, show_ic = type != "ic",
      empty_msg = if (type == "ax") "No excerpts assigned." else "No excerpts.",
      code_type = if (type == "fc") NULL else type, code_name = if (type == "fc") NULL else name)
  }
  memo_pos <- function(id) match(id %||% "", vapply(isolate(rv$memos), function(m) m$id, ""))
  memo_bump <- function() rv$memo_rev <- isolate(rv$memo_rev) + 1L
  memo_code_exists <- function(code) {
    role <- sub(":.*$", "", code)
    name <- sub("^[a-z]+:", "", code)
    slot <- c(ic = "ic", ax = "ac", fc = "fc")[role]
    if (is.na(slot) || (role == "ax" && identical(isolate(rv$coding_levels), 2L))) return(FALSE)
    !is.null(isolate(rv[[slot]])[[name]])
  }
  memo_rename_code <- function(role, old, new) {
    from <- paste0(role, ":", old)
    to <- paste0(role, ":", new)
    if (identical(from, to) || !any(vapply(isolate(rv$memos), function(m) from %in% m$codes, logical(1)))) return(invisible(NULL))
    rv$memos <- lapply(isolate(rv$memos), function(m) {
      if (from %in% m$codes) m$codes <- unique(replace(m$codes, m$codes == from, to))
      m
    })
    memo_bump()
    invisible(NULL)
  }
  memo_restore_codes <- function(saved) {
    if (!length(isolate(rv$memos))) return(invisible(NULL))
    updated <- lapply(isolate(rv$memos), function(m) {
      if (!is.null(saved[[m$id]]))
        m$codes <- unique(c(saved[[m$id]], m$codes[vapply(m$codes, memo_code_exists, logical(1))]))
      m
    })
    if (identical(updated, isolate(rv$memos))) return(invisible(NULL))
    rv$memos <- updated
    memo_bump()
    invisible(NULL)
  }
  memo_links <- function(m) {
    whs <- isolate(rv$working_hypotheses)
    segs <- isolate(rv$segs)
    seg_ids <- vapply(segs, function(s) s$id %||% "", "")
    list(
      codes = lapply(Filter(memo_code_exists, m$codes), function(code)
        list(role = sub(":.*$", "", code), name = sub("^[a-z]+:", "", code))),
      whs = Filter(function(w) (w$key %||% "") %in% m$wh_keys, whs),
      segs = segs[seg_ids %in% m$seg_ids])
  }
  memo_link_groups <- function() isolate({
    two <- identical(rv$coding_levels, 2L)
    c(paste("By", lv("fc"), "code"),
      if (!two) paste("Axial codes not in a", lv("fc"), "code"),
      paste(Lv("ic"), "codes not in", if (two) paste("a", lv("fc"), "code") else "an axial code"))
  })
  memo_link_choices <- function() isolate({
    two <- identical(rv$coding_levels, 2L)
    az <- function(x) x[order(tolower(x))]
    opt <- function(role, nm) setNames(paste0(role, ":", nm), nm)
    ics_of <- function(an) intersect(rv$ac[[an]]$initials %||% character(0), names(rv$ic))
    tree <- character(0)
    for (f in names(rv$fc)) {
      tree <- c(tree, opt("fc", f))
      for (an in intersect(rv$fc[[f]]$axials %||% character(0), names(rv$ac))) {
        if (two) { if (!is.null(rv$ic[[an]])) tree <- c(tree, opt("ic", an)) }
        else tree <- c(tree, opt("ax", an), unlist(lapply(ics_of(an), function(i) opt("ic", i))))
      }
    }
    placed_ax <- unique(unlist(lapply(rv$fc, function(x) x$axials)))
    loose_ax <- character(0)
    if (!two) for (an in setdiff(names(rv$ac), placed_ax))
      loose_ax <- c(loose_ax, opt("ax", an), unlist(lapply(ics_of(an), function(i) opt("ic", i))))
    placed_ic <- if (two) intersect(placed_ax, names(rv$ic)) else unique(unlist(lapply(rv$ac, function(x) x$initials)))
    loose_ic <- unlist(lapply(az(setdiff(names(rv$ic), placed_ic)), function(i) opt("ic", i)))
    groups <- list(tree, if (!two) loose_ax, loose_ic)
    if (two) groups <- groups[-2]
    groups <- lapply(groups, function(g) { g <- g[!duplicated(g)]; as.list(g) })
    out <- setNames(groups, memo_link_groups())
    Filter(length, out)
  })
  memo_link_render <- function() isolate({
    two <- identical(rv$coding_levels, 2L)
    grp <- memo_link_groups()
    gi <- paste0("{", paste0(vapply(grp, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), ""), ":", seq_along(grp) - 1L, collapse = ","), "}")
    base <- if (two) "{fc:0,ic:1,ax:1}" else "{fc:0,ax:1,ic:2}"
    lt <- lv_letters()
    letters <- sprintf("{ic:%s,ax:%s,fc:%s}", jsonlite::toJSON(lt[["ic"]], auto_unbox = TRUE),
      jsonlite::toJSON(lt[["ax"]], auto_unbox = TRUE), jsonlite::toJSON(lt[["fc"]], auto_unbox = TRUE))
    I(paste0("{option: function(item, escape) {",
      "var r = String(item.value).split(':')[0], g = ", gi, "[item.optgroup] || 0, d = Math.max(0, (", base, "[r] || 0) - g);",
      "return '<div class=\"option memo-link-opt\" style=\"padding-left:' + (8 + d * 16) + 'px\"><span class=\"memo-chip-role memo-role-' + r + '\" aria-hidden=\"true\">' + ", letters, "[r] + '</span><span>' + escape(item.label) + '</span></div>';",
      "}, item: function(item, escape) {",
      "var r = String(item.value).split(':')[0];",
      "return '<div class=\"item\"><span class=\"memo-link-item\"><span class=\"memo-chip-role memo-role-' + r + '\" aria-hidden=\"true\">' + ", letters, "[r] + '</span>' + escape(item.label) + '</span></div>';",
      "}}"))
  })
  memo_add <- function(seg_ids = character(0), type = MEMO_TYPES[1]) {
    ids <- vapply(isolate(rv$memos), function(m) m$id, "")
    n <- length(ids) + 1L
    repeat {
      id <- paste0("memo_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", n)
      if (!id %in% ids) break
      n <- n + 1L
    }
    rv$memos <- c(list(list(id = id, title = "", type = type, text = "",
      created = Sys.time(), codes = character(0), wh_keys = character(0), seg_ids = seg_ids)), isolate(rv$memos))
    memo_bump()
    session$sendCustomMessage("memo_focus", list(id = id))
  }
  memo_view_now <- function() {
    v <- isolate(rv$memo_view)
    if (nzchar(v)) v else NOTEBOOK$view
  }
  memo_focused <- function(kind, key) isolate(identical(rv$memo_focus$kind, kind) && identical(rv$memo_focus$key, key))
  memo_open_at <- function(kind, key, filter = paste0("kind:", kind)) {
    rv$memo_focus <- list(kind = kind, key = key)
    memo_bump()
    session$sendCustomMessage("memo_open", list(filter = filter))
    session$sendCustomMessage("memo_focus", list(kind = kind, key = key))
  }
  memo_bank_items <- function(with_empty = FALSE) isolate({
    labels <- c(ic = paste(Lv("ic"), "code memo"), ax = "Axial code memo", fc = paste(Lv("fc"), "code memo"))
    slots <- c(ic = "ic", ax = "ac", fc = "fc")
    items <- list()
    add <- function(...) items[[length(items) + 1L]] <<- list(...)
    for (role in c("fc", "ax", "ic")) {
      if (role == "ax" && identical(rv$coding_levels, 2L)) next
      codes <- rv[[slots[[role]]]]
      for (nm in names(codes)) {
        txt <- trimws(codes[[nm]]$memo %||% "")
        if (nzchar(txt) || with_empty || memo_focused("code", paste0(role, ":", nm)))
          add(kind = "code", key = paste0(role, ":", nm), label = labels[[role]], role = role, name = nm, text = txt,
            refs = paste0(role, ":", nm), wh_keys = character(0))
      }
    }
    segs <- rv$segs
    seg_by <- setNames(segs, vapply(segs, function(x) x$id %||% "", ""))
    whs <- rv$working_hypotheses
    wh_by <- setNames(whs, vapply(whs, function(w) w$id, ""))
    for (a in rv$wh_assignments) {
      txt <- trimws(a$memo %||% "")
      seg <- seg_by[[a$seg_id %||% ""]]
      wh <- wh_by[[a$wh_id %||% ""]]
      if (is.null(seg) || is.null(wh) || (!nzchar(txt) && !memo_focused("wh_memo", paste0(seg$id, "|", wh$id)))) next
      add(kind = "wh_memo", key = paste0(seg$id, "|", wh$id), label = "WH memo", wh = wh, seg = seg, text = txt,
        word = WH_STATUS_WORDS[[a$status %||% "supports"]], status = a$status %||% "supports", refs = paste0("ic:", seg$initial_code %||% ""), wh_keys = wh$key %||% "")
    }
    for (wh in whs) {
      key <- wh$key %||% ""
      refs <- paste0("fc:", rv$fc_by_fac[[wh$from_id %||% ""]] %||% "")
      v <- rv$wh_verdicts[[key]]
      if (nzchar(trimws(v$why %||% "")))
        add(kind = "verdict", key = wh$id, label = "Verdict reason", wh = wh, text = trimws(v$why),
          word = WH_VERDICTS[[v$verdict %||% ""]] %||% "", verdict = v$verdict %||% "", refs = refs, wh_keys = key)
      nc <- rv$negative_cases[[key]] %||% list()
      for (item in names(nc))
        add(kind = "nc", key = paste0(wh$id, "|", item), label = "Negative case", wh = wh, item = item,
          text = trimws(nc[[item]] %||% ""), word = "", refs = refs, wh_keys = key)
      just <- trimws(rv$wh_justifications[[key]] %||% "")
      if (nzchar(just))
        add(kind = "justification", key = wh$id, label = "WH justification", wh = wh, text = just, word = "", refs = refs, wh_keys = key)
    }
    note_quote <- function(n) {
      raw <- rv$intv[[n$intv_id %||% ""]] %||% ""
      st <- suppressWarnings(as.integer(n$start %||% NA)); en <- suppressWarnings(as.integer(n$end %||% NA))
      if (is.na(st) || is.na(en) || en < st || en > nchar(raw)) return(n$snippet %||% "")
      substr(raw, st, en)
    }
    pn <- rv$pending_note
    notes <- rv$ann
    if (!is.null(pn) && !nzchar(pn$id) && memo_focused("note", "new"))
      notes <- c(notes, list(modifyList(pn, list(id = "new", note = ""))))
    for (n in notes) {
      txt <- trimws(n$note %||% "")
      if (!nzchar(txt) && !identical(n$id, "new")) next
      over <- Find(function(x) identical(x$intv_id, n$intv_id) && x$start <= n$end && x$end >= n$start, segs)
      num <- note_numbers(Filter(function(a) identical(a$intv_id, n$intv_id), rv$ann))
      add(kind = "note", key = n$id, label = "Excerpt note", item = n$intv_id, quote = note_quote(n), text = txt, used = isTRUE(n$used),
        num = if (as.character(n$id) %in% names(num)) paste0("n", num[[as.character(n$id)]]) else "",
        refs = if (is.null(over)) character(0) else paste0("ic:", over$initial_code %||% ""), wh_keys = character(0))
    }
    for (m in rv$memos)
      add(kind = "free", key = m$id, memo = m, text = m$text,
        refs = c(m$codes, paste0("ic:", vapply(seg_by[intersect(m$seg_ids, names(seg_by))], function(x) x$initial_code %||% "", ""))),
        wh_keys = m$wh_keys)
    items
  })
  memo_sections <- function(view) isolate({
    m <- NOTEBOOK
    items <- memo_bank_items(with_empty = identical(view, "code") && isTRUE(rv$memo_show_empty))
    items <- items[order(match(vapply(items, function(x) x$kind, ""), m$kinds))]
    taken <- rep(FALSE, length(items))
    take <- function(title, test) {
      hit <- !taken & vapply(items, test, logical(1))
      taken[hit] <<- TRUE
      if (any(hit)) list(list(title = title, items = items[hit]))
    }
    by_kind <- function() {
      ks <- m$kinds[order(MEMO_KINDS[m$kinds], method = "radix")]
      secs <- unlist(lapply(ks, function(k) take(MEMO_KINDS[[k]], function(x) identical(x$kind, k))), recursive = FALSE)
      lapply(secs, function(s) {
        if (!identical(s$items[[1]]$kind, "free")) return(s)
        tp <- vapply(s$items, function(x) x$memo$type %||% "", "")
        s$groups <- lapply(sort(unique(tp), method = "radix"), function(t) list(title = t, items = s$items[tp == t]))
        s
      })
    }
    out <- list()
    if (!identical(view, "kind")) for (t in m$first)
      out <- c(out, take(t, function(x) identical(x$kind, "free") && identical(x$memo$type, t)))
    if (identical(view, "wh")) {
      for (w in rv$working_hypotheses) {
        sec <- take(paste0(w$id, ": ", wh_full_text(w)), function(x) (w$key %||% "") %in% x$wh_keys)
        if (length(sec)) {
          its <- sec[[1]]$items
          sec[[1]]$items <- its[order(match(vapply(its, function(x) x$kind, ""), WH_SECTION_KINDS))]
        }
        out <- c(out, sec)
      }
      out <- c(out, by_kind())
    } else if (identical(view, "code")) {
      for (f in names(rv$fc)) {
        axials <- rv$fc[[f]]$axials
        refs <- c(paste0("fc:", f), unlist(lapply(axials, function(a)
          c(paste0("ax:", a), paste0("ic:", rv$ac[[a]]$initials)))))
        sec <- take(f, function(x) any(x$refs %in% refs))
        if (length(sec)) {
          its <- sec[[1]]$items
          sec[[1]]$items <- its[order(match(vapply(its, function(x) x$kind, ""), m$kinds),
            match(vapply(its, function(x) x$refs[1], ""), refs))]
        }
        out <- c(out, sec)
      }
      out <- c(out, take(paste0("Not in a ", lv("fc"), " code"), function(x) identical(x$kind, "code")),
        take("Other memos", function(x) TRUE))
    } else {
      out <- by_kind()
    }
    out
  })
  nc_ref <- function(key) {
    wid <- sub("\\|.*$", "", key)
    item <- sub("^[^|]*\\|", "", key)
    wh <- wh_by_id(wid)
    if (!grepl("|", key, fixed = TRUE) || is.null(wh) || is.null(rv$negative_cases[[wh$key %||% ""]][[item]])) return(NULL)
    list(wh = wh, item = item)
  }
  memo_edit <- function(kind, key, value) {
    val <- trimws(value)
    if (identical(kind, "code")) {
      role <- sub(":.*$", "", key)
      nm <- sub("^[a-z]+:", "", key)
      slot <- unname(c(ic = "ic", ax = "ac", fc = "fc")[role])
      if (is.na(slot) || is.null(rv[[slot]][[nm]])) return(invisible(NULL))
      if (identical(trimws(rv[[slot]][[nm]]$memo %||% ""), val)) return(invisible(NULL))
      push_history()
      rv[[slot]][[nm]]$memo <- val
      rv$dirty <- TRUE
      push_state(session, rv)
    } else if (identical(kind, "wh_memo")) {
      parts <- strsplit(key, "|", fixed = TRUE)[[1]]
      if (length(parts) != 2L) return(invisible(NULL))
      hit <- vapply(rv$wh_assignments, function(z)
        identical(z$seg_id %||% "", parts[1]) && identical(z$wh_id %||% "", parts[2]), logical(1))
      if (!any(hit)) return(invisible(NULL))
      old <- trimws(rv$wh_assignments[[which(hit)[1]]]$memo %||% "")
      if (identical(old, val)) return(invisible(NULL))
      push_history()
      rv$wh_assignments[hit] <- lapply(rv$wh_assignments[hit], function(z) { z$memo <- val; z })
      log_wh_memo(parts[1], parts[2], val, old)
      rv$dirty <- TRUE
    } else if (identical(kind, "verdict")) {
      wh <- wh_by_id(key)
      if (is.null(wh)) return(invisible(NULL))
      v <- rv$wh_verdicts[[wh$key]] %||% list()
      if (identical(trimws(v$why %||% ""), val)) return(invisible(NULL))
      push_history()
      v$why <- val
      rv$wh_verdicts[[wh$key]] <- v
      rv$dirty <- TRUE
    } else if (identical(kind, "justification")) {
      wh <- wh_by_id(key)
      if (is.null(wh)) return(invisible(NULL))
      if (identical(trimws(rv$wh_justifications[[wh$key]] %||% ""), val)) return(invisible(NULL))
      push_history()
      rv$wh_justifications[[wh$key]] <- val
      updateTextAreaInput(session, paste0("wh_just_", gsub("[^A-Za-z0-9]", "_", wh$key)), value = val)
      rv$dirty <- TRUE
    } else if (identical(kind, "nc")) {
      ref <- nc_ref(key)
      if (is.null(ref)) return(invisible(NULL))
      rv$negative_cases[[ref$wh$key]][[ref$item]] <- val
      rv$dirty <- TRUE
    } else if (identical(kind, "note")) {
      pn <- rv$pending_note
      if (identical(key, "new")) {
        if (is.null(pn)) return(invisible(NULL))
        if (!nzchar(pn$id)) {
          if (!nzchar(val)) return(invisible(NULL))
          push_history()
          id <- as.character(rv$next_ann_id)
          rv$next_ann_id <- rv$next_ann_id + 1L
          rv$ann[[length(rv$ann) + 1L]] <- list(id = id, intv_id = pn$intv_id, start = pn$start, end = pn$end,
            note = val, snippet = pn$snippet, ts = Sys.time())
          rv$pending_note$id <- id
          rv$dirty <- TRUE
          num <- note_numbers(Filter(function(a) identical(a$intv_id, pn$intv_id), rv$ann))
          session$sendCustomMessage("note_created", list(id = id,
            num = if (id %in% names(num)) paste0("n", num[[id]]) else "",
            nums = as.list(stats::setNames(paste0("n", num), names(num))),
            used_btn = as.character(note_used_btn(id, FALSE))))
          return(invisible(NULL))
        }
        key <- pn$id
      }
      hit <- vapply(rv$ann, function(n) identical(n$id, key), logical(1))
      if (!any(hit)) return(invisible(NULL))
      if (!nzchar(val)) {
        showNotification("An excerpt note cannot be blank. To delete it, click its \u00D7.", type = "warning", duration = 4)
        memo_bump()
        return(invisible(NULL))
      }
      push_history()
      rv$ann[hit] <- lapply(rv$ann[hit], function(n) { n$note <- val; n })
      rv$dirty <- TRUE
    }
    invisible(NULL)
  }
  memo_role_square <- function(role) {
    letter <- lv_letters()[[role]]
    tagList(tags$span(class = paste0("memo-chip-role memo-role-", role), `aria-hidden` = "true", letter),
      tags$span(class = "sr-only", paste0(Lv(role), " code: ")))
  }
  memo_chip_wh <- function(wh, ...) tags$span(class = "memo-chip memo-chip-wh", `data-wh-id` = wh$id, title = wh_full_text(wh), wh$id, ...)
  memo_card_ui <- function(m, drag = TRUE) {
    ln <- memo_links(m)
    div(class = "memo-card", `data-memo-id` = m$id, `data-memo-kind` = "free", `data-memo-type` = m$type,
      div(class = "memo-card-head",
        if (drag) tags$span(class = "memo-drag-handle", draggable = "true", title = "Drag to reorder", "\u22ee\u22ee"),
        tags$textarea(class = "memo-title", rows = 1, `aria-label` = "Memo title", placeholder = "Title", m$title),
        tags$select(class = "memo-type", title = "Memo type", lapply(unique(c(NOTEBOOK$types, m$type)), function(t)
          tags$option(value = t, selected = if (identical(t, m$type)) NA, t))),
        tags$button(class = "memo-delete", type = "button", title = "Delete memo", HTML("&times;"))),
      tags$textarea(class = "memo-text", `aria-label` = paste("Memo text", m$title %||% ""), rows = 3, placeholder = "Write your memo", m$text),
      div(class = "memo-links",
        lapply(ln$codes, function(x) tags$span(class = "memo-chip memo-chip-code", `data-code` = paste0(x$role, ":", x$name), title = "Show this code's excerpts",
          memo_role_square(x$role), tags$span(class = "memo-chip-name kbd-link", tabindex = "0", role = "link", x$name),
          tags$button(class = "memo-chip-x", type = "button", title = "Remove this code", HTML("&times;")))),
        lapply(ln$whs, function(w) memo_chip_wh(w,
          tags$button(class = "memo-chip-x", type = "button", title = "Remove this WH", HTML("&times;")))),
        lapply(ln$segs, function(sg) {
          txt <- seg_coded_text(sg, isolate(rv$intv))
          tags$span(class = "memo-chip memo-chip-seg", `data-seg-id` = sg$id, `data-intv-id` = sg$intv_id, title = txt,
            tags$span(class = "memo-two-lines kbd-link", tabindex = "0", role = "link", tags$span(class = "memo-seg-src", sg$intv_id), " ", tags$span(class = "tree-snip-coded", txt)),
            tags$button(class = "memo-chip-x", type = "button", title = "Remove this excerpt", HTML("&times;")))
        }),
        tags$button(class = "memo-link-btn", type = "button", "+ Link codes or WHs")),
      div(class = "memo-time", log_time_text(m$created)))
  }
  memo_item_ui <- function(x, drag) {
    if (identical(x$kind, "free")) return(memo_card_ui(x$memo, drag))
    about <- switch(x$kind,
      code = tagList(tags$span(class = "memo-chip memo-chip-code", `data-code` = paste0(x$role, ":", x$name), title = "Show this code's excerpts", memo_role_square(x$role), tags$span(class = "memo-chip-name kbd-link", tabindex = "0", role = "link", x$name))),
      note = tagList(tags$span(x$item), if (nzchar(x$num %||% "")) tags$span(class = "memo-chip-role memo-role-note", x$num)),
      nc = tagList(memo_chip_wh(x$wh), tags$span(x$item)),
      tagList(memo_chip_wh(x$wh),
        if (identical(x$kind, "wh_memo")) tags$span(class = paste("wh-status-pill", x$status), x$word)
        else if (nzchar(x$word)) tags$span(class = paste("wh-verdict-tag", x$verdict), x$word)))
    div(class = paste("memo-card memo-card-bank", if (isTRUE(x$used)) "note-used"), `data-memo-kind` = x$kind, `data-edit-kind` = x$kind, `data-edit-key` = x$key,
      div(class = "memo-card-head", tags$span(class = "memo-kind", x$label), tags$span(class = "memo-about", about),
        if (identical(x$kind, "note") && !identical(x$key, "new")) note_used_btn(x$key, isTRUE(x$used)),
        if (identical(x$kind, "note")) tags$button(class = "memo-delete", type = "button", title = "Delete excerpt note", HTML("&times;")),
        if (identical(x$kind, "nc")) tags$button(class = "memo-delete", type = "button", title = "Unmark negative case", HTML("&times;")),
        if (identical(x$kind, "wh_memo")) tags$button(class = "memo-delete", type = "button", `data-wh-id` = x$wh$id %||% "",
          title = paste0("Delete this WH memo and unlink the excerpt from ", x$wh$id %||% "the WH"), HTML("&times;"))),
      if (identical(x$kind, "nc") && nzchar(item_attrs_text(x$item))) div(class = "memo-attrs", item_attrs_text(x$item)),
      tags$textarea(class = "memo-text memo-bank-text", `aria-label` = trimws(paste(x$label, switch(x$kind, code = x$name, note = paste(x$item, x$num %||% ""),
        nc = paste(x$wh$id %||% "", x$item), x$wh$id %||% ""))), rows = 2,
        placeholder = if (identical(x$kind, "note")) "Write your excerpt note" else "Write your memo", x$text),
      if (identical(x$kind, "wh_memo")) {
        txt <- seg_coded_text(x$seg, isolate(rv$intv))
        marked <- !is.null(isolate(rv$negative_cases)[[x$wh$key %||% ""]][[x$seg$intv_id]])
        div(class = "memo-links", tags$span(class = "memo-chip memo-chip-seg", `data-seg-id` = x$seg$id, `data-intv-id` = x$seg$intv_id, title = txt,
          tags$span(class = "memo-two-lines kbd-link", tabindex = "0", role = "link", tags$span(class = "memo-seg-src", x$seg$intv_id), " ", tags$span(class = "tree-snip-coded", txt))),
          tags$button(class = paste("memo-nc-btn", if (marked) "has-content"), type = "button", `data-seg-id` = x$seg$id, `data-wh-id` = x$wh$id,
            title = paste0("Mark ", x$seg$intv_id, " as a negative case for ", x$wh$id, " and write why"),
            if (marked) "Show negative case" else "+ Negative case"))
      },
      if (identical(x$kind, "nc")) div(class = "memo-links",
        tags$button(class = "memo-sampling-btn", type = "button", title = "Start a Next data memo", "+ Next data")),
      if (identical(x$kind, "note")) div(class = "memo-quote memo-two-lines", `data-ann-id` = x$key, `data-intv-id` = x$item, tabindex = "0", role = "link",
        title = "Show this excerpt note in the data", tags$span(class = "tree-snip-coded", x$quote)))
  }
  output$memo_tools_ui <- renderUI({
    rv$memo_rev
    isolate({
      view <- memo_view_now()
      kinds <- vapply(memo_bank_items(with_empty = identical(view, "code") && isTRUE(rv$memo_show_empty)), function(x) x$kind, "")
      chip <- function(value, label, n) tags$button(type = "button", class = paste("memo-chip-filter", if (!n) "empty"),
        `data-filter` = value, HTML(paste0(label, ' <span class="memo-chip-count">', n, '</span>')))
      tagList(
        div(class = "memo-group", tags$span(class = "memo-group-label", "Group"),
          div(class = "memo-group-switch", lapply(names(MEMO_VIEWS), function(v)
            tags$button(type = "button", class = paste0("memo-group-btn", if (identical(v, view)) " active"), `data-view` = v, MEMO_VIEWS[[v]])))),
        div(class = "memo-chips", chip("", "All", length(kinds)),
          lapply(names(MEMO_CHIPS), function(k) chip(paste0("kind:", k), MEMO_CHIPS[[k]], sum(kinds == k)))),
        if (identical(view, "code")) tags$label(class = "memo-show-empty-label",
          tags$input(type = "checkbox", class = "memo-show-empty", checked = if (isTRUE(rv$memo_show_empty)) NA),
          tags$span("Show codes with no memo")))
    })
  })
  output$memo_list_ui <- renderUI({
    rv$memo_rev
    isolate({
      view <- memo_view_now()
      secs <- memo_sections(view)
      if (!length(secs)) return(tags$p(class = "memo-empty", "No memos yet."))
      drag <- identical(view, "kind")
      sec_ui <- function(s, cls = "memo-section") div(class = cls,
        tags$h6(class = "memo-section-title", title = "Fold or unfold", fold_btn(tags$span(class = "memo-section-arrow"), s$title)),
        if (length(s$groups)) lapply(s$groups, sec_ui, cls = "memo-section memo-subsection")
        else lapply(s$items, memo_item_ui, drag = drag))
      lapply(secs, sec_ui)
    })
  })
  observe({
    locked <- isTRUE(rv$setup_locked)
    shinyjs::toggleState("memo_nb_btn", condition = !locked)
    if (locked) session$sendCustomMessage("memo_close", list())
  })
  observeEvent(input$memo_action, {
    a <- input$memo_action
    if (isTRUE(rv$setup_locked)) return()
    tp <- a$type %||% ""
    if (tp == "refresh") {
      if (isTRUE(a$reset)) rv$memo_focus <- list(kind = "", key = "")
      memo_bump()
      return()
    }
    if (tp == "focus_code") {
      key <- a$key %||% ""
      if (!memo_code_exists(key)) return()
      rv$memo_focus <- list(kind = "code", key = key)
      memo_bump()
      session$sendCustomMessage("memo_focus", list(kind = "code", key = key))
      return()
    }
    if (tp == "new_note") {
      iid <- a$interview_id %||% ""
      st <- suppressWarnings(as.integer(a$start)); en <- suppressWarnings(as.integer(a$end))
      if (is.null(rv$intv[[iid]]) || !length(st) || !length(en) || is.na(st) || is.na(en) || en < st) return()
      rv$pending_note <- list(id = "", intv_id = iid, start = st, end = en, snippet = substr(a$text %||% "", 1, 80))
      rv$memo_focus <- list(kind = "note", key = "new")
      memo_bump()
      session$sendCustomMessage("memo_focus", list(kind = "note", key = "new"))
      return()
    }
    if (tp == "sampling_note") {
      ref <- nc_ref(a$key %||% "")
      if (is.null(ref)) return()
      attrs <- item_attrs_text(ref$item)
      session$sendCustomMessage("memo_open", list(filter = "kind:free"))
      memo_add(type = "Next data")
      rv$memos[[1]]$title <- if (nzchar(attrs)) paste0("Next data: more cases with ", attrs) else paste0("Next data: more cases like ", ref$item)
      rv$memos[[1]]$text <- paste0(ref$item, if (nzchar(attrs)) paste0(" (", attrs, ")"), " is a negative case for ", ref$wh$id, ".")
      rv$memos[[1]]$wh_keys <- ref$wh$key
      rv$dirty <- TRUE
      return()
    }
    if (tp %in% c("mark_nc", "mark_nc_seg")) {
      if (tp == "mark_nc") {
        wh <- Find(function(w) identical(w$key %||% "", a$key %||% ""), rv$working_hypotheses)
        item <- a$item %||% ""
      } else {
        wh <- Find(function(w) identical(w$id %||% "", a$wh_id %||% ""), rv$working_hypotheses)
        seg <- Find(function(sg) identical(sg$id %||% "", a$seg_id %||% ""), rv$segs)
        item <- if (is.null(seg)) "" else seg$intv_id %||% ""
      }
      if (is.null(wh) || !item %in% names(rv$intv)) return()
      if (is.null(rv$negative_cases[[wh$key]][[item]])) {
        push_history()
        nc <- rv$negative_cases[[wh$key]] %||% list()
        nc[[item]] <- ""
        rv$negative_cases[[wh$key]] <- nc
        add_log(paste0(item, " marked as a negative case for ", wh$id, "."))
        rv$dirty <- TRUE
        push_state(session, rv, code_index())
      }
      memo_open_at("nc", paste0(wh$id, "|", item))
      return()
    }
    if (tp == "focus_nc") {
      ref <- nc_ref(a$key %||% "")
      if (is.null(ref)) return()
      memo_open_at("nc", a$key)
      return()
    }
    if (tp == "delete_wh_memo") {
      key <- a$key %||% ""
      sid <- sub("\\|.*$", "", key); wid <- sub("^[^|]*\\|", "", key)
      hit <- vapply(rv$wh_assignments, function(x) identical(x$seg_id %||% "", sid) && identical(x$wh_id %||% "", wid), logical(1))
      if (!nzchar(sid) || !any(hit)) return()
      push_history()
      old <- rv$wh_assignments[hit][[1]]
      rv$wh_assignments <- rv$wh_assignments[!hit]
      if (nzchar(trimws(old$memo %||% ""))) log_wh_memo(sid, wid, "", trimws(old$memo))
      log_wh_link(sid, wid, "", old$status %||% "supports")
      if (identical(rv$memo_focus$kind, "wh_memo") && identical(rv$memo_focus$key, key)) rv$memo_focus <- list(kind = "", key = "")
      rv$dirty <- TRUE
      push_state(session, rv, code_index())
      memo_bump()
      return()
    }
    if (tp == "delete_nc") {
      ref <- nc_ref(a$key %||% "")
      if (is.null(ref)) return()
      push_history()
      nc <- rv$negative_cases[[ref$wh$key]]
      nc[[ref$item]] <- NULL
      rv$negative_cases[[ref$wh$key]] <- if (length(nc)) nc else NULL
      add_log(paste0(ref$item, " unmarked as a negative case for ", ref$wh$id, "."))
      rv$dirty <- TRUE
      push_state(session, rv, code_index())
      memo_bump()
      return()
    }
    if (tp == "note_used") {
      key <- as.character(a$key %||% "")
      hit <- which(vapply(rv$ann, function(n) identical(as.character(n$id %||% ""), key), logical(1)))
      if (!length(hit)) return()
      used <- isTRUE(a$used)
      n <- rv$ann[[hit[1]]]
      if (identical(isTRUE(n$used), used)) return()
      push_history()
      rv$ann[[hit[1]]]$used <- used
      num <- note_numbers(Filter(function(x) identical(x$intv_id, n$intv_id), rv$ann))[[key]]
      add_log(paste0("Marked excerpt note n", num, " (", n$intv_id, ") as ", if (used) "addressed." else "not addressed."))
      rv$dirty <- TRUE
      return()
    }
    if (tp == "delete_note") {
      key <- a$key %||% ""
      pn <- rv$pending_note
      if (identical(key, "new") && !is.null(pn)) key <- pn$id
      if (!nzchar(key)) { rv$pending_note <- NULL; memo_bump(); return() }
      hit <- vapply(rv$ann, function(n) identical(n$id %||% "", key), logical(1))
      if (!any(hit)) return()
      push_history()
      rv$ann <- rv$ann[!hit]
      if (!is.null(pn) && identical(pn$id, key)) rv$pending_note <- NULL
      rv$dirty <- TRUE
      memo_bump()
      return()
    }
    if (tp == "focus_note") {
      key <- a$key %||% ""
      if (!key %in% vapply(rv$ann, function(n) n$id %||% "", "")) return()
      rv$memo_focus <- list(kind = "note", key = key)
      memo_bump()
      session$sendCustomMessage("memo_focus", list(kind = "note", key = key))
      return()
    }
    if (tp == "view") {
      if (isTRUE(a$value %in% names(MEMO_VIEWS))) { rv$memo_view <- a$value; memo_bump() }
      return()
    }
    if (tp == "show_empty") { rv$memo_show_empty <- isTRUE(a$value); memo_bump(); return() }
    if (tp == "edit") {
      memo_edit(a$kind %||% "", a$key %||% "", as.character(a$value %||% ""))
      if (isTRUE(a$redraw)) memo_bump()
      return()
    }
    i <- memo_pos(a$id)
    if (tp == "new") {
      memo_add(type = if (isTRUE(a$memo_type %in% MEMO_TYPES)) a$memo_type else MEMO_TYPES[1])
    } else if (tp == "add_seg") {
      sid <- a$seg_id %||% ""
      if (!sid %in% vapply(rv$segs, function(s) s$id %||% "", "")) return()
      if (is.na(i)) memo_add(sid) else {
        rv$memos[[i]]$seg_ids <- unique(c(rv$memos[[i]]$seg_ids, sid))
        memo_bump()
        session$sendCustomMessage("memo_focus", list(id = rv$memos[[i]]$id))
      }
    } else if (tp == "reorder") {
      ids <- unlist(a$ids)
      have <- vapply(rv$memos, function(m) m$id, "")
      if (!setequal(ids, have) || length(ids) != length(have)) return()
      rv$memos <- rv$memos[match(ids, have)]
    } else if (is.na(i)) {
      return()
    } else if (tp == "set") {
      field <- a$field %||% ""
      val <- as.character(a$value %||% "")
      if (!field %in% c("title", "text", "type") || (field == "type" && !val %in% MEMO_TYPES)) return()
      rv$memos[[i]][[field]] <- val
      if (field == "type") memo_bump()
    } else if (tp == "delete") {
      rv$memos <- rv$memos[-i]
      memo_bump()
    } else if (tp == "unlink_seg") {
      rv$memos[[i]]$seg_ids <- setdiff(rv$memos[[i]]$seg_ids, a$seg_id %||% "")
      memo_bump()
    } else if (tp == "unlink_code") {
      rv$memos[[i]]$codes <- setdiff(rv$memos[[i]]$codes, a$code %||% "")
      memo_bump()
    } else if (tp == "unlink_wh") {
      wh <- wh_by_id(a$wh_id %||% "")
      if (is.null(wh)) return()
      rv$memos[[i]]$wh_keys <- setdiff(rv$memos[[i]]$wh_keys, wh$key %||% "")
      memo_bump()
    } else if (tp == "links_open") {
      m <- rv$memos[[i]]
      rv$pending_memo <- m$id
      whs <- rv$working_hypotheses
      showModal(modalDialog(
        title = "Link this memo",
        div(class = "memo-link-form",
          selectizeInput("memo_link_codes", "Codes", choices = memo_link_choices(), selected = m$codes,
            multiple = TRUE, width = "100%", options = list(placeholder = "Choose codes", plugins = list("remove_button"),
              render = memo_link_render())),
          selectizeInput("memo_link_whs", "Working hypotheses",
            choices = setNames(vapply(whs, function(w) w$key %||% "", ""),
              vapply(whs, function(w) paste0(w$id, ": ", wh_full_text(w)), "")),
            selected = m$wh_keys, multiple = TRUE, width = "100%", options = list(placeholder = "Choose WHs", plugins = list("remove_button")))),
        footer = tagList(modalButton("Cancel"), actionButton("confirm_memo_links", "Save", class = "btn-primary")),
        easyClose = TRUE))
      return()
    } else return()
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_memo_links, {
    i <- memo_pos(rv$pending_memo)
    removeModal()
    if (is.na(i)) return()
    hidden <- grep("^ax:", rv$memos[[i]]$codes, value = TRUE)
    if (!identical(rv$coding_levels, 2L)) hidden <- character(0)
    rv$memos[[i]]$codes <- unique(c(as.character(input$memo_link_codes), hidden))
    rv$memos[[i]]$wh_keys <- as.character(input$memo_link_whs)
    memo_bump()
    rv$dirty <- TRUE
  }, ignoreInit = TRUE)
  observeEvent(input$tree_cards_req, {
    r <- input$tree_cards_req
    session$sendCustomMessage("tree_cards", list(nonce = r$nonce,
      html = as.character(tree_cards_ui(r$type %||% "ic", r$name %||% ""))))
  }, ignoreInit = TRUE)
  make_ic_node_row <- function(ic, ic_cnt) {
    ic_memo <- rv$ic[[ic]]$memo %||% ""
    ic_nd <- tags$span(class="tree-node ic-node", tabindex="0", role="button", `data-code-type`="ic", `data-code-name`=ic,
      code_chip_text(ic, ic_cnt, ic_memo, "ic"))
    div(class="tree-node-row", ic_nd)
  }
  make_ax_node_row <- function(an, ax_cnt) {
    ax_memo <- rv$ac[[an]]$memo %||% ""
    ax_nd <- tags$span(class="tree-node ax-node", tabindex="0", role="button", `data-code-type`="ax", `data-code-name`=an,
      code_chip_text(an, ax_cnt, ax_memo, "ax"))
    div(class="tree-node-row", `data-drag-target-ax`=an, ax_nd)
  }
  tree_toggle_btn <- function() tags$button(type="button", class="tree-toggle", title="Fold or unfold this code")
  tree_blocks <- function() {
    if (!length(rv$fc) && !length(rv$ac) && !length(rv$ic))
      return(p(em("No codes assigned yet.")))
    idx <- code_index()
    iid <- count_scope_iid()
    ord <- input$tree_order %||% "created"
    cnt <- function(type, nm) idx_code_count(idx, type, nm, iid)
    sorted <- function(nms, type) {
      nms <- as.character(nms)
      if (length(nms) < 2 || identical(ord, "created")) return(nms)
      if (identical(ord, "az")) return(nms[order(tolower(nms))])
      nms[order(-vapply(nms, function(n) cnt(type, n), 0L), seq_along(nms))]
    }
    ic_li <- function(ic, from) tags$li(draggable="true", `data-drag-type`="ic", `data-drag-name`=ic, `data-drag-from`=from,
      make_ic_node_row(ic, cnt("ic", ic)))
    ax_li <- function(an, from) {
      if (two_level())
        return(tags$li(draggable="true", `data-drag-type`="ax", `data-drag-name`=an, `data-drag-from`=from,
          make_ic_node_row(an, cnt("ic", an))))
      ic_lis <- lapply(sorted(rv$ac[[an]]$initials, "ic"), ic_li, from = an)
      tags$li(draggable="true", `data-drag-type`="ax", `data-drag-name`=an, `data-drag-from`=from,
        make_ax_node_row(an, cnt("ax", an)),
        if (length(ic_lis)) tags$ul(class="tree-ul", ic_lis) else NULL)
    }
    unplaced_block <- function(key, label, lis) div(class="tree-block tree-unassigned", `data-tree-key`=key,
      p(tree_toggle_btn(), tags$em(label), style="font-size:12px;color:#6b6b6b;margin:0 0 4px;"),
      tags$ul(class="tree-ul", lis))
    blocks <- list()

    un_ic <- sorted(Filter(function(nm) !ic_placed(nm), names(rv$ic)), "ic")
    if (length(un_ic))
      blocks[[length(blocks)+1]] <- unplaced_block("unassigned-ic",
        paste0(Lv("ic"), " codes not yet assigned to ", if (two_level()) paste0("a ", lv("fc"), " code:") else "an axial code:"),
        lapply(un_ic, function(nm) if (two_level()) ax_li(nm, "") else ic_li(nm, "")))

    unfc_ax <- sorted(setdiff(names(rv$ac), unique(unlist(lapply(rv$fc, `[[`, "axials")))), "ax")
    if (length(unfc_ax) && !two_level())
      blocks[[length(blocks)+1]] <- unplaced_block("unassigned-ax", "Axial codes not yet assigned to a selective code:",
        lapply(unfc_ax, ax_li, from = ""))

    fns <- sorted(names(rv$fc), "fc")
    filled <- vapply(fns, function(f) length(rv$fc[[f]]$axials) > 0, TRUE)
    for (fn in c(fns[!filled], fns[filled])) {
      fc_memo <- rv$fc[[fn]]$memo %||% ""
      fc_nd  <- tags$span(class="tree-node fc-node", tabindex="0", role="button", `data-code-type`="fc", `data-code-name`=fn,
        code_chip_text(fn, cnt("fc", fn), fc_memo, "fc"))
      fc_row <- div(class="tree-node-row", `data-drag-target-fc`=fn,
        tree_toggle_btn(),
        fc_nd
      )
      header <- tags$p(style="margin:0 0 6px;font-weight:bold;", fc_row)
      ax_lis <- lapply(sorted(rv$fc[[fn]]$axials, if (two_level()) "ic" else "ax"), ax_li, from = fn)
      blocks[[length(blocks)+1]] <- div(class="tree-block", `data-tree-key`=paste0("fc:", fn),
        header,
        if (length(ax_lis)) tags$ul(class="tree-ul", ax_lis)
        else p(em(if (two_level()) paste0("No ", lv("ic"), " codes assigned yet.") else "No axial codes assigned yet."),
               style="font-size:12px;color:#6b6b6b;margin-left:22px;"))
    }

    if (!length(blocks)) p(em("No codes assigned yet.")) else tagList(blocks)
  }
  output$tree_side_ui <- renderUI(tree_blocks())

  cb_scope <- reactive(make_scope(input$codebook_scope %||% ""))
  cb_df <- reactive({
    sc <- cb_scope()
    cds <- scope_codes(sc)
    if (!length(cds$segs)) return(data.frame())
    facs <- facs_r()
    intv_all <- rv$intv
    rows <- bind_rows(lapply(cds$segs, function(seg) {
      ic <- seg$initial_code
      ax <- Find(function(n) ic %in% cds$ac[[n]]$initials, names(cds$ac)) %||% ""
      fc <- if (nchar(ax)) Find(function(n) ax %in% cds$fc[[n]]$axials, names(cds$fc)) %||% "" else ""
      assigns <- scope_seg_assigns(sc, seg$id)
      if (!length(assigns)) assigns <- list(list(wh_id="", status="", memo=""))
      bind_rows(lapply(assigns, function(a) {
        wh <- wh_by_id(a$wh_id %||% "")
        data.frame(data=seg$intv_id, focused_code=fc, axial_code=ax, initial_code=ic,
          text_snippet=seg_coded_text(seg, intv_all),
          working_hypothesis_id=a$wh_id %||% "",
          wh_disp=scope_id(sc, a$wh_id %||% ""),
          working_hypothesis_text=wh_full_text(wh),
          evidence_status=a$status %||% "",
          evidence_memo=a$memo %||% "",
          seg_id=seg$id,
          stringsAsFactors=FALSE)
      }))
    }))
    fc_order <- facs[nchar(facs) > 0]
    rows$fc_rank <- match(rows$focused_code, fc_order)
    rows$fc_rank[is.na(rows$fc_rank)] <- 999L
    wh_order <- vapply(rv$working_hypotheses %||% list(), function(x) x$id %||% "", character(1))
    rows$wh_rank <- match(rows$working_hypothesis_id, wh_order)
    rows$wh_rank[is.na(rows$wh_rank)] <- 999L
    rows$status_rank <- match(rows$evidence_status, c(names(WH_STATUS_LETTERS), ""))
    rows$status_rank[is.na(rows$status_rank)] <- 999L
    ord <- if (identical(input$code_tbl_sort %||% "code", "wh")) {
      order(rows$wh_rank, rows$status_rank, rows$focused_code, rows$axial_code,
        rows$initial_code, rows$data)
    } else {
      order(rows$fc_rank, rows$axial_code, rows$initial_code)
    }
    rows[ord,
         c("data","focused_code","axial_code","initial_code","text_snippet",
           "working_hypothesis_id","wh_disp","working_hypothesis_text","evidence_status","evidence_memo","seg_id")]
  })
  codebook_code_rows <- function(cds, sc, detail_cols) {
    fac_nms <- trimws(head(rv$fac_names, rv$n_fac))
    fac_nms <- fac_nms[nchar(fac_nms) > 0]
    fc_ordered <- c(fac_nms[fac_nms %in% names(cds$fc)], setdiff(names(cds$fc), fac_nms))
    build_code_rows(cds, rv$intv, fc_ordered, detail_cols, function(id) scope_seg_assigns(sc, id))
  }
  build_code_rows <- function(cds, intv, fc_ordered, detail_cols, assigns_for) {
    rows <- list()
    for (fn in fc_ordered) {
      fc_memo <- trimws(cds$fc[[fn]]$memo %||% "")
      for (an in (cds$fc[[fn]]$axials %||% character(0))) {
        ac_memo <- trimws(cds$ac[[an]]$memo %||% "")
        for (ic in (cds$ac[[an]]$initials %||% character(0))) {
          code <- list(fc=fn, fc_memo=fc_memo, ac=an, ac_memo=ac_memo,
                       ic=ic, ic_memo=trimws(cds$ic[[ic]]$memo %||% ""))
          excerpts <- if (detail_cols) Filter(function(s) s$initial_code == ic, cds$segs)
          if (!length(excerpts)) {
            rows[[length(rows)+1]] <- c(code, list(seg="", src=""))
            next
          }
          for (seg in excerpts) {
            rows[[length(rows)+1]] <- c(code, list(
              seg=seg_coded_text(seg, intv), seg_id=seg$id, src=seg$intv_id %||% "",
              wh_assigns=assigns_for(seg$id)))
          }
        }
      }
    }
    rows
  }
  code_row_spans <- function(rows) {
    n <- length(rows)
    spans <- function(field, parent = FALSE) {
      values <- vapply(rows, `[[`, "", field)
      starts <- which(parent | c(TRUE, values[-1L] != values[-n]))
      result <- integer(n)
      result[starts] <- diff(c(starts, n + 1L))
      result
    }
    fc <- spans("fc")
    ac <- spans("ac", fc > 0L)
    list(fc=fc, ac=ac, ic=spans("ic", ac > 0L))
  }
  output$code_tbl <- renderUI({
    sc <- cb_scope()
    cds <- scope_codes(sc)
    fc_all   <- cds$fc; ac_all <- cds$ac; ic_all <- cds$ic; segs_all <- cds$segs
    show_memo      <- isTRUE(input$show_memos_cb)
    show_segments  <- isTRUE(input$show_segments_cb)
    show_wh        <- isTRUE(input$show_wh_cb)
    show_wh_memo   <- isTRUE(input$show_wh_memos_cb)
    show_data      <- isTRUE(input$show_data_cb)
    show_freq      <- isTRUE(input$show_code_freq_cb)
    two            <- two_level()

    mk_code_cell <- function(name, memo, type) {
      if (!nchar(name %||% "")) return(NULL)
      cnt <- if (show_freq) code_seg_count(type, name, segs_all, ac_all, fc_all) else 0L
      name_el <- tags$span(class="tbl-code", `data-code`=paste0(type, ":", name), tabindex="0", role="button",
        title="Show this code's excerpts", if (identical(type, "fc")) tags$strong(name) else name)
      parts <- list(name_el)
      if (show_freq && cnt > 0)
        parts[[length(parts)+1]] <- tags$span(class="code-freq", paste0(" (", cnt, ")"))
      if (show_memo && nchar(trimws(memo %||% "")))
        parts[[length(parts)+1]] <- tagList(tags$br(), tags$br(),
          tags$span(class="cell-memo", paste0("(", trimws(memo), ")")))
      do.call(tagList, parts)
    }

    link_cls <- function(x) if (nchar(x %||% "")) "tbl-link-cell"
    seg_link <- function(txt, seg_id, item) tags$span(class="tbl-seg", `data-seg-id`=seg_id, `data-intv-id`=item,
      tabindex="0", role="button", title="Show this excerpt in the data", paste0("\u201C", txt, "\u201D"))
    data_cell <- function(item) {
      if (!nchar(item %||% "")) return(tags$td())
      tags$td(class="tbl-link-cell", tags$span(class="tbl-data", `data-intv-id`=item, tabindex="0", role="button",
        title="Show this data item from the beginning", item))
    }
    wh_link <- function(seg_id, wh_id, ...) tags$span(class="tbl-wh", `data-seg-id`=seg_id, `data-wh-id`=wh_id,
      tabindex="0", role="button", title="Show this WH memo in the Memobook", ...)

    if (identical(input$code_tbl_sort %||% "code", "wh")) {
      df <- cb_df()
      if (!nrow(df))
        return(p(em("No coded excerpts yet."), style="color:#6b6b6b;padding:14px;"))
      tr_list <- lapply(seq_len(nrow(df)), function(i) {
        r <- df[i, , drop=FALSE]
        has_wh <- nchar(r$working_hypothesis_id) > 0
        wh <- if (has_wh)
          wh_link(r$seg_id, r$working_hypothesis_id,
            tags$b(paste0(r$wh_disp, ":")), paste0(" ", r$working_hypothesis_text))
        else
          "(No WH)"
        fc_nm <- r$focused_code %||% ""
        ac_nm <- r$axial_code %||% ""
        ic_nm <- r$initial_code %||% ""
        nc <- if (has_wh) nc_keys_for(r$data, r$working_hypothesis_id) else character(0)
        cells <- list(
          tags$td(class=if (has_wh) "tbl-link-cell", wh),
          tags$td(class=if (has_wh && !length(nc)) "tbl-link-cell",
            if (has_wh) tagList(wh_link(r$seg_id, r$working_hypothesis_id,
              tags$span(class=paste0("wh-count-", r$evidence_status), wh_status_label(r$evidence_status)),
              if (show_wh_memo && nchar(trimws(r$evidence_memo)))
                tagList(tags$br(), tags$span(class="cell-memo", paste0("(", trimws(r$evidence_memo), ")")))),
              if (length(nc)) tagList(tags$br(), HTML(tbl_nc_html(nc[[1]]))))),
          tags$td(class=link_cls(fc_nm), mk_code_cell(fc_nm, fc_all[[fc_nm]]$memo %||% "", "fc")),
          if (!two) tags$td(class=link_cls(ac_nm), mk_code_cell(ac_nm, ac_all[[ac_nm]]$memo %||% "", "ax")),
          tags$td(class=link_cls(ic_nm), mk_code_cell(ic_nm, ic_all[[ic_nm]]$memo %||% "", "ic"))
        )
        if (show_segments) {
          seg_parts <- list()
          if (nchar(r$text_snippet)) seg_parts[[1]] <- seg_link(r$text_snippet, r$seg_id, r$data)
          cells[[length(cells)+1]] <- do.call(tags$td, c(list(class=link_cls(r$text_snippet)), seg_parts))
        }
        if (show_data)
          cells[[length(cells)+1]] <- data_cell(r$data)
        do.call(tags$tr, cells)
      })
      ths <- list(
        tags$th("Working hypothesis"), tags$th("Status"),
        tags$th(paste(Lv("fc"), "code")), if (!two) tags$th("Axial code"), tags$th(paste(Lv("ic"), "code"))
      )
      if (show_segments) ths[[length(ths)+1]] <- tags$th("Coded excerpts")
      if (show_data) ths[[length(ths)+1]] <- tags$th("Data")
      return(div(class="code-tbl-wrap",
        tags$table(class="code-tbl",
          tags$thead(tags$tr(ths)),
          tags$tbody(do.call(tagList, tr_list))),
        p(class="wh-legend", WH_LEGEND_TEXT)))
    }

    if (!length(fc_all))
      return(p(em("No codes assigned yet."), style="color:#6b6b6b;padding:14px;"))

    rows <- codebook_code_rows(cds, sc, show_segments || show_wh || show_data)
    if (!length(rows))
      return(p(em("No coded excerpts yet."), style="color:#6b6b6b;padding:14px;"))

    spans <- code_row_spans(rows)
    tr_list <- lapply(seq_along(rows), function(i) {
      r <- rows[[i]]
      cells <- list()
      if (spans$fc[i] > 0)
        cells[[length(cells)+1]] <- tags$td(
          class=paste("fc-cell", link_cls(r$fc)), rowspan=as.character(spans$fc[i]),
          mk_code_cell(r$fc, r$fc_memo, "fc"))
      if (spans$ac[i] > 0 && !two)
        cells[[length(cells)+1]] <- tags$td(
          class=paste("ac-cell", link_cls(r$ac)), rowspan=as.character(spans$ac[i]),
          mk_code_cell(r$ac, r$ac_memo, "ax"))
      if (spans$ic[i] > 0)
        cells[[length(cells)+1]] <- tags$td(
          class=paste("ic-cell", link_cls(r$ic)), rowspan=as.character(spans$ic[i]),
          mk_code_cell(r$ic, r$ic_memo, "ic"))
      if (show_segments) {
        seg_parts <- list()
        if (nchar(r$seg)) seg_parts[[1]] <- seg_link(r$seg, r$seg_id, r$src)
        cells[[length(cells)+1]] <- do.call(tags$td, c(list(class=link_cls(r$seg)), seg_parts))
      }
      if (show_wh) {
        nc <- nc_keys_for(r$src, vapply(r$wh_assigns, function(a) a$wh_id %||% "", ""))
        cells[[length(cells)+1]] <- tags$td(class=if (length(r$wh_assigns) == 1L && !length(nc)) "tbl-link-cell",
          wh_status_cell(r$wh_assigns, link = TRUE, memos = show_wh_memo, nc = nc, ids = sc$ids))
      }
      if (show_data)
        cells[[length(cells)+1]] <- data_cell(r$src)
      do.call(tags$tr, cells)
    })

    ths <- list(
      tags$th(paste(Lv("fc"), "code")), if (!two) tags$th("Axial code"), tags$th(paste(Lv("ic"), "code"))
    )
    if (show_segments) ths[[length(ths)+1]] <- tags$th("Coded excerpts")
    if (show_wh) ths[[length(ths)+1]] <- tags$th("Working hypotheses")
    if (show_data) ths[[length(ths)+1]] <- tags$th("Data")

    div(class="code-tbl-wrap",
      tags$table(class="code-tbl",
        tags$thead(tags$tr(ths)),
        tags$tbody(do.call(tagList, tr_list))
      )
    )
  })
  output$dl <- downloadHandler(
    filename = function() paste0("qualia_codebook_",Sys.Date(),".csv"),
    content  = function(f) {
      isolate({
        show_memo <- isTRUE(input$show_memos_cb)
        show_segments <- isTRUE(input$show_segments_cb)
        show_wh <- isTRUE(input$show_wh_cb)
        show_wh_memo <- isTRUE(input$show_wh_memos_cb)
        show_data <- isTRUE(input$show_data_cb)
        show_freq <- isTRUE(input$show_code_freq_cb)
        two <- two_level()
        roles <- if (two) c(fc = "selective_code", ic = "open_code") else c(fc = "selective_code", ax = "axial_code", ic = "open_code")
        sc <- cb_scope()
        cds <- scope_codes(sc)
        store <- list(fc = cds$fc, ax = cds$ac, ic = cds$ic)
        code_cols <- function(names_by_role) {
          out <- list()
          for (r in names(roles)) {
            nm <- names_by_role[[r]]
            out[[roles[[r]]]] <- nm
            if (show_freq) out[[paste0(roles[[r]], "_excerpts")]] <- vapply(nm, function(x)
              if (nchar(x)) as.character(code_seg_count(r, x, cds$segs, cds$ac, cds$fc)) else "", "", USE.NAMES = FALSE)
            if (show_memo) out[[paste0(roles[[r]], "_memo")]] <- vapply(nm, function(x)
              trimws(store[[r]][[x]]$memo %||% ""), "", USE.NAMES = FALSE)
          }
          out
        }
        if (identical(input$code_tbl_sort %||% "code", "wh")) {
          df <- cb_df()
          has_wh <- nchar(df$working_hypothesis_id) > 0
          out <- list(working_hypothesis_id = df$wh_disp,
            working_hypothesis_text = df$working_hypothesis_text,
            evidence_status = wh_status_label(df$evidence_status))
          if (show_wh_memo) out$wh_memo <- trimws(df$evidence_memo)
          out$negative_case <- vapply(seq_len(nrow(df)), function(i) if (has_wh[i] &&
            length(nc_keys_for(df$data[i], df$working_hypothesis_id[i]))) "Negative case" else "", "")
          out <- c(out, code_cols(list(fc = df$focused_code, ax = df$axial_code, ic = df$initial_code)))
          if (show_segments) out$text_snippet <- df$text_snippet
          if (show_data) out$data <- df$data
        } else {
          rows <- codebook_code_rows(cds, sc, show_segments || show_wh || show_data)
          col <- function(k) vapply(rows, function(r) r[[k]] %||% "", "", USE.NAMES = FALSE)
          out <- code_cols(list(fc = col("fc"), ax = col("ac"), ic = col("ic")))
          if (show_segments) out$text_snippet <- col("seg")
          if (show_wh) out$working_hypotheses <- vapply(rows, function(r) {
            nc <- names(nc_keys_for(r$src %||% "", vapply(r$wh_assigns %||% list(), function(a) a$wh_id %||% "", "")))
            paste(vapply(r$wh_assigns %||% list(), function(a) {
              st <- a$status %||% ""
              memo <- trimws(a$memo %||% "")
              paste0(scope_id(sc, a$wh_id %||% ""), if (st %in% names(WH_STATUS_WORDS)) paste0(": ", WH_STATUS_WORDS[[st]]) else "",
                if (show_wh_memo && nchar(memo)) paste0(" (", memo, ")") else "",
                if ((a$wh_id %||% "") %in% nc) " Negative case" else "")
            }, ""), collapse = "; ")
          }, "", USE.NAMES = FALSE)
          if (show_data) out$data <- col("src")
        }
        write_csv(as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE), f, na = "")
      })
    })

  docx_progress <- NULL
  docx_ready <- NULL
  docx_step <- function(v, detail) if (is.function(docx_progress)) docx_progress(v, detail)
  docx_filename <- function() {
      pn      <- isolate(rv$project_name) %||% ""
      pn_safe <- gsub("[^A-Za-z0-9_-]", "_", trimws(pn))
      if (!nchar(pn_safe)) pn_safe <- "project"
      sc <- isolate(input$codebook_scope %||% "")
      sc_safe <- if (!is.null(make_word_scope(sc))) paste0("_", gsub("_+", "_", gsub("[^A-Za-z0-9_-]", "_", trimws(sc)))) else ""
      paste0("qualia_report_", pn_safe, sc_safe, "_", Sys.Date(), ".docx")
  }
  docx_build <- function(f) {
      word_scope <<- make_word_scope(isolate(input$codebook_scope %||% ""))
      on.exit(word_scope <<- NULL, add = TRUE)
      tryCatch({

      pn       <- isolate(rv$project_name) %||% ""
      cds         <- isolate(ws_codes())
      ic_all      <- cds$ic; ac_all <- cds$ac
      fc_all      <- cds$fc; segs_all <- cds$segs
      intv_all    <- isolate(rv$intv)
      wh_assigns  <- isolate(ws_assigns())
      show_memos  <- isTRUE(isolate(input$show_memos_cb))
      show_segments <- isTRUE(isolate(input$show_segments_cb))
      show_wh     <- isTRUE(isolate(input$show_wh_cb))
      show_wh_memo <- isTRUE(isolate(input$show_wh_memos_cb))
      show_data   <- isTRUE(isolate(input$show_data_cb))
      show_freq   <- isTRUE(isolate(input$show_code_freq_cb))
      sort_mode   <- isolate(input$code_tbl_sort %||% "code")

      add <- function(doc, txt, style="Normal") {
        if (!identical(style, "Normal")) return(officer::body_add_par(doc, txt, style=style))
        if (!nchar(trimws(txt))) return(doc)
        word_par(doc, officer::ftext(txt))
      }

      doc <- officer::read_docx()

      title_txt <- if (nchar(trimws(pn))) trimws(pn) else "Qualia report"
      doc <- officer::body_add_fpar(doc,
        officer::fpar(officer::ftext(title_txt,
          officer::fp_text(bold=TRUE, font.size=20, font.family=WORD_FONT)), fp_p = officer::fp_par(padding.top = 18)))
      doc <- word_par(doc, officer::ftext(paste0("Exported: ", format(Sys.Date(), "%B %d, %Y"))), bottom = 18)
      doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext("Table of contents",
        officer::fp_text(bold=TRUE, font.size=14, font.family=WORD_FONT)), fp_p = officer::fp_par(padding.bottom = 8)))
      doc <- officer::body_add_toc(doc, level = 3)
      doc <- officer::body_end_block_section(doc, officer::block_section(officer::prop_section(
        page_size = officer::page_size(orient = "portrait"), type = "nextPage", footer_default = docx_page_footer(),
        page_margins = officer::page_mar(top = 0.5, bottom = 0.5, left = 0.75, right = 0.75, header = 0.3, footer = 0.3, gutter = 0))))

      doc <- add(doc, "Project summary", "heading 1")
      doc <- isolate(add_word_overview(doc))

      docx_step(0.1, "Model")
      doc <- add(doc, "Model", "heading 1")
      doc <- add(doc, "Variables", "heading 2")
      doc <- isolate(add_word_variables(doc, add))
      doc <- isolate(provisional_word_section(doc, add))
      doc <- isolate(add_word_revised_model(doc, add))

      docx_step(0.3, "Working hypotheses")
      doc <- add(doc, "Working hypotheses", "heading 1")
      doc <- isolate(add_word_whs(doc, add))

      docx_step(0.4, "Codes")
      doc <- add(doc, "Codes", "heading 1")
      doc <- add(doc, "Codes summary", "heading 2")
      doc <- isolate(add_word_codes_outline(doc, add))
      doc <- isolate(add_word_examples(doc, add))
      docx_step(0.5, "Codebook")

      doc <- officer::body_end_block_section(doc,
        officer::block_section(
          officer::prop_section(
            page_size = officer::page_size(orient = "portrait"),
            type      = "nextPage",
            footer_default = docx_page_footer()
          )
        )
      )

      doc <- add(doc, "Codebook", "heading 2")
      two <- isolate(two_level())
      code_cols <- if (two) c("FC", "IC") else c("FC", "AC", "IC")

      TF  <- 9
      TFN <- WORD_FONT
      fp_norm  <- officer::fp_text(font.size=TF, font.family=TFN)
      fp_bold  <- officer::fp_text(font.size=TF, font.family=TFN, bold=TRUE)
      fp_ital  <- officer::fp_text(font.size=TF, font.family=TFN, italic=TRUE)
      compose_code_cell <- function(ft, i, j, name, memo, type) {
        if (!nchar(name %||% "")) return(ft)
        cnt <- if (show_freq) code_seg_count(type, name, segs_all, ac_all, fc_all) else 0L
        np_name <- if (identical(j, "FC")) fp_bold else fp_norm
        chunks <- list(flextable::as_chunk(name, props=np_name))
        if (show_freq && cnt > 0)
          chunks[[length(chunks)+1]] <- flextable::as_chunk(paste0(" (", cnt, ")"), props=fp_bold)
        if (show_memos && nchar(trimws(memo %||% ""))) {
          chunks[[length(chunks)+1]] <- flextable::as_chunk("\n\n", props=fp_norm)
          chunks[[length(chunks)+1]] <- flextable::as_chunk(
            paste0("(", trimws(memo), ")"), props=fp_ital)
        }
        flextable::compose(ft, i=i, j=j, value=do.call(flextable::as_paragraph, chunks))
      }

      style_code_table <- function(ft) {
        ft <- flextable::fontsize(ft, size=TF, part="all")
        ft <- flextable::font(ft, fontname=TFN, part="all")
        ft <- flextable::bold(ft, part="header")
        bdr <- officer::fp_border(color="black", width=0.5)
        ft <- flextable::border_outer(ft,   border=bdr, part="all")
        ft <- flextable::border_inner_h(ft, border=bdr, part="all")
        ft <- flextable::border_inner_v(ft, border=bdr, part="all")
        ft
      }
      ft <- NULL
      if (identical(sort_mode, "wh")) {
        wh_df <- cb_df()
        if (!is.null(word_scope)) wh_df <- wh_df[wh_df$working_hypothesis_id %in% names(word_scope$ids), , drop = FALSE]
        wh_df$disp_id <- vapply(wh_df$working_hypothesis_id, ws_id, "", USE.NAMES = FALSE)
        if (nrow(wh_df)) {
          seg_txt <- if (show_segments) paste0("\u201C", wh_df$text_snippet, "\u201D") else character(nrow(wh_df))
          tbl_cols <- list(
            WH = ifelse(nchar(wh_df$working_hypothesis_id),
              paste0(wh_df$disp_id, ": ", wh_df$working_hypothesis_text),
              "(No WH)"),
            Status = wh_status_label(wh_df$evidence_status),
            FC = wh_df$focused_code,
            AC = wh_df$axial_code,
            IC = wh_df$initial_code
          )
          if (two) tbl_cols$AC <- NULL
          if (show_segments) tbl_cols$SEG <- seg_txt
          if (show_data) tbl_cols$DATA <- wh_df$data
          tbl_df <- as.data.frame(tbl_cols, stringsAsFactors = FALSE)
          ft <- flextable::flextable(tbl_df)
          hdr <- list(WH="Working hypothesis", Status="Status",
                      FC=paste(Lv("fc"), "code"), AC="Axial code", IC=paste(Lv("ic"), "code"))
          if (two) hdr$AC <- NULL
          if (show_segments) hdr$SEG <- "Coded excerpts"
          if (show_data) hdr$DATA <- "Data"
          ft <- do.call(flextable::set_header_labels, c(list(ft), hdr))
          ft <- style_code_table(ft)
          ft <- flextable::align(ft, align="left", part="all")
          ft <- flextable::valign(ft, valign="top", part="body")
          ft <- flextable::set_table_properties(ft, layout="autofit", width=1)
          if (show_freq || show_memos) {
            for (i in seq_len(nrow(tbl_df))) {
              r <- wh_df[i, , drop=FALSE]
              ft <- compose_code_cell(ft, i, "FC", r$focused_code,
                fc_all[[r$focused_code]]$memo %||% "", "fc")
              if (!two) ft <- compose_code_cell(ft, i, "AC", r$axial_code,
                ac_all[[r$axial_code]]$memo %||% "", "ax")
              ft <- compose_code_cell(ft, i, "IC", r$initial_code,
                ic_all[[r$initial_code]]$memo %||% "", "ic")
            }
          }
          wh_rows <- which(nchar(wh_df$working_hypothesis_id) > 0)
          if (length(wh_rows))
            ft <- flextable::compose(ft, i = wh_rows, j = "WH", value = flextable::as_paragraph(
              flextable::as_chunk(paste0(wh_df$disp_id[wh_rows], ":"),
                props = officer::fp_text(font.size = 9, font.family = WORD_FONT, bold = TRUE)),
              flextable::as_chunk(paste0(" ", wh_df$working_hypothesis_text[wh_rows]),
                props = officer::fp_text(font.size = 9, font.family = WORD_FONT))))
          for (st in names(WH_STATUS_COLORS)) {
            rows_st <- which(wh_df$evidence_status == st)
            if (length(rows_st))
              ft <- flextable::color(ft, i=rows_st, j="Status", color=WH_STATUS_COLORS[[st]])
          }
          has_wh_row <- nchar(wh_df$working_hypothesis_id) > 0
          memo_row <- show_wh_memo & nchar(trimws(wh_df$evidence_memo)) > 0
          nc_row <- vapply(seq_len(nrow(wh_df)), function(i) has_wh_row[i] &&
            length(nc_keys_for(wh_df$data[i], wh_df$working_hypothesis_id[i])) > 0, TRUE)
          for (i in which(has_wh_row & (memo_row | nc_row))) {
            st <- wh_df$evidence_status[i]
            chunks <- list(flextable::as_chunk(wh_status_label(st), props = officer::fp_text(font.size = 9, font.family = WORD_FONT,
              color = WH_STATUS_COLORS[[st]] %||% "black")))
            if (memo_row[i]) chunks <- c(chunks, list(flextable::as_chunk(paste0("\n(", trimws(wh_df$evidence_memo[i]), ")"),
              props = officer::fp_text(font.size = 9, font.family = WORD_FONT, italic = TRUE))))
            if (nc_row[i]) chunks <- c(chunks, list(flextable::as_chunk("\nNegative case",
              props = officer::fp_text(font.size = 9, font.family = WORD_FONT, italic = TRUE, color = "#c8324b"))))
            ft <- flextable::compose(ft, i = i, j = "Status", value = do.call(flextable::as_paragraph, chunks))
          }
        }
      } else {
        detail_cols <- show_segments || show_wh || show_data
        rows <- build_code_rows(cds, intv_all, names(fc_all), detail_cols, function(id)
          Filter(function(x) identical(x$seg_id %||% "", id), wh_assigns))
        if (length(rows)) {
          tbl_cols <- list(
            FC  = sapply(rows, `[[`, "fc"),
            AC  = sapply(rows, `[[`, "ac"),
            IC  = sapply(rows, `[[`, "ic")
          )
          if (two) tbl_cols$AC <- NULL
          if (show_segments) tbl_cols$SEG <- vapply(rows, function(r)
            if (nchar(r$seg)) paste0("\u201C", r$seg, "\u201D") else "", "")
          if (show_wh) tbl_cols$WH <- character(length(rows))
          if (show_data) tbl_cols$DATA <- sapply(rows, `[[`, "src")
          tbl_df <- as.data.frame(tbl_cols, stringsAsFactors = FALSE)

          ft <- flextable::flextable(tbl_df)
          hdr <- list(FC=paste(Lv("fc"), "code"), AC="Axial code", IC=paste(Lv("ic"), "code"))
          if (two) hdr$AC <- NULL
          if (show_segments) hdr$SEG <- "Coded excerpts"
          if (show_wh) hdr$WH <- "Working hypotheses"
          if (show_data) hdr$DATA <- "Data"
          ft <- do.call(flextable::set_header_labels, c(list(ft), hdr))
          ft <- flextable::merge_v(ft, j=code_cols)

          ft <- style_code_table(ft)
          ft <- flextable::align(ft,  j=code_cols, align="left",   part="body")
          ft <- flextable::valign(ft, j=code_cols,
            valign=if (detail_cols) "center" else "top", part="body")
          ft <- flextable::align(ft,  j=code_cols, align="left",   part="header")
          ft <- flextable::bold(ft, j="FC", part="body")
          for (col in setdiff(names(tbl_df), code_cols)) {
            ft <- flextable::align(ft, j=col, align="left", part="body")
            ft <- flextable::valign(ft, j=col, valign="top", part="body")
          }
          ft <- flextable::set_table_properties(ft, layout="autofit", width=1)

          spans <- code_row_spans(rows)
          for (i in seq_along(rows)) {
            r <- rows[[i]]
            if (spans$fc[i] > 0L)
              ft <- compose_code_cell(ft, i, "FC", r$fc, r$fc_memo, "fc")
            if (!two && spans$ac[i] > 0L)
              ft <- compose_code_cell(ft, i, "AC", r$ac, r$ac_memo, "ax")
            if (spans$ic[i] > 0L)
              ft <- compose_code_cell(ft, i, "IC", r$ic, r$ic_memo, "ic")
            if (show_segments)
              ft <- flextable::compose(ft, i=i, j="SEG",
                value=flextable::as_paragraph(flextable::as_chunk(tbl_df$SEG[i], props=fp_norm)))
            if (show_wh && length(r$wh_assigns)) {
              chunks <- list()
              nc_ids <- names(nc_keys_for(r$src, vapply(r$wh_assigns, function(a) a$wh_id %||% "", "")))
              any_memo <- length(nc_ids) > 0 || show_wh_memo && any(vapply(r$wh_assigns, function(a) nchar(trimws(a$memo %||% "")) > 0, TRUE))
              for (k in seq_along(r$wh_assigns)) {
                a <- r$wh_assigns[[k]]
                st <- a$status %||% ""
                if (k > 1) chunks[[length(chunks)+1]] <- flextable::as_chunk(if (any_memo) "\n" else ", ", props=fp_norm)
                chunks[[length(chunks)+1]] <- flextable::as_chunk(paste0(ws_id(a$wh_id %||% ""),
                  if (st %in% names(WH_STATUS_WORDS)) ": " else ""), props=fp_norm)
                if (st %in% names(WH_STATUS_WORDS))
                  chunks[[length(chunks)+1]] <- flextable::as_chunk(
                    WH_STATUS_WORDS[[st]],
                    props=officer::fp_text(font.size=TF, font.family=TFN, color=WH_STATUS_COLORS[[st]]))
                if (show_wh_memo && nchar(trimws(a$memo %||% "")))
                  chunks[[length(chunks)+1]] <- flextable::as_chunk(paste0("\n(", trimws(a$memo), ")"), props=fp_ital)
                if ((a$wh_id %||% "") %in% nc_ids)
                  chunks[[length(chunks)+1]] <- flextable::as_chunk("\nNegative case",
                    props=officer::fp_text(font.size=TF, font.family=TFN, italic=TRUE, color="#c8324b"))
              }
              ft <- flextable::compose(ft, i=i, j="WH", value=do.call(flextable::as_paragraph, chunks))
            }
          }
        }
      }
      if (is.null(ft)) doc <- add(doc, "(No coded excerpts yet.)")
      else doc <- flextable::body_add_flextable(doc, ft)

      docx_step(0.6, "Attributes, Memobook and audit trail")
      doc <- docx_after_codebook(doc, add)

      docx_step(0.85, "Contents")
      docx_number_headings(doc)
      docx_fill_toc(doc)
      docx_step(0.9, "Writing the file")
      print(doc, target=f)
      docx_finish(f)

      }, error = function(e) {
        err_doc <- officer::read_docx()
        err_doc <- officer::body_add_par(err_doc, "Export failed — R error:", style="heading 1")
        err_doc <- officer::body_add_par(err_doc, conditionMessage(e))
        print(err_doc, target=f)
      })
  }
  docx_drop <- function() {
    if (!is.null(docx_ready)) unlink(docx_ready$path)
    docx_ready <<- NULL
    shinyjs::hide("dl_docx")
  }
  docx_download <- downloadHandler(
    filename = function() if (!is.null(docx_ready)) docx_ready$name else docx_filename(),
    content  = function(f) {
      r <- docx_ready
      if (!is.null(r) && file.exists(r$path)) file.copy(r$path, f, overwrite = TRUE) else docx_build(f)
    }
  )
  output$dl_docx <- docx_download
  outputOptions(output, "dl_docx", suspendWhenHidden = FALSE)
  observeEvent(input$prep_docx, {
    f <- tempfile("qualia-report-", fileext = ".docx")
    nm <- docx_filename()
    withProgress(message = "Preparing the Word report", value = 0, {
      docx_progress <<- function(v, detail) setProgress(value = v, detail = detail)
      tryCatch(docx_build(f), finally = docx_progress <<- NULL)
      setProgress(1, detail = "Done")
    })
    docx_drop()
    if (!file.exists(f)) {
      showNotification("The Word report could not be written.", type = "error")
      return()
    }
    docx_ready <<- list(path = f, name = nm)
    shinyjs::show("dl_docx")
    shinyjs::runjs("setTimeout(function(){var a=document.getElementById('dl_docx'); if (a) a.click();}, 300);")
  })
  observeEvent(list(rv$project_name, input$tabs, input$t7_sub), docx_drop(), ignoreInit = TRUE)
  observe({
    nms <- vapply(rv$wh_diagram_sets, function(x) x$name %||% "", "")
    cur <- isolate(input$codebook_scope %||% "")
    updateSelectInput(session, "codebook_scope", choices = c("Whole project" = "", setNames(nms, nms)),
      selected = if (cur %in% nms) cur else "")
    shinyjs::toggle("codebook_scope_wrap", condition = length(nms) > 0)
  })

  history_files <- reactive({
    input$refresh_history; rv$history_refresh
    dirs <- save_search_dirs()
    files <- unlist(lapply(dirs, function(d)
      list.files(d, pattern="\\.rds$", full.names=TRUE)), use.names=FALSE)
    files <- unique(files)
    if (!length(files)) return(data.frame())
    info  <- file.info(files)
    fnames <- basename(files)
    is_auto <- is_autosave_filename(fnames)
    auto_slot <- rep(NA_integer_, length(fnames))
    slot_match <- grepl("^autosave_.*_\\d+\\.rds$", fnames)
    auto_slot[slot_match] <- as.integer(sub("^autosave_.*_(\\d+)\\.rds$", "\\1", fnames[slot_match]))
    df <- data.frame(
      path=files, fname=fnames, mtime=info$mtime, size=info$size,
      is_auto=is_auto, auto_slot=auto_slot,
      stringsAsFactors=FALSE)
    df[order(df$mtime, decreasing=TRUE), ]
  })

  output$history_ui <- renderUI({
    df <- history_files()
    sdir <- active_save_dir()
    save_hdr <- div(
      style="font-size:12px;color:#666;margin-bottom:12px;padding:8px 12px;background:#f8f9fa;border-radius:6px;border:1px solid #eee;",
      icon("folder-open"), " Save location: ",
      tags$code(style="font-size:11px;word-break:break-all;", sdir)
    )
    if (!nrow(df)) return(tagList(
      save_hdr,
      p(em("No saved sessions yet. Click Save to create one."),
        style="color:#6b6b6b;padding:14px;")
    ))
    current_proj <- trimws(isolate(rv$project_name))

    manual_df <- df[!df$is_auto, , drop=FALSE]
    rows_data <- lapply(seq_len(nrow(manual_df)), function(i) {
      row <- manual_df[i, ]
      info <- tryCatch({
        d <- readRDS(row$path)
        list(
          proj  = trimws(d$project_name %||% ""),
          sess  = trimws(d$session_name %||% ""),
          n_ic  = length(d$ic   %||% list()),
          n_seg = length(d$segs %||% list()),
          n_ac  = if (identical(d$coding_levels, 2L)) NA_integer_ else length(d$ac %||% list()),
          whs   = save_wh_summary(d)
        )
      }, error=function(e) list(proj="", sess="", n_ic=0, n_seg=0, n_ac=0, whs=""))
      c(list(idx=i, path=row$path, fname=row$fname, mtime=row$mtime, size=row$size), info)
    })
    latest_path <- if (length(rows_data)) rows_data[[1]]$path else ""

    auto_df <- df[df$is_auto, , drop=FALSE]
    auto_data <- lapply(seq_len(nrow(auto_df)), function(i) {
      row <- auto_df[i, ]
      info <- tryCatch({
        d <- readRDS(row$path)
        list(
          proj  = trimws(d$project_name %||% ""),
          n_ic  = length(d$ic   %||% list()),
          n_seg = length(d$segs %||% list()),
          n_ac  = if (identical(d$coding_levels, 2L)) NA_integer_ else length(d$ac %||% list()),
          whs   = save_wh_summary(d)
        )
      }, error=function(e) list(proj="", n_ic=0, n_seg=0, n_ac=0, whs=""))
      c(list(idx=i + nrow(manual_df), path=row$path, fname=row$fname,
             mtime=row$mtime, size=row$size, slot=row$auto_slot), info)
    })

    card_meta <- function(x) paste0(x$n_ic, " open \u00B7 ", if (!is.na(x$n_ac)) paste0(x$n_ac, " axial \u00B7 "), x$n_seg, " excerpts",
      if (nchar(x$whs %||% "")) paste0(" \u00B7 ", x$whs))
    make_card <- function(x, is_latest) {
      meta <- card_meta(x)
      disp <- if (nchar(x$sess)) x$sess else log_time_text(x$mtime)
      i <- x$idx
      div(style=paste0("border:1px solid ", if(is_latest) "#82e0aa" else "#ddd",
            ";border-radius:6px;padding:10px 14px;margin-bottom:8px;",
            "background:", if(is_latest) "#f0faf4" else "#fafafa", ";"),
        div(style="display:flex;align-items:flex-start;gap:12px;flex-wrap:wrap;margin-bottom:6px;",
          div(style="flex:1;min-width:160px;",
            tags$b(if(is_latest) "\u2605 " else "", disp),
            if (nchar(x$sess)) tags$span(style="color:#6b6b6b;font-size:12px;margin-left:5px;", log_time_text(x$mtime)),
            div(style="font-size:12px;color:#666;margin-top:2px;", meta),
            div(style="font-size:11px;color:#6b6b6b;margin-top:2px;",
                x$fname, " \u2014 ", round(x$size/1024, 1), " KB")
          ),
          div(style="display:flex;gap:6px;flex-wrap:wrap;align-items:center;",
            tags$button("Restore", class="btn btn-sm btn-success",
              `data-fp`=x$path,
              onclick="Shiny.setInputValue('restore_path',this.getAttribute('data-fp'),{priority:'event'});"),
            tags$button(tagList(icon("pencil"), " Label"), class="btn btn-sm btn-default",
              `data-fp`=x$path,
              onclick="Shiny.setInputValue('rename_path',this.getAttribute('data-fp'),{priority:'event'});"),
            downloadButton(paste0("dl_save_", i), "Download", class="btn-sm btn-default"),
            tags$button("\u00D7 Delete", class="btn btn-sm btn-danger delete-save-btn",
              `data-fp`=x$path, `data-what`="save")
          )
        )
      )
    }

    make_auto_card <- function(x, newest_save) {
      i    <- x$idx
      unsaved <- is.null(newest_save) || x$mtime > newest_save
      meta <- card_meta(x)
      div(class = "autosave-card", style="border:1px solid #e0d0f0;border-radius:6px;padding:8px 14px;margin-bottom:8px;background:#fdf8ff;",
        div(style="display:flex;align-items:flex-start;gap:12px;flex-wrap:wrap;",
          div(style="flex:1;min-width:160px;",
            tags$b(style="font-size:13px;", if (unsaved) "Unsaved work" else "Auto-save"),
            tags$span(style="color:#6b6b6b;font-size:12px;margin-left:5px;", log_time_text(x$mtime)),
            div(style="font-size:12px;color:#666;margin-top:2px;",
              if (unsaved) "Auto-saved after your last save. Restore it to go on from here." else "Older than your last save."),
            div(style="font-size:12px;color:#666;margin-top:2px;", meta),
            div(style="font-size:11px;color:#6b6b6b;margin-top:2px;",
                x$fname, " \u2014 ", round(x$size/1024, 1), " KB")
          ),
          div(style="display:flex;gap:6px;align-items:center;",
            tags$button("Restore", class="btn btn-sm btn-warning",
              `data-fp`=x$path,
              onclick="Shiny.setInputValue('restore_path',this.getAttribute('data-fp'),{priority:'event'});"),
            downloadButton(paste0("dl_save_", i), "Download", class="btn-sm btn-default"),
            tags$button("\u00D7",
              title="Delete this auto-save",
              class="btn btn-sm btn-danger delete-save-btn",
              `data-fp`=x$path, `data-what`="auto-save")
          )
        )
      )
    }

    get_proj <- function(x) if (nchar(x$proj)) x$proj else "(Unnamed project)"
    proj_labels  <- if (length(rows_data)) sapply(rows_data, get_proj) else character(0)
    auto_labels  <- if (length(auto_data))  sapply(auto_data,  get_proj) else character(0)
    unique_projs <- unique(c(proj_labels, auto_labels))

    sections <- lapply(unique_projs, function(pn) {
      proj_rows  <- if (length(proj_labels)) rows_data[proj_labels == pn] else list()
      is_current <- identical(pn, current_proj) ||
                    (pn == "(Unnamed project)" && !nchar(current_proj))

      cards <- lapply(proj_rows, function(x) make_card(x, x$path == latest_path))

      proj_auto <- Filter(function(x) {
        ap <- if (nchar(x$proj)) x$proj else "(Unnamed project)"
        ap == pn
      }, auto_data)
      if (length(proj_auto) > 1)
        proj_auto <- proj_auto[order(-sapply(proj_auto, function(x) as.numeric(x$mtime)))]
      newest_save <- if (length(proj_rows)) max(do.call(c, lapply(proj_rows, function(x) x$mtime))) else NULL
      auto_section <- if (length(proj_auto))
        do.call(tagList, lapply(proj_auto, make_auto_card, newest_save = newest_save)) else NULL

      proj_all <- c(proj_rows, proj_auto)
      n_saves <- length(proj_rows); n_autos <- length(proj_auto)
      proj_summary <- paste(c(
        if (n_saves) paste0(n_saves, if (n_saves == 1) " save" else " saves"),
        if (n_autos) paste0(n_autos, if (n_autos == 1) " auto-save" else " auto-saves"),
        paste0("last saved ", day_text(max(do.call(c, lapply(proj_all, function(x) x$mtime)))))), collapse = " \u00B7 ")
      summary_content <- div(
        style="display:flex;align-items:center;gap:10px;width:100%;",
        tags$span(style="flex:1;font-weight:bold;color:#444;font-size:14px;",
          icon("folder"), " ", pn,
          tags$span(style="font-weight:normal;color:#6b6b6b;font-size:12px;margin-left:8px;", proj_summary)),
        tags$button(tagList(icon("pencil"), " Rename project"),
          class="btn btn-xs btn-default",
          `data-proj`=pn,
          onclick="event.preventDefault();event.stopPropagation();Shiny.setInputValue('rename_proj_name',this.getAttribute('data-proj'),{priority:'event'});"),
        tags$button(tagList(icon("trash"), " Delete project"),
          class="btn btn-xs btn-danger",
          `data-proj`=pn,
          onclick="event.preventDefault();event.stopPropagation();Shiny.setInputValue('delete_project',this.getAttribute('data-proj'),{priority:'event'});")
      )

      tags$details(class = "hist-proj", `data-proj` = pn,
        open = if (is_current) "" else NULL,
        style="margin-top:18px;border:1px solid #e8e8e8;border-radius:8px;padding:0 14px 10px 14px;",
        tags$summary(
          style=paste0(
            "cursor:pointer;padding:10px 0 6px 0;border-bottom:1px solid #eee;",
            "margin-bottom:10px;list-style:none;"),
          summary_content
        ),
        auto_section,
        do.call(tagList, cards)
      )
    })
    tagList(save_hdr, do.call(tagList, sections))
  })

  observe({
    df <- history_files()
    if (!nrow(df)) return()
    manual_df <- df[!df$is_auto, , drop=FALSE]
    auto_df   <- df[df$is_auto,  , drop=FALSE]
    n_manual  <- nrow(manual_df)
    lapply(seq_len(n_manual), function(i) {
      local({ ii <- i; fp <- manual_df$path[ii]
        output[[paste0("dl_save_", ii)]] <- downloadHandler(
          filename = function() basename(fp),
          content  = function(f) file.copy(fp, f)
        )
      })
    })
    lapply(seq_len(nrow(auto_df)), function(j) {
      local({ ii <- j + n_manual; fp <- auto_df$path[j]
        output[[paste0("dl_save_", ii)]] <- downloadHandler(
          filename = function() basename(fp),
          content  = function(f) file.copy(fp, f)
        )
      })
    })
  })

  observeEvent(input$restore_path, {
    fp <- input$restore_path
    if (!save_path_allowed(fp))
      { showNotification("Invalid file path.", type="error"); return() }
    if (!file.exists(fp)) { showNotification("File not found.", type="error"); return() }
    d <- tryCatch(readRDS(fp), error=function(e) NULL)
    if (is.null(d)) { showNotification("Cannot read file.", type="error"); return() }
    open_or_offer_autosave(fp, d, "Restoring this save")
  })

  observeEvent(input$delete_path, {
    fp <- input$delete_path
    if (!save_path_allowed(fp))
      { showNotification("Invalid file path.", type="error"); return() }
    is_auto <- is_autosave_filename(basename(fp))
    tryCatch(file.remove(fp), error=function(e) NULL)
    showNotification(if (is_auto) "Auto-save deleted." else "Session deleted.",
                     type="message", duration=2)
    rv$history_refresh <- isolate(rv$history_refresh) + 1L
  })

  pending_delete_project <- NULL
  project_save_files <- function(pn) {
    df <- history_files()
    if (!nrow(df)) return(character(0))
    df$path[vapply(df$path, function(fp) {
      nm <- trimws(tryCatch(readRDS(fp)$project_name, error = function(e) "") %||% "")
      identical(if (nchar(nm)) nm else "(Unnamed project)", pn)
    }, TRUE)]
  }
  observeEvent(input$delete_project, {
    pn <- input$delete_project %||% ""
    pending_delete_project <<- NULL
    paths <- project_save_files(pn)
    if (!length(paths)) { showNotification("No saved files found for this project.", type = "warning"); return() }
    pending_delete_project <<- list(name = pn, paths = paths)
    n_auto <- sum(is_autosave_filename(basename(paths)))
    n_save <- length(paths) - n_auto
    showModal(modalDialog(title = tagList(icon("trash"), " Delete this project?"),
      p(tags$b(pn, .noWS = "after"), paste0(": ", n_save, if (n_save == 1) " save" else " saves", " and ", n_auto,
        if (n_auto == 1) " auto-save" else " auto-saves", " will be deleted from the save folder. This cannot be undone.")),
      tags$ul(style = "max-height:220px;overflow-y:auto;font-size:12px;color:#555;", lapply(basename(paths), tags$li)),
      if (identical(pn, trimws(rv$project_name %||% "")))
        p("This project is open. It stays on screen until you open another; saving it again would make a new copy."),
      footer = tagList(modalButton("Cancel"), actionButton("confirm_delete_project",
        paste0("Delete ", length(paths), if (length(paths) == 1) " file" else " files"), class = "btn-danger")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_delete_project, {
    pend <- pending_delete_project
    pending_delete_project <<- NULL
    removeModal()
    if (is.null(pend)) return()
    failed <- character(0)
    for (fp in pend$paths) {
      ok <- save_path_allowed(fp) && tryCatch(file.remove(fp), error = function(e) {
        message("[DEBUG] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " confirm_delete_project: ", fp, ": ", conditionMessage(e))
        FALSE
      })
      if (!isTRUE(ok)) failed <- c(failed, basename(fp))
    }
    if (identical(pend$name, trimws(rv$project_name %||% ""))) rv$dirty <- FALSE
    if (length(failed)) showNotification(paste0("Could not delete: ", paste(failed, collapse = ", ")), type = "error", duration = NULL)
    else showNotification(paste0("Deleted the project \u201C", pend$name, "\u201D."), type = "message", duration = 3)
    rv$history_refresh <- isolate(rv$history_refresh) + 1L
  }, ignoreInit = TRUE)

  observeEvent(input$rename_path, {
    fp <- input$rename_path
    d_old  <- tryCatch(readRDS(fp), error=function(e) NULL)
    old_nm <- if (!is.null(d_old)) (d_old$session_name %||% "") else ""
    rv$renaming_path <- fp
    showModal(modalDialog(
      title  = tagList(icon("pencil"), " Label this save"),
      textInput("rename_modal_input", "Label:", value=old_nm,
                placeholder="e.g. First draft coding", width="100%"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_rename", "Save", class="btn-primary")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$rename_proj_name, {
    proj <- input$rename_proj_name
    rv$renaming_project <- proj
    showModal(modalDialog(
      title = tagList(icon("pencil"), " Rename project"),
      textInput("rename_proj_input", "New project name:", value=proj, width="100%"),
      helpText("This will update the project name in all saved sessions for this project."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_rename_proj", "Save", class="btn-primary")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirm_rename_proj, {
    old_proj <- isolate(rv$renaming_project)
    new_proj <- trimws(input$rename_proj_input %||% "")
    if (!nchar(new_proj)) {
      showNotification("Project name cannot be empty.", type="warning"); return()
    }
    df <- isolate(history_files())
    updated <- 0L
    for (fp in df$path) {
      d <- tryCatch(readRDS(fp), error=function(e) NULL)
      if (!is.null(d) && trimws(d$project_name %||% "") == old_proj) {
        d$project_name <- new_proj
        d <- strip_machine_paths(d)
        tryCatch({ saveRDS(d, fp); updated <- updated + 1L },
                 error=function(e) NULL)
      }
    }
    if (identical(isolate(rv$project_name), old_proj)) {
      rv$project_name <- new_proj
      updateTextInput(session, "project_name_in", value=new_proj)
    }
    rv$renaming_project <- NULL
    removeModal()
    rv$history_refresh <- isolate(rv$history_refresh) + 1L
    showNotification(paste0("Project renamed in ", updated, " session(s)."), type="message", duration=3)
  }, ignoreInit=TRUE)
}

shinyApp(ui, server)
