# ---------------------------------------------------------------------------
# SERVER
#
# One question, asked about one player: she is about to serve, what does she
# do with it?
#
# Pick her from the chips. Everything under them is her serves and nothing
# else: where they land, what they are worth, who she has been serving at,
# and the last fifteen of them one by one with the pass each drew and who
# won the rally after it.
#
# No file is special here. Every serve in whatever is loaded and not filtered
# out in the rail is counted, whether it came off an upload or off the file
# being watched. The tab used to reach past the rail for "scouting films" and
# treat the watched file as a different kind of thing; it does not any more.
#
# A serve row carries the grade it drew (srv_rec) and, since this tab needed
# it, who passed it (srv_rec_num). That pairing is checked against the raw
# file rather than inferred: see tests/verify.R.
# ---------------------------------------------------------------------------

#' Who has served, both teams, most serves first
#'
#' Keyed by side and number, because the two teams number independently and a
#' #1 on each would otherwise be one chip.
server_keys <- function(P) {
  S <- P[P$skill == "S" & !is.na(P$num), ]
  if (!nrow(S)) return(character())
  k <- paste(S$side, S$num, sep = "|")
  names(sort(table(k), decreasing = TRUE))
}

#' The label for one server key, as the chips and the heading say her
server_label <- function(P, key) {
  parts <- strsplit(key, "|", fixed = TRUE)[[1]]
  rs <- P[P$side == parts[1] & !is.na(P$num) & P$num == as.integer(parts[2]), ]
  nm <- rs$player_short[1]
  sprintf("#%s %s", parts[2], if (is.na(nm) || !nzchar(nm)) "" else nm)
}

#' Her serves, in the order they were hit
server_rows <- function(P, key) {
  parts <- strsplit(key, "|", fixed = TRUE)[[1]]
  rs <- P[P$skill == "S" & P$side == parts[1] &
            !is.na(P$num) & P$num == as.integer(parts[2]), ]
  if (nrow(rs)) data.table::setorder(rs, date, match_id, set_no, rally_no, seq)
  rs
}

#' One serve as a chip: who passed it, how, and who won the rally
#'
#' The grade is the border colour, because the grade is what the serve did.
#' The rally is the small mark after it: a serve that drew a terrible pass
#' and lost the point is a different row from one that drew the same pass and
#' won it, and a coach reading the strip wants both without doing arithmetic.
srv_log_chip <- function(r) {
  g <- if (is.na(r$srv_rec)) "" else r$srv_rec
  cls <- if (is_kill(r$effect)) "kill"
         else if (is_err(r$effect)) "error"
         else if (g %in% c("#", "+")) "in"
         else if (nzchar(g)) "blocked" else "in"
  who <- if (is.na(r$srv_rec_num)) "" else
    sprintf("%s", if (!is.na(r$srv_rec_player) && nzchar(r$srv_rec_player))
                    esc(r$srv_rec_player) else paste0("#", r$srv_rec_num))
  res <- if (is_kill(r$effect)) "ace"
         else if (is_err(r$effect)) "err"
         else if (nzchar(g)) g else "&ndash;"
  won <- if (is.na(r$point_won)) "" else if (isTRUE(r$point_won)) "+" else "&minus;"
  sprintf('<span class="att %s" title="%s"><i>%s</i> %s <b>%s</b></span>',
          cls, esc(sprintf("set %s, %s", r$set_no, r$score %||% "")),
          res, who, won)
}

#' Who she has been serving at
#'
#' One row per passer who has taken one of her serves, with what those passes
#' came out as. The denominator is her serves that drew a pass, so a serve
#' into the net is in nobody's row, which is the same rule serve_line uses.
srv_targets_card <- function(rs) {
  tg <- rs[!is.na(rs$srv_rec_num), ]
  if (!nrow(tg)) return(card("Who she serves",
    empty("No serve of hers in this filter drew a coded reception.")))
  key <- paste(tg$srv_rec_num, ifelse(is.na(tg$srv_rec_player), "",
                                      tg$srv_rec_player), sep = "|")
  GRADES <- list(c("#", "#"), c("+", "+"), c("!", "!"), c("-", "&minus;"),
                 c("/", "/"), c("=", "="))
  rows <- lapply(by_size(crosstab(tg, key)), function(g) {
    rc <- g$rows$srv_rec
    n <- length(rc)
    perf <- sum(rc == "#"); insys <- perf + sum(rc == "+")
    parts <- strsplit(g$key, "|", fixed = TRUE)[[1]]
    won <- g$rows$point_won[!is.na(g$rows$point_won)]
    c(sprintf("<b>%s</b> %s", parts[1], esc(parts[2] %||% "")),
      n, pct(n / nrow(tg)),
      vapply(GRADES, function(gl) {
        c0 <- sum(rc == gl[1]); if (c0) as.character(c0) else thin("0")
      }, ""),
      pct(perf / n), pct(1 - insys / n),
      if (length(won)) pct(sum(won) / length(won)) else "")
  })
  rc <- tg$srv_rec
  perf <- sum(rc == "#"); insys <- perf + sum(rc == "+")
  won <- tg$point_won[!is.na(tg$point_won)]
  rows <- c(rows, list(tot_row(c("Total", nrow(tg), "",
    vapply(GRADES, function(gl) as.character(sum(rc == gl[1])), ""),
    pct(perf / nrow(tg)), pct(1 - insys / nrow(tg)),
    if (length(won)) pct(sum(won) / length(won)) else ""))))
  card("Who she serves", c(tbl_generic(
    c("Passer", "Srv", "Share", vapply(GRADES, `[`, "", 2), "Pass #%", "KO%",
      "Pt won"),
    rows),
    tiny("Her serves that drew a coded reception, by the player who took them. Pass #% is how often that passer passed her serve perfect and KO% how often the pass was neither # nor +. Pt won is the share of those rallies the serving team won, which is the rally and not the serve alone.")))
}

#' Where they land, by zone
srv_zone_card <- function(rs) {
  in_court <- rs[rs$has_xy & !out_of_court(rs$x1, rs$y1), ]
  if (!nrow(in_court)) return("")
  z <- srv_zone6_or_coded(in_court$end_zone, in_court$x1, in_court$y1)
  card("Where they land", c(tbl_generic(
    c("Zone", "Srv", "Share", "Ace", "Err", "Eff"),
    lapply(by_key(crosstab(in_court, z, serve_line)), function(g)
      c(sprintf("<b>%s</b>", esc(g$key)), g$stat$n,
        pct(g$stat$n / nrow(in_court)), g$stat$ace, g$stat$err,
        eff_td(g$stat$eff)))),
    tiny("Serves that landed in the court and carry a zone. Zones are the receiving team's, 1 through 6.")))
}

#' The tab.
#'
#' `P` is every play in the current filter, both teams. `pick` is the server
#' key this device has chosen, or empty for the one who has served most.
tab_nextserver <- function(P, o, coords_ok, labels = NULL) {
  if (is.null(P) || !nrow(P))
    return(empty("No plays in the current filter."))
  keys <- server_keys(P)
  if (!length(keys))
    return(empty("Nobody has served in the files loaded, so there is nothing to read here yet."))

  pick <- o$srvWho %||% ""
  if (!(pick %in% keys)) pick <- keys[1]
  rs <- server_rows(P, pick)
  st <- serve_line(rs)
  mono <- isTRUE(o$mono)

  side_of <- strsplit(pick, "|", fixed = TRUE)[[1]][1]
  team_name <- function(sd) {
    nm <- P$team_name[P$side == sd][1]
    if (is.na(nm)) toupper(sd) else nm
  }

  # The chips, grouped by team, because a server is somebody's server and two
  # lists of numbers with no team on them is a puzzle.
  chips <- paste0(vapply(unique(vapply(strsplit(keys, "|", fixed = TRUE),
                                       `[`, "", 1)), function(sd) {
    mine <- keys[startsWith(keys, paste0(sd, "|"))]
    sprintf('%s%s',
            sprintf('<span class="tiny" style="align-self:center;margin:0 6px 0 0">%s</span>',
                    esc(team_name(sd))),
            paste0(vapply(mine, function(k) {
              n <- nrow(server_rows(P, k))
              sprintf('<button class="chip %s" data-o="srvWho" data-v="%s">%s <span class="n">%s</span></button>',
                      if (identical(k, pick)) "on" else "", esc(k),
                      esc(server_label(P, k)), n)
            }, ""), collapse = ""))
  }, ""), collapse = "")

  H <- hdr(sprintf("%s · %s", server_label(P, pick), esc(team_name(side_of))))
  H <- c(H, sprintf('<div class="chips" style="margin:0 0 10px">%s</div>', chips))
  H <- c(H, kpis(list(
    list(k = "Serves", v = st$n),
    list(k = "Eff", v = eff(st$eff)),
    list(k = "Serve average", v = if (is.na(st$avg)) "" else sprintf("%.2f", st$avg)),
    list(k = "Aces", v = st$ace, s = pct(st$acepct)),
    list(k = "Errors", v = st$err, s = pct(st$errpct)),
    list(k = "Op", v = st$op, s = "no attack"),
    list(k = "Perfect against", v = pct(st$opp_perfpct),
         s = sprintf("%d of %d passes", st$opp_perf, st$rec_n)),
    list(k = "KO%", v = pct(st$kopct), s = "not # or +"))))

  # The last fifteen, oldest on the left, the same idiom as Last 6.
  last <- utils::tail(rs, 15)
  log <- if (!nrow(last)) "" else
    card("Her last serves", c(
      sprintf('<div class="atts" style="flex-wrap:wrap">%s</div>',
              paste0(vapply(seq_len(nrow(last)),
                            function(i) srv_log_chip(last[i, ]), ""), collapse = "")),
      tiny("One serve each, oldest on the left: what the serve did, who passed it, and + or &minus; for the rally the serving team won or lost. Colour is the serve: green an ace, red an error, gold a pass that was neither # nor +.")))

  xy <- rs[rs$has_xy, ]
  rect <- list(x0 = 0, y0 = COURT$NET, x1 = COURT$W, y1 = COURT$L)
  court <- if (!nrow(xy)) "" else plain_card(c(
    court_svg("NS", x_min = -170, x_max = 1070, y_min = -260, y_max = 1990,
              labels = zone_number_layer("opp", rect),
              marks = arrow_layer(xy, "NS", 1, mono,
                                  extra = function(r)
                                    paste(vapply(r$y1 - COURT$NET, m1, ""), "m past net")),
              alt = sprintf("serves by %s", server_label(P, pick)),
              mono = mono, coords_ok = coords_ok),
    legend(c("var(--kill)", "ace"), c("var(--inplay)", "returned"),
           c("var(--blocked)", "opponent scramble"), c("var(--err)", "error"))))
  no_chart <- if (nrow(xy)) "" else
    card("Where they land",
         empty("No serve of hers carries a landing point in this file, so there is nothing to draw. The tables still count every one of them."))

  paste0(c(H, log, cols2(c(court, no_chart), c(srv_targets_card(rs),
                                               srv_zone_card(rs)), 520)),
         collapse = "")
}
