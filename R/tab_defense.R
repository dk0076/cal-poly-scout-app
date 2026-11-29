# ---------------------------------------------------------------------------
# DEFENSE
#
# Three questions, in the order a coach asks them:
#
#   who is beating us        -- their hitters, by what they get against us
#   do we get a hand on it   -- touched, dug, stuffed
#   do we win the rally      -- conversion off the dig
#
# The page is tables, in one column, widest question first. The court comes
# last and only on request: it answers "where", which is the fourth question
# and the one that needs the most screen for the least number. This replaced
# a layout where an empty court held the top half of the page and eight
# cards fought for the rest of it.
#
# A defence that digs a lot and converts none of it is not a good defence,
# and a block that never stuffs anything can still be the reason the dig was
# possible. So touched, dug and converted sit in the same row rather than
# rolled into one number.
#
# The court is drawn from our side: their attacks are mirrored into our
# frame, so their contact is across the net and the ball lands in our court,
# the way the defence sees it.
# ---------------------------------------------------------------------------

#' One row of what a set of their attacks did to us
#'
#' Shared by every table on this tab so the columns mean the same thing
#' everywhere: their shot first, then ours.
#' `rows` must carry `we_touched` and `we_dug`, which `mark_defense()` puts
#' on every one of their attacks at once. They cannot be computed from a
#' subset: a hitter's own attacks do not say where the next attack of theirs
#' began, and the dig window ends there.
def_row <- function(rows, F) {
  s <- attack_line(rows)
  n <- nrow(rows)
  touched <- if (n && "we_touched" %in% names(rows)) sum(rows$we_touched) else 0L
  dug <- if (n && "we_dug" %in% names(rows)) sum(rows$we_dug) else 0L
  won <- rows$point_won[!is.na(rows$point_won)]
  list(n = n, k = s$k, e = s$e, b = s$b, kpct = s$kpct, eff = s$eff,
       touched = touched, tpct = if (n) touched / n else NA_real_,
       dug = dug, dpct = if (n) dug / n else NA_real_,
       # Their point_won is theirs, so ours is the other side of it.
       wpct = if (length(won)) sum(!won) / length(won) else NA_real_)
}

#' Answer "did we touch it" and "did we dig it" for every attack of theirs,
#' once, on the whole set. Every table on the tab then counts the columns.
mark_defense <- function(OA, F) {
  if (!nrow(OA)) return(OA)
  OA <- data.table::copy(OA)
  data.table::set(OA, j = "we_touched", value = block_touched(OA, F))
  data.table::set(OA, j = "we_dug", value = dug_after(OA, F))
  OA
}

DEF_HEAD <- c("Att", "K", "E", "Blk", "Their K%", "Their eff",
              "Touched", "Dug", "Rally won")

def_cells <- function(d)
  c(d$n, d$k, d$e, d$b, pct(d$kpct), eff_td(d$eff),
    pct(d$tpct), pct(d$dpct), pct(d$wpct))

#' Which area of our block an attack of theirs was hit at
#'
#' The same three jobs `blocker_of` uses, named the way the staff's own
#' in-match app names them: A2 is our right side, where their left pin is
#' blocked; A3 is the middle; A4 is our left, where their right pin is. A
#' back-row ball, a quick and a setter dump are all A3, read off where the
#' ball was struck rather than off the call.
BLOCK_AREA <- c(opp = "A2", mb = "A3", oh = "A4")

block_area_of <- function(rows) {
  if (!nrow(rows)) return(character(0))
  slot <- unname(BLOCK_SLOT[as.character(suppressWarnings(as.integer(rows$start_zone)))])
  if ("season_call" %in% names(rows)) {
    miss <- is.na(slot)
    if (any(miss)) slot[miss] <- unname(CALL_SLOT[as.character(rows$season_call[miss])])
  }
  unname(BLOCK_AREA[slot])
}

tab_defense <- function(F, Opp, cv, o, coords_ok) {
  OA <- mark_defense(Opp[Opp$skill == "A", ], F)
  D  <- F[F$skill == "D", ]
  B  <- F[F$skill == "B", ]
  if (!nrow(OA) && !nrow(D) && !nrow(B))
    return(empty("No opponent attacks, digs or blocks in the current filter."))

  all_d <- def_row(OA, F)
  dg <- dig_line(D)
  bl <- block_line(B)
  conv <- convert_line(cv$won)
  mono <- isTRUE(o$mono)

  H <- hdr("Defense")
  H <- c(H, kpis(list(
    list(k = "They hit", v = eff(all_d$eff), s = sprintf("%s kill", pct(all_d$kpct))),
    list(k = "Touched", v = pct(all_d$tpct),
         s = sprintf("%d of %d attacks", all_d$touched, all_d$n)),
    list(k = "Dug", v = pct(all_d$dpct), s = sprintf("%d digs up", dg$n)),
    list(k = "In system", v = pct(dg$in_sys_pct), s = sprintf("%d dig errors", dg$err)),
    list(k = "Stuff", v = bl$stuff, s = sprintf("of %d touches", bl$n)),
    list(k = "Convert", v = pct(conv$pct),
         s = sprintf("%d transition chances", conv$n)),
    list(k = "Rally won", v = pct(all_d$wpct), s = "per attack of theirs"))))

  R <- list()

  # ---- who is beating us ---------------------------------------------
  # First, and the widest table on the page: the question every other table
  # here is a cut of. Their hitter, what she gets, and what we get back.
  if (nrow(OA)) {
    key <- paste(OA$num, ifelse(is.na(OA$player_short), "", OA$player_short),
                 sep = "|")
    rows <- lapply(by_size(crosstab(OA, key)), function(g) {
      parts <- strsplit(g$key, "|", fixed = TRUE)[[1]]
      c(sprintf("<b>%s</b> %s", parts[1], esc(parts[2] %||% "")),
        def_cells(def_row(g$rows, F)))
    })
    rows <- c(rows, list(tot_row(c("Total", def_cells(all_d)))))
    R <- c(R, card("Their hitters, against us", c(
      tbl_generic(c("Hitter", DEF_HEAD), rows),
      tiny("Their K% and eff are theirs, so low is good down those two columns. Touched is the share our block got a hand on, dug the share we kept up. Rally won is per attack rather than per rally: the share of her swings after which the point came our way, so a rally she attacked twice is counted twice. Blk is the ones we stuffed."))))
  }

  # ---- what they run at us -------------------------------------------
  if (nrow(OA)) {
    rows <- lapply(by_size(crosstab(OA, OA$season_call)), function(g)
      c(sprintf("<b>%s</b>", esc(call_label(g$key, g$rows$call_name[1]))),
        def_cells(def_row(g$rows, F))))
    R <- c(R, card("What they run at us", tbl_generic(c("Call", DEF_HEAD), rows)))

    ht <- by_size(crosstab(OA, OA$hit_type))
    if (length(ht) > 1L)
      R <- c(R, card_extra(TRUE, "By tempo", tbl_generic(c("Tempo", DEF_HEAD),
        lapply(ht, function(g)
          c(sprintf("<b>%s</b>", esc(if (is.na(HITTYPE[g$key])) g$key
                                     else unname(HITTYPE[g$key]))),
            def_cells(def_row(g$rows, F)))))))
  }

  # ---- by our rotation -------------------------------------------------
  R <- c(R, card("By our rotation", c(tbl_generic(
    c("Rot", "Their att", "Their eff", "Touched", "Dug", "In-sys%",
      "Tr chances", "Convert%"),
    lapply(ROTS, function(k) {
      q <- OA[!is.na(OA$opp_rot) & OA$opp_rot == k, ]
      d0 <- def_row(q, F)
      d <- dig_line(D[!is.na(D$rot) & D$rot == k, ])
      c0 <- convert_line(cv$won[!is.na(cv$rot) & cv$rot == k])
      c(sprintf("<b>%s</b>", k), d0$n, eff_td(d0$eff), pct(d0$tpct),
        pct(d0$dpct), pct(d$in_sys_pct), c0$n, pct(c0$pct))
    })),
    tiny("Their attack efficiency cut by OUR rotation, which is what they managed while we stood in it. Convert% is transition rallies won of rallies where we dug their attack or played a free ball, one chance per rally."))))

  # ---- our blockers, their hitters -------------------------------------
  # One blocker per attack, the one whose job put her in front of it,
  # whether or not she touched it: the matchup is the point.
  blkv <- blocker_of(OA)
  if (any(!is.na(blkv))) {
    FR <- data.table::copy(OA)
    data.table::set(FR, j = "blocker", value = blkv)
    FR <- FR[!is.na(FR$blocker), ]
    name_of <- function(n, rows) {
      nm <- rows$player_short[match(n, rows$num)]
      if (is.na(nm) || !nzchar(nm)) sprintf("#%s", n) else sprintf("#%s %s", n, nm)
    }
    rows <- lapply(by_size(crosstab(FR, as.character(FR$blocker))), function(g)
      c(sprintf("<b>%s</b>", esc(name_of(as.integer(g$key), F))),
        def_cells(def_row(g$rows, F))))
    R <- c(R, card("In front of the ball", c(
      tbl_generic(c("Our blocker", DEF_HEAD), rows),
      tiny("One blocker an attack, the one whose job put her in front of it, credited whether or not she touched it: a ball hit past her counts against her. Their left pin is our opposite, their right our outside, and their middle, their dump and anything out of the back row is our middle, read off where the ball was struck rather than off the call. Who is doing which job comes from our setter's zone, because everybody switches after the contact."))))
  }

  # ---- the block, by area and rotation ---------------------------------
  # The staff's own in-match app carries this as a lineup table: for the
  # rotation coming up, who is at A2, A3 and A4. It is the sheet a coach
  # reads before the rally rather than after it. Here it is the same table
  # with what each area has actually given up written beside the name, since
  # the file already knows.
  area <- block_area_of(OA)
  if (any(!is.na(area)) && any(!is.na(OA$opp_rot))) {
    AR <- data.table::copy(OA)
    data.table::set(AR, j = "area", value = area)
    data.table::set(AR, j = "blk", value = blocker_of(OA))
    AR <- AR[!is.na(AR$area) & !is.na(AR$opp_rot), ]
    who <- function(q) {
      v <- q$blk[!is.na(q$blk)]
      if (!length(v)) return("")
      n <- as.integer(names(sort(table(v), decreasing = TRUE))[1])
      nm <- F$player_short[match(n, F$num)]
      sprintf("<b>%s</b> %s", n, esc(if (is.na(nm)) "" else nm))
    }
    rows <- lapply(ROTS, function(k) {
      q <- AR[AR$opp_rot == k, ]
      c(sprintf("<b>%s</b>", k),
        unlist(lapply(c("A2", "A3", "A4"), function(a) {
          z <- q[q$area == a, ]
          d <- def_row(z, F)
          c(who(z), d$n, eff_td(d$eff))
        })))
    })
    tot <- unlist(lapply(c("A2", "A3", "A4"), function(a) {
      z <- AR[AR$area == a, ]
      d <- def_row(z, F)
      c("", d$n, eff_td(d$eff))
    }))
    rows <- c(rows, list(tot_row(c("All", tot))))
    R <- c(R, card("Our block, area by rotation", c(tbl_generic(
      c("Rot", "A2", "Att", "Their eff", "A3", "Att", "Their eff",
        "A4", "Att", "Their eff"), rows),
      tiny("A2 is our right side, where their left pin is blocked; A3 the middle; A4 our left, where their right pin is. The name is whoever was in that area most often in that rotation of ours, read from the lineup rather than from who touched the ball. Their eff is theirs at that area, so low is good."))))
  }

  # ---- against our block ------------------------------------------------
  # Only where the file varies the count. Every Cal Poly file to hand
  # records 2 blockers on every attack, and a one-row table there reads
  # like a finding when it is a constant.
  nb <- unique(OA$blockers[!is.na(OA$blockers)])
  if (length(nb) > 1L)
    R <- c(R, card("Against our block", c(tbl_generic(
      c("Blockers up", DEF_HEAD),
      lapply(by_key(crosstab(OA, OA$blockers)), function(g)
        c(blockers_label(g$key), def_cells(def_row(g$rows, F))))),
      tiny("Whether their efficiency actually falls as the block grows."))))

  # ---- our diggers and blockers ----------------------------------------
  R <- c(R, card("By digger", c(tbl_generic(
    c("Player", "Digs", "In system", "OOS", "Over", "Err", "In-sys%", "Err%"),
    lapply(by_size(crosstab(D, paste(D$num, D$player_short, sep = "|"), dig_line), "n"),
      function(g) {
        parts <- strsplit(g$key, "|", fixed = TRUE)[[1]]
        s <- g$stat
        c(sprintf("<b>%s</b> %s", parts[1], esc(parts[2])), s$n, s$in_sys,
          s$oos, s$over, s$err, pct(s$in_sys_pct), pct(s$err_pct))
      })),
    tiny("In system is a dig graded # or +, the ones the setter can run an offence off; OOS is ! or -; Over is a dig sent straight back over."),
    if (nrow(D) && !any(!is.na(D$effect) & D$effect == "#"))
      sprintf('<div class="warn">No dig in this filter is graded <code>#</code>, so this file is not using the full scale; in-system here means little more than "kept up". Grades present: %s.</div>',
              paste(sort(unique(na.omit(D$effect))), collapse = " ")) else "")))

  if (nrow(B))
    R <- c(R, card("By blocker", tbl_generic(
      c("Player", "Touches", "Stuff", "Touch", "Err", "Stuff%"),
      lapply(by_size(crosstab(B, paste(B$num, B$player_short, sep = "|"), block_line), "n"),
        function(g) {
          parts <- strsplit(g$key, "|", fixed = TRUE)[[1]]
          s <- g$stat
          c(sprintf("<b>%s</b> %s", parts[1], esc(parts[2])), s$n, s$stuff,
            s$touch, s$err, pct(s$stuff_pct))
        }))))

  # ---- where it lands, and the court ------------------------------------
  # Last, because it is the one that needs the most screen for the fewest
  # numbers, and behind the chart switch like every other court in the app.
  if (nrow(OA[OA$has_xy, ])) {
    MX <- mirror_plays(OA[OA$has_xy, ])
    R <- c(R, card("Where their attacks land in our court", c(tbl_generic(
      c("Zone", "Att", "Sh%", "Their K%", "Their eff"),
      lapply(by_size(crosstab(MX, zone_or_coded(NA, MX$x1, MX$y1, "own"))), function(g)
        c(paste("Zone", g$key), g$stat$ta, pct(g$stat$ta / nrow(MX)),
          pct(g$stat$kpct), eff_td(g$stat$eff)))),
      tiny("Zones of our own court, from the landing coordinate of their attack."))))
  }

  chart <- ""
  if (charts_on(o) && nrow(OA[OA$has_xy, ])) {
    touched <- OA$we_touched
    drawn <- if (isTRUE(o$defTouch)) OA[OA$has_xy & !touched, ] else OA[OA$has_xy, ]
    MA <- mirror_plays(drawn)
    rect <- list(x0 = 0, y0 = 0, x1 = COURT$W, y1 = COURT$NET)
    chart <- plain_card(c(
      viewbar(vtoggle("defTouch", "Drop balls we touched", o$defTouch)),
      court_svg("DF", x_min = -170, x_max = 1070, y_min = -190, y_max = 1700,
                marks = arrow_layer(MA, "DF", 1, mono,
                  extra = function(r) paste("lands", vapply(COURT$NET - r$y1, m1, ""),
                                            "m our side of the net")),
                labels = zone_number_layer("own", rect),
                alt = "opponent attacks into our court",
                mono = mono, coords_ok = coords_ok),
      legend(c("var(--kill)", "their kill"), c("var(--inplay)", "we kept it up"),
             c("var(--blocked)", "we blocked it"), c("var(--err)", "they erred"),
             trailing = "their contact at the top &middot; the ball lands in our half"),
      tiny(sprintf("Their attacks mirrored into our frame, so this is the view from our baseline.%s",
                   if (!isTRUE(o$defTouch)) ""
                   else sprintf(" %d of them came off our block and are left out; the tables above count all of them.",
                                sum(touched & OA$has_xy))))))
  }

  paste0(c(H, charts_toggle(o), R, chart), collapse = "")
}

#' Which of their attacks our block got a hand on.
#'
#' A ball off the block is not where the hitter put it: it drops short, or
#' sideways, or back over, and on a chart of where they hit it is the block's
#' mark rather than theirs. So the chart can drop them and show the swings
#' that went past untouched.
#'
#' A touch is our own block row sitting directly after their attack, which is
#' how both formats record it: 82 of 136 attacks in a scouted match, every
#' one of the nine stuffs among them. The grade on that row does not matter,
#' a block error is still a touch. An attack graded blocked counts as well,
#' for a file that records the stuff on the attack and never writes the block
#' row.
#' Answers per row rather than by uid: a uid is unique inside its own file
#' and starts again at 1 in the next one, so a library of four films has four
#' plays numbered 7 and `%in%` cannot tell them apart.
block_touched <- function(oa, F) {
  if (!nrow(oa)) return(logical(0))
  stuffed <- !is.na(oa$effect) & oa$effect == "/"
  B <- F[F$skill == "B", ]
  if (!nrow(B)) return(stuffed)
  after <- paste(B$match_id, B$set_no, B$rally_no, B$seq - 1L)
  stuffed | paste(oa$match_id, oa$set_no, oa$rally_no, oa$seq) %in% after
}

#' Which of their attacks we dug.
#'
#' A dig of ours after that attack and before their next one. All three parts
#' matter, and the obvious shortcut gets every one of them wrong: "any dig of
#' ours in this rally" credits an attack with a dig that happened before it,
#' and in a rally with two of their attacks it credits both with the one dig
#' that answered the second. On one fixture that read 63 of 102 attacks dug
#' where 39 were, and the column it fed was the one a coach reads to decide
#' whether the defence is the problem.
#'
#' A dig graded = is an error, so it is a ball we did not keep up.
#'
#' Per rally rather than by uid: a uid is unique inside its own file and
#' starts again at 1 in the next one, so a dig in one film was answering an
#' attack in another.
dug_after <- function(oa, F) {
  if (!nrow(oa)) return(logical(0))
  out <- rep(FALSE, nrow(oa))
  if (!nrow(F)) return(out)
  dig <- F[F$skill == "D" & (is.na(F$effect) | F$effect != "="), ]
  if (!nrow(dig)) return(out)
  rk <- function(x) paste(x$match_id, x$set_no, x$rally_no)
  oa_key <- rk(oa); dig_key <- rk(dig)
  for (k in unique(oa_key)) {
    i <- which(oa_key == k)
    ds <- dig$seq[dig_key == k]
    if (!length(ds)) next
    # Their attacks in this rally, in order, so each one's window ends where
    # the next one begins.
    ord <- i[order(oa$seq[i])]
    sq <- oa$seq[ord]
    nxt <- c(sq[-1], Inf)
    for (j in seq_along(ord))
      out[ord[j]] <- any(ds > sq[j] & ds < nxt[j])
  }
  out
}
