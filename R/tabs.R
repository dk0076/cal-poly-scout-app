# ---------------------------------------------------------------------------
# The tabs, and the two ways into them.
#
# Kept apart from app.R because the tab list is the one piece of the UI that
# other things are checked against: a mode names tabs, and a mode that names
# a tab nobody has any more is a device that opens on nothing.
# ---------------------------------------------------------------------------

# Tabs that describe one team's play, and so can be shown for both at once.
# Rotations and Defense already compare the two by construction, and Plays is
# a wide table where a second copy would only cost width.
PAIRED_TABS <- c("attack", "serve", "setter", "passing", "last6")

# Set origin is not here. It was a second tab about setting whose own chart
# needs a coordinate on the setter's contact, and no file in this program
# carries one: not a match, not a practice, not an opponent film scouted off
# video. Its one table that did not need coordinates, the setter calls, now
# sits on the Setter tab. The code is kept, and the tab comes back the day
# anyone codes set contacts.
TABS <- list(c("attack", "Attacking"), c("serve", "Serving"),
             c("setter", "Setter"),
             c("passing", "Serve receive"), c("defense", "Defense"),
             c("rotation", "Rotations"), c("last6", "Last 6"),
             c("nextserver", "Next server"),
             c("sheet", "Scout sheet"),
             c("plays", "Plays &amp; export"), c("roster", "Roster"))

# Whose iPad this is. The opening screen asks before a file is loaded,
# because the answer does not depend on the file: a coach reads the same
# four or five tabs every match.
#
# This replaced a pair called Scouting and In game, which were jobs rather
# than people. They made sense while scouting files and the live file were
# different kinds of thing; once a file became a file they were two tab
# lists with names that suggested they did more.
#
# A name here is a tab list and nothing else. It is the tab picker
# underneath, so it is a starting point rather than a mode anything else in
# the app checks, and any tab can be turned back on from Tabs afterwards.
# Another coach is four lines.
MODES <- list(
  list(id = "addie", label = "Addie",
       blurb = "Attacking, rotations, defense, last 6.",
       tabs = c("attack", "rotation", "defense", "last6")),
  list(id = "sam", label = "Sam",
       blurb = "Attacking, setter, serving, serve receive, next server.",
       tabs = c("attack", "setter", "serve", "passing", "nextserver"))
)

#' The tabs a mode leaves off, which is what the browser actually stores.
mode_hidden <- function(m) {
  all_ids <- vapply(TABS, function(t) t[1], "")
  paste(setdiff(all_ids, m$tabs), collapse = ",")
}
