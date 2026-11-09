# ---------------------------------------------------------------------------
# scoutR -- opponent and self scouting off VolleyStation (.vsm) and DataVolley
# (.dvw) coded match files.
#
# Shiny port of the scout_vsm single-file tool. The panels are rendered as HTML
# strings rather than built from Shiny widgets: the tables and courts are read
# off paper as often as off a screen, and raw HTML is what keeps the print
# stylesheet, the repeating table headers and the per-shot SVG tooltips intact.
# One delegated JS click handler (www/app.js) feeds every control back in.
#
# Run:  shiny::runApp("scoutR")
# ---------------------------------------------------------------------------

library(shiny)
suppressMessages(library(data.table))

for (f in c("core.R", "tabs.R", "net.R", "qr.R", "positions.R", "next_server.R", "parse_vsm.R", "parse_dvw.R", "model.R", "svg.R",
            "tables.R", "tab_attack.R", "tab_serve.R", "tab_set.R",
            "tab_setter.R", "tab_passing.R", "tab_defense.R", "tab_rotation.R",
            "tab_last6.R", "tab_roster.R", "tab_nextserver.R", "tab_sheet.R", "plot_rotation.R", "plot_runs.R", "plot_sr_sets.R", "matchup.R",
            "tab_plays.R"))
  source(file.path("R", f))

# A merged multi-match .vsm runs well past Shiny's 5 MB default, and a
# truncated upload presents as a parsing error rather than as a size problem.
options(shiny.maxRequestSize = 300 * 1024^2)

# ---------------------------------------------------------------------------
# Version
# ---------------------------------------------------------------------------

#' A version that moves without anyone remembering to move it
#'
#' Read from git once at startup, because a number kept by hand is a number
#' that is wrong by the second week. The commit count is the part worth
#' reading, since it only goes up; the short hash is what pins a screenshot
#' from the bench to an exact state of the code. A copy without git, or
#' without git installed, still runs and just says v1.
app_version <- local({
  git <- function(...) tryCatch(suppressWarnings(
    system2("git", c(...), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  n <- git("rev-list", "--count", "HEAD")
  sha <- git("rev-parse", "--short", "HEAD")
  day <- git("log", "-1", "--format=%ad", "--date=short")
  if (!length(n) || !nzchar(n[1]))
    list(label = "v1", build = "")
  else
    list(label = sprintf("v1.%s", n[1]),
         # The corner has room for a number, not a number and a hash. The
         # hash is what pins a screenshot from the bench to a state of the
         # code, so it goes where it can be found without taking space.
         build = sprintf("%s%s", if (length(sha)) sha[1] else "",
                         if (length(day) && nzchar(day[1])) paste0(", ", day[1]) else ""))
})

# ---------------------------------------------------------------------------
# Reading one file
# ---------------------------------------------------------------------------

#' Read and finalize one match file, or return a condition
#'
#' Both formats go through here, and so does every caller: an upload, the
#' bundled sample, and the shared poller below. A file caught mid-write is
#' truncated rather than corrupt, so the caller is handed the condition and
#' decides whether to keep what it already had.
read_match_file <- function(path, name = basename(path)) {
  tryCatch({
    txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    txt <- sub("^\ufeff", "", txt)
    # .dvw is DataVolley's plain text; .vsm is JSON. Sniff the content too,
    # since a file renamed on the way out of VolleyMetrics is common.
    is_dvw <- grepl("[.]dvw$", name, ignore.case = TRUE) ||
      grepl("^\\s*\\[3DATAVOLLEYSCOUT\\]", txt)
    finalize_match(if (is_dvw) parse_dvw(txt, name) else parse_vsm(txt, name))
  }, error = function(e) e)
}

# ---------------------------------------------------------------------------
# The shared watch
# ---------------------------------------------------------------------------
# One file, one poller, however many people are looking at it. At a match the
# laptop codes and the bench reads it off iPads on the same router, so the
# alternative is N tablets costing N pollers and N parses of the same bytes on
# the one machine that is also running VolleyStation.
#
# So the watched file is a property of the app, not of a viewer. Anyone can
# start it or stop it and everyone sees the same match, which is what the room
# means by watching the game. Uploads stay per viewer: an iPad can open last
# week's file without taking the bench off the live one.
#
# An upload cannot be followed either way. Shiny copies it to a temp path, so
# the original can grow all it likes and the app never sees it.
#
# Ten polls a second while the file is moving. The stat() itself is free; what
# it costs is a Shiny timer tick, measured at about 13% of one core at this
# rate against 0.8% for the app sitting still. That is a fair price during a
# match and a silly one for an app left open overnight, so the poll drops to
# twice a second after ten seconds of nothing and picks straight back up on
# the next change. The re-parse is the same work either way: at full match
# length, 795 plays, 0.11s to read and parse, finalize included.
#
# The labelling pass after it used to cost more than the parse, and grew with
# the library: 0.13s with tonight's file alone, 1.25s with four scouting
# films open, which is the match-day setup. It relabelled every film to the
# same answers on every coded rally. Now only the file that changed is
# relabelled, measured at 0.27s with those same five files loaded.
#
# A change has to hold still for one tick before it is read. VolleyStation
# writes in bursts, and at this rate a poll lands inside a burst often rather
# than rarely, which would mean parsing half-written files all match. Waiting
# one tick costs 100ms and removes the whole class of problem.
WATCH_POLL  <- 100
WATCH_SLOW  <- 500
WATCH_QUIET <- 100L                  # ticks of no change before backing off

# `gen` counts successful parses. Sessions watch it rather than `match`,
# because a data.table that compares equal to the last one would not wake them.
# `pin` is the bench's pick: the jersey somebody on the coding laptop said is
# serving next, which every device on this router then shows. It belongs here
# rather than in a device's own options because that is the whole point of it:
# one person reads the rotation off the file they are coding and the iPads
# stop guessing. Empty means nobody has said.
LIVE <- reactiveValues(path = "", name = "", at = "", match = NULL, gen = 0L,
                       pin = "", pin_at = "")

# Who this R is. A page that reconnects to a different process has a screen
# full of the old one's numbers and no way to know: on a restart the tab sat
# there showing a live clock from a server that had never seen a file. The
# page compares this with what it was given when it loaded, and reloads if it
# has changed, which is the only way back to numbers that are true.
BOOT_ID <- paste0(Sys.getpid(), "-", as.integer(Sys.time()))

# ---------------------------------------------------------------------------
# What belongs to everyone, and what belongs to a device
# ---------------------------------------------------------------------------
# Two kinds of setting, and putting one in the wrong place is a bug either
# way. Which tabs a coach wants is theirs: it lives in their browser, and two
# iPads watching the same match can show different things. Who plays where is
# not theirs. A correction made on the laptop is a correction to the match,
# so it has to reach every screen already looking at it rather than waiting
# for each one to be reloaded.
#
# So the roster sits here, beside the watch, and sessions follow `gen` the
# same way. The file on disk is what survives a restart; this is what carries
# a change across the room.
ROSTER <- reactiveValues(ov = read_positions(), gen = 0L)

# The files that are loaded. App scope for the same reason as the watch and
# the roster: the laptop loads the opponent's films before a match and every
# iPad on the bench is meant to be looking at them. Held per session, which
# is where this started, the films existed only in the browser that uploaded
# them and the tablets saw the live file and nothing else.
#
# `gen` counts changes. Sessions mirror this into their own copy rather than
# reading it directly, so the forty-odd places that already say S$matches
# keep working and there is one place where sharing can go wrong instead of
# forty.
LIB <- reactiveValues(matches = list(), focus_name = "", focus = list(),
                      gen = 0L)

#' Order, label and focus whatever is loaded, once for everyone
#'
#' Was per session, which meant this ran once per connected tablet and each
#' one kept its own answer. It is a property of the files, so it happens here
#' and the result is broadcast.
lib_settle <- function(only = NULL) {
  if (!length(LIB$matches)) {
    LIB$gen <- LIB$gen + 1L
    return(invisible(FALSE))
  }
  # Re-applied every time: a live re-parse rebuilds the plays from the file,
  # which would otherwise undo every roster correction mid-match.
  ms <- apply_positions(LIB$matches, ROSTER$ov)
  ms <- ms[order(vapply(ms, function(m) paste0(m$date %||% "", "|", m$file_name), ""))]
  # `only` on the live path. A rally landing in tonight's file changes
  # tonight's file and nothing else, and relabelling four scouting films to
  # the same answers cost about a second of every rally.
  ms <- classify_systems(ms, only)
  ms <- add_season_codes(ms, only)
  LIB$matches <- ms
  idx <- team_index(ms)
  # The default is the team appearing in the most files, ties breaking
  # alphabetically. That is right until a scouting library is loaded: three
  # films of the opponent against one match of ours and the opponent is in
  # all four, so the app would decide we are Grand Canyon. A remembered
  # choice therefore wins over the count.
  if (!nzchar(LIB$focus_name) || !(LIB$focus_name %in% idx$name)) {
    saved <- read_our_team()
    LIB$focus_name <- if (nzchar(saved) && saved %in% idx$name) saved else idx$name[1]
  }
  LIB$focus <- focus_sides(ms, LIB$focus_name)
  LIB$gen <- LIB$gen + 1L
  invisible(TRUE)
}

#' Put one parsed match into the library
lib_add <- function(m) {
  if (is.null(m)) return(invisible(FALSE))
  LIB$matches[[m$match_id]] <- m
  invisible(TRUE)
}

local({
  w_sig <- ""        # the file as it was when last parsed
  w_seen <- ""       # the file as it looked on the previous tick
  w_idle <- 0L

  # domain = NULL: this observer belongs to the app, not to whoever happened
  # to press Watch, so it keeps running after that tab closes.
  observe({
    path <- LIVE$path
    if (!nzchar(path)) { w_sig <<- ""; w_seen <<- ""; w_idle <<- 0L; return() }
    sig <- file_sig(path)                       # "" if gone or briefly locked
    changed <- nzchar(sig) && !identical(sig, w_sig)
    w_idle <<- if (changed) 0L else w_idle + 1L
    # Scheduled after the stat, not before it, so the tick that confirms a
    # change is always a fast one. Otherwise the first touch after a timeout
    # would be read at the slow cadence it arrived on.
    invalidateLater(if (w_idle > WATCH_QUIET) WATCH_SLOW else WATCH_POLL,
                    session = NULL)
    if (!changed) return()
    # Seen once but not twice: a write is in progress. Come back in a tick.
    if (!identical(sig, w_seen)) { w_seen <<- sig; return() }
    m <- read_match_file(path, isolate(LIVE$name))
    # The signature only moves on a parse that landed. A read caught mid-write
    # otherwise consumes the change and the new rallies wait for the next one.
    if (inherits(m, "condition")) return()
    w_sig <<- sig
    LIVE$match <- m
    LIVE$at <- format(Sys.time(), "%H:%M:%S")
    lib_add(m)
    lib_settle(only = m$match_id)
    LIVE$gen <- LIVE$gen + 1L
  }, domain = NULL)
})

DEFAULT_OPTS <- list(
  # "auto" draws arrows while they are readable and the landing grid when
  # they are not. Tendency lines are off: they are a summary drawn over the
  # evidence, and they were the only legible thing on a team-sized chart,
  # which is a sign of covering a mess rather than showing anything.
  aView = "auto", aBins = 3, aColor = "volume", aIncErr = TRUE, tend = FALSE,
  sView = "auto", sBins = 3, srvType = "all", sPass = FALSE, charts = TRUE,
  eView = "points", eBins = 3, setSetter = "", setZones = character(),
  setterWho = "main", setterEx = character(), lastN = 6,
  mono = FALSE, phases = character(), sys = character(), showshare = FALSE,
  pair = TRUE, pinServer = "", nsShare = FALSE, blkType = "all", defTouch = FALSE, defWho = "", aWho = "", aCall = "", fit = FALSE,
  # The printed sheet: which one, and about whom. Blank means the opponent if
  # the files name one, and our own team otherwise.
  sheet = "attackers", sheetTeam = "", sheetPick = character()
)

# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------

# Stamp the static assets with their own modification time. Shiny serves www/
# with a Last-Modified header and no Cache-Control, so a browser is free to
# keep serving an old stylesheet after an edit -- which it did, and the app
# then looks broken in a way that has nothing to do with the code. The stamp
# changes whenever the file does, so the browser cannot reuse a stale copy.
asset <- function(f) {
  p <- file.path("www", f)
  if (!file.exists(p)) return(f)
  sprintf("%s?v=%d", f, as.integer(file.info(p)$mtime))
}

ui <- fluidPage(
  tags$head(
    tags$title("Cal Poly Scout App"),
    tags$link(rel = "stylesheet", href = asset("styles.css")),
    tags$script(src = asset("app.js"))
  ),
  tags$header(
    class = "appbar",
    # The brand doubles as the way back. Loading one file and then wanting a
    # different one is the common case, and the top left corner is where
    # everyone presses to go home.
    tags$button(class = "brand", `data-home` = "1", type = "button",
        title = "Start over",
        # The Mustangs primary mark, full colour, which the athletics brand
        # guide wants on a light background. The header is white, so this is
        # the version with the most contrast, which is what the guide asks
        # for. Served at twice the drawn size so it stays sharp on a retina
        # iPad, and never recoloured or rotated.
        tags$img(class = "mark", src = asset("cp-mark.png"),
                 srcset = paste0(asset("cp-mark.png"), " 1x, ",
                                 asset("cp-mark@2x.png"), " 2x"),
                 alt = "Cal Poly Mustangs"),
        h1(HTML("Cal Poly <span>Scout</span>")),
        span(class = "v", title = app_version$build, app_version$label)),
    div(class = "uploadwrap", style = "min-width:260px",
        uiOutput("uploader", inline = TRUE)),
    div(class = "spacer"),
    uiOutput("focus_pick", inline = TRUE),
    uiOutput("header_tools", inline = TRUE),
    # The light/dark button used to sit here and wrapped onto a line of its
    # own under the brand, because this row is already full of the file
    # controls. It is on the view strip below with the other page-wide
    # switches, where there is room for it.
    # The tablet-only Tools button that used to live here is gone. It folded
    # the whole strip away, which on a tablet took Detail and Simplify with
    # it -- the two a bench actually presses -- and it shared its name with
    # the Tools menu on the strip itself. One control, one name: the menu
    # below now does this job at every width.
  ),
  uiOutput("body")
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------

server <- function(input, output, session) {

  # A dropped websocket must not end the match. Shiny's own answer to one is
  # to grey the page out and stop, which on a bench is indistinguishable from
  # the app having died, and it happened on a laptop whose R process was
  # alive and listening the whole time: 46 seconds of CPU, no error in the
  # log, a page that had simply stopped talking to it.
  #
  # "force" rather than TRUE: TRUE only takes effect behind Shiny Server Pro
  # or Connect, which this is not. The session is held open for a short
  # window so the browser can pick the same one up again, filters, tab and
  # all. If it cannot, app.js reloads the page, and because the files, the
  # watch and the roster all live at app scope, a reload costs a coach their
  # scroll position and nothing else.
  session$allowReconnect("force")

  # Sent on every connect, including a reconnect. Same R, same id, nothing
  # happens; a new R and the page reloads itself.
  session$sendCustomMessage("scoutr-boot", BOOT_ID)

  # The coding laptop sends its picks without being asked. A page that came
  # in on the loopback address is open on the machine running the app, which
  # is the machine the match is being coded on: the one device whose pick the
  # iPads should follow. A tablet reaches the same app over the router and
  # keeps its own pick, as before. Nothing else about it changes, the chip
  # included, so pressing it here still turns the sending off.
  own_device <- is_loopback(session$request$REMOTE_ADDR)
  opts0 <- DEFAULT_OPTS
  if (own_device) opts0$nsShare <- TRUE

  S <- reactiveValues(
    matches = list(), focus_name = "", focus = list(),
    sel = list(matches = character(), sets = integer(), players = integer(),
               rots = character(), passers = integer()),
    o = opts0, tab = "attack", errors = character(), warnings = character(),
    live_id = "", printall = FALSE
  )

  # ------------------------------------------------------------ file intake

  # One file input, always in the DOM. On the opening screen it is visually
  # hidden and the drop zone forwards to it; once files are loaded it becomes
  # the way to add more. Hidden with the clip pattern rather than display:none,
  # because a display:none input cannot be opened with .click().
  output$uploader <- renderUI(
    div(class = if (length(S$matches)) "" else "upload-quiet",
        fileInput("files", NULL, multiple = TRUE,
                  accept = c(".vsm", ".dvw", ".json"),
                  placeholder = "Add .vsm / .dvw files", width = "100%"))
  )

  # The bundled sample is loaded only on request, never on startup. One of the
  # two files under data/ is a generated fixture: it exists so the coordinate
  # charts have something to draw, and a number read off it would be a number
  # about nothing. Making it opt-in, and banner-ing it once loaded, is what
  # keeps that distinction visible.
  # Only the .vsm. data/ also holds the .dvw it was generated from, and loading
  # both would pool one match with a copy of itself -- every total doubled,
  # every rate unchanged, which is exactly the kind of wrong that looks right.
  # tests/verify.R loads both on purpose, to exercise each parser.
  observeEvent(input$load_sample, {
    f <- Sys.glob(file.path("data", "fixture_coords.vsm"))
    if (!length(f)) {
      S$errors <- "data/fixture_coords.vsm not found. Generate it with: Rscript data-raw/make_fixture.R data/sample_match.dvw data/fixture_coords.vsm"
      return()
    }
    ingest(data.frame(name = basename(f), datapath = f, stringsAsFactors = FALSE),
           sample = TRUE)
  })

  observeEvent(input$files, ingest(input$files))

  # ---- following the shared watch -------------------------------------
  # The poller lives at app scope; a session only says which file to follow
  # and takes what comes back.

  observeEvent(input$watch_go, {
    p <- trimws(input$watch_path %||% "")
    p <- gsub('^"|"$', "", p)                     # pasted paths arrive quoted
    if (!nzchar(p)) return()
    if (!file.exists(p)) {
      S$errors <- sprintf("No file at %s", p)
      return()
    }
    # Arm the watch only once the file has parsed. A path that is not a match
    # file should say so and stay off, rather than everyone else's screen
    # being handed a file the app cannot read.
    m <- read_match_file(p)
    if (inherits(m, "condition")) {
      S$errors <- conditionMessage(m)
      return()
    }
    S$errors <- character()
    LIVE$name <- basename(p)
    LIVE$path <- p
    LIVE$match <- m
    LIVE$at <- format(Sys.time(), "%H:%M:%S")
    LIVE$gen <- LIVE$gen + 1L
  })

  observeEvent(input$watch_stop, {
    LIVE$path <- ""; LIVE$at <- ""
  })

  # Back to the opening screen, with nothing loaded. The watch stops too: it
  # is app-wide, so leaving it on would re-adopt the match on its next
  # refresh and the button would look broken. That does mean a tablet going
  # home takes the bench's feed with it, which is why it asks first.
  observeEvent(input$js_home, {
    LIVE$path <- ""; LIVE$at <- ""; LIVE$name <- ""; LIVE$match <- NULL
    LIB$matches <- list(); LIB$focus_name <- ""; LIB$focus <- list()
    LIB$gen <- LIB$gen + 1L
    S$matches <- list()
    S$focus_name <- ""; S$focus <- list()
    S$sel <- list(matches = character(), sets = integer(), players = integer(),
                  rots = character(), passers = integer())
    # Starting over is about the files, not about which device this is.
    S$o <- opts0
    S$tab <- "attack"
    S$errors <- character(); S$warnings <- character()
  })

  # Every change to the library, and once on connect, so a tablet that joins
  # at the end of the second set has the films and the match already.
  observeEvent(LIB$gen, {
    S$matches <- LIB$matches
    S$focus_name <- LIB$focus_name
    S$focus <- LIB$focus
  }, ignoreInit = FALSE)

  observeEvent(LIVE$gen, {
    m <- LIVE$match
    if (!is.null(m)) S$live_id <- m$match_id
  }, ignoreInit = FALSE)

  # Stopping the watch does not unload the file, but it does stop it being
  # tonight's match, so it drops back to being one more file on the shelf.
  observeEvent(LIVE$path, {
    if (!nzchar(LIVE$path)) S$live_id <- ""
  }, ignoreInit = TRUE)

  # `keep_view` is set on a live refresh. A re-parse every few seconds must not
  # reset the focus team or clear the player chips, or the rail resets itself
  # out from under whoever is reading it mid-rally.
  # Order, label and focus whatever is now loaded. Called after an upload and
  # after every live refresh, so it has to be safe to run ten times a minute.
  # The ordering and focus pass lives at app scope now; this only carries
  # the one piece that is the viewer's own.
  settle <- function(keep_view = FALSE) {
    lib_settle()
    if (!keep_view) S$sel$players <- integer()
    invisible(length(LIB$matches) > 0L)
  }

  ingest <- function(files, sample = FALSE, keep_view = FALSE) {
    errs <- character(); warns <- character(); got <- 0L
    for (i in seq_len(nrow(files))) {
      m <- read_match_file(files$datapath[i], files$name[i])
      # A file caught mid-write is truncated, not corrupt. Keep the last good
      # parse and try again on the next poll rather than blanking the screen.
      if (inherits(m, "condition")) {
        errs <- c(errs, conditionMessage(m))
        next
      }
      warns <- c(warns, m$warnings)
      if (!nrow(m$plays))
        warns <- c(warns, sprintf("%s: loaded, no coded rallies yet.", files$name[i]))
      lib_add(m)
      got <- got + 1L
    }
    # Mid-match, a torn read is routine and self-correcting. Painting its error
    # over a screen that still holds the last good parse would mean a banner
    # flashing every few seconds for something nobody can act on.
    if (!keep_view || !length(LIB$matches)) S$errors <- errs
    settle(keep_view)
    if (sample)
      warns <- c("Bundled sample loaded. fixture_coords.vsm is SYNTHETIC, its events are real but its coordinates are generated, so read it as a demonstration of the charts, never as a measurement.",
                 warns)
    S$warnings <- unique(warns)
    invisible(got > 0L)
  }

  # ------------------------------------------------------- control handlers

  observeEvent(input$js_tab, S$tab <- input$js_tab$tab)

  observeEvent(input$js_opt, {
    k <- input$js_opt$key; v <- input$js_opt$val
    # Who is on the printed sheet is a set, not a setting: a chip adds a
    # player or takes her off again, and an empty value clears the lot back
    # to whoever charted the most. Kept here rather than given its own
    # message because it is still one chip posting one value.
    if (identical(k, "sheetPick")) {
      cur <- as.character(S$o$sheetPick %||% character())
      S$o$sheetPick <- if (!nzchar(v)) character()
                       else if (v %in% cur) setdiff(cur, v)
                       else c(cur, v)
      return()
    }
    v <- if (identical(v, "true")) TRUE else if (identical(v, "false")) FALSE
         else if (!is.na(suppressWarnings(as.numeric(v))) && nzchar(v)) as.numeric(v)
         else v
    S$o[[k]] <- v
    # The coding laptop's picks go to every device. It is the same click as
    # anyone else's pick, with this device saying it speaks for the room, so
    # there is nothing extra to remember to press between rallies.
    if (identical(k, "pinServer") && isTRUE(S$o$nsShare)) {
      LIVE$pin <- as.character(v)
      LIVE$pin_at <- format(Sys.time(), "%H:%M:%S")
    }
    # Turning it on sends what this device is already showing, so the iPads
    # do not sit on the match's guess until the next pick.
    if (identical(k, "nsShare")) {
      if (isTRUE(v)) {
        LIVE$pin <- as.character(S$o$pinServer %||% "")
        LIVE$pin_at <- format(Sys.time(), "%H:%M:%S")
      } else {
        LIVE$pin <- ""; LIVE$pin_at <- ""
      }
    }
  })

  # team|jersey|position, with an empty position meaning "back to the file"
  observeEvent(input$js_pos, {
    parts <- strsplit(input$js_pos$val, "|", fixed = TRUE)[[1]]
    if (length(parts) < 2) return()
    team <- parts[1]; num <- parts[2]
    pos <- if (length(parts) >= 3) parts[3] else ""
    ov <- set_position(ROSTER$ov, team, num, pos)
    # To disk first. A correction that reached the screens but not the file
    # would come back wrong after the next restart, which is worse than one
    # that never appeared to take.
    saved <- tryCatch(write_positions(ov), error = function(e) {
      S$errors <- sprintf("Could not save positions: %s", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(saved)) return()
    ROSTER$ov <- ov
    ROSTER$gen <- ROSTER$gen + 1L
  })

  # Every session re-settles when the roster changes, including the one that
  # made the change, so a correction on the laptop lands on the bench iPads
  # without anyone reloading.
  observeEvent(ROSTER$gen, {
    if (!length(S$matches)) return()
    settle(keep_view = TRUE)
  }, ignoreInit = TRUE)

  observeEvent(input$js_sel, {
    k <- input$js_sel$key; v <- input$js_sel$val
    if (k %in% c("phases", "sys")) {
      cur <- S$o[[k]]
      S$o[[k]] <- if (v %in% cur) setdiff(cur, v) else c(cur, v)
      return()
    }
    cur <- S$sel[[k]]
    v2 <- if (k %in% c("sets", "players", "passers")) as.integer(v) else v
    S$sel[[k]] <- if (v2 %in% cur) setdiff(cur, v2) else c(cur, v2)
  })

  observeEvent(input$js_clear, {
    k <- input$js_clear$key
    if (k %in% c("phases", "sys")) S$o[[k]] <- character()
    else S$sel[[k]] <- if (k %in% c("sets", "players", "passers")) integer() else character()
  })

  observeEvent(input$js_match, {
    id <- input$js_match$val
    cur <- S$sel$matches
    # "nothing selected" means "all on", so the first click has to materialise
    # the full set before removing one from it
    if (!length(cur)) cur <- names(S$matches)
    cur <- if (id %in% cur) setdiff(cur, id) else c(cur, id)
    if (length(cur) == length(S$matches)) cur <- character()
    S$sel$matches <- cur
  })

  observeEvent(input$js_side, {
    LIB$focus[[input$js_side$id]] <- input$js_side$val
    LIB$gen <- LIB$gen + 1L
    S$focus[[input$js_side$id]] <- input$js_side$val
    S$sel$players <- integer()
  })

  observeEvent(input$js_setx, {
    v <- input$js_setx$val; cur <- S$o$setterEx
    S$o$setterEx <- if (v %in% cur) setdiff(cur, v) else c(cur, v)
  })

  observeEvent(input$js_zone, {
    v <- input$js_zone$val; cur <- S$o$setZones
    S$o$setZones <- if (v %in% cur) setdiff(cur, v) else c(cur, v)
  })
  observeEvent(input$js_zoneclear, S$o$setZones <- character())

  observeEvent(input$focus_team, {
    req(input$focus_team)
    # Written down, so loading the opponent's films later cannot move it.
    tryCatch(write_our_team(input$focus_team), error = function(e) NULL)
    LIB$focus_name <- input$focus_team
    LIB$focus <- focus_sides(LIB$matches, input$focus_team)
    LIB$gen <- LIB$gen + 1L
    S$focus_name <- input$focus_team
    S$focus <- focus_sides(S$matches, input$focus_team)
    S$sel$players <- integer()
  })

  # ------------------------------------------------------------- reactives

  # ---- what each tab is allowed to see --------------------------------
  # Scouting files are loaded before a match so the Next server tab has a
  # history to read: where their #12 serves, which of their passers to go
  # at. Every other tab is about the match being played, and pooling last
  # month's film into tonight's hitting percentage would be wrong in the
  # quiet way, producing a number that looks like tonight and is not.
  #
  # So once a file is being followed, everything except Next server is
  # scoped to it. Picking matches by hand in the rail overrides this: an
  # explicit choice is an explicit choice.
  sel_live <- reactive({
    sel <- S$sel
    if (length(sel$matches)) return(sel)
    id <- S$live_id
    if (!nzchar(id) || !(id %in% names(S$matches))) return(sel)
    sel$matches <- id
    sel
  })

  F <- reactive(focus_plays(S$matches, sel_live(), S$focus))
  F_nosys <- reactive(focus_plays(S$matches, sel_live(), S$focus, ignore_sys = TRUE))
  coords_ok <- reactive(coords_available(S$matches, sel_live()))

  # ------------------------------------------------------------------- body

  output$body <- renderUI({
    if (!length(S$matches)) return(intro_ui(S$errors))
    div(
      if (isTRUE(S$o$showshare)) div(class = "sharebar", uiOutput("share")) else NULL,
      div(class = "wrap",
        tags$aside(class = "rail", uiOutput("rail")),
        tags$main(class = "panel",
                  # The bar that stays at the top of the screen. The clock is
                  # its own output so that a rally landing in the live file
                  # redraws six characters rather than the whole tab bar
                  # under a coach's finger.
                  div(class = "topbar", uiOutput("tabbar"),
                      uiOutput("tablive", inline = TRUE)),
                  uiOutput("panel"))))
  })

  output$focus_pick <- renderUI({
    idx <- team_index(S$matches)
    if (!nrow(idx)) return(NULL)
    tagList(
      tags$label("Our team"),
      tags$select(id = "focus_team", class = "shiny-input-select",
                  onchange = "Shiny.setInputValue('focus_team', this.value)",
                  lapply(seq_len(nrow(idx)), function(i)
                    tags$option(value = idx$name[i],
                                selected = if (identical(idx$name[i], S$focus_name)) "selected",
                                sprintf("%s · %s/%s files", idx$name[i], idx$files[i],
                                        length(S$matches)))))
    )
  })

  # The address to hand a tablet, with a code to point it at. Built from the
  # port this browser connected on and the host names this machine answers
  # to, never from the browser's own address: on the laptop that reads
  # localhost, which is no use to anyone else in the gym.
  share_urls <- reactive({
    port <- session$clientData$url_port
    if (is.null(port) || !nzchar(as.character(port))) port <- "7815"
    lan_urls(port)
  })

  output$share <- renderUI({
    u <- share_urls()
    if (!length(u)) return(div(class = "share",
      div(class = "sharenote", "No network address. Check the laptop is on the router.")))
    div(class = "share",
        HTML(qr_svg(u[1], px = 150, alt = paste("QR code for", u[1]))),
        div(class = "sharetxt",
            div(class = "sharelbl", "Point an iPad at this"),
            div(class = "shareurl", u[1]),
            if (length(u) > 1)
              div(class = "sharealt", sprintf("or type %s", u[2])) else NULL))
  })

  output$header_tools <- renderUI({
    if (!length(S$matches)) return(NULL)
    tagList(
      # Outside the fold. A frozen feed is the one thing worth seeing on a
      # tablet without asking for it, and Filters is how the rail is reached
      # once the rail itself is off screen.
      # The watch is app-wide, so the badge names the file: on a tablet across
      # the gym, "Live" alone does not say live off what.
      if (nzchar(LIVE$path))
        div(class = "livebox", title = LIVE$path,
            span(class = "dot"),
            span(class = "lbl", sprintf("Live %s", LIVE$at)),
            span(class = "who", LIVE$name),
            actionButton("watch_stop", "Stop", class = "chip ghost")) else NULL,
      # The same control as the opening screen, because the order of a match
      # day is load the scouting files, then start following tonight's. Once
      # a file is loaded the opening screen is gone, and with it the only way
      # to point the watch at a different file. The two never render at the
      # same time, so they can share their ids and their observers.
      if (!nzchar(LIVE$path))
        div(class = "watchrow tight",
            textInput("watch_path", NULL, width = "260px",
                      placeholder = "path of the file being coded"),
            actionButton("watch_go", "Watch", class = "chip")) else NULL,
      # What is left on the top strip: the things that act on the whole page.
      #
      # The two that confused a bench have moved to where they act. How many
      # tabs is a question about the tab bar, so it is asked on the tab bar,
      # by a button the browser writes there -- it was already the browser's
      # question, since the choice never reaches the server. How much inside
      # a tab is a question about the panel, so it is asked in the panel's
      # own heading, beside the title it expands. Neither needed a name on
      # this strip once it sat next to the thing it changes.
      #
      # Mono is gone. It set a print colour profile from a row a coach reads
      # between rallies, and Print itself is two controls away in Share.
      tags$button(class = "chip railbtn", `data-rail` = "1", "Filters"),
      # Only where there are two sides to show. On Rotations and Defense
      # both teams are already on the screen.
      if (S$tab %in% PAIRED_TABS)
        tags$button(class = "chip", `data-o` = "pair",
                    `data-v` = if (isTRUE(S$o$pair)) "false" else "true",
                    if (isTRUE(S$o$pair)) "One team" else "Both teams") else NULL,
      # Only while both teams are up, because it is about what the two
      # columns cost in height. Per device, like the other view switches:
      # the laptop at the scorer's table and an iPad on the bench are not
      # the same amount of screen.
      if (S$tab %in% PAIRED_TABS && isTRUE(S$o$pair))
        tags$button(class = paste("chip", if (isTRUE(S$o$fit)) "on" else ""),
                    `data-o` = "fit",
                    `data-v` = if (isTRUE(S$o$fit)) "false" else "true",
                    "Fit to screen") else NULL,
      tags$button(class = "chip themetog", `data-theme-toggle` = "1",
                  type = "button", title = "Light or dark",
                  `aria-label` = "Switch between light and dark",
                  span(class = "themeicon", `aria-hidden` = "true", "")),
      # Getting the numbers off this screen and onto something else: a
      # tablet, a printer, a spreadsheet. Opened after the match, or before
      # it, and left alone during. The class names still say "tools" because
      # that is the mechanism underneath; the label is what a coach reads.
      div(class = "toolset",
        tags$button(class = "chip toolsbtn", `data-tools` = "1",
                    type = "button", `aria-expanded` = "false", "Share"),
        div(class = "toolmore",
          tags$button(class = "chip", `data-o` = "showshare",
                      `data-v` = if (isTRUE(S$o$showshare)) "false" else "true",
                      if (isTRUE(S$o$showshare)) "Hide code" else "Connect"),
          tags$button(class = "chip", onclick = "window.print()", "Print"),
          tags$button(class = "chip", `data-printall` = "1", type = "button",
                      title = "Every tab, one page break between each",
                      "Print all tabs"),
          downloadButton("csv", "CSV", class = "chip")
        )
      )
    )
  })

  # The live clock is repeated here, not moved. On a laptop it belongs in the
  # header beside the file it names; on a tablet the header scrolls away and
  # this is the copy that stays in view. The stylesheet shows one or the
  # other, never both.
  output$tablive <- renderUI({
    if (!nzchar(LIVE$path)) return(NULL)
    HTML(sprintf('<span class="tablive" title="%s"><span class="dot"></span>Live %s</span>',
                 esc(LIVE$path), esc(LIVE$at)))
  })

  output$tabbar <- renderUI(HTML(paste0(paste0(vapply(TABS, function(t)
    sprintf('<button class="tab %s" data-tab="%s">%s</button>',
            if (identical(S$tab, t[1])) "on" else "", t[1], t[2]), ""),
    collapse = "")) |>
      (\(x) sprintf('<div class="tabs">%s</div>', x))()))

  output$rail <- renderUI(HTML(rail_html(S)))
  # Shiny stops rendering an output whose element is hidden, and below the
  # tablet breakpoint the rail is display:none until someone presses Filters.
  # Left to itself that means the rail is never built on a tablet, so the
  # button opens an empty panel. The cost of keeping it current is one small
  # block of HTML.
  outputOptions(output, "rail", suspendWhenHidden = FALSE)

  # One team's plays through one tab. Called once for us and once for them,
  # so the two columns can only differ by their input. The tab is an argument
  # rather than S$tab because Print all tabs builds every one of them while
  # the app is still sitting on whichever tab the coach left it on.
  one_side <- function(P, o, tb, sys_rows = NULL) {
    if (tb == "attack")       tab_attack(P, o, coords_ok())
    else if (tb == "serve")   tab_serve(P, o, coords_ok())
    else if (tb == "setter")  tab_setter(P, o, coords_ok())
    else if (tb == "passing") tab_passing(P, o, coords_ok(), sys_rows = sys_rows)
    # the rotation chips are dropped for this tab: it compares the six
    # against each other, so filtering to one would empty it
    else if (tb == "last6")   tab_last6(P, o)
  }

  # One tab's HTML, built from its id rather than from whichever tab is
  # showing, because Print all tabs asks for every one of them in a single
  # render and the panel is no longer the only caller.
  build_tab <- function(tb, o) {
    tryCatch({
      if (tb %in% PAIRED_TABS) {
        ours <- one_side(F(), o, tb,
                         sys_rows = system_card(F_nosys(),
                                                convert_rallies(S$matches, sel_live(), S$focus)))
        if (!isTRUE(o$pair)) ours
        # The opponent's own plays, read in their own frame: their attacks
        # from their side, not mirrored into ours. Mirroring is for the
        # Defense tab, where the question is what we see coming.
        else two_up(ours, one_side(opponent_plays(S$matches, sel_live(), S$focus), o, tb),
                    side_labels(S)$us, side_labels(S)$them, fit = isTRUE(o$fit))
      }
      else if (tb == "nextserver") {
        # The two halves of this tab come from different places on purpose.
        # Who serves next is a fact about the match being played, so it is
        # read from the live file alone, and from both sides, since it is
        # not a fact about whichever team is in focus. What that player
        # does with the serve is a tendency, so it reads everything loaded,
        # which is why the scouting files were loaded in the first place.
        ns <- next_server(all_plays(S$matches, sel_live()))
        ours <- !is.null(ns) && !is.na(ns$side) &&
          any(vapply(S$matches, function(m)
            identical(S$focus[[m$match_id]], ns$side), TRUE))
        # Every file against tonight's opponent, and no others. A scouting
        # library holds several teams, and more history is only better when
        # it is history of the same people.
        # By team name, not through the focus team. A scouting film is the
        # opponent playing somebody else, with us not in it at all, so
        # asking for "our opponent in that file" finds nothing and throws
        # away the whole library.
        opp_name <- live_opponent(LIVE$match, S$focus, S$focus_name)
        sel_hist <- if (length(S$sel$matches)) S$sel
                    else sel_with_team(S$matches, S$sel, opp_name)
        tab_nextserver(focus_plays(S$matches, sel_live(), S$focus),
                       team_plays(S$matches, sel_hist, opp_name), ns, o,
                       coords_available(S$matches, sel_hist), side_labels(S), ours,
                       n_files = if (length(sel_hist$matches)) length(sel_hist$matches)
                                 else length(S$matches),
                       live_only = nzchar(LIVE$path) && !length(S$sel$matches),
                       opponent = opp_name, live_id = S$live_id %||% "",
                       shared = LIVE$pin, shared_at = LIVE$pin_at,
                       # Every player on both teams, so the picker is a
                       # roster before the first serve rather than a row of
                       # whoever has already served.
                       PT = position_table(S$matches, ROSTER$ov),
                       us_name = S$focus_name,
                       matchup = local({
                         # Where the two rotations stand for the rally about
                         # to be played, and what that pairing has done. The
                         # last rally's state stepped by how it went: the
                         # receiving side rotates when it wins.
                         ru <- rally_outcomes(S$matches, sel_live(), S$focus)
                         rt <- rally_outcomes(S$matches, sel_live(), S$focus,
                                              opp = TRUE)
                         if (!nrow(ru)) "" else {
                           data.table::setorder(ru, match_id, set_no, rally_no)
                           data.table::setorder(rt, match_id, set_no, rally_no)
                           i <- nrow(ru)
                           nx <- matchup_next(ru$rot[i], rt$rot[i],
                                              isTRUE(ru$served[i]))
                           st <- if (is.null(nx)) NULL
                                 else if (isTRUE(ru$won[i])) nx$we_win else nx$they_win
                           if (is.null(st)) "" else {
                             Fp <- focus_plays(S$matches, sel_live(), S$focus)
                             Op <- opponent_plays(S$matches, sel_live(), S$focus)
                             lu <- function(d, cols) {
                               if (!nrow(d)) return(NULL)
                               as.integer(unlist(d[nrow(d), cols, with = FALSE]))
                             }
                             matchup_card(st$ours, st$theirs, st$we_serve,
                                          matchup_history(ru, rt),
                                          lu(Fp, paste0("lu", 1:6)),
                                          lu(Op, paste0("lu", 1:6)))
                           }
                         }
                       }))
      }
      else if (tb == "sheet") {
        # Every play in the files, both sides: a scout sheet is usually about
        # the other team, so it cannot be built from the focus team's rows.
        tab_sheet(all_plays(S$matches, sel_live()), o, coords_ok(),
                  focus_name = S$focus_name,
                  opponent = live_opponent(LIVE$match, S$focus, S$focus_name))
      }
      else if (tb == "roster")
        tab_roster(position_table(S$matches, ROSTER$ov), S$focus_name)
      else if (tb == "defense") {
        tab_defense(F(), opponent_plays(S$matches, sel_live(), S$focus),
                    convert_rallies(S$matches, sel_live(), S$focus), o, coords_ok())
      }
      else if (tb == "rotation") {
        sel_all <- sel_live(); sel_all$rots <- character()
        # an opponent play already carries the opponent's own rotation in
        # `rot`; `opp_rot` on it is ours
        Op <- opponent_plays(S$matches, sel_all, S$focus)
        tab_rotation(rally_outcomes(S$matches, sel_all, S$focus),
                     focus_plays(S$matches, sel_all, S$focus),
                     rally_outcomes(S$matches, sel_all, S$focus, opp = TRUE),
                     Op, o,
                     live = nzchar(LIVE$path) && !length(S$sel$matches),
                     file_label = local({
                       ids <- if (length(sel_all$matches)) sel_all$matches
                              else names(S$matches)
                       m <- S$matches[[utils::tail(ids, 1)]]
                       if (is.null(m)) "" else m$file_name
                     }),
                     n_files = length(if (length(sel_all$matches)) sel_all$matches
                                      else names(S$matches)))
      }
      else tab_plays(F(), o)
    }, error = function(e)
      empty(sprintf("Nothing coded yet on this tab. It fills in as the match is scouted. (%s)",
                    esc(conditionMessage(e)))))
  }

  # Every tab on paper in one pass. A staff that wants the whole book before
  # a match was pressing Print eleven times and collating it by hand. Plays
  # is left out on purpose: it is the export tab, it can run to thousands of
  # rows, and CSV is the way that data is meant to leave.
  PRINTALL_SKIP <- c("plays")
  printall_html <- function(o) {
    ts <- Filter(function(t) !(t[1] %in% PRINTALL_SKIP), TABS)
    paste0(vapply(seq_along(ts), function(i) {
      t <- ts[[i]]
      # No heading of its own: every tab already opens with its own name and
      # the count behind it, and a second one printed above that is a line
      # of paper spent saying the same word twice.
      sprintf('<section class="printtab%s" data-printtab="%s">%s</section>',
              if (i == 1L) " first" else "", t[1],
              paste0(build_tab(t[1], o), collapse = ""))
    }, ""), collapse = "")
  }

  output$panel <- renderUI({
    o <- S$o
    body <- if (isTRUE(S$printall)) printall_html(o) else build_tab(S$tab, o)
    HTML(paste0(coverage_warning(S), body))
  })

  # The browser asks for the whole book and then watches the page for it.
  # Nothing is sent back from here: the panel arriving is the signal, and
  # the dialog is opened by the browser once the sections are on screen.
  observeEvent(input$printall, S$printall <- TRUE)
  # Dialog closed, printed or cancelled. The screen goes back to one tab.
  observeEvent(input$printall_done, S$printall <- FALSE)

  output$csv <- downloadHandler(
    filename = function()
      sprintf("scoutR_%s_%s.csv", gsub("[^A-Za-z0-9]+", "-", S$focus_name),
              format(Sys.Date(), "%Y%m%d")),
    content = function(path) {
      rows <- F()
      keep <- intersect(CSV_COLS, names(rows))
      data.table::fwrite(rows[, keep, with = FALSE], path)
    }
  )
}

# ---------------------------------------------------------------------------
# Static chrome
# ---------------------------------------------------------------------------

#' The opening screen: a title and somewhere to put the files.
#'
#' The drop zone is not its own file input -- there is one `fileInput` in the
#' header and this forwards to it -- because two inputs sharing an id is how
#' uploads start going to the wrong one.
intro_ui <- function(errors) {
  div(id = "intro",
      h2("Cal Poly Scout App"),
      div(class = "lede", "Opponent & self scout"),
      div(class = "byline", "Andrew King"),
      div(class = "affil", "Statistics & Data Science, Cal Poly"),
      # Two slots, in the order a match day happens, because the two kinds of
      # file are treated differently and guessing which is which from a
      # single drop zone is how they end up pooled.
      div(class = "slot",
          div(class = "slotn", "1"),
          div(class = "slotbody",
              div(class = "slott", "The match being coded"),
              div(class = "slotd", "Every tab counts this file, and it alone."),
              # Watching needs a real path: an upload is a snapshot of the
              # file as it was when picked, and never changes again.
              div(class = "watchrow",
                  textInput("watch_path", NULL, width = "100%",
                            placeholder = "paste the path of the .dvw being coded"),
                  actionButton("watch_go", "Watch", class = "chip")))),
      div(class = "slot",
          div(class = "slotn", "2"),
          div(class = "slotbody",
              div(class = "slott", "Scouting films, optional"),
              div(class = "slotd", HTML("Previous matches of tonight's opponent, including ones where they played somebody else. They feed the <b>Next server</b> tab: serve charts and passer history. Nothing else counts them.")),
              div(id = "drop", tabindex = "0", role = "button",
                  `aria-label` = "Select or drag scouting films",
                  HTML('<svg class="ico" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 16V4m0 0L7.5 8.5M12 4l4.5 4.5" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/><path d="M4 15v3.5A1.5 1.5 0 0 0 5.5 20h13a1.5 1.5 0 0 0 1.5-1.5V15" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/></svg>'),
                  div(class = "big", "Select or drag films"),
                  div(class = "small", HTML("<code>.vsm</code> or <code>.dvw</code> · as many as you like"))))),
      # Third, and last, because it is the only one of the three that changes
      # nothing about the data: it decides how much of the app is on screen.
      div(class = "slot",
          div(class = "slotn", "3"),
          div(class = "slotbody",
              div(class = "slott", "What this device is for"),
              div(class = "slotd", HTML("Sets which tabs this device shows. It is remembered here and nowhere else, so the bench iPad and the laptop running the match can be set differently. Change it any time from <b>Tabs</b> at the end of the tab bar.")),
              div(class = "modes",
                  lapply(MODES, function(m)
                    tags$button(class = "mode", type = "button",
                                `data-mode` = m$id, `data-hide` = mode_hidden(m),
                                tags$b(m$label), tags$span(m$blurb)))))),
      uiOutput("share"),
      # Only offered when a sample is actually present. data/ is not in the
      # repository, match files are not ours to publish, so a fresh clone has
      # none, and a link that only produces an error is worse than no link.
      if (length(Sys.glob(file.path("data", "fixture_coords.vsm"))))
        div(class = "introfoot",
            actionLink("load_sample", "Load the bundled sample")) else NULL,
      HTML(paste0(vapply(errors, function(e) sprintf('<div class="err">%s</div>', esc(e)), ""),
                  collapse = ""))
  )
}

#' Per-file coding depth, surfaced rather than buried: pooling files coded to
#' different depths biases every rate on every tab.
coverage_warning <- function(S) {
  bad <- character()
  for (m in S$matches) {
    if (length(S$sel$matches) && !(m$match_id %in% S$sel$matches)) next
    side <- S$focus[[m$match_id]]
    if (is.null(side) || is.na(side)) next
    cv <- coverage(m, side)
    if (!is.na(cv$pct) && cv$pct < 0.85)
      bad <- c(bad, sprintf("%s (%s of receive rallies have a coded attack)",
                            esc(m$file_name), pct(cv$pct)))
  }
  w <- S$warnings
  out <- character()
  if (length(bad))
    out <- c(out, sprintf('<div class="warn">Thinly coded next to the others, so pooled rates are pulled toward the fuller files: %s</div>',
                          paste(bad, collapse = "; ")))
  if (length(w))
    out <- c(out, sprintf('<div class="warn">%s</div>',
                          paste(vapply(w, esc, ""), collapse = "<br>")))
  paste0(out, collapse = "")
}

#' The filter rail. Rendered as one HTML string for the same reason the panels
#' are: ~60 chips whose counts change with every other chip.
rail_html <- function(S) {
  F <- focus_plays(S$matches, S$sel, S$focus)
  sets_avail <- sort(unique(unlist(lapply(S$matches, function(m)
    vapply(m$sets, function(s) s$set_no, 0)))))
  roster <- focus_roster(S$matches, S$focus)
  H <- character()

  # Only ever seen on a tablet, where the rail opens over the panel rather
  # than beside it and so needs a way out. CSS hides it on a wide screen.
  H <- c(H, '<div class="railtop"><button class="chip" data-rail="1">Done</button></div>')

  # Two kinds of file, kept apart on the screen because they are kept apart
  # everywhere else. The match being coded is what every tab counts. The
  # scouting films are the opponent playing somebody else, and they feed the
  # Next server tab alone.
  live_id <- S$live_id %||% ""
  is_live <- vapply(S$matches, function(m) identical(m$match_id, live_id), TRUE)
  groups <- list(
    list(lbl = "Tonight", which = which(is_live),
         note = "Every tab counts this file."),
    list(lbl = "Scouting films", which = which(!is_live),
         note = "Serve charts and passer history on the Next server tab. Counted nowhere else."))

  for (g in groups) {
    if (!length(g$which)) next
    H <- c(H, sprintf('<div class="grp"><div class="lbl">%s <button data-clr="matches">all</button></div><div class="meta grpnote">%s</div>',
                      g$lbl, g$note))
  for (m in S$matches[g$which]) {
    on <- !length(S$sel$matches) || m$match_id %in% S$sel$matches
    has_focus <- identical(m$teams$home$name, S$focus_name) ||
                 identical(m$teams$away$name, S$focus_name)
    side <- S$focus[[m$match_id]]
    intra <- identical(m$teams$home$name, m$teams$away$name)
    opp <- if (has_focus && !is.na(side))
      m$teams[[if (side == "home") "away" else "home"]]$name else NA_character_
    H <- c(H, sprintf('<div class="matchrow" style="%s%s">
        <div class="top">
          <div class="nm" title="%s">%s</div>
          <button class="chip %s" data-mt="%s">%s</button>
        </div>%s
        <select data-focus="%s">
          <option value="home"%s>%s</option>
          <option value="away"%s>%s</option>
        </select>
        <div class="meta">%s · %s sets · %s rallies%s</div>
      </div>',
      if (on) "" else "opacity:.45",
      if (has_focus) "" else ";border-color:var(--blocked)",
      esc(m$file_name),
      if (intra) sprintf("intrasquad · %s side", if (is.na(side)) "?" else side)
        else if (has_focus) paste("vs", esc(opp))
        else paste(esc(m$teams$home$name), "vs", esc(m$teams$away$name)),
      if (on) "on" else "", esc(m$match_id), if (on) "on" else "off",
      # A scouting film has neither of our teams in it, which is normal and
      # not a problem: it is read by the team being scouted, by name. Only
      # say something when the file is in the group that is supposed to be
      # ours and is not.
      if (has_focus || !identical(m$match_id, live_id)) ""
        else sprintf('<div class="meta" style="color:var(--blocked)">no "%s" in this file, so the match tabs have nothing to count. Switch the team above.</div>',
                     esc(S$focus_name)),
      esc(m$match_id),
      # An intrasquad practice file has the same team name on both sides, so
      # the two options would be indistinguishable. Say which side each is.
      if (identical(side, "home")) " selected" else "",
      esc(paste0(m$teams$home$name, if (intra) ", home side" else "")),
      if (identical(side, "away")) " selected" else "",
      esc(paste0(m$teams$away$name, if (intra) ", away side" else "")),
      esc(m$date %||% "no date"), length(m$sets),
      sum(vapply(m$sets, function(s) s$rallies, 0)),
      if (m$no_coords) " · no coordinates" else ""))
    }
    H <- c(H, "</div>")
  }

  H <- c(H, chip_group("Sets", "sets", lapply(sets_avail, function(n)
    list(v = n, l = paste("Set", n))), S$sel$sets))
  H <- c(H, chip_group("Rotation · setter at", "rots", lapply(1:6, function(n)
    list(v = paste0("R", n), l = paste0("R", n))), S$sel$rots))

  G <- focus_plays(S$matches, S$sel, S$focus, ignore_sys = TRUE)
  seen <- vapply(c("5-1", "6-2", "?"), function(k)
    length(unique(paste(G$match_id, G$set_no, G$rally_no)[!is.na(G$sys) & G$sys == k])), 0)
  H <- c(H, sprintf('<div class="grp"><div class="lbl">System <button data-clr="sys">all</button></div><div class="chips">%s</div>%s</div>',
    paste0(vapply(c("5-1", "6-2", "?"), function(k)
      sprintf('<button class="chip wide %s" data-set="sys" data-v="%s">%s<span class="n">%s r</span></button>',
              if (k %in% S$o$sys) "on" else "", k, SYS_LABEL[[k]], seen[[k]]), ""),
      collapse = ""),
    tiny("Per rally. Read from R4-R6: setter in the slot = 5-1, opposite in the slot with a setter across from her = 6-2. R1-R3 take the label of the surrounding R4-R6 stretch.")))

  H <- c(H, chip_group("Attack phase", "phases",
    lapply(names(PHASE), function(k) list(v = k, l = PHASE[[k]], wide = TRUE)), S$o$phases))

  # Passers, so "what happened off her pass" is one click
  pass_counts <- list()
  for (m in S$matches) {
    if (length(S$sel$matches) && !(m$match_id %in% S$sel$matches)) next
    side <- S$focus[[m$match_id]]
    if (is.null(side) || is.na(side)) next
    p <- m$plays
    keep <- p$side == side & p$skill == "A" & !is.na(p$passer) & p$reportable
    if (length(S$sel$sets)) keep <- keep & p$set_no %in% S$sel$sets
    if (!any(keep)) next
    for (n in unique(p$passer[keep])) {
      nm <- m$rosters[[side]]$last[match(n, m$rosters[[side]]$num)]
      k <- paste(n, if (is.na(nm)) paste0("#", n) else nm, sep = "|")
      pass_counts[[k]] <- (pass_counts[[k]] %||% 0L) + sum(keep & p$passer == n)
    }
  }
  if (length(pass_counts)) {
    ord <- order(-unlist(pass_counts))
    H <- c(H, '<div class="grp"><div class="lbl">Passed by <button data-clr="passers">all</button></div><div class="chips">')
    for (k in names(pass_counts)[ord]) {
      parts <- strsplit(k, "|", fixed = TRUE)[[1]]
      H <- c(H, sprintf('<button class="chip wide %s" data-set="passers" data-v="%s">%s %s<span class="n">%s atk</span></button>',
                        if (as.integer(parts[1]) %in% S$sel$passers) "on" else "",
                        parts[1], parts[1], esc(parts[2]), pass_counts[[k]]))
    }
    H <- c(H, "</div>",
           tiny("Shows only attacks off that player's serve-receive pass."), "</div>")
  }

  H <- c(H, '<div class="grp"><div class="lbl">Players <button data-clr="players">all</button></div><div class="chips">')
  for (i in seq_len(nrow(roster))) {
    r <- roster[i, ]
    H <- c(H, sprintf('<button class="chip wide %s" data-set="players" data-v="%s">%s %s<span class="n">%sa %ss %se</span></button>',
                      if (r$num %in% S$sel$players) "on" else "", r$num, r$num,
                      esc(r$name), r$atk, r$srv, r$set))
  }
  H <- c(H, "</div></div>")

  H <- c(H, sprintf('<div class="grp"><div class="lbl">Filtered</div><div class="tiny">%s attacks · %s serves · %s sets · %s receptions</div></div>',
                    nrow(attacks_of(F, S$o$phases)), sum(F$skill == "S"),
                    sum(F$skill == "E"), sum(F$skill == "R")))

  paste0(H, collapse = "")
}

chip_group <- function(label, key, items, sel) {
  body <- paste0(vapply(items, function(it)
    sprintf('<button class="chip %s %s" data-set="%s" data-v="%s">%s</button>',
            if (isTRUE(it$wide)) "wide" else "",
            if (it$v %in% sel) "on" else "", key, it$v, esc(it$l)), ""),
    collapse = "")
  sprintf('<div class="grp"><div class="lbl">%s <button data-clr="%s">all</button></div><div class="chips">%s</div></div>',
          label, key, body)
}

shinyApp(ui, server)
