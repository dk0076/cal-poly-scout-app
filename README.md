# Cal Poly Scout App

Opponent and self scouting off coded match files, in R/Shiny. Reads
VolleyStation `.vsm` and DataVolley `.dvw`, in any mix.

By **Andrew King**, Statistics and Data Science, Cal Poly. Built with AI
assistance. How it got here: [STORY.md](STORY.md).

## Running it

R 4.5 with `shiny` and `data.table`. Nothing to install, no build step.

Double-click **scoutR.exe**. It finds R, picks a port nothing is using, waits
until the server answers, opens the app in a window of its own, and shows the
addresses to type into the iPads. Closing its window stops the server and
closes the app window with it, so nothing is left running and the port is
free next time.

While that window is open the laptop will not sleep. This is the whole
reason the screen used to go grey mid-match: Windows puts this machine into
Modern Standby after three idle minutes, on mains as well as battery, and
tears the network down with it, which takes the app away from every tablet
at once. The launcher asks Windows to keep the system up for as long as it
runs and gives that back when it closes, so no power setting has to be
changed and nothing has to be put back. The screen is still free to go dark.

That window is Chrome or Edge in app mode: no address bar, no tabs, its own
taskbar button, in a profile of its own so it is never mixed in with your own
browsing. Something has to render HTML, and the alternatives are worse.
Embedding a browser engine (WebView2) needs SDK assemblies from NuGet, so the
build would stop working on a laptop with no internet, which is the one place
it has to work. The engine that ships inside .NET is IE11, which cannot draw
this app at all: CSS grid and custom properties are what the layout is made
of. Windows may warn about an unsigned program the first time: More info,
then Run anyway, or build your own copy with the one-line command below.

**scout.bat** does the same thing in a console window, and `Rscript run.R`
does it from a prompt. Open `app.R` in RStudio and click Run App for just
this machine.

The exe is not a packaged copy of the app: R still does the work and has to
be installed. Bundling R would mean shipping 200 MB and keeping a second copy
of it up to date, and the laptop that codes a match has R on it already.

Rebuild it after changing `build/scoutR.cs`:

```powershell
powershell -ExecutionPolicy Bypass -File build\make-exe.ps1
```

That uses the C# compiler inside Windows itself, so there is no toolchain to
install and it works in a gym with no internet. It takes about a second. The
icon is made in the same script from the mark the app already serves, rather
than kept as a separate file that can drift from it.

## Match files are not in this repository

`data/` is gitignored, along with every `.vsm`, `.dvw` and `.vss`. Coded files
carry real players and opponents. A fresh clone has no sample and no fixtures,
and the app says so rather than offering a button that errors.

To run the checks, pass your own files:

```bash
Rscript tests/verify.R path/to/match.vsm path/to/another.dvw
```

## The tabs

| Tab | What it answers |
| --- | --- |
| **Attacking** | Where each hitter puts the ball and what it returns. Trajectories, landing grid, lanes, line/cross, depth, middle routes, serve-receive vs transition. |
| **Serving** | Contact to landing. By type, server, target zone, depth, and where to stand a passer against each server. Each server also carries what her serves did to the other team's pass: Pass #% and KO%. |
| **Setter** | Distribution and efficiency. Every player who set is listed as a chip and any can be switched off, but the By setter table only draws a row at 5 sets or more; anyone under that is named beneath it. Her calls are cross-tabbed against rotation out of serve receive. |
| **Serve receive** | Sorted worst first, because this page is for picking who to serve. Pass average, earned FBSO, 5-1 vs 6-2. No court: reception is read as grades, not geometry. |
| **Defense** | Their hitters first: what each one gets against us, how often we touch it, dig it, and win the rally after. Then the same columns by call, by our rotation, and by the blocker the matchup put in front of it. Court last, behind the chart switch. |
| **Rotations** | SO%, ESO%, FBSO%, PS%, +/-, aces and errors per rotation, both teams, then the same by set. |
| **Last 6** | Who is swinging well now. Recent attempts as chips, split into pins and middles. |
| **Next server** | One server at a time, picked from chips of everyone who has served. Her chart, her serving line, who she has been serving at, and her last fifteen serves with the pass each drew. |
| **Scout sheet** | One Letter page to print and write on. Every attacker, a strip each with her calls laid left to right, or every server, nine to a page with where the ball lands and where her passers start. |
| **Plays & export** | The raw touches, and a CSV of every filtered play. |
| **Roster** | Who plays where. Set before coding, since every mention of pins and middles reads it. |

Attacking, Serve, Set origin, Setter, Pass quality and Last 6 show both teams
at once, side by side, ours in green and theirs in red. Nothing to switch
between, and the comparison is the point. The **One team** button gives a
single side the full width, and below 1180px the two stack rather than
squeeze. Rotations and Defense already had both teams by construction.

**Fit to screen** is the bench's version of that view: the two columns
locked to the window, the page itself not moving. It keeps the whole tab,
courts and all, and drops the furniture, which is the chip rows, since they
are controls, and the footnotes, since they are read once; what is left is
tighter and shorter. Each column scrolls inside itself under a heading that
stays put, so reading further down one team never takes the other off the
screen, which was what was wrong with the paired view at a bench. The height
is measured in the browser rather than assumed, because only it knows where
the columns start once the header has wrapped, and the filter rail is cut to
the window with them, since it was the only other thing left to scroll. The
columns hold side by side down to an iPad stood up, which is 768 across and
two columns of about 345 once the gutter is off: the type steps down at 900
and nothing stacks until 600, which is a phone in all but name. Headings
wrap at that width too, since what sets a numeric column's width is its
heading rather than its numbers. Checked at 1512x900, at 1024x768 and at
768x1024, all three with the page itself not scrolling at all. Standing up,
Attacking and Last 6 fit whole; By server, By setter and By passer are still
wider than half an iPad and scroll sideways inside their own card.

In Fit the widest tables lose their directional columns, because half a
window is not a panel and sixteen columns had to be scrolled sideways inside
their own card, which is the one thing a coach between rallies will not do.
By hitter drops line / seam / cross and the three arrow columns, By server
drops the same three, and By passer drops the strip of her last fifteen
receptions as chips, keeping the three windows beside it that say the same
stretch as numbers. Where the ball went is what goes, since the court under
the table is those columns drawn. Columns are dropped by their heading
rather than by position, so renaming one takes its entry with it, and the
narrowing only happens while two columns are actually being drawn. Measured
after: no table on any of the five paired tabs scrolls sideways.

The team picker in the header no longer decides whose numbers you see. It
says which team is yours, which is what sets the colours and the order.

**What is shared and what is yours.** The loaded files, the match being
followed and the roster belong to everyone: load a file or correct
a position on the laptop and every screen already watching changes, with
nobody reloading. Which tabs you want, and
the filters and view options, are yours alone, so one coach cutting to R1
does not cut the whole bench to R1.

**Detail** folds away the secondary breakdowns: landing third, line versus
cross, depth, against the block, serve depth band, serving position. They
are interesting rather than necessary, and they were crowding out the
numbers a coach acts on. Nothing is deleted, the fold is per device, and one
tap brings them back.

**Set origin is retired.** Its chart wanted a coordinate on the setter's own
contact, and no file here has one: not a match, not a practice, not an
opponent film, where the scout charted attacks and serves and left set
contacts alone. Its one table that never needed coordinates, the setter
calls, moved to the Setter tab. The code is kept and the tab returns the day
anyone codes set contacts.

**Simplify** cuts the bar to three: Attacking, Pass quality, Rotations. The
attacking numbers, the passing numbers and the rotational analysis, which is
what a staff asked to be left with. Pressing it again brings everything
back, and the per-tab picker overrides it either way.

**Whose device is this.** The opening screen asks before a file is loaded,
because the answer does not depend on the file. **Addie** is attacking,
rotations, defense and last 6; **Sam** is attacking, setter, serving, serve
receive and next server. A name is a tab list and nothing more: it changes
no number, and the device it is picked on is the only device it applies to.
Any tab is still reachable from **Tabs** at the end of the tab bar, and
nobody's name claims the printed sheet or the export, which are reached that
way by whoever is printing. New names are four lines in `MODES` in
`R/tabs.R`, and the suite checks every tab a name claims is a tab that
exists.

This replaced a pair called Scouting and In game. They were jobs rather than
people, and they made sense while scouting files and the live file were
different kinds of thing. Once a file became a file they were two tab lists
with names that suggested they did more.

**The sheet prints as a sheet.** The Print button takes the app off the page:
no tab bar, no filters, no footnotes, just the 199 x 261mm page inside
Letter's margins, black on white whatever the screen is wearing. Its little
courts are drawn the way the staff's own sheet has always read, net at the
top and the ball coming down, which is the one place the app flips its
charts over.

**Every other tab prints too.** Ctrl+P on any tab now gives a page rather
than a mess. The controls come off it, the chart-beside-tables split stacks,
the cards that scroll sideways on a tablet show all of it, the reception
chips wrap instead of running off the edge, and a court is sized by its
height so it cannot take a page to itself. Before this, the grid was wider
than a sheet of paper and printed clipped down the right-hand edge, and
because a grid row cannot break across pages in Chrome, Defense came out as
seven pages with two of them blank. It is four now, and all eleven tabs were
printed headless at both an 8mm and a one-inch margin to check that the ink
stays inside the page and no page comes out empty.

**Or print the whole book at once.** **Share** then **Print all tabs**
rebuilds the panel with every tab stacked in it, one page break between each,
and opens the print dialog when the last one is on the page. The filters,
the team in focus and the view switches are whatever they are set to, so the
book is the app as it stands rather than a second report with its own rules.
Plays & export is left out: it is the export tab, it can run to thousands of
rows, and CSV is the way that data is meant to leave. Building ten tabs off a
season of files takes a few seconds, which is why the button says Building
while it waits rather than opening an empty dialog.

**Each device picks its own tabs.** The **Tabs** button hides the ones a
coach does not want, and the choice is remembered on that device. One laptop
serves every iPad on the bench, so this is kept in the browser rather than on
the server: the coach watching serve and pass and the coach watching attack
and defence are looking at the same session. Hiding the tab you are on moves
you to the first one still showing, and hiding every tab is ignored rather
than obeyed. The button at the foot of the picker reads **Show all** when
something is hidden and **Clear all** when nothing is, where it leaves the
tab being read and hides the rest.

The left rail filters everything at once: matches, which side is your team,
sets, rotation, system, phase, passer, players.

## Following a match as it is coded

VolleyStation appends to the `.dvw` while you code, so the app can follow one.
Paste the file's path into the box under the drop zone and press Watch. It
re-reads about four tenths of a second after each change and keeps your
filters, tab and scroll position.

**Going back to fix a play works.** Every refresh is a full re-read, and the
match is replaced rather than added to, so a corrected grade, a deleted touch
or a renumbered rally all land the same way an appended one does. A correction
that leaves the file exactly as long is still caught, because the app compares
timestamp and size as a pair rather than watching the file grow. The badge in the header carries the time of the last
refresh, so a feed that has stopped reads as a stale clock rather than as
numbers that quietly stop moving.

A dropped or browsed file cannot be followed. Shiny copies an upload to a temp
path, so the original can grow all it likes and the app never sees it.

The rally in progress has no score row until the point ends, so SO%, ESO%,
FBSO% and PS% lag the court by one rally. The Rotations tab says so.

Polling ten times a second costs about 19% of one core while someone is
coding. After ten seconds of no change it drops to twice a second, about 2%,
and picks straight back up on the next touch. `WATCH_POLL` in `app.R` is the
knob.

## On the bench, on iPads

The same shape as VolleyStation's own sharing. The laptop coding the match
double-clicks `scout.bat`, and the iPads open the address it prints. Any router,
no internet: the router does not have to reach anything, only to be a
network, and every script, stylesheet and font the page loads is served from
this machine. All that matters is that the devices are on the same router.

```
  on the tablets      http://drews-laptop.local:7815
  or by address       http://192.168.1.42:7815
  on this laptop      http://localhost:7815

  network             MatchRouter (Private)
  firewall rule       in place

  Ready for the tablets.
```

Use the first line. It is the laptop's own name, so it survives changing
routers, which the address does not. iPads resolve it natively.

The app shows that address as a QR code, on the opening screen and behind
the Connect button once a match is loaded, so a tablet is pointed at the
laptop rather than typed at. The encoder is in `R/qr.R`, written out rather
than taken from a package because a missing package cannot be installed in a
gym with no internet. It was checked module for module against an
independent implementation, 416 of 416 matrices over versions 1 to 6 and all
eight masks, and the matrices are kept in `tests/verify.R` so that check
still runs offline.

It checks the two things that stop it working and prints the command to fix
each: a network Windows has filed as Public, and a missing firewall rule.
The rule is once ever, the network is once per router. Campus and venue
Wi-Fi is the case no setting fixes, since those networks keep their clients
from seeing each other at all.

The full match-day sheet, written to be read on the laptop with no internet,
is [BENCH.md](BENCH.md).

**One file, one poller, however many people are watching.** The watched file
belongs to the app, not to a tab, so anyone can press Watch and everyone sees
the same match, and a tablet that joins in the third set has the match
already. Uploads stay per viewer: an iPad can open last week's file without
taking the bench off the live one. Measured with two viewers on one coding
file, 14% of one core, against 19% for a single viewer before this was
shared.

**The bench's pick.** The person coding knows who is serving next before
anybody else does, because it is in the file they are typing into. On the Next
server tab, Send picks to every device turns that laptop into the one that
says: every server picked there is the player the iPads show, with the time it
was sent. Nobody on the bench is reading a rotation off a sheet and guessing.

It is already on where the app is running. A page opened on the machine
itself arrives on the loopback address, and that is the machine the match is
being coded on, so its picks go out without anybody finding the button first.
A tablet reaches the same app over the router and keeps its own pick, as
before. The chip still works both ways on the laptop, and reads Picking for
every device while it is sending.

Order of precedence is your own pick, then the bench's, then the match. A coach
who picks somebody on her own iPad is reading ahead and keeps her pick until
she presses Follow the match, which hands her back to whatever the bench is
showing. Turning the sending off releases every device back to the match's own
prediction. The pick lives with the watched file rather than with a tab
(`LIVE$pin` in `app.R`), so a tablet that joins late has it.

Below 900px the filter rail opens over the page from a Filters button rather
than sitting beside it, so the numbers are the first thing on the screen.

## Worth knowing

**The chart follows how much there is to draw.** A team's swings as arrows
is a ball of wool: eighty lines over one court, where neither direction nor
volume survives. Above thirty the landing grid is drawn instead, below it
the arrows, and pressing Trajectories overrides either. Filter to a hitter
and the arrows come back by themselves, which is the scale the chart was
built for. Tendency lines are off unless asked for: they are a summary drawn
over the evidence, and on a team-sized chart they were the only legible
thing on it.

**Attacking cuts the same way, by hitter and by hit type.** Above the court
are two rows of chips, one per shirt and one per call, and they cross: our
#10 alone, her Go alone, or her Go alone. The counts on the chips are the
attempts in the current filter, so they say what a pick is about to draw
before it is pressed. Like Defense, the pick holds the chart and the
per-hitter strip only; By hitter and By hit type under it stay on everybody,
since those tables are already cut that way.

**Serve receive setter calls are read by rotation.** The call is the plan,
and the plan is made rotation by rotation, since who is in the front row
decides what is available. So the Setter tab cross-tabs her calls against
R1 through R6, out of serve receive only: in transition the call is whatever
the scramble allowed, and mixing the two averaged two different games. Each
cell is the count and its share of that rotation's called sets, so a row
reads across to 100%, with a tail of one-off calls added up under Other
rather than dropped. Checked against the raw file for both teams in a
scouted match: every rotation total agrees, bar three sets that followed a
dig, which are transition and are left out on purpose.

**The block is read per hit type, not as one number.** The same three bodies
that stuff a high ball outside are the ones a quick goes through, and a tip
goes over all of it, so Defense groups their attacks by the tempo on the
coder's own entry and gives stuff% and dug% out of their attacks on that
tempo. Both are counts first and rates second, and the rates go quiet under
five attacks, because one match gives a handful of stuffs per row. The rows
are a partition: every attack of theirs is on exactly one, and the stuffs add
back to the attacks graded blocked, which `tests/verify.R` asserts two ways.

**Drop balls we touched** leaves out every attack our block got a hand on, so
the chart is where they hit when they were not touched. A touch is our own
block row sitting directly after their attack, which is how both formats
record it, and every stuff counts as one. On a scouted match it takes 136
arrows down to 54. The tables under the court still count all of them.

**The chart cuts to one player, either side of the net.** Above the court is
a row of their hitters and a row of our blockers, and picking one draws that
player's balls alone: their #7 is forty arrows off the left pin, our #6 is
the forty-five she was in front of whether or not she touched any of them.
Their hitter is who struck it; our blocker is the matchup, the same
`blocker_of()` the table below uses. The two pickers compose, so their high
ball at our #6 is twelve of the hundred and thirty-six, and two of those once
the touched balls are dropped. The pick holds the chart only: the tables
under it stay on everybody, since Blocking by player is already cut that way.
The chip counts were checked straight off the raw file, which gives the same
136 attacks and the same per-shirt split.

Picking a ball takes the court with it: the chart above the tables draws that
play alone, so their slide is nineteen arrows off one pin rather than a
hundred and thirty-six crossing each other. The numbers in the strip above it
stay on every attack, and the caption under the court says so.

Under it, the same split by player: pick a ball and the table is whoever was
in front of it, so two blockers can be read side by side against their high
ball. Two rows of chips, one choice between them. The first is the tempo the
ball was hit at; the second is the play it came off, in this program's own
season codes, so the pick is their Go (`PG`) or their highball outside (`V4`)
rather than a shape in the air.

**One blocker an attack, by the matchup** (`blocker_of()` in `R/model.R`).
Their left pin is our opposite, their right pin our outside, and their middle,
their dump and anything out of the back row our middle. Which of our three is
doing which job comes from our setter's zone rather than from where she stood
in serve receive, because everybody switches after the contact; which job is
in front of which attack comes from the zone that attack was struck from,
per attack, since a highball outside is occasionally set to the middle. On a
scouted match their Go goes only to the two who play our right side and their
slide only to the two outsides, which is the check that this is a matchup and
not a minutes table. It is the same attribution the staff's nn app uses for
its blocking matchups, so the two agree on who was in front of a ball.

She is credited whether or not she touched it: a ball hit past her is the
point of the table. Her touch count, which is a different number, is the By
blocker table further down.

**Checked against the staff's own reference app.** Every formula in
`natengo1/cpvb_nn` that this program also computes was re-implemented from
its source and run against the fixture: attack efficiency as
(kills &minus; errors &minus; blocked) / attempts, kill rate, reception
in-system as # or + only, reception side-out rate, serve errors, serve in
rate, aces, and point-score rate. Every one agrees to the digit.

One rule differs, and this program keeps its own. That app splits transition
from side-out by asking whether the skill two touches back was a reception,
which assumes every attack has a set coded in front of it. Where the set is
missing, a perfect pass attacked on the second ball or an overpass put away,
two back is the serve and a textbook side-out is filed as transition: 7 of
the 205 attacks in `data/sample_match.dvw`. On a synthetic file the same
shortcut labelled the serving team's own attack as serve receive, which
cannot happen. This program walks back through that team's own touches to
the reception and stops if the other side touched the ball, and the two
cases are pinned down in the suite.

**A dig belongs to one attack.** Not to the rally it happened in. An
attack of theirs counts as dug when a dig of ours lands after it and before
their next attack. The loose version, any dig anywhere in the rally, credits
an attack with a dig that happened before it, and in a rally they attacked
twice it credits both with the one dig that answered the second. On the
fixture that read 63 of 102 attacks dug where 39 were, and the column it fed
is the one a staff reads to decide whether the defence is the problem. The
same trap one level down: the window ends at their next attack, so it cannot
be computed from one hitter's own attacks. Every attack is marked once on
the whole set and the tables count the column.

**Shot charts only work on files coded with lines.** No coordinates, no charts.
The tables still work. Either format can carry them.

**A file is a file.** There is no second kind. The opening screen takes
files, by drop or by pointing the watch at the one being coded, and every
tab counts every file loaded. The **Filters** rail is the only thing that
narrows that, and it narrows it for every tab at once.

This replaced a split between "the match being coded" and "scouting films",
where films fed the Next server tab alone and every other tab was scoped to
the live file. It was defensible and it was confusing: two tabs could
disagree about what was in the match and neither said which files it was
counting. One pool is a rule you can hold in your head at the scorer's
table. If you do not want last month in tonight's hitting percentage, switch
last month off in the rail.

The team picker is remembered in `data/our_team.txt`. The default picks the
team appearing in the most files, which is right until opponent films are
loaded: three of theirs against one of yours and the app would decide you
are Grand Canyon.

**A serve order is per film, never pooled.** A rotation label means their
setter is in that zone, which compares across matches only while the lineup
does. On four UCSB films the same label picked a different server in
different films, and pooling produced rows claiming more serves than the
player named had played. Each film gets its own table, most recent first,
and each says what share of its rotations was served by somebody other than
the named player: 1% on one of those films and 57% on another, which is the
difference between an order you can use and a label.

**Who serves next is worked out, not read off the lineup.** Three rules were
measured against real matches: zone 1 of the lineup and "same server if they
held" both managed 72% on side-outs, and the rule this uses, whoever served
the last time that side was in the rotation they are about to be in, managed
96.7%. The difference is serving substitutes. Per match it called 100% on one
scouted opponent and 98% on another, and the tab says which rule answered.

**Positions come from the file.** Both formats store one per player, using
VolleyStation's own codes, so pins and middles are read rather than guessed.
The Roster tab shows what the file said and lets a staff correct it where the
file is wrong or blank, which is usual for an opponent typed from a lineup
sheet. A correction is kept by team and jersey number in ,
so it holds through live refreshes, a restart, and the next file off the same
roster. Where a roster carries no position at all, the pins and middles split
falls back to what each hitter actually runs.

**Rotation labels are sequence-based.** R1 is the setter in zone 1, then 6, 5,
4, 3, 2, so R1 to R3 are the setter-back-row rotations.

**Some touches never reach a rate.** Practice players #98 and #99. They still
show on the Plays tab, and the count appears in a banner.

Plays carrying `00` in the custom field used to be held out too, as plays the
coder had marked to revisit. They are not: the field holds set locations, `00`,
`00F`, `00B`, `<1`, `>2` and the rest, so `00` is a ball put up on the pin. One
file had 80 such touches of 803, across both teams, every skill and whole
rallies at a time, and they were the best-set rallies in it. A jersey is the
second reason to leave `00` alone: players wear it.

**A card with nothing in it is not drawn.** Most cards here are built on
coordinates, and a file coded live has none, so they would be frames of
zeros pushing the real numbers off the screen between rallies. On a live
file that hides eight cards; on a scouted film six of those eight come back,
and the two about set origin stay away because set contacts carry no line
even there.

**The blocker count is read, not worked out.** It is a coded field. Cal
Poly's own files record 2 on every attack because nobody changes the
default, so Against the block is drawn only where a file actually
distinguishes. The scouted films do: 0, 1, 2 and 4 all appear, and 4 is a
DataVolley code rather than four people blocking.

**Two defensive fields are not being coded.** Every Cal Poly file records 2
blockers on every attack, and digs are never graded `#`. The Defense tab says
so rather than printing a table built on a constant.

**A printed scout sheet will show fewer serves than this does.** The sheets are
built from the chart, so they count only plays coded with a line. Checked
against the staff's own UCSB sheet over four films: all nine servers agree
exactly on serves, aces and efficiency once uncharted serves are set aside,
and the attacker page agrees without any adjustment. The Next server tab
counts every serve and prints the charted count beside it, so the two
reconcile on sight.

## Metrics are defined against VolleyStation

Not reconciled afterwards. VolleyStation computes every skill efficiency with
one formula:

```
efficiency = (winning symbols - losing symbols) / total
```

That symbol table is transcribed into `VS_SYMBOLS` in `R/core.R`, and
`vs_efficiency(effect, skill)` applies it. `tests/verify.R` asserts on real
data that attack efficiency, serve `Eff` and reception positive% each equal
VolleyStation's, and asserts the one deliberate departure: dig "in system"
follows the staff's scout report, which excludes the over-dig VolleyStation
counts as winning.

Define any new metric through `vs_efficiency()` where VolleyStation has an
opinion. Where it does not, say so in the column note.

Conventions that are this program's own and should be read within one file:
`Assist%`, `Set eff`, earned `FBSO%`, `Convert%`, and the 0 to 4 pass and serve
scales in `PASS_SCALE` / `SERVE_SCALE`.

`SO%` on Pass quality and `PS%` on Serving are rally outcomes attached to a
player, not a skill grade: a rally has one serve and one reception, so a
passer's receptions are the rallies she received and a server's serves are the
rallies she served, and the column is the share of those won. They are not her
doing alone, which is why each sits beside what the player did with the ball
rather than replacing it. Rallies the file records no winner for are left out
of both sides. `PS%` by server pools exactly to the rally-level point-score
rate; `SO%` by passer pools to the side-out rate over rallies we actually
received a serve in, which is a subset of the rally-level `SO%`, since a
side-out won on an opponent serve error has no reception to hang on. Both are
asserted in `tests/verify.R`.

## Colours and the mark

Cal Poly's own values, not approximations: Poly Green `#154734`, Mustang
Gold `#BD8B13`, Avocado `#D0DF00`, Heritage Orange `#FF6A39`, each named as a
variable in `www/styles.css`.

Legibility decided where each one could go, measured rather than eyeballed.
Mustang Gold is 2.70:1 on the cream court, below readable for a line somebody
has to follow, so chart strokes use it at 75%, which is 4.49:1 and plainly
the same gold. Heritage Orange is 2.85:1 on white, so text and rules use it
at 75%. Avocado is 1.26:1 on a light background and 7.18:1 on Poly Green, so
it appears once: the dot on the live badge, which is now green.

Heritage Orange replaced red for the opponent. Red read as "bad" where it
only meant "not us", and it collided with the red that does mean an error.

The header carries the Mustangs primary mark, full colour on white, which is
the version the athletics brand guide asks for on a light background. Scaled
proportionally, never recoloured, as that guide requires.

Two golds sit side by side in the header, and that is the decision rather
than an oversight. The athletics guide specifies **Copper Gold** `#B38F4F`
and **Stadium Gold** `#F8E08E`, which is what the logo artwork uses, while
the university palette gives Mustang Gold. The interface keeps Mustang Gold;
the mark keeps the artwork it ships with.

## Layout

```
scoutR.exe         double-click this at a match
scout.bat          the same, in a console window
build/scoutR.cs    what scoutR.exe is, in 300 lines of C#
build/make-exe.ps1 builds it with the compiler inside Windows
run.R              serve it on any router, printing the address
BENCH.md           the match-day sheet
app.R              UI, server, shared file watch, filter rail, file intake
R/core.R           geometry, zones, season codes, VolleyStation symbol table
R/net.R            the addresses this machine answers on
R/qr.R             a QR encoder, so a tablet can be pointed at the screen
R/positions.R      position overrides, kept by team and jersey
R/next_server.R    who serves next, and each side's serve order
R/parse_vsm.R      VolleyStation JSON reader
R/parse_dvw.R      DataVolley text reader
R/model.R          rally linking, roles, 5-1/6-2, stat lines, filters
R/svg.R            court plots, as inline SVG
R/tables.R         KPI strips, cards, table builder
R/tab_*.R          one file per tab
tests/verify.R     the check suite
tests/parity.R     compare one match exported two ways
tools/             .vss lint and diff
data-raw/          fixture generator
legacy/            the single-file tool this app was ported from
```

`legacy/scout_vsm_v95.html` is the whole thing in one file: open it in a
browser, drop match files on it, no R and no install. It is kept because the
printed scout sheet here is a port of its sheet, and because it still answers
what the sheet used to look like. It differs from the version this app was
ported from in one way: it reads ball coordinates out of a DataVolley `.dvw`
as well as a VolleyStation `.vsm`, using the same grid conversion as
`R/parse_dvw.R`. Checked on a match held in both formats, the contact points
agree within about 0.3 m.

Charts are inline SVG, not ggplot2: each shot carries a `<title>`, so hovering
gives the hitter, set, score, call and outcome, and it stays vector-crisp in
print.

## Checking it

```bash
Rscript tests/verify.R "../SCOUT/cleaned scout"/*.vsm
```

Parser invariants, the phase walk, set-to-attack linking, zone round-trips,
every tab in every view state, and the empty and single-play cases. Run it
after any change to parsing or geometry: a parse that shifts by one column
still produces output that looks like volleyball.

To compare one match exported both ways:

```bash
Rscript tests/parity.R match.vsm match.dvw
```

Two parser bugs came out of running that. Rallies in a `.dvw` were derived only
from score rows, which collapsed whole sets into one rally on files coded
without a score; and phase was computed in two places that had drifted apart.
Both are fixed and asserted.

### Still owed

No rate has been compared against VolleyStation's rendered report output. It
computes at display time, so that one needs a human running the app.
