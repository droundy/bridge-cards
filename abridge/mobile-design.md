# A table page for phones

The aim is a page made for phones that keeps the four seats in place and
fits without scrolling. The hands, seat tiles and calls shrink when the
available height is short. This note lists what the page shows
(`player.html`, `player-page.html`) in order of how much a player needs it.

## What the page shows today

Around the table (`player-page.html`):
- ⚙ Settings, Redeal and Robots buttons along the top.
- The video bar along the bottom, while in a call.
- The panel that compares the hand with other tables, below the page.
- The name dialog.

The settings (⚙):
- My name.
- My picture.
- How the robots look.
- The bell, notices, and red and black suits.
- The bidding system and its booklet.
- Count for me.

Above the table:
- "Bidding SAYC", linking to the booklet, with "change" before the first
  call.
- Who is vulnerable.
- The auction table, every call with its meaning on hover.

The four seats, fixed with North at the top whoever the player is:
- A tile: a picture (a video or a persona), the name, and the persona
  picker.
- The cards the player may see: their own, the dummy's, and every hand once
  the hand is done.
- Count for me's points (HCP, LHCP, SHCP), and "Counting" by a seat that
  counts.
- A highlight on the seat whose turn it is.

The middle of the table:
- During the auction, each seat's last call.
- During the play, the current trick.

Under the table:
- During the auction, at the player's turn, the 38 calls, each with its
  meaning as a tooltip.
- During the play, the tricks won by N–S and E–W.
- At the player's turn to call, the bidding advice: the suggested call,
  "Possible contracts" with its chances, and the "Pass:" line.

Things the page never shows:
- The contract and declarer, which have to be read off the auction.
- The previous trick.
- The result and score, which appear only in the comparison panel.

## Essential: always on screen

1. **My hand**, the largest thing on the screen, with the cards I may play
   marked.  It sits along the bottom, so the player is always South on
   their own screen and the other seats turn with them.
2. **The four seats** in fixed places:
   - partner at the top, left- and right-hand opponents at the sides, me at
     the bottom;
   - each seat a small square tile (picture and short name) that never
     changes size;
   - the seat whose turn it is ringed.
3. **The middle square**, which keeps its size:
   - during the auction, the auction itself (four columns, partner's at the
     top, as a grid);
   - during the play, the current trick, each card in front of its player.

   Showing the auction in the middle replaces both the auction table above
   the board and each seat's last call.
4. **The dummy**, once it is down, in its seat's place:
   - across the top when it is partner;
   - as four short suit rows in a narrow column when it is an opponent.

   This is the one moment the layout may change.
5. **At my turn to call, the calls**, in a fixed panel just above my hand,
   where the dummy area or tricks line sits otherwise.  Only calls that are
   legal and useful are big; the rest can be smaller.
6. **During the play, a status line**:
   - the contract and declarer (new: today it has to be read off the
     auction);
   - tricks won as "us / them" (rather than N–S and E–W);
   - who is vulnerable, as a red edge on the vulnerable side's tiles, as
     boards do.
7. **At the end of a hand**, the result and score, with "Next hand".

## Hidden until asked for: one tap away

- **The meaning of a call**: press and hold it, on the bid panel or in the
  auction.  Phones have no hover.
- **The bidding advice**: a "Hint" button by the calls, opening a sheet from
  the bottom.
- **The full auction during the play**: tap the contract.
- **The previous trick**: tap the trick area (new).
- **Settings**, in a sheet, and the less frequent actions in a ☰ menu:
  - Redeal during a hand (risky to leave out in the open);
  - Robots;
  - the bidding system and its booklet.
- **Robots**: offered as a big button only while a seat is empty and
  nobody has bid.
- **The comparison with other tables**, and every hand with its points
  after the hand: a sheet from the result line.
- **The persona picker**: tap a robot's tile.
- **The call controls**, while in a call: a small floating button that
  opens them.
- **Count for me's points**: a small badge on my hand, and on the dummy,
  rather than a line of text.

## Left off the phone

- The "Bidding SAYC / change" line above the table; the system lives in
  settings.
- "Counting" written by a seat; a small icon on its tile instead.
- Each seat's last call in the middle, replaced by the auction grid there.
- The backs of hidden hands; at most the number of cards left, small.
- Full long names; one line, cut short.
- The auction's hover text in the table, replaced by press and hold.

## Questions to settle in the mockups

- Should the call panel take the place of the middle square, which would
  leave the auction nowhere?  Or sit above my hand, which pushes my hand
  down and may not fit on a short phone?
- When an opponent is the dummy, is a narrow column at the side readable at
  375 px, or should that dummy go across the top, with partner's tile
  moving aside?
- Landscape: probably the same grid, with the calls and hint to the right.

## Decisions from the mockups (Dec 26)

The mockups (`abridge/css-test/mobile-mockup.html`, removed once the page
itself was built; it is in the branch's history) drew the auction, declaring
and defending on a 375 × 740 phone, in abridge's own style (hands as a line
for each suit, the trick as text on the green table, no pictures of cards).

- **Seats are fixed.** I am always at the bottom of my own screen, partner at
  the top, the opponents at the sides.  The tiles and the table never move or
  change size; only the dummy going down changes anything.
- **Video tiles** are the same size for everyone, dummy or not.  An opponent
  dummy's tile moves to the top of its column, at full size.
- **My row** has the same height in the auction and the play.  It holds
  my hand (four suit rows), then the calls during the auction and the strip
  of tricks (or chat) during the play.
- **The calls** are every call at once, one tap each, starting from the
  lowest level that can still be bid, with the slams half as tall, then
  Pass, X, XX and Hint.  Press and hold a call for its meaning.
- **Partner's dummy** is set out like my hand, in four rows, beside partner's
  tile, since I play both.  **An opponent's dummy** is one line of cards down
  that opponent's own column, under their tile, with its played cards
  dropped.
- **The space the calls held during the play** has the strip of every trick so far
  when Count for me is on.  When it is off, it has chat instead, and tapping
  the table shows the last trick.
- **Chat**: the last messages and a row of one-tap phrases.  When the
  keyboard comes up to type, everything squishes to fit what is left of the
  screen; there is no separate sheet.  On the server a message is an
  `Action`, trimmed and capped like a name.  The table keeps the last 20 or
  so in `GameState`, so that they survive redraws, and each seat is limited
  as the video signals are.
- **Card themes**: today's text cards stay the default.  A theme of
  rectangular cards can come later, as a preference.

## Building it

Phone mode is built as the only mode for now; switching (a preference or
responsive CSS) comes later.  Steps, each its own commit on `mobile-design`:

1. **Done:** each player sees their own seat at the bottom (`player.html`
   names the hands `top`, `left`, `right` and `bottom` from `self.seat`, and
   `TrickCards` takes the seat at the bottom).
2. **Done** (8f0c2d7, 9f4e4a1): a grid for the page (`style.css`, the "phone layout" section at its end): bar 44 px, partner's row, the middle
   row (left tile, the table as a square, right tile), my row of fixed
   height; `100dvh`, no scrolling; the top buttons (⚙, Redeal, Robots) go
   into the bar, Redeal and Robots behind ☰.
3. **Mostly done**: the auction is on the table in columns from the player's left (`bridge_player::AuctionFrom`), behind a tap in the bar once it is over, and the advice behind Hint.  Still to do: player names over the columns, and a mark for the call to come.  Original plan: the auction on the table: `AuctionTable` drawn in the middle square
   during the auction, its columns starting from the player's left, and the
   board's other lines (system, vulnerability) moved into the bar.
4. My hand in four suit rows at the top of my row.  Under it, during the
   auction, the calls as a 5-column grid from the lowest legal level, with
   slams half height, and Pass, X, XX and Hint (the advice in a sheet).
   Press and hold shows a call's meaning; `.tooltip` today needs hover.
5. The dummies: partner's in four rows beside partner's tile, an opponent's
   as a line down its column under its tile; tiles all one size.
6. The status line in the bar: contract, declarer, tricks as us/them
   (`ns_tricks`/`ew_tricks` by side), and the result at the end.
7. The strip of tricks under my hand when Count for me is on (needs the
   game's past tricks), chat when it is off (an `Action`, the last 20 kept
   in `GameState`, limited per seat), and tapping the table for the last
   trick.
8. Vulnerability as red frames on the tiles; the turn as the tile's glow.

Seen in a browser at 375 × 812 and 375 × 667: nothing scrolls, and the space
for the calls keeps its height when it is empty.  The calls' hidden hover
tooltips hang below the screen (harmless, gone with step 4).  Robots is now
behind ☰, though the design wants it in plain sight while seats are empty.

Dec 26, later: the settings moved into ☰ with Redeal and Robots, so the bar
holds only the board's line and the menu.  The board number is left off,
as on the old page, and so is the system, which is in the settings.

Dec 26, later still: the calls start at the lowest legal level, slams half
height, and press and hold shows a call's meaning (step 4 done).  The table
is the largest square between the side tiles, also during the play.
Partner's dummy sits in four rows beside partner's tile, and an opponent's
dummy is a line of cards down its side under its tile (step 5 done, but a
full 13-card side dummy only just fits at 375 × 812, and would overflow on
a shorter phone).  The tricks' count (NS/EW) still sits under my hand
until step 6 moves it to the bar.

Then: the bar shows the contract, declarer and "Us n · Them n" (step 6
done, except the result at the end).  Four-row hands shrink their cards
with their width as the longest suit grows (a 13-card suit fits at 18 px
on a 375 px phone).  Left: step 7 (the strip of tricks, chat, the last
trick on a tap), step 8 (vulnerability frames, the turn's glow), Robots
in plain sight while seats are empty, names over the auction's columns, and
a side dummy on a short phone.

Then (9efbc80): names over the auction's columns, the result and score in
the bar at the end (not yet seen in a browser), and Robots in the bar while
a seat is empty.  Next: step 7.

Step 7, Dec 26 (0f20131, 690fe41): chat when Count for me is off (the
server only relays it; each tab keeps the last 50 in sessionStorage), and
the strip of tricks when it is on.  Not done: the last trick on a tap; the
chat box overlaps the video bar during a call; a player choosing a call
cannot see the chat.  Left: step 8.

Step 8 done (219ab8b): red frames on the vulnerable side's tiles, and the
turn as a glow on the tile.  The chat box now sits above the call's bar
during a video call (812e7a7, checked with a stand-in button, not a real
call).  Left: the last trick on a tap, the chat while choosing a call, the
strip's place in its space, a side dummy on a short phone.

Gaps closed (Dec 26): a tap on the table shows the last trick; a message
that arrives while the player is choosing a call shows for 6 s over the
top; the strip starts at the top of its space (tables are centred by
default); a side hand's suits wrap into a second column on a short phone,
and a void suit's sign has its own line.  Left: switching between this
layout and the desktop one.

Robots is only in the ☰ menu again (the user's choice, Dec 26).

## Wider windows

Up to 959 px, the table uses the phone layout. From 960 px, the auction,
call meanings and previous trick sit above the tools in a column to the
left of the table. From 1280 px, the history stays on the left and the
tools get their own column on the right. The hands, current trick, calls
and trick strip stay in the center.

Hint opens on request and keeps its open state across turns. Chat can stay
visible while bidding or counting, and the comparison can stay open after
a redeal. The main page fits the window height. Longer content scrolls
inside the columns, with the playable cards and calls still in view.
