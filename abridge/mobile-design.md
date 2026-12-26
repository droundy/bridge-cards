# A table page for phones

The aim is a page that never scrolls on a phone, keeps the four seats where
they are whatever is shown, and looks made for a phone.  This note lists what
the page shows today (`player.html`, `player-page.html`) and sorts it by how
much a player needs it.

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
