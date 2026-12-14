# The Grassroots App's design (GUI, Nimrod, 2026-12-13)

A design for the Grassroots App's own screens, settled on a clickable mockup (`mockup.html` here: open it in a
browser; the panel on its left switches the choices below). It is to become the standard UI package: a UI
structure and UI styles for the app's home, drawn by the host from the contracts, nothing written for one contract.

## What the person sees

1. **Always a phone**, with a bar at the foot: Home, and the tabs the person keeps (People, Contracts, Activities).
   Each tab keeps its own way back; tapping the tab you are on returns to its start.
2. **Home is about Alice, as a summary**: "Welcome to Grassroots"; what she has (her people, her contracts and her
   activities, and how many activities each contract has); then **Waiting for you**: the activities that wait for
   her answer, each a shortcut into it.
3. **People**: everyone she is connected to. **Contracts**: every contract she has. **Activities**: every activity.
4. **A person's page** lists her activities with that person, each separately (a single chat thread carrying
   them all was tried and dropped: not useful). A **contract's page** lists its activities, by person.
5. **An activity's page** is the contract's own UI (its UI structure and UI style), with the contract's terms
   behind an info button.
6. **What waits for her always comes first**, newest first, then the rest, newest first: in every list.
7. **The messaging underneath shows as ticks** on her own acts: ✓ sent, ✓✓ signed by both (all).
8. **First day**: no one yet; the home offers Add someone (her code to show, or scan theirs).
9. Top of a page: a big title on a tab's start; deeper, a back arrow and what the page is about (the person, or
   the activity and with whom). No breadcrumbs.

## The person's choices (in the app's Settings)

People who share a contract may each use a different UI (GUI paper); so each person picks, in Settings:

1. **Tabs**: People, Contracts, Activities, each on or off (Home always).
2. **Alerts**: badges (counts on people, contracts and tabs) or one banner at the foot of the screen, above the
   tabs, until dismissed.
3. **Design** (the UI style), one of five; each draws the same structure:
   - **WhatsApp-like**: lists, a row per person or activity: its line, the time, the count waiting.
   - **Home screen**: icons on a wallpaper with red counts; a contract is a **folder**, Android-style (its icon
     shows small faces of the people its activities are with); tapping opens it over the screen: its activities
     as icons and a New icon.
   - **Browser**: an address on every page (`alice`, `dana`, `dana/chess`, `alice/chess`), links between pages
     (an activity's page links to its person and its contract); an address can be typed.
   - **Feed**: cards, each with the contract's preview of the activity (the board, the vote's bar, the balance).
   - **Swipe**: one thing per screen, flicked upward; an activity's card is the contract's full UI, used in
     place; a rail at its side leads to the person, the contract and the terms.
   An item the person just acted on stays in place until she leaves the page (it may no longer wait for her).

## Definitions the design rests on (general, from the contract)

1. **An activity** is one contract with one friend or one group: a conversation of an installed program
   (GSA, Section 5: one execution per program, a root channel per conversation). See the gap below.
2. **Waiting for her**: in an activity, a question of hers is open (the program waits for her answer). Its count
   is the number of such questions.
3. **Ticks**: an act of hers is sent (✓) and then signed by the other side (✓✓); this is the messaging layer's
   state of the act, shown and not interpreted.
4. **A line about an activity**: what waits for her if anything, else the newest event, in the contract's words.

## In the UI language (programs/gce/ui/README.md)

Already there: `LIST ... STARTS ... OPENS`, `ARE ICONS` (with how many questions wait), `LANDMARKS ARE ICONS`,
`IS A SHEET`, `QUESTIONS ARE ON TOP`, `ARE EMPTY AS`, `IS MARKED`. Proposed (for the package to settle):

1. UI structure: the Home summary's counts (a count of a list), and lists of activities across contracts.
2. UI style: `LANDMARKS ARE TABS.`; `L ARE ROWS. / ARE ICONS. / ARE CARDS. / ARE PAGES.`; `L ARE WAITING FIRST.`;
   a contract's list `IS A FOLDER.`; `PAGES HAVE ADDRESSES.`; `ALERTS ARE BADGES. / ARE BANNERS.`;
   `ACTS SHOW TICKS.`

## The gap

As GSA stands, an installed program has one user-interface channel for all its conversations, opaque to the
Grassroots App, so nothing can tell which question belongs to which activity. `activities-proposal.md` is the
proposal (three ways for GSA to choose), to be filed on `udi-shapiro/Grassroots-Audit`. Until then, the counts
and "Waiting for you" can be per contract, not per activity.
