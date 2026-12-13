---
navigation:
  key: Raycast
layout: topic-layout.njk
---

<style>
  img {
    border: 1px solid gray;
  }
</style>

<figure style="width: 30%">
  <img alt="Raycast logo" style="border: 0"
    src="/blog/assets/raycast-logo.png">
</figure>

## Overview

From the Raycast manual,
<a href="https://www.raycast.com/new" target="_blank">Raycast v2</a>
is a ground-up rebuild of the keyboard-driven productivity launcher
for macOS and Windows, designed to unify application launching,
file search, system utilities, and AI workflows.
Built specifically for Apple Silicon and macOS Tahoe (and requiring those),
it replaces Raycast v1 while
migrating existing extensions, snippets, and settings.
It also runs on Windows 10 and 11.

Most of the functionality provided by Raycast can be used for free,
but some features (especially those related to AI) require a paid Pro plan.

## Installing

The steps to install Raycast in macOS are:

- Browse <https://www.raycast.com/new> (for v2).
- Click the "Download" button.
- Double-click the downloaded file.
- Drag the Raycast app to the Applications folder.

Double-click the Raycast app in the Applications folder to start it.
This adds a menu bar item for Raycast.
Clicking it opens a menu containing many items including
"Send Feedback...", "Manual" (opens in the default web browser),
"Troubleshooting" (opens in the default web browser),
"Check for updates", "Settings...", "Quit Raycast", and more.

On a Mac that meets the v2 requirements, Raycast can also be installed
with Homebrew by running `brew install --cask raycast`.

The steps to install Raycast in Windows are:

TODO: Try this on one of Jeremy's laptops and add detail here.

## Configuring

To open the Raycast settings, launch Raycast and
click the menu button in the lower-left (or press cmd-,).

The hotkey for launching Raycast defaults to option-space.
To change this to cmd-space, replacing the use of Spotlight,
open the Raycast settings, select "General" in the sidebar,
and click the "Replace Spotlight" button.

To regain the ability to launch Spotlight using a hotkey,
open "System Settings", select "Keyboard" in the sidebar,
click the "Keyboard Shortcuts..." button,
select "Spotlight" in the sidebar,
check the "Show Spotlight search" button,
double-click its hotkey (cmd-space),
press a new hotkey combination (such as option-space),
and click the "Done" button.

By default Raycast opens on the screen containing the mouse.
To change this, open the Raycast settings,
search for "Show Raycast on", and select one of the following options:
"Screen containing mouse", "Screen with active window", or "Primary screen".

The "General" category within the Raycast settings
allows setting the "Window Mode" to Compact or Expanded.
In Expanded mode, the window opens at its full height and retains that height.
The list below the search input
shows matching items in groups that appear in the following order:
Favorites, Suggestions,
Commands (includes AI Commands, Quicklinks, and Shortcuts),
Applications, and System Settings.
In Compact mode, a small window opens containing only the search input.
As soon as typing begins, the window expands to its full height
and matching items are listed.
But the items aren't listed in separate groups as in Expanded mode.
I much prefer Expanded mode!

The Raycast "hyper key" simulates pressing cmd-ctrl-option-shift all together.
To configure a key to be the hyper key
which can be used for global hotkeys,
open the Raycast settings, search for "Hyper Key",
and select a key in the "Hyper Key" dropdown.
I chose the right command key which, for the purpose of hotkeys,
is seen as distinct from the left command key.
When Raycast displays a hotkey that begins with the hyper key,
it represents it with a star symbol (✦).

To assign a global hotkey to a Raycast command,
open Raycast, search for the command, select it,
press cmd-k, select "Configure Command...",
select "Set Hotkey...", and press the desired hotkey combination.

## Launching

To launch Raycast, press its hotkey.
A Raycast window displaying the "root search" will open,
by default on the monitor where the mouse cursor resides.
To change where it opens, open the Raycast settings,
select "Launcher" in the sidebar, and
change the "Show Raycast on" dropdown to
"Screen containing mouse", "Screen with active window", or "Primary screen".

## Basics

To view the Raycast Manual, open the Raycast Settings and select "Manual".

Raycast displays a single stack of windows starting at the root search.
To pop the current window off of the stack,
returning to the previous window, press the esc key.
When at the root search, press esc to close the Raycast window.
On macOS, press cmd-w to close the window from any view.

The root search window displays the Raycast icon before the text input.
All other windows display a left chevron before the text input.
So you have returned to the root search when you see the Raycast icon.
To return to the root search without needing to
press the escape key multiple times, press cmd-esc.

When the search box is empty, the root search window lists favorites first,
followed by Suggestions and then the most recently used commands.
Raycast suggests apps and commands based on
how recently and how often you've used them.

By default, Raycast will remember the last content it was displaying
and show that again if Raycast is reopened within 90 seconds.
To adjust this, open the Raycast settings,
search for "Pop to Root Search", and select a different setting.
The "Immediately" option causes Raycast to always open at the root.

Once you start typing, the items are filtered using fuzzy matching
based on what has been typed so far.
For example, typing "yt" will find the YouTube application
because its name contains those letters in that order.
Raycast also learns which result you tend to choose for a given query
and ranks it higher when you type that query again.

There are many commonly used commands whose names
begin with "Search" and "Toggle".
Type either of those to see them.

Item names appear on the left side and their type appears on the right side.
The supported types include:

- AI Extension (all are Pro-only)
- Application
- Command (some are marked as Pro)
- Draft
- Menu Bar Command
- Quicklink
- Shortcut
- System Setting

There are three ways to select an item in the Raycast window.
You can click an item.
You can use the down and up arrow keys to navigate to an item.
Finally, you can hold down the command key to display a number
on the right side of each item and then press that number.

An item can be a Raycast command, application, file, or directory.
When an item is selected,
its primary action is executed by pressing the return key.
For example, the primary action for an application is to launch it.
You may prefer launching applications this way
rather than moving the cursor to the Dock and clicking them.
If so, most (or even all) applications can be removed from the Dock.

Many items also have a secondary action that is executed by pressing cmd-return.
For example, when a file is selected,
the primary action is to open it in its default application and
the secondary action is to open it in the Finder
so you can see where the file is located.

Additional item-specific actions can be selected from an "action panel"
which is displayed by pressing cmd-k.
To execute an action in the action panel,
select it and press the return key or double-click it.

To recall a previously used command, repeatedly press the up arrow key
until it appears and then press the return key to run it again.

### Fallback Commands

When a query has no matches, Raycast offers
fallback commands in the search results.

To add an eligible command as a fallback, find it in the root search,
select it, press cmd-k, and select "Add to Fallbacks".
To add, reorder, or remove fallback commands,
open Raycast Settings, select "Launcher" in the sidebar,
and look for the "Fallback Commands" section.
Click "Add Fallback Command" to add one.
Hover over a command in the list to reveal a grabber icon for repositioning it,
and a minus button to remove it from the list of fallback commands.

A script command can serve as a fallback
if its first argument is text and all other arguments are optional.
Whatever you typed in the root search is
passed to the script as its first argument.
For example, a script could use that text to search a documentation site.

Personally I don't find most fallback commands to be useful.
I deleted all of them except "Search Contacts".
This enables me to enter a last name and quickly find all matching contacts.

## Basic Features

### Launch an application

1. Enter part of the application name.
1. Select the application.
1. Press the return key.

### Find a file based on its name

1. Enter part of the file name.
1. Optionally open the file by selecting it and pressing the return key.

Rather than performing a true fuzzy search,
it tends to favor filename prefixes and word beginnings.

### Find a file based on its content

If Content Search isn't already enabled,
press cmd-, to open the Raycast settings, enter "File Search",
click it, scroll down, and turn on "Content Search".

1. Run the "Search Files" command.
1. Enter text contained in the file.
1. Optionally open the file by selecting it and pressing the return key.

When a directory is selected, press cmd-option-downArrow
to see a list of directories and files inside that directory.
To return to the parent directory, press cmd-option-upArrow.

In macOS this depends on Spotlight's index.

If expected files do not appear in the results,
clicking the "Index Files" button in the lower-right
and trying again may help.

I assigned the alias "sf" and the hotkey rightCmd-f
to the "Search Files" command.

The free extension "Fuzzy File Search" is an alternative
that performs fuzzy matching of file names.
It has its own "Search Files" command that you may prefer.

### Folders/Directories

To open a directory by name in a new Finder window,
enter its name under the "Files" section,
select it, and press the return key.

## More Features

### AI

Raycast AI features such as "Quick AI" and "AI Chat"
are only available in the Pro version which currently costs
$10 per month or $8 per month when billed annually.

### Auto Quit

Any application can be configured to quit automatically
when it hasn't been the front-most app
for a specific amount of time which defaults to three minutes.

To configure the time for all auto quits, open the Raycast settings,
click "Applications" in the sidebar, click "Auto Quit",
and select a different duration.
The options are 1, 3, 5, 10, and 15 minutes.

To configure an application to auto quit,
find it from the root search, select it,
press cmd-k, and select "Enable Auto Quit".

To disable this, repeat the same process,
but select "Disable Auto Quit".

### Calculator History

The "Calculator History" command displays a list of all the expressions that
Raycast has evaluated in the past three months, along with their results.
To copy the result of an expression,
select an expression and press the return key.
To evaluate a new expression that is similar to a past one,
select a past expression and
press cmd-ctrl-return to "Put Question in Search Bar".
The expression can then be edited to display a new result.

### Clipboard History

Raycast automatically saves clipboard entries.
In the free version, this is limited to entries from the past three months.
It defaults to 1 week and can be changed to
5 minutes, 1 hour, 1 day, 1 week, 1 month, or 3 months.

To paste a clipboard entry, launch Raycast,
run the "Clipboard History" command, and
double-click the entry to paste (or select it and press the return key).
Type any part of the desired clipboard text to
filter the entries to only those containing what is typed.
I assigned the hotkey cmd-shift-v to the "Clipboard History" command.

By default, this pastes plain text rather than
retaining the formatting of the copied text.
To paste formatted text, press cmd-k and
select "Paste to {app-name}" or press cmd-ctrl-return.

To instead copy the selected entry to the clipboard
so it can be pasted in the normal way later,
press cmd-k, and select "Copy to Clipboard".

Frequently used clipboard items can be
pinned to the top of the list for easier reuse.
To do this, select an entry, press cmd-k, and select "Pin Entry".
To unpin an entry, select it, press cmd-k, and select "Unpin Entry".
Alternatively, select an entry and press cmd-. to toggle whether it is pinned.

To edit a clipboard entry, select it, press cmd-k, and select "Edit".

To delete a clipboard entry, select it, press cmd-k, and select "Delete Entry".
To clear entries from a recent time window, select "Delete Recent Entries..."
and select from "Last 5 Minutes", "Last 15 Minutes", "Last 30 Minutes",
"Last Hour", and "Last 24 Hours".
To clear the entire history, select "Delete All Entries".

To keep Raycast from recording clipboard entries from an app such as 1Password,
open the Raycast settings, select "Clipboard History" in the sidebar,
and add the app under "Disabled Applications".

### Cloud Sync

Cloud Sync, a Pro feature, keeps your Raycast setup consistent
on every device where you're signed in.
This includes shortcuts, Quicklinks, Snippets, Notes, AI chats,
themes, window management layouts, and more.
The setup is synced continuously in the background.
Devices that have been offline catch up automatically.

### Color Picker

To copy the hex code for a color from a selected pixel on the screen,
enter "Pick Color". The code can then be pasted anywhere.

Also see the Raycast commands "Color Wheel" and "Convert Color".

### Confetti

To sprinkle confetti all over the screen,
enter the "Confetti" command.
I set the hotkey for this command to rightCmd-c.

### Contacts

The Contacts extension integrates with the Contacts app.
To search for a contact, run the "Search Contacts" command.
I assigned the alias "con" to this command.

### Currency Conversions

To convert between currencies, enter an expression like
"1$ in euros" which evaluates to "€0.90".

Raycast periodically fetches currency exchange rates in the background
whenever you have an internet connection
and caches them locally on your machine.
Because the rates are cached, currency conversions
still work offline using the most recently synced rates.

For more information on the expressions that Raycast understands,
see its [Calculator page](https://manual.raycast.com/calculator).

### Date Calculations

Raycast can perform many date calculations.
Type a query, but don't press the return key.
Pressing the return key copies the answer to the clipboard.
Examples include:

- now - displays the current date and time
- today - displays the current date
- yesterday
- tomorrow
- days until April 16 - displays the number of days until my birthday
- days until Christmas - displays the number of days until Christmas
- 50 days ago - displays the date 50 days ago
- December 25 + 50 - displays the date 50 days after December 25
- now + 2:15 - displays the time 2 hours and 15 minutes from now

### Desktop

The command "Show Desktop" toggles between
hiding every window so the entire desktop is visible,
and showing every window again.
I mapped the hotkey rightCmd-d to this.

### Dictation (requires Pro)

If dictation isn't already enabled,
press cmd-, to open the Raycast settings,
select "Dictation" in the sidebar,
click the toggle in the upper-right to enable dictation,
and add a hotkey to the "Dictate" command (such as cmd-d).

Optionally change "Language" from "Auto" to a specific language (like "English")
if you will always be speaking in that language.

To dictate text to be entered in the focused text input,
press the hotkey, speak the text, and press the hotkey again.

It seems that a period is automatically added to the end of the text.
To prevent this, open the Raycast settings,
select "Dictation" in the sidebar,
click "Personalization", click "Custom Instructions", and enter
"Transcribe speech naturally, but do not include
a period at the end of the final sentence or phrase."
It's ridiculous that this is so complicated!

To paste a past dictation, enter "Dictation History",
select an entry, and press the return key.

### Dictionary

On macOS, run the "Define Word" command and
type a word to look up its definition.

### Emoji search

To search for an emoji,
enter "emoji", select "Search Emoji & Symbols", and enter a topic.
I assigned the hotkey for this command to rightCmd-e.

To paste an emoji into the current document,
select it and press the return key.

To copy an emoji to the clipboard,
select it, press cmd-k, and select "Copy to Clipboard".

When focus is in a Raycast text field, not a text field in another application,
there's an easy way to insert an emoji.
Type `:` to open the inline emoji picker and type part of the emoji name.
Then either click the desired emoji or
use the arrow keys to navigate to it and press the return key.

### Favorites

Any item can be pinned to the top of the root search
in the "Favorites" section that only appears
when there is at least one favorited item.

To favorite an item, select it, press cmd-k, and select "Add to Favorites".

Favorites are grouped by type and can only be reordered within their type.
To move a favorite up or down, select it, press cmd-k,
and select "Move Favorite Up" or "Move Favorite Down".

To remove an item from the Favorites list,
select it, press cmd-k, and select "Remove from Favorites".

### Flight tracking

For flight information today, enter "flight {flight-number}"
or just the flight number with no spaces in the flight number.
For example, "WN2885".

This provides the city name, time, and airport code
for both the departure and arrival cities.
It also indicates whether the flight is delayed.

For flight information on a different day,
add that day after the flight number.
For example, "tomorrow", "December 25", or "on Christmas".

### GIF search

To search for a GIF image,
enter "gif", select "Search for GIFs", and enter a topic.
I assigned the hotkey for this command to rightCmd-g.

To copy the selected image to the clipboard, press the return key.

### Google Gemini

The "Google Gemini" extension provides commands
for interacting with "Google Gemini", including "AI Chat".

To use this, browse <https://aistudio.google.com/api-keys>,
sign in with your Google credentials, click "API Keys" in the sidebar,
click the key for the "Default Gemini Project", and click the "Copy key" button.
Then install the "Google Gemini" extension and run its "AI Chat" command.
The first time this is run, you'll be prompted for a Gemini API Key.
Paste the key copied above and press cmd-return.
Enter a prompt and press return to evaluate it.

A log of past prompts is maintained in the sidebar.
Click one to recall its response.

I assigned the alias "gemini" to the "AI Chat" command.

A downside of the "AI Chat" command is that
prompts must be entered on a single line.
Long prompts scroll horizontally, hiding the beginning of the prompt.

Another issue is that it seems there is no way to issue follow-up prompts,
keeping the previous context.

### Internet Speed

To measure your internet connection speed, install the "Speedtest" extension
and run the "Test Internet Speed" command.

### Keyboard Cleaning

To lock your keyboard so it can be cleaned without activating any keys,
install the "Clean Keyboard" extension,
run the "Lock Keyboard" command, and select a duration.
A countdown will be displayed, during which time you can clean the keyboard.
It will automatically unlock at the end of the selected duration.
To unlock the keyboard earlier, press ctrl-u.

### Language Translation

To translate text from one language to another,
install the "Google Translate" extension.

The "Translate Form" command presents a form with fields for input text,
source language, and target language.
The input text defaults to text selected in the active application, if any.
This is good for longer, multi-paragraph text or
manually selecting the from and to languages
without needing to create a language set.

The "Translate" command translates using auto-detect or a saved "language set".
Select a language set, then enter text to be translated.
Select a translation and press cmd-t to hear it spoken.

To create a new language set, select "Manage Language Sets..."
from the dropdown in the upper-right.
Then double-click "Add new language set...".
For example, you can create a language set where the source language is English
and the target languages are French, German, and Spanish.
With that language set selected, you can enter text in English
and see its translation in all the target languages.

The "Quick Translate" command translates
the text selected in the active application
and displays the result using the "Quick Translate Results" command.
The source language can be automatically detected
by selecting "Auto-Detect" from the dropdown in the upper-right.
Alternatively you can specify the source language
by selecting it in the dropdown.
By default, this command only translates to English.
I don't see a way to change this.
See <https://github.com/raycast/extensions/issues/33547>.

The "Quick Translate Results" command displays the results
from the last run of the "Quick Translate" command.

All the commands whose name begins with "Instant Translate"
translate the selected text in the active application
to the "Primary Language" selected in the extension settings.
None of them open a Raycast window.

The "Instant Translate Copy" command copies the result to the clipboard.

The "Instant Translate Paste" command pastes the result over the selected text.

The "Instant Translate View" displays the result in a popup
whose display duration scales with text length.
The result is display-only and cannot be manually copied.

I created a quicklink that uses the Google Translate website.
It uses the URL
`https://translate.google.com/?sl={argument name="from"}&tl={argument name="to"}&text={argument name="input"}&op=translate`,
the name "My Google Translate", and the alias "translate".
This prompts for from and to language codes and input text.
For example, entering "en", "es", and "What time is it?"
opens a web page that displays "¿Qué hora es?".

### Light/Dark Mode

The command "Toggle System Appearance"
toggles the system between light and dark mode.
I assigned the hotkey rightCmd-a to this command.

### Math

To evaluate a math expression, enter it.
For example, "sin(19deg)^2 + cos(19deg)^2" evaluates to 1.

To copy the answer so it can be pasted elsewhere, press the return key.

To compute percentage increases, enter an expression like
"943 + 3.6%" which evaluates to "976.948".

To perform a unit conversion, enter an expression like
"26.2 miles in kilometers" which evaluates to "42.1648128 km"
or "1 gal in liters" which evaluates to "3.785411784 L".

To perform conversions between Celsius and Fahrenheit,
enter a number followed by F or C.

See the "Calculator History" command.

### MDN Documentation

To view specific documentation in the MDN site
(formerly known as the Mozilla Developer Network),
install the "Search MDN" extension, run the "Search Web Docs" command,
enter search text, select a matching topic, and press the return key.

### Menu Items

The "Search Menu Bar Items" command searches through
all menu items in the current application and can select them.
For example, when the Finder is the current application,
searching for "list" reveals that
the View menu contains the "as List" command.

I assigned the hotkey rightCmd-p to this command
because it is like a command palette.

### Navigation

To switch to any open window in any application,
run the "Switch Windows" command.
This displays a list of the open windows.
I assigned the hotkey rightCmd-w to this.

Select a window and press the return key to make it the active window.

Other supported actions on the selected window include
"Close Window", "Enter Fullscreen", and "Quit Application".

### Notes

Raycast Notes provides a lightweight way to capture notes.
Markdown syntax is supported.
The free plan has a limit of five notes.

There are four Raycast commands related to note-taking:

- "Create Note" creates a new note and opens the window.
- "Raycast Notes" toggles display of a floating Notes window
  that stays above all other apps.
- "Create Daily Note" opens today's note,
  titled with today's date in your region's format.
  If it doesn't exist yet, the command creates it
  with the date as a heading and places the cursor below it.
- "Search Notes" allows you to search all your notes by title and content.

### Processes

To kill the process listening on a given port,
run the "Kill Process Listening on" command.
Enter the port and press the return key.
(NOTE: This doesn't seem to work if
the process was started with "node --watch".)

### Quick Fix

The "Quick Fix" command corrects spelling and grammar errors in selected text.
By default, its hotkey is pressing the right shift key twice.
For example, it changes "Ths txt has meny speling erors."
to "This text has many spelling errors."

### Quicklinks

Quicklinks provide a fast way to open a file, folder, URL,
or application (with deep linking).
They can also provide a fast way to run a Raycast command
with a URL starting with raycast://extensions/.

To create a quicklink for a file or folder,
open Raycast, find and select the file or folder,
press cmd-k, select "Save as QuickLink",
enter a name, optionally select an icon,
select the application in which to open it,
optionally enter tags, and press cmd-return to save it.
For example, you can create a quicklink that
opens a frequently used spreadsheet in the Numbers app or
opens your Downloads folder in a new Finder window.

To create a quicklink to a URL,
run the "Create Quicklink" command and enter or paste a URL.
If you're currently viewing the page, it will be filled in automatically.
There are buttons that can be clicked to
add a [dynamic placeholder](#dynamic-placeholders) in the URL
or to create a URL for a file or folder.
The icon will default to the favicon of the web page.
Then enter a name, optionally select a different icon,
select the web browser in which to open it, optionally enter tags
and press cmd-return to save it.

A quicklink URL can contain a [dynamic placeholder](#dynamic-placeholders).
For example, to create a quicklink that searches YouTube, use the URL
`https://www.youtube.com/results?search_query={argument name="query"}`.
Raycast prompts for the search term when you open the quicklink.

To use a ready-made quicklink, open the Raycast settings,
select "Quicklinks" in the sidebar, and click "Add from Library".
Examples include Wikipedia and YouTube searches.

To open a quicklink, enter part of its name,
select it, and press the return key.
Alternatively, press cmd-k and select "Open With..."
to select the application in which to open it.

To see a list of all the quicklinks that have been created,
run the "Search Quicklinks" command.
The quicklinks are ordered by how frequently they have been used,
not alphabetically.
Select a quicklink to act on it. Then ...

- to open it with its specified application, press the return key
- to open it with a different application,
  press cmd-k, select "Open With...", and select the application
- to pin it to the top of the list, press cmd-k, and select "Pin Quicklink"
- to edit it, press cmd-k, and select "Edit Quicklink"
- to add a hotkey, press cmd-k, select "Configure QuickLink...",
  select "Set hotkey...", press the hotkey combination,
  and press the return key
- to specify an alias, press cmd-k, select "Configure QuickLink...",
  select "Set alias...", enter the alias, and press the return key
- to delete it, press cmd-k, and select "Delete Quicklink"

I created the following quicklinks, some with an alias and/or hotkey:

- Bank of America website, hotkey rightCmd-b
- Desktop directory, alias "desktop" (for quickly finding screenshots)
- my GitHub web page, alias "mg"
- my Google Translate, alias "translate"
- Project Gutenberg web page (for free e-books), alias "pg"
- Remove Background Image website, alias "bg"
- my retirement spreadsheet, alias "retirement"
- my RunningLog spreadsheet, alias "runlog"
- oMLX Chat, alias "ai" (local LLM)
- Star of Honolulu website, alias "soh"

### Reminders

To add Raycast commands for interaction with the Apple Reminders app,
install the "Apple Reminders" extension.

To create a new reminder, run the "Create Reminder" command.
This opens a dialog where the details can be entered.
Press cmd-return to create it.

Run the "My Reminders" command to find and complete reminders.
Select an option from the filter dropdown in the upper-right
to filter the reminders display to only those that are
Overdue, Today, Scheduled, All, or in a specific list.
Use "Quick Add Reminder" to add a reminder
to the default list (typically Inbox).

I assigned the hotkey rightCmd-r to open the Apple Reminders app.

### Schedule

To see scheduled Calendar app items, run the "My Schedule" command.
This displays calendar items in groups listed in the following order:
Today, Next Week, Rest of {current month}, and each month that follows.
I assigned the alias "cal" to this.

To view an item in the Calendar app,
double-click it, or select it and press the return key.

For other operations on an item, select it and press cmd-k.
These include "Create Event", "Edit Event", and "Delete Event".

To show your current or next event in the macOS menu bar,
open the Raycast settings, select "Calendar" in the sidebar,
and choose when events should appear under "Show Events in Menu Bar".
This feature is disabled by selecting "Never".

On macOS, Raycast needs permission to access your calendars.
If events are missing, open "System Settings",
select "Privacy & Security" in the sidebar, select "Calendars",
and verify that "Raycast.app" is present and enabled.

### Screenshots

The "Search Screenshots" command lists all the screenshots
currently on your computer.
Select one and then press the return key to copy it to the clipboard.
Other actions on the selected screenshot include:

- Open (in the Preview app)
- Open with... (a selected app)
- Quick Look
- Show in Finder
- Annotate in CleanShot X (if installed)
- Copy Text from Image
- Delete Screenshot
- and more

To see the screenshot settings,
select "Screenshots" in the Raycast settings sidebar.

### Script Commands

Script Commands are used to run scripts written in many languages including
AppleScript (macOS-only), Bash, C#, Go, JavaScript,
PowerShell (Windows-only), Python, Ruby, Swift, and TypeScript.

Raycast extensions to be published in the official store
must be implemented in JavaScript/TypeScript and
can use React to implement their user interface.

Let's walk through the steps to create a simple script command in TypeScript.

- Open Raycast.
- Run the "Create Script Command".
- Choose a template. I chose "TypeScript".
- Choose a mode.

  - Compact:
    This displays the last line of output in the status bar
    in the lower-left of the root search window.
    Press cmd-t to display options, including Copy with cmd-option-c.
  - Silent:
    Use this for scripts that are only run for side effects
    rather than displaying output.
    The last line of output is briefly flashed near the bottom of the screen.
  - Full Output:
    This expands into a scrollable terminal-like view
    where all output is displayed.
    It is ideal for scripts that produce multiple lines of output.
  - Inline:
    This mode is ideal for scripts that need to run repeatedly
    at a specific time interval and display a new value.
    These scripts don't require manual execution.
    They instead run automatically when Raycast is opened
    and run repeatedly at the interval set by @raycast.refreshTime.
    The value must be specified in seconds (like 30s; minimum is 10s),
    minutes (like 1m), hours (like 1h), or days (like 1d).
    The first line of their output is displayed
    after the command name in the root search (inline).
    Consider selecting "Add to Favorites" for these commands
    so they always appear near the top of the root search.
    See the example later in this section.
    Raycast only automatically refreshes the first 10 inline script commands.
    Any beyond that must be refreshed manually by selecting them
    and pressing the return key.

- Enter a title, description, and package name (optional?).
- Optionally check the "Needs confirmation" checkbox.

  If you check this checkbox,
  Raycast asks for confirmation before running the script.
  The dialog that appears will contain the script name,
  the text "Are you sure you want to run this script?",
  a "Cancel" button, and a "Run Script" button.
  This prevents accidental runs, which is useful for scripts that
  perform destructive, irreversible, or high-impact actions
  like quitting all applications or restarting the computer.

- Optionally check the "With argument" checkbox.

  If you check this checkbox, selecting the command in the root search
  displays an inline input field after the command name.
  By default, it will have the placeholder text "Placeholder".
  To change this, modify the following configuration comment
  inside the script file:
  `// @raycast.argument1 { "type": "text", "placeholder": "your name" }`

  After entering an argument value, press the return key.
  The script can access this value as a command-line argument.
  In JavaScript, it can be accessed with `process.argv[2]`.

- Verify the "Author Name" and "Author URL".
- Press cmd-return.
- Verify the "Save As" file name.
- Select the directory where it will be saved.
- Click the "Save" button.

The generated script will just output "Hello World!".
Modify it to change its functionality.

To run the script:

- Run the "Search Script Commands" command.
- Select the script in the sidebar.
- Press the return key to execute it.

After a script has been run for the first time,
it can be found by entering part of its name in the root search.

To assign an alias or hotkey to a script command,
enter part of its name in the root search,
select the script command, press cmd-k,
select "Configure Command...", and
click "Set Hotkey..." or "Set Alias...".

After modifying a script file, it may be necessary
to run the "Reload Script Commands" command.

Here's an example of a script that runs in inline mode
and displays the current temperature at your location.

```js
#!/usr/bin/env node

// Required parameters:
// @raycast.schemaVersion 1
// @raycast.title Current Temperature
// @raycast.mode inline

// Optional parameters:
// @raycast.icon ☀️
// @raycast.description This uses Open-Meteo to get the current temperature at your location.
// @raycast.refreshTime 1m

// Documentation:
// @raycast.author mvolkmann
// @raycast.authorURL https://raycast.com/mvolkmann

// Create a free ipapi.is account at https://ipapi.is/app/signup
// and get its API key.
const apiKey = 'insert-ipapi-key-here';

async function getLocalTemperature() {
  let res = await fetch(`https://api.ipapi.is/?key=${apiKey}`);
  if (!res.ok) throw new Error('Failed to resolve location');

  let json = await res.json();
  const {latitude, longitude} = json.location;

  const url = `https://api.open-meteo.com/v1/forecast?latitude=${latitude}&longitude=${longitude}&current=temperature_2m&temperature_unit=fahrenheit`;
  res = await fetch(url);
  if (!res.ok) throw new Error('Failed to fetch weather data.');

  json = await res.json();
  const temp = json.current.temperature_2m;
  const unit = json.current_units.temperature_2m;
  console.log(`${temp}${unit}`);
}

getLocalTemperature();
```

### Settings

To export all your Raycast settings into an encrypted, binary file:

- Run the "Export Settings & Data" command.
- Press the return key.
- Enter a password for encrypting the file.
- Enter it again to confirm.
- Select the directory where the file will be saved.
- Click the "Export" button.

This creates a file named
`Raycast-X-{year}-{month}-{day} {hour}.{minute}.{seconds}.rayconfig`.
The file describes data in many categories including
Clipboard History, Quicklinks, Raycast Notes, "Settings, Aliases & Hotkeys",
Snippets, Store Extensions, and Window Management Layouts.

To use those settings on another computer,

- Copy the `.rayconfig` file to the computer.
- Run the "Import Settings & Data" command.
- By default, all data categories are included.
  Uncheck the categories that should not be imported.
- Click the "Import" button.
- Select the `.rayconfig` file.
- Click the "Select File" button.
- Enter the password that was used to export the settings.
  It can be found in the Raycast settings under Advanced ... Export Passphrase.

When the "Store Extensions" checkbox is checked,
any store extensions (not local extensions) listed in the `.rayconfig` file
that aren't already installed will be installed.

### Shortcuts

Shortcuts provide an easier way to access items.
There are two kinds, aliases and hotkeys.
Aliases can be typed in the Raycast root search input
to find the associated item.
Hotkeys activate the associated item and are global,
which means they work regardless of the current application.

Aliases can be assigned to items to simplify selecting them.
When part of an alias is typed in the root search,
associated items are listed first.
For example, I assigned the alias "kn" to the Keynote application.
To assign an alias to an item, select the item, press cmd-k,
select "Configure {item-type}...", select "Set Alias...",
enter an alias, and press the return key.

The same alias can be assigned to any number of items.
Entering the alias displays all matching items.

To assign a hotkey to an item, select the item, press cmd-k,
select "Configure {item-type}...", select "Set Hotkey...",
press a key combination, and press the return key.
While it seems odd to do this, assigning a hotkey to be a double-tap
on a modifier key (command, option, control, or shift) is supported.

The same hotkey cannot be assigned to multiple items.
If this is attempted, the message "Already used by {name}" appears.
Press the return key to remove the previous assignment and keep this one.
Press the escape key to keep the previous assignment.

If you assign to a command a hotkey that
another app already uses (like cmd-c for copy),
Raycast will intercept it and trigger the Raycast command
instead of its normal functionality outside of Raycast.
Raycast only checks for conflicts with
hotkeys assigned to other Raycast commands.
Avoid this issue by not assigning hotkeys that begin with the left command key.
The right command key doesn't conflict with any macOS or application hotkeys,
so it's a good choice.

To see all the shortcuts that have been defined in Raycast,
run the Shortcuts command associated with "Raycast Settings",
not the Shortcuts application.
This lists items in five alphabetical groups which are
Applications, Extensions, Quicklinks, System, and System Settings.
Each section can be collapsed or expanded to show its items.

The dropdown in the upper-right allows the items
to be filtered in many ways to show only the items that:

- have a hotkey assigned
- have a hotkey conflict (I can't find a way to create a conflict!)
- have an alias set
- are enabled or disabled
- are in a specific category
  (Applications, Extensions, Quicklinks, System, or System Settings)

Extensions can have any number of associated commands
that each can have their own shortcuts.

The row for each item shows the item name,
its alias if any, and its hotkey if any.
The checkmark at the end of each row
allows its shortcuts to be temporarily disabled.
Most items will likely not have an alias or hotkey.

### Snippets

To enable use of snippets, open "System Settings",
select "Privacy & Security", select "Input Monitoring",
click the "+", and add the Raycast app.

To create a new snippet, enter the "Create Snippet" command.
In the "Snippet" field, enter the snippet text.
In the "Name & Icon" field, enter a name for the snippet
and optionally select an icon from a long dropdown.
There are icons for many topics, including specific programming languages.
In the "Keyword" field, enter the keyword text,
typically starting with a special character
so the keyword is unlikely to be useful literally.

To expand a snippet inside another app,
type the trigger text.

To view all the defined snippets, enter the "Search Snippets" command.

I created the following snippets:

- @@ for my email address
- +1 for the thumbs up emoji
- @lambda for the lambda character
- @log for JavaScript console.log statements

  This prompts for an expression and expands to something like
  `console.log('foo =', foo);`

A snippet can contain a [dynamic placeholder](#dynamic-placeholders).
For an example, see my @log snippet.

### Stock Prices

To see the current stock price for a given ticker symbol, and
its changes over the past day (1D), week (1W), month (1M), or year (1Y),
enter "stock {ticker}" or "${ticker}".
For example, "$aapl" for Apple stock.

Displaying the values of indexes like the Dow Jones Industrial Average,
the S&P 500, and the NASDAQ Composite is not currently supported.

### SVG Search

The Svgl extension provides the command "Search SVG Logos"
which finds tech-related SVG logos for things like
frameworks, cloud providers, developer tools, social platforms, and AI tools.
Enter text to find matching logos.
Select a logo and press the return key to copy it to the clipboard.

### System Commands

The commands described in this section focus on
those that run in both macOS and Windows,
and also those that only run on macOS.
Commands that only run on Windows are not listed here.
The commands I find most useful are in bold.

Many of these commands become more useful when
they are assigned a hotkey and executed using it.

The supported system commands include:

- **Empty Trash**
- Lock Screen
- Log Out
- Open Trash
- **Restart**
- **Show Desktop**
- Show Screen Saver
- **Shut Down**
- **Sleep**
- Sleep Displays
- **Toggle Hidden Files**
- **Toggle System Appearance**

To keep the computer awake while a long-running process finishes,
install the "Coffee" extension.
Then run the "Caffeinate" command.
To allow the computer to sleep again, run the "Decaffeinate" command.

The following commands affect audio and other media:

- Play, Pause
- Next Track, Previous Track
- Toggle Mute
- Turn Volume Up, Turn Volume Down
- Set Volume {percent}

### System Info

The "System Info" command provides information about your computer such as
CPU usage across all cores, memory usage, memory pressure, top processes,
and disk usage.

Time Machine backups are each listed as separate disks in this display.

### System Settings

To open a specific section within the System Settings app,
enter its name, select it, and press the return key.
Examples include Accessibility, Appearance, Audio, Battery, Desktop & Dock,
Displays, General, Keyboard, Mouse, Network, Notifications, Passwords,
Printers & Scanners, Privacy & Security, Sharing, Software Update, Sound,
Spotlight, Storage, Time Machine, Touch ID & Password, Users & Groups,
Wallet & Apple Pay, Wallpaper, and Wi-Fi.

### Themes

Themes customize the look and feel of Raycast.
They can specify the background, primary text, and
colors which adapt between light and dark mode.

The "Switch Theme" command enables selecting a new theme
from the set of defined themes.
Four dark and four light themes are provided.
Use the up and down arrow keys to select a theme.
The currently selected theme is previewed in the Raycast window.
It becomes the current theme when the return key is pressed.

Theme Studio is a built-in editor that is Pro-only.
It can tweak an existing theme and design a new theme from scratch.

### Time

To find the current time in another city,
type "time" followed by a city name and do not press the return key.
Pressing the return key copies the answer to the clipboard.
For example, "time Honolulu".

To find the time difference between the current location and another city,
type "time diff {city}". For example, "time diff Honolulu".

To find the time difference between two cities,
type "time diff" followed by two city names.
For example, "time diff St. Louis Honolulu".
For the current city, use "here".

To find the time to walk, drive, and take transit between two cities,
type "time from {city1} to {city2}".
For some reason this doesn't work for "St. Louis" or "Saint Louis".

### Trash

To empty the trash, enter the "Empty Trash" command.

### Typing Practice

To practice typing and measure speed, run the "Start Typing Practice" command.

### Uninstalling Applications

The "Uninstall Applications" command
displays a list of all the installed applications.
Select one to display a list containing
the application and all its supporting files.
It doesn't always find every supporting file
that a dedicated uninstaller would find.
By default, all the files are checked, but they can be unchecked.
Press the return key to move all the checked files to the trash.
They aren't actually deleted until the trash is emptied.

### Weather

To see specific weather forecasts, enter expressions like the following:

- weather here
- precipitation here
- wind here
- weather in 4 hours
- weather in Brooklyn OR Brooklyn weather

### Widgets

The "Manage Widgets" command opens a dialog where up to four widgets
can be dragged to a new row to be displayed below the root search input.
Widgets in the row can be dragged left or right to reorder them.

To remove a widget, drag it out of the widget row.

Currently the provided widgets include:

- AI Chat: Sessions: evaluates an AI chat prompt; Pro-only

- AI Usage: displays usage percentages remaining in the next 5 hours
  and the next week for selected AI subscriptions.

  To enable tracking usage of Claude and/or ChatGPT,
  open the Raycast settings, select AI in the sidebar,
  click "Models & Providers", find the "Local AI Subscriptions" section,
  and toggle them on.

  To configure the subscriptions described above,
  run the "Manage Widgets" command,
  right-click the widget and select "Configure Widget...".
  Currently only Raycast AI, ChatGPT, and Claude are supported.
  The Claude Free plan does not include Claude Code access
  and isn't tracked in the "AI Usage" widget.

  Click the widget to access additional options like usage limit resets.

- Flappy: game

- Flight Tracker: displays details about a single, selected flight

  Click the widget to display more detail.

- My Schedule: displays all the Calendar events for today

- Next Event: displays the next Calendar event

- Now Playing: displays the currently playing song in the Music app

  Click the widget to toggle between play and pause.

- Pac-Man: game

- Raycast Focus: to start a focus session

- Raycast Notes: to see a list of created notes and select one to display it

- Snake: game

- Tetris: game

- Weather: displays the weather forecast for today in the current location

  Click the widget to open the Apple Weather app.

If any installed extensions provide widgets,
those will also appear in the "Manage Widgets" window.

Widgets only appear in the root search and
only when nothing has been entered in the search input yet.

By default, the widgets are automatically sized to occupy
equal portions of the entire width of the Raycast window.
To change the size of a widget relative to the others,
press the left and right arrow keys to move focus to it
and then press cmd-plus or cmd-minus.

Use the arrow keys to navigate to a widget.
In compact mode, press the down arrow key to
move from the text input down to the first widget.
In expanded mode, press the up arrow key to
move from the first displayed item up to the first widget.

Clicking some widgets activates their default action.

Once a widget is focused:

- Press the return key to activate the widget's default action.
- Press cmd-k to see a menu of other actions.
- If there are 2 or 3 widgets displayed,
  press cmd-plus and cmd-minus to change the widget's width.
- Press cmd-option-leftArrow and cmd-option-rightArrow
  to change the widget's position within the row.
- Press cmd-shift-downArrow and cmd-shift-upArrow
  to move through scrollable items in the widget.

For more detail on using widgets in Raycast,
see [Widgets](https://manual.raycast.com/widgets).

### Window Management

Window Management is a built-in extension that,
at last check in macOS, provides 70 commands for things like
resizing and repositioning the active window.

To size and position the active window visually,
run the "Toggle Grid Overlay" command and
choose the region of the grid the window should fill.
Configured gaps are applied between windows and at the screen edges.
Run the "Restore" command to return the window
to its previous size and position.

"Save Current Layout" is a Pro command that
opens a prepopulated layout editor that can save the current
multi-application arrangement and create a new command.
When that command is run, it launches any applications
associated with the saved windows that aren't already running,
opens each of the windows, sizes them, and positions them
as they were when the layout was created.
An alias and a hotkey can be assigned to the new command.

I assigned the following aliases and hotkeys to Window Management commands:

- Left Half - lh, rightCmd-left arrow
- Right Half - rh, rightCmd-right arrow

- First Third - lt
- Center Third - ct
- Last Third - rt
- First Two Thirds - l2t
- Last Two Thirds - r2t

- First Fourth - lq (q for quarter), cmd-shift-left arrow
- Center Half - ch, cmd-shift-c
- Last Fourth - rq, cmd-shift-right arrow

- Maximize - max, cmd-shift-m

- Toggle Grid Overlay - grid

- Move to Next Display - nd, cmd-shift-n
- Move to Previous Display - pd

## <a name="dynamic-placeholders">Dynamic Placeholders</a>

Dynamic placeholders are special text wrapped in curly braces
that are replaced by computed content.
They can be used in snippets, quicklinks, and AI commands (pro).

The supported kinds of placeholders include:

- argument (`{argument name="..."}`)
- selected text (`{selection}`)
- clipboard text (`{clipboard}`)
- current date (`{date}`)
- current time (`{time}`)
- current date & time (`{datetime}`)
- current day of the week (`{day}`)
- snippet value (`{snippet name="..."}`) - only used in snippets;
  nests the result of one snippet in another
- generated UUID (`{uuid}`)
- result of a math expression to be entered (`{calculator}`)
- cursor position (`{cursor}`) - only used in snippets;
  marks the position where the cursor will be placed after inserting the text
- focused browser tab (rarely used)

An example of using an argument placeholder is
`https://www.google.com/search?q={argument name="topic"}`.
When the quicklink is activated, prompts for the arguments will appear.
Also see the "My Google Translate" quicklink
described at the end of the "Language Translation" section.

An argument placeholder can specify a default value.
For example, `{argument name="planet" default="Earth"}`.

An argument placeholder can specify options
so one can be selected from a dropdown.
For example, `{argument name="color" options="red,green,blue"}`.

An argument placeholder can use the same value in multiple places.
For example, `foo {argument name="text"} bar {argument name="text"} baz`.
A snippet defined in this way will prompt for "text" once and
insert the same value for both arguments because they have the same name.

Placeholders can use one or more modifiers to modify their value.
These include `uppercase`, `lowercase`, `trim`,
`percent-encode`, and `json-stringify`.

A `date` placeholder can specify a `format`
to use a date format other than the default.

A `date`, `time`, `datetime`, or `day` placeholder
can include an `offset` to adjust its current value.
For example, `{date offset=+1d}` for tomorrow.

A `date`, `time`, `datetime`, or `day` placeholder
can include a locale to output the value
in a locale other than the default.

For more detail on placeholders in quicklink URLs,
see <https://manual.raycast.com/dynamic-placeholders>.

## Extensions

The Raycast store offers many free extensions,
none of which are installed by default.
Many of these integrate with popular applications.
To view them, run the "Store" command.
By default, the extensions in "All Categories" are listed.
The dropdown in the upper-right can be changed
to view only the extensions in these categories:
Installed, AI Extensions, Applications, Communication, Data, Documentation,
Design Tools, Developer Tools, Finance, Fun, Media, News,
Productivity, Security, System, Web, and Other.

To see the extensions that are already installed,
open the Raycast settings (cmd-,).
They are listed in the sidebar below "Window Management".
Alternatively, run the "Store" command and
select "Installed" in the upper-right dropdown.

To install an extension from the store, select it,
press the return key to see details about it,
and press the return key again to install it.

There are two ways to uninstall an extension.

The first way uses the "Store" command.
Change the Category dropdown in the upper-right
to only show installed extensions,
select the extension to uninstall, press cmd-k,
select "Uninstall extension", and confirm.

The second way uses the Raycast settings screen.
All the installed extensions are listed in the sidebar
below "Window Management".
Select an extension, click the ellipsis in the upper-right,
and select "Uninstall Extension".
Alternatively, you can disable the extension without uninstalling it
by clicking the switch in the upper-right.

When updates to extensions installed from the Raycast Store are available,
they are automatically updated in the background.
You can also run the "Check for Extension Updates" command
to manually trigger a check.

The commands provided by each extension can be enabled or disabled.
Some extensions ship with less frequently used commands disabled
in order to avoid clutter when searching for a command.
To enable or disable specific commands, open the Raycast settings,
select the extension in the sidebar, and
check or uncheck the checkboxes after each listed command.

Popular extensions include:

- Apple Reminders: integrates with the Reminders app;
  see the "Create Reminder" command
- Clean Keyboard: locks keyboard while cleaning it;
  see the "Lock Keyboard" command
- Coffee: prevents computer from going to sleep;
  see the "Caffeinate" and "Decaffeinate" commands
- Color Picker: provides many commands related to colors
  including "Pick Color" which picks a color from a clicked pixel
- Fuzzy File Search: provides the "Search Files" command
  which does a fuzzy file name search
- GIF Search: searches for matching GIF images;
  see the "Search for GIFs" command
- Google Gemini: provides many commands including
  "AI Chat" (keeps a log of past prompts and responses),
  "Ask AI" (a one-shot), "Chat History" (displays past prompts and responses),
  "Ask About Selected Text", "Fix Spelling and Grammar", "Summarize",
  "Make Shorter", and several more
- Google Translate: translates text from one language to another
- Kill Process: displays all processes sorted on CPU percentage or memory usage,
  and can kill a selected process; can filter on name
- Music: provides many commands to control the Apple Music app

  Most of the commands are disabled by default.

  The following commands seem useful:
  - Search Apple Music

    This finds an album or track, but doesn't automatically play it.
    It is likely the most used command in the Music extension.

    To see the tracks on an album, select it
    and press cmd-shift-a for "View Track List".

    To play a track, select it and press the return key.
    That opens the Music app and selects the track.
    Once in the Music app,
    optionally use the keyboard up and down arrows to select a track,
    and press the return key to play it.

  - Play Library Album

  - Play Library Track

  - Just Play: a more minimal version of "Play Library Track"

  - Reveal Track

    This opens the currently playing track in the Apple Music app,
    but doesn't display its album. It's useful for viewing lyrics.

  - Rate Track: Select 0 to 5 stars.

  - Search Apple Music

    The first time this is run, you must sign in to Apple Music.
    Enter an artist name to see a list of their albums
    with the year and number of tracks for each.
    Select an album to open it in the Apple Music app.
    Use the keyboard up and down arrows to select a track,
    and press the return key to play it.

  - Currently Playing Track

    This displays the track title and artist inline
    in the root search after the command name.
    Select "Add to Favorites" to make it visible near the top of root search.
    This only updates once every minute.
    If no track name or the wrong track name is displayed,
    select the command and press return to refresh immediately.

  - View Recommendations

    This displays the contents of your Apple Music recommendations page
    inside the Raycast window. Double-click an album to open it.
    To play an album or track, click its play button.

- Port Manager: can kill the process listening on a given port, and more;
  see the "Kill Process Listening on" command
- Search MDN: displays MDN documentation; see the "Search Web Docs" command
- SF Symbols Search: find and copy SF symbols
  with the "Search SF Symbols" command
- Speedtest: measures internet speed; see the "Test Internet Speed" command
- Svgl: finds tech-related SVG logos
- System Monitor: displays information related to
  CPU usage, memory usage, power usage, network usage, and temperature;
  see the "System Monitor" command
- Toggle Menu Bar: toggles the visibility of the menu bar
  which is useful during screen recordings and demos;
  I assigned the hotkey rightCmd-m to this

More extensions to consider:

- 2FA Code Finder: <https://www.raycast.com/yuercl/imessage-2fa#readme>
- Brew
- Claude
- ChatGPT
- Messages
- Music
- Ollama AI
- OpenAI GPT
- YouTube Search
- Wikipedia

### Creating Custom Extensions

Raycast extensions are implemented with TypeScript, React, and Node.js.
The Raycast API provides its own UI components,
including lists, forms, and detail views that render Markdown.
Extensions can also add macOS menu bar items with actions and
optionally refresh them at a set interval.
See [Menu Bar Commands](https://developers.raycast.com/api-reference/menu-bar-commands).

1. Run the "Create Extension" command.
1. Enter a name, choose a template such as "Detail", and select the parent folder.
1. Open a terminal in the generated project folder, run `npm install`,
   and then `npm run dev`.
1. Find the new command in Raycast and run it.
   While `npm run dev` is running,
   changes to the extension are picked up automatically.

The extension's `package.json` serves as its manifest.
It declares the extension's commands, arguments, and preferences.

For more detail on creating extensions, see
[Create Your First Extension](https://developers.raycast.com/basics/create-your-first-extension),
[Extensions Guidelines](https://manual.raycast.com/extensions-guidelines),
[Manifest reference](https://developers.raycast.com/information/manifest), and
[Publish an Extension](https://developers.raycast.com/basics/publish-an-extension).

AI tools can be used to create extensions
and the widgets those extensions provide.

## Comparing to macOS Spotlight

macOS Spotlight now covers several of Raycast’s everyday uses,
though Raycast remains more customizable.
However, it seems that in most cases
the Spotlight equivalents are considerably slower.

The Raycast features that are also available in Spotlight include:

- **app launching**:
  Find and open applications.
- **file search**:
  Find and open files and folders.
- **calculator**:
  Calculate the results of math expressions.
- **conversions**:
  Convert between units and currencies.
- **clipboard history**:
  Search and reuse previously copied text, links, images, and files.
- **actions inside apps**:
  Perform app-specific tasks such as sending messages,
  creating reminders, and starting timers directly from Spotlight.
  Third-party apps can expose actions through Apple's App Intents API.
- **running shortcuts**:
  Find and execute workflows created in Apple's Shortcuts app.
- **short command aliases**:
  Spotlight's "Quick Keys" resemble Raycast aliases.
  For example, type `sm` to run the fictional "Send Message" command.
- **menu command search**:
  Find commands from the active app's menu bar without navigating its menus.

The Raycast features that are not available in Spotlight include:

- **Windows support**:
  Use the same tool across platforms (macOS and Windows).
- **extensive extension store**:
  Install community-built integrations and utilities
  that provide their own interfaces and commands inside Raycast.
  Spotlight supports third-party app actions,
  but doesn’t offer an equivalent extension marketplace.
- **snippets and text expansion**:
  Save reusable text, insert it through search,
  or expand abbreviations automatically,
  with dynamic placeholders for templates.
- **custom Quicklinks**:
  Create named links to websites, files, and folders,
  including parameterized searches.
  For example, you can create a command that
  searches a particular website for whatever you type.
- **more extensive window management**:
  Resize, position, and move windows between displays
  using commands and customizable hotkeys.
  macOS has its own window tiling, but Raycast
  supplies a broader command-driven interface.
- **global hotkeys for individual commands**:
  Assign a keyboard combination that runs a Raycast command
  immediately from any app.
  Spotlight's Quick Keys must be typed after opening Spotlight.
- **richer clipboard tools**:
  Pin and edit entries, extract text from images,
  paste in different formats, and turn clips into snippets.
  Raycast also supports much longer retention.
- **custom script commands**:
  Expose your own scripts as searchable commands
  with arguments and displayed output.
  Spotlight can run automation through Shortcuts,
  but lacks Raycast’s direct script-command system.
- **integrated, multi-model AI workspace**:
  Raycast Pro (paid) offers AI chat, reusable AI commands,
  model selection, and AI-powered extensions.
  This goes beyond launching an AI app or running an AI-enabled Shortcut.

## Comparing to the Windows Search bar

Windows provides a Search bar that, like macOS Spotlight,
acts as a system-wide application launcher and does much more.
By default, it is placed to the right of the Start button on the taskbar.
However, it can be configured to only show an icon or be hidden entirely.

Press Win + S to open Windows Search,
even if the search box is hidden from the taskbar.
Pressing Win + S also displays past searches.

The Search bar can also:

- find files by name or content
- perform web queries using Bing and
  display the results in the default browser
- launch tools like cmd, Device Manager, Disk Cleanup,
  msconfig, powershell, and regedit.
- jump to specific menus in Settings or Control Panel
- evaluate basic math expressions
- perform unit conversions (e.g. "5 km in miles")
- perform currency conversions (e.g. "100 usd to eur")
- execute natural language commands to adjust system settings
  (e.g. "Turn on dark mode")
- move the currently focused window (e.g. "Snap this window left")
- minimize applications (e.g. "Minimize all but Excel")
- open applications and position them
  (e.g. "Open Notepad and Calculator snapped")
- make a phone call (e.g. "Call {contact name or number}")
- send a text message (e.g. "Text {contact name} {message}")
- find your linked phone (e.g. "Find my phone")
- open an app on your linked phone (e.g. "Launch {app name} on my phone")

In Classic mode, only files in standard folders like
Desktop, Documents, Pictures, and Music are indexed and searched.
In Enhanced mode, additional files are indexed and searched.
To narrow the scope of the search, add prefixes like
`apps:`, `documents:`, `email:`, `folders:`, `music:`,
`photos:`, `settings:`, `videos:`, and `web:`.
Searches can also filter on metadata such as
`kind:document`, `datemodified:today`, `size:>10MB`, or `ext:.pdf`.
