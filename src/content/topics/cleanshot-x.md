---
navigation:
  key: CleanShot X
layout: topic-layout.njk
---

## Overview

[CleanShot X](https://cleanshot.com) is an
all-in-one screenshot and screen recording utility for macOS
designed to replace the built-in Apple capture tools
with a faster, more feature-rich workflow.
It runs in the Mac menu bar and
displays a floating Quick Access Overlay whenever you capture something,
making it easy to copy, save, drag-and-drop, or edit captures immediately.

## Screen Capture

CleanShot X provides five options for capturing the screen as a PNG image.

1. Capture Area

   With this option, you specify what to capture
   by dragging out a rectangular area of the screen.

1. Capture Window

   With this option, the cursor turns to a camera
   and you click the window to capture.

1. Capture Fullscreen

   With this option, the entire screen containing the mouse pointer is captured
   without any addition action on your part.
   When this option is selected from the menu bar,
   it always captures the screen containing the menu bar.
   To capture another screen, move the mouse pointer to it
   and press the shortcut for this option, which is cmd-shift-3.

1. Scroll Capture

   This option captures a scrollable area that can be larger than its window.
   There are four steps:

   1. Drag to specify the area to be captured, making sure to include
      the bottom where more content will scroll into view.
   1. Click the "Start Capture" button.
   1. Scroll downward through the content.
   1. Click the "Done" button.

1. Capture Text (OCR)

   With this option, you drag out a rectangle around the text to be captured
   and the text is copied to the clipboard,
   ready to paste anywhere that accepts text.

After each capture, a "Quick Access Overlay" appears
in the lower-right corner of the screen.
Initially this just displays a scaled-down version of the captured image.

<img title="CleanShot Quick Access Overlay"
  alt="CleanShot Quick Access Overlay" style="width: 25%"
  src="/blog/assets/cleanshot-quick-access-overlay.png">

Hovering over it reveals the following buttons:
Save (or Copy), Move to Trash (trashcan), Close
"Open Annotate tool", "Pin to the screen", and "Upload to CleanShot Cloud".

<img title="CleanShot Quick Access Overlay with hover"
  alt="CleanShot Quick Access Overlay" style="width: 50%"
  src="/blog/assets/cleanshot-quick-access-overlay-hover.png">

By default, the capture isn't saved until the Save button is pressed.
It saves the file in the Desktop directory with the name
`CleanShot {year}-{month}-{day} at {hour}.{minute}.{second} {AM|PM}.png`.

To configure CleanShot X to automatically save captures:

1. Click the CleanShot X icon in the macOS menu bar.
1. Select Settings.
1. Select General.
1. Locate the "After Capture" settings.
1. Enable "Save" for screenshots and/or screen recordings.
1. Optionally enable "Copy file to clipboard" for screenshots.
1. Leave "Show Quick Access Overlay" enabled if you still want
   convenient access to editing, copying, and sharing.

To configure where the file is saved:

1. Click the CleanShot X icon in the macOS menu bar.
1. Select Settings.
1. Select General.
1. Locate the "Export location", click the "Choose..." button.
1. Select a target directory.

To configure the file name used for captures:

1. Click the CleanShot X icon in the macOS menu bar.
1. Select Settings.
1. Select Advanced.
1. Adjust the options under "File Name".

If you dismiss the overlay and automatic saving is disabled,
you may still be able to recover captures
using Capture History in the CleanShot X menu bar menu.
However, this is temporary storage and
should not be relied upon for permanent retention.

If you click the edit button (scissors icon) in the Quick Access Overlay,
an Annotate tool window is opened which allows the image
to be annotated and modified in various ways.

<img title="CleanShot Annotate tool"
  alt="CleanShot Annotate tool" style="width: 70%"
  src="/blog/assets/cleanshot-annotate-tool.png">

TODO: Describe each of the buttons inside it.

## Annotating Existing Files

CleanShot X can annotate any image file
regardless of whether it created the file.
To do so, click the CleanShot X menu bar icon, select "Open...",
select the file to annotate, and click the Open button.
Alternatively, right-click an image file in the Finder,
hover over "Open With...", and select "CleanShot X".

## Screen Recording

To create a screen recording, click the "CleanShot X" logo in the menu bar
and select "Record Screen".
Drag out a rectangle to define the part of the screen to record, or
press the space bar and click any window to record only that window.

The control panel shown below will appear.

<img alt="CleanShot X Record Screen controls" style="width: 35%"
  src="/blog/assets/cleanshot-record-screen-controls.png">

Many settings can be changed by clicking the settings icon
(looks like three vertical sliders) in the upper-left.
This opens the settings dialog below.

<img alt="CleanShot X Record Screen settings" style="width: 60%"
  src="/blog/assets/cleanshot-record-screen-settings.png">

By default, the "Show Keystrokes" feature is set to "Show only command keys".
To avoid showing keystrokes, turn the "Show keystrokes" toggle off.
To show all keystrokes, change the "Show keystrokes" option to "Show all keys".

To begin recording, click the "Record Screen" or "Record in Studio Mode".
The difference between these is what happens you stop the recording
and what editing options are available.

When recording is stopped in "Record Screen", an audio dialog appears.
This allows you to preview the video,
including audio from the microphone and the system.
There are sliders that adjust the volume of each.
Click the "Don't Merge" button to
keep those audio tracks separate with their own volumes, or
click the "Merge Audio" button to merge them into a single audio track.
Next, a Quick Access Overlay appears in the lower-right corner of the screen.
Click the "Open Video Editor" button (scissors icon)
to edit the video in limited ways.

When recording is stopped in "Record in Studio Mode",
the Video Editor is opened.
This supports more editing options than in "Record Screen",
including changing the cursor size, smoothing cursor movement,
editing keystroke overlays, and modifying the webcam placement.

<img alt="CleanShot X Video Editor" style="width: 100%"
  src="/blog/assets/cleanshot-record-in-studio-mode.png">

Editing options include:

- hide/show cursor
- change cursor size, style, and motion (Natural or Smooth)
- hide/show keystrokes
- change keystroke display size size, style, and position
- show only command keys or all keys
- exclude/include microphone audio
- change microphone volume
- exclude/include system audio
- change system audio volume
- hide/show camera
- change camera size, shape (Circle, Square, Rectangle, or Vertical),
  and position
- change the background (including gradient colors)
- add wallpaper
- change the aspect ratio, padding, shadow, and corner radii
- select amount of motion blur
- select zoom animations (Smooth or Dynamic)

To add zoom segments to the video, 
click an empty spot just above the video track where the zoom should begin
and drag to where it should end.
This is best done in a section of the video where the screen is not scrolling.
Each zoom segment is represented by a rounded rectangle
that can be dragged left and right.
The rectangle is blue when selected and gray when not selected.
Either end of a zoom rectangle can be dragged to change its start and end.
To configure a particular zoom, select it and then modify its
zoom level, mode (Follow Cursor or Manual), and animation settings.
Manual zooms can be dragged to a specific area of the video
whose size is determined by the zoom level.

To delete a zoom segment, select it and press the delete key.
