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
All its features can be accessed from the Mac menu bar.

There are two plans: Basic (a $35 one-time purchase) and Pro ($10/month).
Both plans include all the Mac app features.
The Basic plan provides one year of updates,
whereas the Pro plan provides continuous app updates.
The Basic plan provides 1 GB of cloud storage,
whereas the Pro plan provides unlimited cloud storage.
The Pro plan also adds advanced cloud features.

## Screen Capture

CleanShot X provides many options for capturing part of the screen
and saving the capture as an image or copying it to the clipboard.
The image format defaults to PNG but can be configured.

The following menu bar options provide different ways to capture the screen.

1. All-In-One

   This opens a toolbar for switching between capture modes.
   You can set exact dimensions for a screenshot,
   lock the aspect ratio, and reuse your last selection.

1. Capture Area

   With this option, you specify what to capture
   by dragging out a rectangular area of the screen.

1. Capture Window

   With this option, the cursor turns into a camera,
   and you click the window to capture.
   You can capture the window with a background
   or make it transparent, with or without a shadow.
   You can also change or remove the background after capture
   in the Annotate tool.

1. Capture Fullscreen

   With this option, the entire screen containing the mouse pointer is captured
   without any additional action on your part.
   When you select this option, CleanShot X always
   captures the screen containing the menu bar.
   To capture another screen, move the mouse pointer to it
   and press the shortcut for this option, which is cmd-shift-3.

1. Scrolling Capture

   This option captures content that
   extends beyond the visible area of a window
   and supports both vertical and horizontal scrolling.
   There are four steps for a vertical capture:

   1. Drag to specify the area to be captured, making sure to include
      the bottom where more content will scroll into view.
   1. Click the "Start Capture" button.
   1. Scroll downward through the content or click the "Auto-Scroll" button.
   1. Click the "Done" button.

   For a horizontal capture, scroll sideways through the content.

1. Capture Text (OCR)

   With this option, you drag out a rectangle around the text to be captured.
   CleanShot X copies the text to the clipboard
   so you can paste it anywhere that accepts text.
   You can also use this tool to read a QR code by selecting the area around it.

1. Capture Previous Area

   This option is similar to Capture Area
   but doesn't require dragging out the area to capture.
   It instead uses the same rectangular region selected previously.

1. Self Timer

   With this option, a selected screen area is captured
   after a specified delay rather than immediately.
   This is useful for capturing menus, tooltips, popovers,
   and other temporary UI elements that
   disappear when you initiate a normal screenshot.
   The delay defaults to 5 seconds but can be configured.

After each capture, a scaled-down Quick Access Overlay image appears.
By default, it will be in the lower-right corner of the screen,
but the position can be configured.

When a new capture is started, all Quick Access Overlays
disappear until the new capture completes.

On a computer with multiple monitors, all Quick Access Overlays
automatically move to the monitor containing the cursor.

<img title="CleanShot Quick Access Overlay"
  alt="CleanShot Quick Access Overlay" style="width: 25%"
  src="/blog/assets/cleanshot-quick-access-overlay.png">

Hovering over it reveals the following buttons:
Copy, Save, Close, "Open Annotate tool", "Pin to the screen",
and "Upload to CleanShot Cloud".
See the "CleanShot Cloud" section below.

<img title="CleanShot Quick Access Overlay with hover"
  alt="CleanShot Quick Access Overlay with hover" style="width: 50%"
  src="/blog/assets/cleanshot-quick-access-overlay-hover.png">

By default, the capture isn't saved until the Save button is pressed.
CleanShot X saves the file in the Desktop directory with the name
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

When "Save" is enabled, Quick Access Overlays contain a "Move to Trash" button,
represented by a trash can icon, instead of a Save button.

To configure where the file is saved:

1. Click the CleanShot X icon in the macOS menu bar.
1. Select Settings.
1. Select General.
1. Locate "Export location" and click the "Choose..." button.
1. Select a target directory.

To configure the file name used for captures:

1. Click the CleanShot X icon in the macOS menu bar.
1. Select Settings.
1. Select Advanced.
1. Adjust the options under "File Name".

If you dismiss the overlay and automatic saving is disabled,
you may still be able to recover past captures
by selecting "Capture History" in the CleanShot X menu bar menu.
However, this is temporary storage and
should not be relied upon for permanent retention.

If you click the edit button (pencil icon) in the Quick Access Overlay,
the Annotate tool opens so you can annotate and modify the image
in various ways.

<img title="CleanShot Annotate tool"
  alt="CleanShot Annotate tool" style="width: 70%"
  src="/blog/assets/cleanshot-annotate-tool.png">

The Color and Thickness dropdowns pictured above
change based on the selected tool.

| Tool             | Controls                                      |
|------------------|-----------------------------------------------|
| Move             | none                                          |
| Rectangle        | color and line thickness                      |
| Filled Rectangle | color                                         |
| Ellipse          | color and line thickness                      |
| Line             | color and line thickness                      |
| Arrow            | color, line thickness, and arrow style        |
| Text             | color, font size, and font style              |
| Redact           | redaction style and amount                    |
| Spotlight        | shape and brightness outside it               |
| Counter          | color, size, and numbering type               |
| Draw             | color, line thickness, and lock/unlock canvas |
| Highlighter      | color, thickness, and lock/unlock canvas      |

With the Draw tool, when the canvas is locked,
more drawing segments can be added.
When it is unlocked, the drawn segments can be dragged to new locations.
Regardless of the lock state, the color and line thickness
of the drawn segments can be changed.

When you drag the Highlighter tool over text,
the highlight must be a horizontal line,
and its thickness matches the text regardless of the selected thickness.
The lock button prevents the highlight you've drawn from being selected.
This allows you to apply multiple highlights over the same area
without accidentally selecting or moving the existing ones.

The Annotate tool can also crop, resize, rotate, and flip images.
To combine images, drag another image into the Annotate window
and position it on the canvas.
Save the result as a `.cleanshot` project file if you want to
reopen it and revise individual annotations later.

The "Add background" button is a toggle.
When selected, a left nav opens, as shown in the screenshot above.
When deselected, the left nav disappears.
Adding a background to the image adds padding around it.
The background can be filled with selected gradient colors,
a wallpaper, a blurred image, or a plain (solid) color.

The Padding slider modifies the amount of padding.

The Inset slider modifies the space inside the image.

The "Auto-balance" checkbox causes the space around the screenshot content
to be adjusted to align it visually.
The change is so subtle that I can't detect a noticeable difference.

The Shadow slider controls the amount of shadow displayed on the image edges,
inside the padding.

The Corners slider controls the corner radius applied to the image.

The Alignment buttons control the placement of the image inside the padding.
Centered alignment is the default and the most common choice.

The Ratio dropdown controls the aspect ratio of the image.
The default ratio of Auto keeps the ratio of the original image,
with evenly applied padding, if any.

The zoom dropdown at the bottom is useful for fine editing
but doesn't affect the saved image.

The "Drag Me" button is used to drag the annotated image
into another application that accepts dragged images, like Keynote.

The Share button presents options for sharing the image in many ways
with people and applications.

The Pin button pins a scaled-down, floating copy of the image
to the screen so it always appears above other windows.
It can serve as a reminder to finish working with the image later.
Right-click inside it and select "Open Annotation Tool" to resume editing.

The "Copy to clipboard" button does what its name implies.
The image can then be pasted in another application.

The "Upload to Cloud" button does what its name implies
and closes the Annotate window.
To see the images that have been uploaded,
visit your "CleanShot Cloud" website.
See the "CleanShot Cloud" section below for more detail.

## Capture History

To see a list of past captures, click the CleanShot X menu item
and select "Capture History...".
The captures are ordered from most to least recent.

To restore a past capture, hover over it and click its "Restore" button.

Right-click a past capture for more options that include
"Open Annotation Tool...", "Pin to the screen",
"Quick Look", "Copy", "Restore", and "Delete".

You can configure how long CleanShot X stores captures.
To view and adjust this setting, open the CleanShot X settings,
select Advanced in the left nav, and
look under "Capture History" for "Keep history".
The options are "Disabled", "1 day", "3 days (default)",
"1 week", and "1 month".

## Annotating Existing Files

CleanShot X can annotate a range of supported image files
regardless of whether it created them.
The supported image formats include
BMP, cleanshot, GIF, HEIC, JPEG, PNG, TIFF, and WebP.
To annotate an image file, click the CleanShot X menu bar icon,
select "Open...", select the file to annotate, and click the Open button.
Alternatively, right-click an image file in the Finder,
hover over "Open With...", and select "CleanShot X".

## CleanShot Cloud

CleanShot Cloud provides cloud storage for your assets,
which can be images and screen recordings.
It provides an easy way to share assets with others.
The Basic plan includes 1 GB of space,
and the Pro plan includes unlimited space.

Both Basic and Pro support comments on shared captures and video transcription.
Shared recordings can display captions and a searchable transcript.
You can also search your uploads by
transcript text, screenshot content, or tags.

Pro plans also provide:

- A custom domain and branding for shared captures.
- File access controls, password protection, and expiration for shared links.
- Team management with centralized access controls, single sign-on (SSO),
  and automated user provisioning using the
  System for Cross-domain Identity Management (SCIM).

To see your "CleanShot Cloud" page, browse to https://cleanshot.com,
click "Log in", and enter your credentials.
The screenshot below shows this page with two uploaded assets,
a screen recording and a screen capture.

<img title="CleanShot Cloud"
  alt="CleanShot Cloud" style="width: 100%"
  src="/blog/assets/cleanshot-cloud.png">

Each asset appears in a rectangle containing its name,
the date and time it was uploaded, and the buttons described below.

To rename an item, hover over it and click its Rename button.
Then type the new name and press Return.

To download an item, hover over it and click its Download button.
By default, it will be downloaded into the ~/Downloads folder.

To share an item with others,
click the "Copy link" button in its lower-right corner.
This copies its URL to the clipboard.
To share the URL, paste it into an email, text message,
or other kind of communication with other users.

To delete an item, hover over it and click its Delete button.
A confirmation dialog will appear.
Click the Delete button to confirm.

## Screen Recording

To create a screen recording, click the "CleanShot X" logo in the menu bar
and select "Record Screen".
Drag out a rectangle to define the part of the screen to record, or
press the space bar and click any window to record only that window.

The capture interface shown below will appear.

<img alt="CleanShot X Record Screen controls" style="width: 35%"
  src="/blog/assets/cleanshot-record-screen-controls.png">

Many settings can be changed by clicking the settings icon
(three vertical sliders) in the upper-left corner.
This opens the settings dialog below.

<img alt="CleanShot X Record Screen settings" style="width: 60%"
  src="/blog/assets/cleanshot-record-screen-settings.png">

By default, the "Show Keystrokes" feature is set to "Show only command keys".
To avoid showing keystrokes, turn the "Show keystrokes" toggle off.
To show all keystrokes, change the "Show keystrokes" option to "Show all keys".

To begin recording, click "Record Video", "Record GIF",
or "Record in Studio Mode".
Your choice determines what happens when you stop the recording
and which editing options are available.

When you stop a recording made with "Record Video", an audio dialog appears.
This allows you to preview the video,
including audio from the microphone and the system.
There are sliders that adjust the volume of each.

If you recorded both microphone and system audio,
click the "Don't Merge" button to
keep those audio tracks separate with their own volumes, or
click the "Merge Audio" button to merge them into a single audio track.

Next, a floating screenshot appears in the lower-right corner of the screen.
Hover over it to reveal a Quick Access Overlay.
Click the "Open Video Editor" button (scissors icon)
to edit the video in limited ways.

When you stop a recording made with "Record in Studio Mode",
the Video Editor opens.
The editor offers more editing options in Studio Mode than in "Record Screen",
including changing the cursor size, smoothing cursor movement,
editing keystroke overlays, and modifying the webcam placement.

<img alt="CleanShot X Video Editor" style="width: 100%"
  src="/blog/assets/cleanshot-record-in-studio-mode.png">

Editing options include:

- hide/show cursor
- change cursor size, style, and motion (Natural or Smooth)
- add a press effect to mouse clicks

  The effect makes the mouse cursor briefly shrink when you click
  and then return to its normal size, creating a visual impression
  of the cursor physically pressing into the screen.

- add a ripple animation to mouse clicks

  A colored circle radiates outward from the click location,
  providing a more noticeable visual indication.

- hide/show keystrokes
- change keystroke display size, style, and position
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
- select the amount of motion blur
- select zoom animations (Smooth or Dynamic)

To rename a screen recording, click its title at the top and enter a new name.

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

To delete a zoom segment, select it and press the Delete key.

To split a video clip into two so one can be trimmed or deleted,
move the scrubber to the timestamp where the split should occur
and select Edit ... Split Clip at Playhead (or press cmd-b).
To trim a clip, drag one of its ends.
To delete a clip, select it and press the Delete key.

CleanShot X doesn't support inserting video clips into an existing video.
Consider using other apps to do that, such as iMovie, which is free.
iMovie also supports adding transitions, text overlays,
narration, and background music.

To upload a screen recording to CleanShot Cloud,
click the cloud button in the upper-right corner.
