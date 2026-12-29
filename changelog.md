# Versions

## v1.3.0

- 2026-12-29
- Nametag
    - Folded nametags with a blank or mirrored back side
    - Settings for nametag size, paper size, inset and flag size
    - Trim lines can be hidden
    - 6 backgrounds to select from. An image can still be uploaded
- Input
    - Optional columns `logo-left`, `logo-right`, `bg-image` and `text-color` change a single nametag
    - Text is printed exactly as written. Characters such as `@` no longer stop the app
    - The number of rows is limited. The limit is shown at the input
    - The number of nametags and any ignored input are shown below the data
    - Country codes can be in upper or lower case
    - Messages for missing columns, repeated columns, wrong encoding and values that are not valid
    - Added example files in `example-input`
- Fonts
    - Any font from Google Fonts can be selected
    - Other writing systems, symbols and emoji are printed with Noto fonts
    - A message is shown if a font can not be downloaded or if letters are missing
- Interface
    - The app can be used while a preview is created. The last preview is kept if an input is not valid
    - Update, Reset and Download stay at the bottom of the sidebar
    - Reset asks for confirmation and also clears uploaded images
    - Sliders for logo height, font size and line spacing
    - White sidebar and Geist as interface font
    - Added a favicon
    - SVG images can be uploaded
- Deployment
    - R 4.6.2 and Quarto 1.11.10
    - The container runs Shiny Server on port 3838 instead of 8787
    - Images are also pushed to GHCR
    - Added a pixi environment to run the app locally
- Other
    - Files of all users are also deleted when the app is stopped
    - The template is replaced by the `nbis-nametag` extension
    - `nametag.qmd` is renamed to `preview.qmd`
    - Only 6 Lato font files are included

## v1.2.3

- 2025-06-30
- Added more logos and simplified logo names

## v1.2.2

- 2025-06-29
- Nametag
    - Added `line5` with country name and flag for country codes
    - Logos can be uploaded
    - Logos are in SVG format
    - Fixed problems with UTF-8 text
- Interface
    - Updated help and preview
    - Added a description for shared links
    - Corrected link
- Other
    - Updated Quarto

## v1.2.1

- 2025-01-10
- Corrected Lato font

## v1.2.0

- 2025-01-01
- Nametags are created with Quarto and Typst
- Logos
    - Logos are listed from the logo folder
    - Added more logos
- Other
    - Added GPL-3 license
    - Changed file name to lowercase

## v1.1.2

- 2020-12-07
- Updated formatting and preview

## v1.1.1

- 2020-11-18
- Updated formatting and style

## v1.1.0

- 2020-11-04
- Nametag
    - Added new logos and a title logo
    - Updated plotting device
- Interface
    - Input is checked and messages are shown if it is not valid
    - Disabled font input
- Deployment
    - Added a container and GitHub actions
    - Fixed port
- Other
    - Files are created in a temporary folder

## v0.2

- 2019-06-02
- Fixed pages after the first not being exported
- The version is shown in the app

## v0.1

- 2019-05-29
- First version
