:newspaper: [Digao Dalpiaz News on Telegram](https://t.me/digaodalpiaznews)

[![YouTube](https://img.youtube.com/vi/rDRJqccQlkw/0.jpg)](https://www.youtube.com/watch?v=rDRJqccQlkw)

*The video is in Brazilian Portuguese. To view translated subtitles, enable automatic translation in YouTube’s subtitle settings.*

# DzHTMLText
## HTML label component for Delphi and Lazarus

![Delphi Supported Versions](https://img.shields.io/badge/Delphi%20Supported%20Versions-XE3..13-blue.svg)
![Platforms](https://img.shields.io/badge/Platforms-Win32,Win64,Android,iOS,Mac,Linux-red.svg)
![Auto Install](https://img.shields.io/badge/-Auto%20Install%20App-orange.svg)
![VCL and FMX](https://img.shields.io/badge/-VCL%20and%20FMX-lightgrey.svg)
![Lazarus support](https://img.shields.io/badge/-Lazarus%20support-green.svg)
![CJK line break](https://img.shields.io/badge/-Chinese+Japanese+Korean%20line%20break%20support-yellowgreen.svg)
![RTL notation](https://img.shields.io/badge/-RTL%20notation-purple.svg)

[![ko-fi](https://ko-fi.com/img/githubbutton_sm.svg)](https://ko-fi.com/C0C53LVFN)

- [What's New](#whats-new)
- [Component Description](#component-description)
- [Available tags](#available-tags)
- [Installing](#installing)
- [Component Properties](#component-properties)
- [Events](#events)
- [Procedures/Functions](#proceduresfunctions)
- [Link Reference Tag](#link-reference-tag)
- [Spoiler Tag](#spoiler-tag)
- [Link object](#link-object)
- [Image Tag](#image-tag)
- [Div Tag](#div-tag)
- [Tab Tag](#tab-tag)
- [Literal tag character](#literal-tag-character)
- [Chinese/Japanese/Korean line break](#chinesejapanesekorean-line-break)
- [Auto Scaling](#auto-scaling)
- [Color Notation](#color-notation)
- [Formatted Message Dialog Component](#formatted-message-dialog-component)
- [Donate](#donate)

## What's New

- 12/31/2026 (Version 6.14)

   - Fixed VCL system colors being resolved from the wrong style in the form designer (#102, thanks to @FranmoFR).
   - Fixed tokenization of supported HTML entities so escaped text is decoded correctly (#111, thanks to @FranmoFR).
   - Included text from nested `<div>` blocks in `PlainText`, preserved their internal line breaks, and refreshed the result when `GeneratePlainText` changes (#112, thanks to @FranmoFR).
   - Improved queued visual-item processing for long sequences containing only punctuation (#113, thanks to @FranmoFR).
   - Reused the VCL bitmap buffer for opaque painting and repainted its background on every frame (#113, thanks to @FranmoFR).
   - Cached VCL image-list icons and cleared the cache when the text or image list changes (#113, thanks to @FranmoFR).
   - Fixed VCL layout rebuilding on every paint, which could repeatedly trigger `OnRetrieveImgRes` for unchanged content (#110, thanks to @FranmoFR).
   - Fixed layout corruption when an `<img:index>` tag has no image list or references an unavailable image (#109, thanks to @FranmoFR).

- 01/23/2026 (Version 6.13)

   - Fixed line-break detection on Android.

- 01/17/2026 (Version 6.12)

   - Added support for justified alignment.
   - Added the `FullWidth` property.
   
<details>
  <summary>Click here to view the entire changelog</summary>

- 11/22/2025 (Version 6.11)

   - Fixed compilation with Delphi 10.3 and earlier (`TImageList.IsScaled` is only available in Delphi 10.4 and later).

- 11/22/2025 (Version 6.10)

   - Fixed compilation with Lazarus (`TImageList.IsScaled` is only available in Delphi).

- 08/16/2025 (Version 6.9)

   - Fixed full support for VCL themes.
   - Fixed image scaling in VCL when using an image list with `Scaled=True`.
   - Fixed the internal builder order in VCL to prevent incorrect construction when loading a scaled form.

- 03/15/2025 (Version 6.8)

   - Added support for right-to-left (RTL) text.
   - When using a div without the `holdprops` parameter (the default), its horizontal text alignment now uses the component’s predefined horizontal alignment.

- 01/26/2025 (Version 6.7)

   - Fixed compilation with Lazarus (GDI+ units).

- 11/14/2024 (Version 6.6)

   - Use the Windows GDI API to draw rounded divs in VCL.
   - Fixed an access violation during VCL DPI scaling caused by accessing `TForm.Monitor` too early.

- 10/14/2024 (Version 6.5)

   - Added the `radius` property to the div tag.

- 03/26/2024 (Version 6.4)

   - Fix Delphi XE3 compiling (Design packages and FMX FillRect)

- 03/25/2024 (Version 6.3)

   - Reviewed VCL font scaling; height is calculated using the default screen PPI.

- 03/24/2024 (Version 6.2)

   - Better FMX design-time border (using the Delphi pattern).
   - Preserve the FMX canvas state so font changes and other canvas properties do not affect how other controls on the form are painted.

- 02/26/2024 (Version 6.1)

   - Added opacity support in FMX.

- 02/23/2024 (Version 6.0)

   - Added design packages. Build all packages and install only the design packages. *The old packages became runtime-only packages. If you previously installed the component, Delphi may report that a runtime-only package cannot be installed. You can ignore this message; the package will not be installed or loaded at design time.*
   - Added a syntax error list. At design time, right-click the component and select “Show Syntax Errors.” The component’s border turns red when syntax errors are present.
   - Fixed word-bound calculations on some FMX platforms, including Android. The component previously used `MeasureCanvas` before the canvas was available, and some platforms returned bounds that were too small. It now builds tokens when the actual canvas becomes available, preventing the last characters of words from being clipped.
   - Fixed first-line tab margins and overlapping margins between tabs, list items, and paragraph indents.
   - Reintroduced `<FLOAT>` tag (as obsolete tag).

- 02/20/2024 (Version 5.3)

   - Reorganized the component folders. Delete the previous component folder before installing this version. **WARNING: The DCU output folder changed to `Lib\{Platform}\{Config}`. Review your library paths.**
   - Added auto-install support for Delphi 12.

- 01/21/2024 (Version 5.2)

   - Fixed the left margin after unordered and ordered list tags.
   - Reintroduced `<T>` and `<TF>` tags.
   - Added the public `PlainText` and `GeneratePlainText` properties; removed the `HTMLToPlainText` method.

- 01/12/2024 (Version 5.1)

   - Improved color notation for VCL, FMX, and HTML. See the Color Notation section.

- 01/05/2024 (Version 5.0)

   | :exclamation: Component breaking changes                                              |
   |---------------------------------------------------------------------------------------|
   | Tags `<T>`, `<TF>` and `<FLOAT>` have been removed                                    |
   | Please use new tag `<DIV>`                                                            |
   | (`<T>` and `<TF>` reintroduced in version 5.2, `<FLOAT>` reintroduced in version 6.0) |

   - **New component engine.**
   - Improved token processing performance
   - Added FMXLinux support.
   - Refactored VCL scaling.
   - Fixed Lazarus Scaling (Lazarus IDE stores Design DPI)
   - Added the `<DIV>` tag.
   - Removed the `<T>`, `<TF>`, and `<FLOAT>` tags; use the new `<DIV>` tag instead.
   - Added the `<H>` header tag.
   - Added the `<STYLE>` tag for custom styles.
   - Bold, italic, underline, and strikeout tags now support an “off” parameter.
   - The spoiler tag can now display its content expanded by default.
   - Fixed the offset tag so the background color no longer extends into the offset area.
   - Fixed compilation on Linux with Lazarus (`DEFAULT_DPI` constant).
   - Removed DesignDPI property (**WARNING!!! If you defined a value other than the default in this property, when opening the form, this value will be removed, but that's okay, because the design of forms in Delphi is always based on 96 pixels per inch**)
   - Added automatic scaling on Linux with Lazarus.
   - Removed the `TFontPt` class; font size now uses `TPixels`.
   - Added support for decimal values in all FMX `TPixels` parameters.
   - Fixed FMX tag parameters to use a period (`.`) as the decimal separator for `TPixels` values.
   - Made spoiler names case-insensitive.
   - Added the read-only `ParagraphCount` property.
   - Added the `LineHorzAlign` and `ParagraphSpacing` properties.
   - Added support for spaces in tag parameters (automatically trimmed).
   - Added the `AutoBreak` property.
   - Added support for tag parameters split across multiple lines.
   - Automatically insert a space between lines when using `<NBR>` or when `AutoBreak` is disabled.
   - Changed `TDHLinkRef.Text` to use `TStringBuilder`.
   - Set the left margin for ordered and unordered list items so wrapped lines align with the item text.
   - The `<BR>` tag now accepts a parameter to choose between a new paragraph and a continuous line.
   - Added the `<PI>` tag for paragraph indentation.
   - Added the `Transparent` property for VCL.

- 12/05/2023 (Version 4.4)

   - Fixed compilation with Lazarus (the `ScalingUtils` directive).

- 12/04/2023 (Version 4.3)

   - Fixed `RetrieveMonitorPPI` on platforms that do not use delayed DLL loading (Lazarus). Previously, this could cause an error on Windows versions earlier than 8.1 because the component tried to load `SHCORE.DLL` even when it was not needed.

- 06/19/2023 (Version 4.2)

   - DPI Scaling improvements
   - Added the `DesignDPI` property (VCL on Windows only).
   - Simplified VCL and FMX units using the `INCLUDE` directive.
   - Added `ScalingUtils` to the VCL package.
   - Removed the GenUnit application.
   - Added component DCR icons with transparency.
   - Added aliases for internal types (`TAnyRect`, `TAnyColor`, `TAnyPoint`, and others) to prevent naming conflicts with other units.
   - Fixed an FMX background-sizing issue when bounds are not integer values.

- 04/26/2023 (Version 4.1)

   - Fixed Delphi 10 Seattle compiling (conditional directive about GetDesignDpi)

- 04/11/2023 (Version 4.0)

   - Added DPI scaling support for VCL on Windows and Linux.

- 04/07/2023 (Version 3.11)

   - Added the `<LINE>`, `<VALIGN>`, and `<OFFSET>` tags.
   - Fixed `MaxWidth` so it calculates the correct text width when borders are used.

- 01/02/2022 (Version 3.10)

   - Fixed canvas usage while the component loads in FMX by using `MeasureCanvas`. This prevents a canvas access violation during loading (issue #65).

- 11/03/2021 (Version 3.9)

   - Cleared and refreshed the selected link when rebuilding text, preventing an access violation when the mouse remains over the previously selected link (issue #59).

- 09/12/2021 (Version 3.8)

   - Delphi 11 auto-install support.

- 08/05/2021 (Version 3.7)

   - Fixed an access violation when creating the component on iOS before the canvas is available.
   - Added support for opening links on macOS and iOS.

- 06/13/2021 (Version 3.6)

   - Added the `HTMLToPlainText` function to remove HTML tags and decode HTML entities.

- 04/21/2021 (Version 3.5)

   - Fixed overlapping `<LI>` items when multiple items appear on the same line of HTML.
  
- 03/31/2021 (Version 3.4)

   - Added the `Borders` property to define the text area margins.

- 03/21/2021 (Version 3.3)

   - Added support for custom VCL themes.
   - Fixed FMX measurement by using `Single` instead of `Integer`, preventing incorrect canvas bounds.
  
- 03/13/2021 (Version 3.2)

   - Removed CompInstall.exe from component sources due to AV false positive warning (now you can get it directly from CompInstall repository).

- 03/05/2021 (Version 3.1)

   - Fixed an `OnLinkClick` error that occurred when the event handler returned after the link was no longer selected.

- 02/10/2021 (Version 3.0)

   - **FMX support!**
   - Color notation now supports 6-digit (HTML) and 8-digit (Delphi) format, prefixed `#` or `$`.
   - Added transparency support in FMX (set `Color` to `Null`).
   - Added support for multiple image formats in FMX resources.
   - *FMX Remarks:*
      - Images property (ImageList) only available for Delphi XE8 or higher (using always first Layer in ImageList).
      - The `AutoOpenLink` property works only on Windows, Linux, and Android (not on iOS or macOS).
   - **Warning: VCL unit changed from DzHTMLText to Vcl.DzHTMLText. If you are not using "Vcl" in Unit Scope Names property in Delphi Compiler options, please review your "uses" clauses.**
   - Removed Delphi XE2 from the list of environments as it was never possible to compile in this version.
   - Fixed Linux compatibility issues with the `Paint` method, platform-specific line breaks, and link text capture.
   - Fixed `AutoOpenLink` so it does nothing when a link has no target.
   - Fixed `AutoWidth` and `AutoHeight` so the component repaints correctly using the calculated text positions.

- 12/18/2020 (Version 2.11)

   - Updated the Component Installer to fix calls to `rsvars.bat` when Delphi is installed in a path containing spaces.

- 11/03/2020 (Version 2.10)

   - Added the `<SUP>` and `<SUB>` tags.
   - Fixed line wrapping so a word is not split when tags appear inside it.
   - Fixed the bullet symbol in Lazarus.
   - Added an internal exception class.

- 10/31/2020 (Version 2.9)

   - Added auto-install support for Delphi 10.4.

- 10/27/2020 (Version 2.8)

   - Fixed the package tag for earlier Delphi versions (including XE2, XE3, XE4, and XE5) that caused compilation errors.
   - Fixed use of the `System.ImageList` unit in the demo project, since it is available only from XE8 onward.
   - Fixed an internal `.ToString` conversion that is unavailable in some Delphi versions.

- 10/27/2020 (Version 2.7)

   - Fixed incorrect Unicode characters on Lazarus (issue #31).

- 10/26/2020 (Version 2.6 *version format reverted to original*)

   - Added internal version tracking so the TDam component can synchronize its TDzHTMLText dependency.

- 10/26/2020 (Version 2.05)

   - Updated CompInstall to version 2.0 (now supports GitHub auto-update)

- 10/18/2020 (Version 2.04 *changed version format*)

   - Since the Dam component depends on this component and it needs to know its version, an internal version constant has been added, and the format of About property has been changed from "0.0" to "0.00", where the previous version was 2.3 and now the version is 2.04.

- 10/14/2020

   - Removed Lazarus warnings.

- 08/30/2020 (Version 2.3)

   - Added overall alignment properties.

- 08/03/2020

   - Fixed Lazarus extra line break (issue #23).
   - Fixed Delphi unsupported property TrailingLineBreak (only available in Delphi 10.1).
   - Fixed Delphi unsupported method TPoint.Zero (Delphi XE7 and below?).

- 08/02/2020
  
   - Added a donation button. Consider making a donation if the project is useful to you.

- 07/31/2020 (Version 2.2)

   - Added the `<LS>` tag for line spacing.

- 07/30/2020 (Version 2.1)

   - Implemented new Lines (TStrings) property and removed Text published property. :warning:
   - Implemented Text (String) public property as a shortcut to new Lines property. :warning:
   - Changed Lines (Integer) property name to LineCount. :warning:

     | :exclamation: Component property change. Risk of data loss! |
     |-------------------------------------------------------------|

     In order to keep TDzHTMLText Text string property content of your projects, you'll need to manually change property on DFM file, before opening projects in Delphi.
     Open the DFM files (using a text editor) that contains TDzHTMLText objects and replace as in the example:

     ```delphi
     object DzHTMLText1: TDzHTMLText
	   //FROM:
       Text = 'Line 1'#13#10'Line 2'#13#10'Line 3'
	   //TO:
       Lines.Strings = (
         'Line 1'#13#10'Line 2'#13#10'Line 3')
     end
     ```

     If you want to keep old Text property, please download the older version here: [TDzHTMLText v2.0](https://github.com/digao-dalpiaz/DzHTMLText/releases/tag/v2.0)

- 07/27/2020 (Version 2.0)

   - Refactored all token-processing methods.
   - Reduced memory use by moving internal properties into new classes and keeping only the properties needed for visual construction.
   - Added full alignment support for tab tags.
   - Fixed unexpected behavior with multiple spaces at line breaks.
   - Fixed a wrapping issue where a single word wider than the line limit was skipped.
   - Added the `<FLOAT>` tag to create floating panels at specified positions. :smile:
   - Added class functions to escape and unescape HTML text.
   - Added decoding of `&amp;` when reading HTML text.
   - Added the `<SPOILER>` and `<SDETAIL>` tags to create collapsible content. :smile:
   - Removed `TDHLinkData` and changed the link event signatures. Update your event handlers for compatibility. :warning:
   
      Removed:
      - The `SelectedLinkID` property
      - The `GetLinkData` function
      - The `GetSelected` function

      Use the `SelectedLink` property and the `LinkRefs` list instead. Link IDs are no longer used.

- 07/15/2020

   - Fixed list bullet characters in Lazarus (issue #16).

- 07/10/2020

   - Fixed TObjectList (generics) declaration for Lazarus 2.0.10 - issue #14.

- 05/24/2020

   - Added support for HTML list tags (`<UL>`, `<OL>`, and `<LI>`).
   - Added the `<NBR>` tag to prevent a `#13#10` sequence from being converted into an HTML line break.

- 05/03/2020

   - Added a reference to `vclimg.dcp` in the package.
   - Updated CompInstall to version 1.2.

- 04/27/2020

   - Updated the version to 1.2.
   - Added the `OnRetrieveImgRes` event to load images manually when using `<IMGRES>`.

- 04/26/2020

   - Added the `<IMGRES>` tag for PNG resource images.

- 04/10/2020

   - Added Chinese, Japanese, and Korean line-breaking support (issue #8).

- 03/09/2020

   - Fixed an `AutoWidth` bug caused by using the wrong component width (issue #7).

- 03/01/2020

   - Added the `BeginUpdate`/`EndUpdate` feature.
   - Made the `Rebuild` procedure public.
   - Removed a redundant rebuild call when auto-properties resize the component.

- 02/15/2020

   - Added the line vertical-alignment property.
   - Added image support through `TImageList`. :art:

- 06/03/2019

   - Lazarus support. Thanks to @jackdp. :grin:

- 02/21/2019

   - Changed the events to support link display text. :warning:

- 02/11/2019

   - Added the auto-install application.

- 02/08/2019

   - Renamed the component. Fully uninstall the previous version before installing this one. :warning:
   
      *The component was renamed to avoid a naming conflict with another commercial component.*

- 02/07/2019

   - Added Win64 support (library folder paths changed). :warning:

</details>

## Component Description

This visual component displays formatted text in a label using a syntax similar to HTML.

## Available Tags

```
<DIV:{DIV_PARAMS}></DIV> - Div Area
  DIV_PARAMS: (split by ",")
    [x=nnn] --> when defined, div will be floating
    [y=nnn] --> when defined, div will be floating
    [width=size|size#|size-|perc%|full] - when not specified, will be AutoWidth
    [height=size|size#|size-|perc%|full|line] - when not specified, will be AutoHeight
      Width and Height params:
        size = Fixed External Size
        size# = Fixed Internal Size
        size- = Remaining parent div size minus this size (only works when AutoWidth/AutoHeight of parent div is disabled)
        perc% = Percent size of parent div (only works when AutoWidth/AutoHeight of parent div is disabled)
        "full" = Remaining size of current line (only works when AutoWidth/AutoHeight of parent div is disabled)
        "line" = Current line height (only in Height param)
    [maxwidth=nnn] --> Max width when using auto width (when width not specified)
    [margin[_left|_top|_right|_bottom]=nnn] --> Spacing between border line and text
    [thick[_left|_top|_right|_bottom]=nnn] --> Border line size
    [pad[_left|_top|_right|_bottom]=nnn] --> Spacing between the outer edge and the border
    [lncolor[_left|_top|_right|_bottom]={COLOR_VALUE}] --> Border line color
    [radius=nnn] --> Corner radius of border line (when specified, thick and lncolor will not support left/top/right/bottom values)
    [color={COLOR_VALUE}] --> Color inside the border line
    [outcolor={COLOR_VALUE}] --> Color outside the border line
    [align=left|center|right] --> Horizontal overall alignment
    [valign=top|center|bottom] --> Overall vertical alignment
    [fullwidth] --> Text will fill full div width. Useful when using horizontal aligns <> left.
    [behind] --> For a floating div, draw it behind the text; otherwise, draw it in front of the text.
    [holdprops] --> Some text properties are reset when entering a div. Use this parameter to preserve them.
      Reset properties: offset, background color, horizontal and vertical text alignment, line spacing, paragraph spacing, and paragraph indent.

<A[:target]></A> - Link
<B[:off]></B> - Bold
<I[:off]></I> - Italic
<U[:off]></U> - Underline
<S[:off]></S> - Strike out
<FN:abc></FN> - Font Name
<FS:123></FS> - Font Size
<FC:{COLOR_VALUE}></FC> - Font Color
<BC:{COLOR_VALUE}></BC> - Background Color
<H:1..6></H> - Header predefined style - font size (calculated according to component main font size) and bold style
<STYLE:name></STYLE> - Custom style, according to CustomStyles collection property (name must be the same as Custom Style "Ident" property - case insensitive)
<BR[:cont]> - Line break (use "cont" for a continuous line; without it, a new paragraph is started)
<NBR> - Prevent new line if used after a line break sequence
<L></L> - Align Left
<C></C> - Align Center
<R></R> - Align Right
<J></J> - Align Justify
<IMG:index> - Image from ImageList where 'index' is image index
<IMGRES:name> - PNG image from Resource where 'name' is the resource name
<UL></UL> - Unordered list
<OL></OL> - Ordered list
<LI></LI> - List item
<SPOILER:name[,exp]></SPOILER> - Spoiler Title (use "exp" param to show spoiler already expanded)
<SDETAIL:name></SDETAIL> - Spoiler Detail
<LS:aaa[,par=bbb]></LS> - Line spacing where 'aaa' is the height in pixels, and 'bbb' is the height when a new paragraph (plus original line space)
<PI:nnn></PI> - Paragraph Indent - left margin of a new paragraph in pixels
<SUP></SUP> - Superscript
<SUB></SUB> - Subscript
<LINE:[width=123|full],[height=456],[color={COLOR_VALUE}],[coloralt={COLOR_VALUE}]> - Horizontal single or dual color line
  "full" option only works when AutoWidth of parent div is disabled
  Default values:
    width = 100
    height = 1
    color = Current font color
    coloralt = No value (specify a color to draw dual color line, otherwise it will draw a single color line)
<VALIGN:top|center|bottom></VALIGN> - Aligning content vertically to the line
<OFFSET:[top=123],[bottom=456]></OFFSET> - Content margin spacing
  Offset values are retained when a subsequent offset tag omits a parameter.
  
OBSOLETE TAGS:
  <T:123> - Tab - left margin offset
  <TF:123> - Tab with continuous lines aligned
  <FLOAT:X,Y[,Width]></FLOAT> - Floating div area
  
----------

* COLOR_VALUE - clColor(VCL)|Color(FMX)|$00BBGGRR|#AARRGGBB|#RRGGBB
* When FMX, all sizes (TPixels) use the "." notation as a decimal separator
```

> Tag names are case-insensitive, so you can use `<B>Text</B>` or `<b>Text</b>`.

Tags must follow the hierarchy as they were opened: 

- `<b><i>text</i></b>` = CORRECT
- `<b><i>text</b></i>` = WRONG

![Runtime example](images/runtime_print.png)

## Installing

> In Lazarus, open the **Package** menu, select **Open Package File (.lpk)**, locate and open `LazDzHTMLText.lpk`, then compile and install the package.

### Automatic installation

1. Download the Component Installer from [its latest release](https://github.com/digao-dalpiaz/CompInstall/releases/latest).
2. Place **CompInstall.exe** in the component repository’s root folder.
3. Close the Delphi IDE and run **CompInstall.exe**.

### Manual install

1. Open **DzHTMLText.groupproj** project in Delphi.
2. Choose the desired platform and ensure that **Release** is selected for all packages. Design packages must be compiled for Win32.
3. Right-click the root item in the project tree and select **Build All**.
4. Right-click **DzHTMLTextDesign_VCL** or **DzHTMLTextDesign_FMX** and select **Install**.
5. In **Tools > Options**, add the library path for your platform. For Win32, use `Lib\Win32\Release`.

Supports Delphi XE3 through Delphi 13.

## Component Properties

> **TPixels** represents `Integer` in **VCL**, or `Single` in **FMX**.

`AutoBreak: Boolean` = When enabled, the component converts line-break sequences into new lines. To prevent a specific sequence from creating a new line, place `<NBR>` after it.

`AutoHeight: Boolean` = Automatically adjusts the control height when the `Text` property changes.

`AutoWidth: Boolean` = Automatically adjusts the control width when the `Text` property changes. When `AutoWidth` is enabled, text does not wrap unless the text contains a line break or `MaxWidth` is set.

`AutoOpenLink: Boolean` = Opens a link automatically when clicked if `AutoOpenLink` is enabled and the `OnLinkClick` handler leaves `Handled` as `False`.

`Borders: TDHBorders` = Defines the `Left`, `Top`, `Right`, and `Bottom` sub-properties, which set the text area margins.

`Color: TAnyColor` = Background color of the control (`TColor` in VCL and `TAlphaColor` in FMX). In FMX, `Null` represents a transparent background.

`CustomStyles: TDHHeaderStyles` = Collection of header styles to use with tag `<H:ident>`, where `ident` is Ident property of a header style in collection list.

`Font: TFont` = Determines the base font. When no tag is specified on text, this base font is used.

`FullWidth: Boolean` = Makes the text fill the full width of the div. Useful with horizontal alignment other than left.

`Images: TCustomImageList` = Image list used by the `<IMG>` tag. In FMX, this property is available only with Delphi XE8 or later.

`LineCount: Integer` = Total number of text lines within the control bounds. Read-only.

`Lines: TStrings` = Text displayed by the label. Use `<BR>` to insert a line break. Line-break sequences in the text are converted into line breaks when `AutoBreak` is enabled.

`LineSpacing: TPixels` = Default line spacing for the text. Use `<LS>` to set line spacing for specific lines.

`LineHorzAlign: TDHHorzAlign (haLeft, haCenter, haRight, haJustify)` = Allows you to specify the horizontal alignment of each element in the line. Default is `haLeft`.

`LineVertAlign: TDHVertAlign (vaTop, vaCenter, vaBottom)` = Sets the vertical alignment of each element on a line. This property only takes effect when elements on the same line have different heights. Default is `vaTop`.

`ListLevelPadding: TPixels` = Width in pixels of each list level when using HTML list tags.

`MaxWidth: TPixels` = Maximum text width when `AutoWidth` is enabled.

`Offset: TDHOffset` = Sets Top and Bottom offset (spacing in Pixels) for each line. When using `<offset>` tag, it will replace this setting, according to the specified attribute (top and/or bottom).

`OverallHorzAlign: TDHHorzAlign (haLeft, haCenter, haRight, haJustify)` = Determines overall text horizontal alignment. This property only takes effect when `AutoWidth` is disabled. Note: `haJustify` is not available for overall alignment.

`OverallVertAlign: TDHVertAlign (vaTop, vaCenter, vaBottom)` = Determines overall text vertical alignment. This property only takes effect when `AutoHeight` is disabled.

`ParagraphCount: Integer` = Returns the total paragraphs of text. This property is read-only.

`ParagraphIndent: TPixels` = Default left margin of a new paragraph.

`ParagraphSpacing: TPixels` = Default paragraph spacing. It is added to the line spacing. Use `<LS>` to set paragraph spacing for specific lines.

`GeneratePlainText: Boolean` (public) = Enables generation of plain text from the component's text.

`PlainText: TStringBuilder` (public, read-only) = Generated plain text. Set `GeneratePlainText` to `True` before rebuilding the text to populate this property.

`RightToLeftText: Boolean` = Enables right-to-left text layout.

`StyleLinkNormal: TDHStyleLinkProp` = Formatting properties for a link when the mouse is not over it.

`StyleLinkHover: TDHStyleLinkProp` = Formatting properties for a link when the mouse is over it.

`SyntaxErrors: TDHSyntaxErrorList` (public) = List of syntax errors. At design time, right-click the component and select **Show Syntax Errors** to view them. The component border is drawn in red when syntax errors are present.

`Text: string` (public) = Shortcut for the `Lines` property. You can read and write it at runtime; the component stores the text in `Lines`.

`TextHeight: TPixels` = Returns the total text height. This property is read-only.

`TextWidth: TPixels` = Returns the total text width. This property is read-only.

`Transparent: Boolean` (VCL only) = Enables component transparency. **With links, repainting may flicker.**

## Events

```delphi
procedure OnLinkEnter(Sender: TObject; Link: TDHBaseLink);
```
Fires when the mouse enters a link area.

```delphi
procedure OnLinkLeave(Sender: TObject; Link: TDHBaseLink);
```
Fires when the mouse leaves a link area.

```delphi
procedure OnLinkClick(Sender: TObject; Link: TDHBaseLink; var Handled: Boolean);
```
Fires when the user left-clicks a link. Set `Handled` to `True` to prevent the `AutoOpenLink` behavior; it is `False` when the handler begins.

```delphi
procedure OnLinkRightClick(Sender: TObject; Link: TDHBaseLink; var Handled: Boolean);
```
Fires when the user right-clicks a link. Set `Handled` to `True` to prevent the `AutoOpenLink` behavior; it is `False` when the handler begins.

```delphi
procedure OnRetrieveImgRes(Sender: TObject; const ResourceName: string; Picture: TAnyPicture; var Handled: Boolean);
```
When the `<IMGRES>` tag is used, this event fires for each image and lets you load an image from any source and supported format by assigning it to `Picture`. Set `Handled := True` after loading the image.
*If this event is not assigned, the component loads the image by name from the application resources. In VCL, the resource must be a PNG; in FMX, any image format supported by Delphi can be used.*

Example:

```delphi
procedure TForm1.DzHTMLText1RetrieveImgRes(Sender: TObject; const ResourceName: string;
  Picture: TAnyPicture; var Handled: Boolean);
var JPG: TJpegImage;
begin
  if ResourceName='TEST' then
  begin
    JPG := TJpegImage.Create;
    try
      JPG.LoadFromFile('C:\Test.jpg');
      Picture.Assign(JPG);
    finally
      JPG.Free;
    end;

    Handled := True; 
  end;
end;
```

## Procedures/Functions

```delphi
function IsLinkHover: Boolean;
```
Returns `True` when the mouse is over a link.

```delphi
property SelectedLink: TDHBaseLink;
```
Returns the selected link object. A link is selected when the mouse is over it; if no link is selected, this property is `nil`.

```delphi
procedure Rebuild;
```
Rebuilds the internal text elements so the component is ready to paint. Call it before reading calculated properties such as `TextWidth` and `TextHeight`; otherwise, you usually do not need to call it directly.

```delphi
procedure BeginUpdate;
```
Increments the internal update counter. While the counter is greater than zero, property changes such as changes to `Text` or `Font` do not trigger an automatic repaint.

```delphi
procedure EndUpdate(ForceRepaint: Boolean = True);
```
Decrements the internal update counter. When it reaches zero, the component repaints the text if `ForceRepaint` is `True`.

*BeginUpdate/EndUpdate example:*
```delphi
DzHTMLText1.BeginUpdate;
try
  DzHTMLText1.Text := 'Text <b>test</b> 1234';
  DzHTMLText1.Font.Color := clRed;
  DzHTMLText1.Font.Size := 20;
finally
  DzHTMLText1.EndUpdate;
end;
```

> Do not use `Lines.BeginUpdate/Lines.EndUpdate`. These methods are not controlled by the component.

## Link Reference Tag

There are two ways to use the link tag:

1. Specify a link target and the text to display:

   `<a:www.google.com>Open Google Search</a>`

   *This will display: [Open Google Search](http://www.google.com)*

2. Just using the display text:

   `<a>www.google.com</a>`

   *This will display: www.google.com*

> You can use any text as the link target. Read the `Link` parameter in a *link event* to handle that target.

> Do not use link tags (`<a>`, `<spoiler>`, `<sdetail>`) inside a `<a>` tag!

## Spoiler Tag

This tag creates a link and a detail div. Clicking the link expands or collapses the detail.

To create the spoiler link: `<spoiler:name>This is the spoiler link text</spoiler>`

To create the detail div: `<sdetail:name>This is the detail div that will be expanded when the spoiler link is clicked.</sdetail>`

The spoiler name is **case insensitive**.

> You can handle spoiler links in *link events*. Set `Handled` to bypass the expand/collapse behavior.

> You can use another spoilers inside a spoiler detail div.

> Multiple links can point to one detail div, and one link can point to multiple detail divs.

> Do not use link tags (`<a>`, `<spoiler>`, `<sdetail>`) inside a `<spoiler>` tag!

## Link object

**`TDHBaseLink` has two possible child classes:**
- `TDHLinkRef`: A link created by the `<A>` tag.
- `TDHSpoiler`: A spoiler created by the `<SPOILER>` tag.

**Properties:**

- `Kind: TDHLinkKind` = The link kind (lkLinkRef or lkSpoiler).

- `LinkRef: TDHLinkRef` = References the TDHLinkRef object when link kind is a `<a>` tag.

   **TDHLinkRef object:**
   - `Target: string` = The link target specified at `<a:target>` tag.
   - `Text: TStringBuilder` = The link display text specified at `<a:target>Display Text</a>` inner text.   

- `Spoiler: TDHSpoiler` = References the TDHSpoiler object when link kind is a `<spoiler>` tag.

   **TDHSpoiler object:**
   - `Name: string` = The spoiler name.
   - `Expanded: Boolean` = If the spoiler details is expanded.

**Link events**

You can access this object through the `OnLinkClick`, `OnLinkRightClick`, `OnLinkEnter`, and `OnLinkLeave` events. You can also read the `SelectedLink` property or the `LinkRefs` and `Spoilers` lists.

## Image Tag

You can use the tags:

- `<IMG:index>` to show an image of a TImageList component. Just assign the Images property to the ImageList. Then use the `index` parameter to indicate the index of the image in the ImageList component. *In FMX environment, this is only available using Delphi XE8 or higher.*

- `<IMGRES:name>` to show an image of a resource. Include an image into application resources and then use the `name` parameter to indicate the name of the resource. In VCL environment, the image must be in PNG format. In FMX environment, all Delphi supported images are allowed. **Important: the image will be displayed only at runtime.**

Example:

![App Resources Dialog](images/app_resources_dialog.png)

In this example, the image tag should be `<imgres:test>`

## Div Tag

![Div Example](images/div.png)

Syntax of the image above:

```html
<div:
margin=40,
thick=5,
pad=20,
lncolor=clGray,
color=clWhite,
outcolor=clLime
><bc:clYellow>Some text inside a div</bc></div>
```

The component is built around div areas. Its main area is a div, and you can nest additional divs inside it. The div tag supports alignment, colors, borders, and margins; you can also create tables by arranging multiple divs.

A div can float at specified X and Y coordinates or be placed inline with the current text when no position is specified.

See [Available Tags](#available-tags) for all supported parameters.

## Tab Tag

There are two **tab** tags you can use:

- `<T:nnn>` = Positions text at pixel offset `nnn` from the component’s left edge. If the text wraps, the next line aligns with the component’s left edge.
- `<TF:nnn>` = Works like `<T:nnn>`, but wrapped lines align with the first line after the tab.

## Literal tag character

If you want to display literal special characters in the text, just type the HTML code:

- `&amp;` = `&`
- `&lt;` = `<`
- `&gt;` = `>`

There are two class functions to deal with HTML characters:

```delphi
class function EscapeTextToHTML(const aText: string): string;
class function UnescapeHTMLToText(const aHTML: string): string;
```

> This component does not implement the full HTML standard. You only need to escape the characters listed above; type accented letters and other characters directly.

## Chinese/Japanese/Korean line break

When the component is narrower than the text, it wraps at certain characters.
These characters are spaces, backslashes (`\`), and forward slashes (`/`). Slashes are treated as word-break points so long paths can wrap onto a new line.

For Chinese, Japanese, and Korean text, the component can break lines between any characters.

## Auto Scaling

### VCL (Delphi and Lazarus)

Measurements are based on a design DPI of 96 pixels per inch and scaled to the current monitor DPI. For example, a 60-pixel tab at 96 DPI is scaled to 75 pixels on a 120-DPI monitor.

For DPI scaling to work correctly, use Windows 8.1 or later with Delphi 10 or later, or use Lazarus.
With earlier Delphi versions, scaling is disabled.
On earlier Windows versions, scaling uses the default monitor DPI rather than the DPI of the monitor where the application is running.

### FMX

In FMX, the FireMonkey framework automatically scales the form layout and its components.

## Color Notation

For tags such as `<FC:color>` and `<BC:color>`, you can use these color formats:

- VCL format: `$00BBGGRR`, where `BB` is blue, `GG` is green, and `RR` is red.
- VCL constant: `clColor`, such as `clBlack` or `clWindowText`.
- FMX format: `#AARRGGBB`, where `AA` is alpha, `RR` is red, `GG` is green, and `BB` is blue. In VCL, the alpha channel only supports `FF`.
- FMX constant: a color name such as `Black`. `TAlphaColor` does not support system colors.
- HTML format: `#RRGGBB`, where `RR` is red, `GG` is green, and `BB` is blue. In FMX, the alpha channel is set to `FF` (opaque).

You can use VCL, FMX, or HTML color notation with either component type.

## Formatted Message Dialog Component

See my [message dialog component](https://github.com/digao-dalpiaz/Dam), which uses this HTML component to display formatted messages and simplify message handling in your application.

Message Dialog Example:

![Dam Example](https://github.com/digao-dalpiaz/Dam/blob/master/images/dam_super_print.png)

## Donate

I have worked on this project for several years and continue to maintain it, which takes time away from my other projects.

If you find this project useful, please consider contributing so I can spend more time improving the code and adding features.

[![](https://www.paypalobjects.com/en_US/i/btn/btn_donateCC_LG.gif)](https://www.paypal.com/cgi-bin/webscr?cmd=_donations&business=623699KF25VZY&item_name=GitHub+Digao+Dalpiaz&currency_code=USD&source=url)

**Thank you very much.** :grin:
