---
name: Eksamensberegner
description: Squared exam paper with a red margin line, where every answer is worked out the way it gets written by hand.
colors:
  ink-blue: "#1F3A8A"
  margin-red: "#C73E48"
  near-black: "#1D2330"
  slate-muted: "#5B6576"
  grid-line: "#E4EBF3"
  shading-blue: "#BFCBEA"
  paper-white: "#FDFEFF"
  page-white: "#FBFCFE"
typography:
  answer:
    fontFamily: "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"
    fontSize: "1.375rem"
    fontWeight: 400
    lineHeight: 1.5
    fontFeature: "tnum"
  body:
    fontFamily: "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"
    fontSize: "1rem"
    fontWeight: 400
    lineHeight: 1.5
    fontFeature: "tnum"
  title:
    fontFamily: "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"
    fontSize: "1rem"
    fontWeight: 600
    lineHeight: 1.5
  label:
    fontFamily: "system-ui, -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif"
    fontSize: "0.875rem"
    fontWeight: 400
    lineHeight: 1.4
  code:
    fontFamily: "ui-monospace, SFMono-Regular, Consolas, Menlo, monospace"
    fontSize: "0.875rem"
    fontWeight: 400
rounded:
  hairline: "2px"
  sm: "4px"
  control: "6px"
  md: "8px"
  lg: "12px"
  pill: "999px"
spacing:
  s1: "4px"
  s2: "8px"
  s3: "12px"
  s4: "16px"
  s6: "24px"
  s8: "32px"
  square: "18px"
  margin-x: "36px"
  content-x: "54px"
components:
  paper:
    backgroundColor: "{colors.paper-white}"
    rounded: "{rounded.sm}"
    padding: "18px 24px 18px 54px"
  answer-main:
    textColor: "{colors.ink-blue}"
    typography: "{typography.answer}"
  button-outline:
    textColor: "{colors.ink-blue}"
    rounded: "{rounded.sm}"
    typography: "{typography.label}"
  button-outline-on:
    backgroundColor: "{colors.ink-blue}"
    textColor: "{colors.paper-white}"
    rounded: "{rounded.sm}"
  input-field:
    backgroundColor: "{colors.paper-white}"
    textColor: "{colors.near-black}"
    rounded: "{rounded.sm}"
    typography: "{typography.body}"
  interval-operator:
    backgroundColor: "{colors.grid-line}"
    textColor: "{colors.ink-blue}"
    rounded: "{rounded.control}"
    typography: "{typography.answer}"
    size: "40px"
  code-box:
    backgroundColor: "{colors.grid-line}"
    textColor: "{colors.near-black}"
    rounded: "{rounded.sm}"
    typography: "{typography.code}"
    padding: "12px"
  chapter-card:
    backgroundColor: "{colors.paper-white}"
    rounded: "{rounded.lg}"
    padding: "24px"
  status-pill:
    backgroundColor: "{colors.shading-blue}"
    textColor: "{colors.near-black}"
    rounded: "{rounded.pill}"
    typography: "{typography.label}"
    padding: "2px 12px"
  search-field:
    backgroundColor: "{colors.paper-white}"
    textColor: "{colors.near-black}"
    rounded: "{rounded.md}"
    height: "52px"
---

# Design System: Eksamensberegner

## Overview

**Creative North Star: "The Squared Exam Sheet"**

Every calculator page is a sheet of squared school paper (*kvadreret papir*). It has a red margin line, the working is written in ink-blue, and the final answer is underlined twice, the way a student marks it by hand. The metaphor is functional, not decoration. It tells the user, *this is what your handwritten answer should look like*, so copying from screen to paper is a straight transcription with nothing to reinterpret.

The system is quiet and dense in the right places. The input column is narrow and plain and sits directly on the page. The paper is the only framed surface, and it holds everything worth reading. Hierarchy comes from color and weight instead of size: ink-blue means mathematics and answers, near-black means prose, slate means help. There are exactly three text sizes. Nothing moves. Under exam pressure the interface should be invisible, so the only thing the user notices is the answer.

The system rejects decorative motion, web fonts, shadows, card-on-card nesting, and colored text on colored backgrounds. Anything without a reason is removed.

**Key Characteristics:**
- Squared paper (18px grid) with a red margin line, used only on the result surface
- Ink-blue for math and answers, a double underline for the single main answer
- Three type sizes (22 / 16 / 14 px), with hierarchy from weight and color
- A 4px spacing scale, and the paper's own geometry is aligned to its 18px grid
- Flat: no shadows, no motion, few borders
- System fonts only, fully offline (KaTeX is served locally)

## Colors

A restrained palette of blue-tinted neutrals with one ink accent and one red reserved for attention.

### Primary
- **Ink Blue** (#1F3A8A): the colour of fountain-pen ink. Used for all mathematics (KaTeX), every answer, links, the active navigation item, highlighted plot bars, focus rings, and the outline buttons. If it is ink-blue, it is either math or something you can act on.

### Secondary
- **Margin Red** (#C73E48): the red margin line of squared paper. Outside the margin it is used only for attention: the left rule on pitfall notes and error messages, and footnote markers in the R reference table. It is never used in plots and never used as a fill.

### Neutral
- **Near-Black** (#1D2330): body text, field labels, the heavy event markers in plots. It has a slight blue tint and is never pure black.
- **Slate Muted** (#5B6576): hints, table headers, step numbers, chapter numbers, the inactive state. It has a contrast of 5.9:1 against the page.
- **Grid Line** (#E4EBF3): the paper's grid squares, thin dividers, table rules, and the quiet tinted surface used for the code box, hover states, the start-page hero and the interval operators.
- **Shading Blue** (#BFCBEA): the shaded area under density curves, plot bars that are not highlighted, and the "kommer" (coming soon) status pill.
- **Paper White** (#FDFEFF): the paper surface. It also sits behind every text run on the paper so the grid never crosses letters.
- **Page White** (#FBFCFE): the page background behind the paper and the sidebar.

### Named Rules
**The Six Colors Rule.** The palette is Ink Blue, Margin Red, Near-Black, Slate Muted, Grid Line and Shading Blue, plus the two near-whites. A new colour needs a written reason.

**The Red Means Look Rule.** Margin Red marks the paper's margin, warnings and errors, and nothing else. Information is never carried by red alone: errors also start with the words "Tjek input:".

**The Grayscale Rule.** Every page must still work in grayscale. A highlighted bar is also darker, an event is also stated in text, and red and blue never sit next to each other as the only difference.

## Typography

**Body Font:** system-ui (with -apple-system, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif)
**Math Font:** KaTeX's bundled Computer Modern (served locally from `www/katex/`), scaled to 1.1em to match the system font's x-height
**Code Font:** ui-monospace (with SFMono-Regular, Consolas, Menlo, monospace)

**Character:** the neutral system sans keeps the interface out of the way, while KaTeX's serif math reads like a textbook and like the student's own working. The contrast between the two separates "the tool talking" from "the mathematics".

### Hierarchy
- **Answer** (400, 22px, 1.5): the main answer only, plus page and note-chapter titles. It is the largest thing on a page.
- **Body** (400, 16px, 1.5): formulas, prose, field labels, secondary answers, navigation. Running text is capped at 72–75ch.
- **Title** (600, 16px): section headings ("Mellemregninger", "R-kode"), card titles (700). These are distinguished by weight, not size.
- **Label** (400, 14px, 1.4): hints, table text and headers, captions, notes, code, chapter numbers.

All numbers use tabular figures (`font-variant-numeric: tabular-nums`) so columns of results line up.

### Named Rules
**The Three Sizes Rule.** Only 22, 16 and 14 px are allowed on a page. Hierarchy beyond that comes from weight (600/700) and colour (ink versus slate), never from a fourth size.

**The No Web Fonts Rule.** The exam has no internet, so only system fonts and the locally bundled KaTeX fonts are allowed. Nothing loads from a CDN.

## Layout

Calculator pages use a fixed asymmetric two-column grid (`calc_page()`). On the left is a 330px input sidebar, transparent, on the page background. On the right is a wide result column holding the paper. A single 1px Grid Line separates them; there is no outer frame. The asymmetry (narrow input, wide result) is deliberate.

The paper is laid out on its own 18px grid. The margin line sits at 36px (the second square) and the text starts at 54px (the third square). The top and bottom padding are one square each. On screens under 576px these shrink to 18px and 36px.

Spacing everywhere else comes from the 4px scale (4, 8, 12, 16, 24, 32). Field labels sit 4px above their field, and fields are 16px apart. Related inputs (a and b, s and t) share a row through `layout_columns()`.

Reading order on the paper: **answer → working → plot → table → R code → formulas**. The main answer must be visible without scrolling on the target laptop (1920 × 1200 at 150% Windows scaling, about 1280 × 800 in the browser).

The start page is centred (max 1120px), with a tinted search hero and then chapter cards in an auto-fill grid (min 320px). The notes page has a sticky 272px table of contents beside the chapter.

### Named Rules
**The Everything Aligns Rule.** Formulas, text and tables on the paper all start on the same vertical line, 54px from the edge. Anything that does not line up with something else is wrong.

**The Live Result Rule.** Results update while the user types. There is no submit button and no hidden state. The "Tegn plot" (draw plot) button is the single deliberate exception.

## Elevation & Depth

The system is completely flat. There are no `box-shadow`s anywhere. Depth comes from surface and framing only: page white, then the paper with its 1px Grid Line border, then the text runs, which get a paper-white background so they lift off the grid. Hover and selection use a Grid Line tint, not lift.

### Named Rules
**The Flat Paper Rule.** Paper lies flat on a desk. Nothing casts a shadow, nothing floats, nothing animates. Without shadows, the paper's border and grid are the only depth cue.

**The One Frame Rule.** The paper frames the result and the sidebar frames the input. No third frame is added. Things are separated with space and background before lines are used.

## Shapes

Corners are small and nested correctly: an inner radius is the outer radius minus the gap between them. Hairline (2px) for inline code chips, small (4px) for the paper, inputs, buttons and the code box, control (6px) for interval operators and chapter links, medium (8px) for the search field and chapter icons, large (12px) for the start-page hero and chapter cards, and a full pill (999px) only for the status badge. Tables have horizontal rules only, and never vertical lines, except the single rule that separates the margins (marginal totals) in a joint table.

## Components

### Paper (signature)
The result surface. It is paper white, with a 1px Grid Line border and a 4px radius. Its background is three layers: the red margin line (2px at 36px), the horizontal grid lines and the vertical grid lines (both 18px). Its padding is 18px top and bottom, 24px on the right, and 54px on the left. Its minimum height is 12 squares.

### Answers
- **Main answer:** ink blue, 22px, with a 4px double underline in ink blue. It is the only double-underlined element in the app, and there is at most one per page.
- **Answer grid** (no main answer): when a question type can ask several things, every answer is shown at the same weight in an auto-fill grid (min 240px, gaps of 12px and 24px).
- **Secondary answers:** ink blue, 16px, wrapped in a row with 24px gaps.

### Working (steps)
An ordered list with slate numbers. Each step is a line of prose (max 75ch), then its display formula in ink blue, left-aligned. The step's working goes formula → numbers inserted → result. A long formula scrolls horizontally inside its own box; the page never scrolls horizontally.

### Buttons
- **Shape:** small radius (4px), 14px label.
- **Outline (default):** ink-blue outline and text. Used for "+ Tilføj oplysning", "+ Tilføj spørgsmål", "Vis næste trin" and "Tegn plot".
- **On state:** a filled ink-blue background with paper-white text (the plot toggle when the plot is shown).
- **Remove (×):** borderless, 32px square, slate. On hover or focus it turns near-black on a Grid Line tint.
- **Focus:** a 2px ink-blue outline, offset 2px, everywhere.

### Inputs / Fields
These are Bootstrap 5 text fields themed by bslib: paper-white, a 4px radius, and a 16px label set 4px above. All inputs are text fields, so fractions and expressions work.
- **Interval operator:** a 40 × 38px tile in Grid Line with an ink-blue 22px symbol (< or ≤). Each click switches the symbol. On hover the border turns Shading Blue; on focus it turns ink blue. The variable X between the fields is set in italic serif ink.
- **Rows:** fact and question rows are laid out as `[type ▾] = [value] [×]`, 8px apart, with Grid Line dividers between question rows.

### Error and pitfall notes
These are paper-white blocks with a 2px Margin Red left rule, near-black text, and a maximum width of 75ch. Errors start with "Tjek input:" and appear where the result would be.

### Tables
14px, with horizontal Grid Line rules only. Headers are slate and semibold over a slate rule. The first column is left-aligned and the numbers are right-aligned. A short caption explains the table.

### Code box
A collapsible "R-kode" section. The copy button sits in the normal flow above the code (never absolutely positioned). The code is a Grid Line block with a 4px radius, 12px padding, 14px monospace, and wrapped lines.

### Navigation
A single-row navbar with "Eksamensberegner" in 16/600, one item per book chapter ("1 Sandsynlighed", "3 Diskrete" …), and a small "Øvetilstand" (practice mode) checkbox on the right. Only the active item is underlined. Below it is a 1px Grid Line.

### Chapter card (start page)
A paper-white card with a 1px Grid Line border, a 12px radius and 24px padding. It has a 40px ink icon on a Grid Line tile (8px radius), a slate 14px chapter number above the 16/700 topic, and the pages as ink link blocks that get a Grid Line tint on hover. It has no shadow and no hover motion.

## Do's and Don'ts

### Do:
- **Do** build every calculator page with `calc_page()`, so all pages share the sidebar + paper grid.
- **Do** take every spacing from the 4px scale (4, 8, 12, 16, 24, 32), and the paper's geometry from its 18px squares.
- **Do** put a paper-white background behind every text run on the paper.
- **Do** use ink blue for math and answers, near-black for prose, and slate for help.
- **Do** keep the main answer visible without scrolling at about 1280 × 800 in the browser.
- **Do** keep text contrast at 4.5:1 or more, including hints.
- **Do** nest radii correctly: outer radius = inner radius + gap.

### Don't:
- **Don't** add animations, transitions, hover motion or heavy effects.
- **Don't** load web fonts or anything from a CDN. Everything runs offline.
- **Don't** use a fourth text size, or double-underline anything except the main answer.
- **Don't** use Margin Red in plots or as a fill, or let colour alone carry meaning.
- **Don't** put gray text on a coloured background.
- **Don't** add shadows, outer frames around the calculator page, or vertical table lines.
- **Don't** use pure black (#000) or pure white (#FFF).
- **Don't** position layout absolutely. Use grid or flexbox.
