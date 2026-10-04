# Product

<!-- impeccable:product-schema 1 -->

## Platform

web

## Users

- **Kenan**, a student in *Introduktion til sandsynlighedsteori og statistik* (Aarhus Universitet, autumn 2026, Markus Kiderlen). He uses the tool during the 4-hour written exam and while practising during the course.
- **Classmates** in the same course, who get the tool through the shared repo. Unlike Kenan, they did not build it and have not followed its development, so they must be able to use it without explanation from him.

The job is the same for everyone: recognise an exam question's type, find the matching calculator, type in the given numbers, and copy the answer and the working by hand onto paper. They do this under time pressure and with exam nerves.

## Product Purpose

The tool is a local calculator and reference for the course. For each question type it gives:

- the answer, as an exact fraction where possible
- the working in order (formula → numbers inserted → result), written so it can be copied by hand
- equivalent R code
- the relevant formulas and notes
- a practice mode that reveals one step at a time

Success means getting a correct answer and working that can be copied onto paper, with no time spent working out how the tool itself works.

The tool is built for one exam. Once the exam is over it will no longer be used, so there is no long-term maintenance or audience to plan for. The final version for the exam must cover the full syllabus, including chapters 5 and 8 and Markov chains (11.2), not only chapters 1–4.

## Positioning

The tool follows this course specifically: the chapters, notation and parametrisation of the textbook (Pishro-Nik, *Introduction to Probability, Statistics and Random Processes*, cited as [IPSR]), the wording of past exam papers, and Kiderlen's integration rules. Its working is laid out to be written down by hand. A general-purpose calculator or CAS cannot do this, because it uses its own notation and gives no workings in the book's terms.

## Operating Context

- The exam is written on paper and the answers are handed in handwritten. A personal computer is allowed as a calculator, and notes and e-books on it are allowed.
- **No internet** and **no generative AI** during the exam.
- Chargers are available at the exam, so battery life is not the main constraint.
- Users run the app locally with `shiny::runApp()`. On Windows they use `start_windows.bat`. They use their own laptops: Kenan's is 14", and classmates' machines and operating systems vary.
- The tool is also used during the course for practice and in the statistics lab, where the R code it outputs matters.

## Capabilities and Constraints

- R Shiny + bslib, otherwise base R. Pure, deterministic computation. Must never call any language model or other network service.
- Fully offline: no CDNs, no web fonts, no network calls. KaTeX is served locally from `www/katex/`. Only system fonts.
- **No animations or heavy visual effects.** This is an explicit user rule. Chargers mean battery is no longer the main reason; the rule is kept so the tool stays calm and predictable under exam pressure.
- The UI text is in Danish. Notation and parameters follow [IPSR], for example N(μ, σ²) with the variance and Geometric counting trials. Where R differs, a note explains the difference; it is never hidden.
- Results update live as the user types. There is no hidden state and no button the user must remember to press. The plot button is a known, deliberate exception.
- Excluded from the syllabus: [IPSR] 4.3 (mixed random variables).
- Kenan's laptop: 14", 1920 × 1200. Windows usually scales this to 150 %, so the browser sees about 1280 × 800. That is the check size for "main answer visible without scrolling" (the Windows scaling is not yet confirmed). Classmates' screens may be smaller, so the check stays conservative.

## Brand Commitments

- Name: "Eksamensberegner".
- The textbook is always called "[IPSR]" in user-facing text, using the book's own English section names.
- The visual language (squared paper, red margin line, ink-blue formulas, double-underlined answer) and its detailed rules are defined in CLAUDE.md under "Visuelt design og brugervenlighed". Those rules are binding.

## Evidence on Hand

- Past exam papers from winter 2017/18 to summer 2026 (18 sets). Their answers serve as test cases in `tests/testthat/test-solvers.R`, with about 175 expectations.
- Claude has no access to the textbook itself. Section numbers must be checked against Kenan's copy before they are shown.
- There are no testimonials, user studies or usage data, and none should be invented.

## Product Principles

1. **Built around the exam paper.** Every screen exists to produce something that can be copied onto the handwritten answer, in the book's notation and the exam's wording.
2. **Usable without instructions.** Classmates who never saw it being built must be able to find the right page, read the input format from the example values already filled in, and understand any error message in plain Danish.
3. **Calm and predictable.** The same structure on every page, no motion, no surprises. Under time pressure, consistency matters more than expression.
4. **Never wrong in silence.** Results are checked (tests against past exam answers, a derivative check on antiderivatives). When the tool cannot verify something, it says so instead of guessing.
5. **Answer only what was asked.** The pages show the questions an exam typically asks, and the user adds further questions as rows, so no irrelevant answers appear.

## Accessibility & Inclusion

- WCAG AA contrast (4.5:1) for all text, including hints.
- Works in greyscale, and meaning never relies on colour alone, because classmates' needs are unknown. Kenan himself has no colour or text-size needs.
- Fully usable with the keyboard alone, with visible focus.
