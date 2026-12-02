# Mental Math Trainer (`AlmostNonTrivial.github.io`)

## Overview
A single-file, zero-build mental math trainer in `index.html` (plain CSS, vanilla JS, KaTeX, and inline monochrome SVGs). Press **Space** to reveal the answer and **Space** again for the next question. Category toggles (plus an `All`/`None` toggle) are persisted in `localStorage`.

## Goal & Philosophy
Built to support progressing through **Math Academy's Mathematical Foundations II & III** (and beyond into Calculus, Linear Algebra, ODEs, and Probability) by making recurring 1-step math facts automatic so working memory stays free for higher-level problem structure.

Core principles:
- **Atomic reflexes only:** Every card should be solvable mentally in a few seconds with a clean, exact answer—no multi-step scratchpad procedures.
- **Cut trivial freebies:** Exclude pointlessly easy cases (e.g., low-by-low times tables, small squares/powers, `k = 0, 1` log spam).
- **True variety, no filler:** Vary drills through genuine inverses and real-world rephrasings of the same underlying math (e.g., `×` / `÷`, $b^y = a \iff \log_b a = y$, $\frac{d}{dx} \leftrightarrow \int$, Factor/Prime + Reduce Fractions + Simplify Radicals + LCM). Never pad a drill with arbitrary extra steps (e.g., `+ 1`).
- **Minimal, low-friction UI:** Plain dark monochrome styling, sharp (`2px`) corners, zero superfluous text or card chrome. Use concise 1–2 word prompts only where notation alone is ambiguous, monochrome SVGs for visual geometry, and muted left-periphery reference rails (toggled via `9`, persisted in `localStorage`) such as primes (`2–139`) + LCM for `Primes & Factoring` and canonical method structures across `Quadratics`, `Logs & Exp`, `Trig`, `Trig Identities`, `Complex`, `Calculus`, `Linear Algebra`, `Series & Binomial`, and `Geometry`.

## Categories
- **Number fluency:** `Times Tables`, `Powers / Roots`, `Primes & Factoring`
- **Algebra, Trig & Geometry:** `Logs & Exp`, `Quadratics`, `Trig`, `Trig Identities`, `Geometry`
- **MF3 / University core:** `Calculus`, `Linear Algebra`, `Complex`, `Series & Binomial`

## Code Conventions
- Keep the entire app self-contained in `index.html` with no build step or CSS framework (KaTeX CDN only).
- Write JavaScript in a procedural, data-oriented, C-like style using `snake_case` and JSDoc annotations.
- Construct problems backward from clean answers when needed (e.g., unimodular matrices, integer-eigenvalue matrices, exact complex divisions) and verify generators numerically/algebraically after edits.
