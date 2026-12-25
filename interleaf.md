---
name: Interleaf
filename: learninterleaf.leaf
contributors:
  - ["Dylan Shade", "https://github.com/dpshde"]
---

Interleaf (`.leaf`) is a human-editable plain-text data format for lifelong
Bible study annotations: highlights, cross-references, margin notes, reading
logs, thematic chains, and declarative study rules.

Its grammar splits into **Part I** (the archival data format: headers,
canonical `v11n eng` passage blocks, annotations, provenance, and chains) and
**Part II** (optional `rule` layers and `where` queries). Every `.leaf` file is
translation-independent UTF-8 text designed to remain readable without software.

```text
# Comments start with `#` followed by whitespace, EOL, or another `#`.
# Tags (`#justification`) have no space after `#` and are never comments.

###############################################################################
# 1. Document Header
###############################################################################

# Top-level header directives start at column 0.
# `by` is required (`E001` if omitted) and sets the default author for the file.
title "Romans 8 — Life in the Spirit"
v11n eng                      # Canonical Paratext eng (85 books; default)
by human:dylan                # Default actor for unmarked artifacts
date 2026-12-15               # Optional ISO-8601 date (YYYY-MM-DD)

# Actor namespaces:
#   human:<id> | human:"Full Name"  -> human author (trusted by default)
#   source:<id> | source:"Author"   -> published/historical source (trusted)
#   group:<id> | group:"Group Name" -> study group or church (trusted)
#   ai:<slug>                       -> AI model (always proposed until verified)
#   tool:<slug>                     -> automated tool (always proposed)

###############################################################################
# 2. Passage Anchors (@REF), Marks, Cross-References, Notes & Read Logs
###############################################################################

# `@REF` anchors all indented statements beneath it until the next top-level
# directive. References use USFM 3.0 book codes validated against Paratext
# `eng.vrs` chapter and verse bounds (66 Protestant + 19 Deuterocanonical).
@ROM.8.1-3
  # Reading touch logs record only dates actually read (never future plans).
  read 2026-12-15, 2026-12-19 [plan "NT in 90 Days", tr BSB]

  # Highlights (`mark`):
  # Styles: gold | blue | green | pink | purple | orange | underline
  # Phrase quotes optionally tag `[tr <CODE>]` and degrade cleanly to verse
  # level in any other Bible translation.
  mark blue "no condemnation" #justification [tr BSB]
  mark gold "law of the Spirit of life" #spirit #pneuma [tr BSB]
  mark underline #memory

  # Cross-references (`xref`):
  # Arrows: `->` (directed) or `<->` (bidirectional).
  # Relations (`rel`): quotes | alludes | fulfills | parallel | contrasts | see
  xref -> ROM.5.1, JHN.3.18 [rel parallel, by source:tsk]
  xref <-> GAL.5.16 [rel parallel]

  # Margin notes (`note:`):
  # Collects deeper-indented UTF-8 prose, `-` outlines, and inline `[[REF]]`
  # passage links without quote escaping.
  note: #justification
    - Forensic acquittal shifts Paul out of ch. 7 into union with Christ.
    - "No condemnation" (G2631) answers [[ROM.5.16]].

    Second paragraphs stay part of the same note when indented deeper than
    the `note:` header.

###############################################################################
# 3. Cross-Chapter Pericopes & Multi-Tradition Books
###############################################################################

# Pericopes can span chapter breaks natively, and multi-word human/source
# names quote cleanly after the actor colon.
@ISA.52.13-53.12
  mark pink #servant [by human:"Clara Shade"]
  note: #servant [by source:"Chrysostom, John"]
    The Fourth Servant Song spans across the chapter break.

# All 19 standard USFM 3.0 Deuterocanonical books are built into `v11n eng`.
@WIS.2.23
  xref -> GEN.1.27 [rel alludes]

###############################################################################
# 4. Strict Human-AI Provenance & Heirloom Attribution
###############################################################################

# Any artifact authored `by ai:*` / `by tool:*` OR mediated `via ai:*` /
# `via tool:*` is structurally `proposed` until a `human:*` stamps
# `verified human:<id> YYYY-MM-DD`. Original attribution is never erased.
@ROM.8.15
  # Unverified AI draft (resolves to `proposed`, `trusted = false`)
  xref -> ISA.53.5 [rel fulfills, by ai:gemini-4-neon]

  # AI suggestion later reviewed and verified by a human (`trusted = true`)
  xref -> GAL.4.6 [rel parallel, by ai:claude, verified human:dylan 2026-12-20]

  # Human words transcribed/placed by a tool (`via tool:*` stays `proposed`
  # until verified, while keeping `by human:dylan` intact)
  note: #adoption [via tool:capture, date 2026-12-20]
    Abba echoes Jesus in Gethsemane ([[MRK.14.36]]).

  # When passing a file to a child or friend, each person adds explicit `by`
  # attribution so generations coexist in one file without overwriting history.
  note: #adoption [by human:clara, date 2026-12-21]
    How does adoption in [[GAL.4.4-7]] deepen Paul's argument here?

###############################################################################
# 5. Thematic Chains (Part I)
###############################################################################

# Ordered multi-passage threads (default `rel see`).
chain "Seed of the Woman" [rel fulfills, by human:dylan]
  GEN.3.15 -> ISA.53.5 -> GAL.4.4 -> ROM.8.3 -> REV.12.9

###############################################################################
# 6. Declarative Rules (Part II — Optional Compute Layer)
###############################################################################

# Rules compute marks or tags deterministically over a host corpus without
# mutating source annotations. Archival Part I readers may safely skip them.
rule "Spirit (G4151) in Romans 8" [by ai:gemini-4-neon]
  where ref in ROM.8 and strongs = G4151
  mark gold #pneuma

rule "Auto-tag forensic notes" [by human:dylan]
  where kind = note and text ~ /condemnation|acquittal/i
  tag #forensic

###############################################################################
# 7. Query Language (Part II — Run via CLI, WASM, or MCP)
###############################################################################

# Target syntax:
#   <verses|chapters|marks|xrefs|notes|reads|artifacts|chains>
#     [where <expr>] [group by <field>] [order by <field> [asc|desc]] [limit N]
#
# Example queries:
#   artifacts where trusted = false
#   notes where ref in ROM.8 and has question
#   chapters where ref in ROM and has no read
#   xrefs where NT -> OT group by book
#   marks where by = human:"Clara Shade" and tag in (#servant, #adoption)
#   artifacts where by = ai:* and verified = none order by ref asc
```

## Further Reading

* [Interleaf Web Reader & Interactive Tour](https://interleaf.bible/docs)
* [Formal Specification][spec]
* [Conformance Test Vectors][vectors]
* [Reference Rust Core, CLI & SDKs](https://github.com/dpshde/interleaf)

[spec]: https://github.com/dpshde/interleaf/blob/main/SPEC.md
[vectors]: https://github.com/dpshde/interleaf/blob/main/vectors/v0.1.json
