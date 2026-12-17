# misete-gt - Quick Reference

## Overview

Study videos in Emacs: a media library of videos with their metadata
and subtitles, transcripts with per-character times, and (in later
stages) a reader that plays any sentence or word and uses yomikun-gt.
The first language is Japanese.

Design: `~/.emacs.d/ai/2026-12-16-misete-design.org`; measurements
behind it: `~/.emacs.d/ai/2026-12-16-misete-prototype.org`.  Work is
tracked in the superproject's beads, epic `emacs-nek` (stage 0 =
`emacs-nek.8`, transcription = `emacs-nek.7`, stage 1 = `emacs-nek.4`,
punctuation = `emacs-nek.9`, stage 2 = `emacs-nek.5`).

## CRITICAL: Git Commit Policy

The superproject's CLAUDE.md (`~/.emacs.d/CLAUDE.md`) governs commits
here.  Claude commits only what the user has approved: an approved
bead's changes, or changes the user explicitly approves; otherwise it
reports the changes as ready and does not commit.  No attribution
trailers.  Approval to commit is not approval to push.

## Files

```
misete-gt/
├── misete-gt.el           # Entry point: commands (add-youtube, add-file)
├── misete-gt-browser.el   # Videos in the browser: site adapters (Netflix, Prime Video), add the tab, capture
│                          # subtitles, and the tab as a player (a script in the page, polled)
├── misete-gt-reader.el    # Transcript buffer: sentences, phrases, play (misete-gt-open)
├── misete-gt-annotate.el  # Annotations in the sidecar ID.annotations.org; shown as overlays
├── misete-gt-mpv.el       # mpv over its IPC socket: play a range, stop
├── misete-gt-player.el    # The operations of a player (generic functions); mpv's methods
├── misete-gt-punctuate.el # Restore punctuation with gpt-4.1 via gptel (misete-gt-punctuate)
├── misete-gt-subtitles.el # SRT/WebVTT/TTML cues -> a transcript timed by cue (no word times)
├── misete-gt-transcript.el # CrispASR JSON -> text + time per character; sentences, phrases
├── misete-gt-transcribe.el # ffmpeg audio + CrispASR transcript (misete-gt-transcribe)
├── misete-gt-process.el   # Run external programs in the background, log; program options
├── misete-gt-library.el   # Ids, directories, source record, subtitle rules (no processes)
├── readme.org             # User documentation (source of the Info manual)
├── Makefile, Makefile.common  # Build/test/lint; Makefile.common is a synced copy
└── test/
    ├── misete-gt-test-helpers.el  # Temporary library, waiting, tiny videos
    ├── misete-gt-*-test.el        # One file per source file
    └── fixtures/                  # fake-yt-dlp, fake-crispasr, ffprobe output,
                                   # plain-40s.json (real CrispASR output, 40 s),
                                   # subtitles.{srt,vtt,ttml} (invented text)
```

Each file requires only the files above it in the list below:
`misete-gt-library` ← `misete-gt-process` ← `misete-gt-transcribe` ←
`misete-gt-transcript` ← `misete-gt-subtitles` ← `misete-gt-punctuate` ←
`misete-gt-mpv` ← `misete-gt-player` ← `misete-gt-browser` ←
`misete-gt-annotate` ← `misete-gt-reader` ← `misete-gt`
(`misete-gt-annotate` declares the reader functions it calls).  gptel is optional: only
`misete-gt-punctuate-with-gptel` needs it.

## Conventions

- Emacs 31 only for now (`Package-Requires: ((emacs "31.1"))`,
  `CI_EMACS_LIST = $(EMACS_31)`).  MELPA is not a concern yet.
- External programs (yt-dlp, ffmpeg, ffprobe, shasum, later mpv and
  CrispASR) are requirements the user installs; check with
  `misete-gt-process-check` and report what is missing.
- Everything slow runs through `misete-gt-process-run` (background,
  callback with status, stdout, stderr).  Multi-step commands pass a
  plist from step to step, adding keys with `append` (no mutation).
- Mutation is allowed only for the players' state (mpv's, and the
  browser player's, user 2026-12-17) and the reader's buffer-local
  variables (user, 2026-12-16); transcript processing,
  sentences and phrases stay free of it.
- The reader buffer's text never changes after insertion: the times
  are text properties on the characters.
- Read and write JSON as UTF-8 (`misete-gt-read-json-file`,
  `misete-gt-write-source`).
- Never use YouTube's automatic captions.
- A transcript made from subtitles is timed by cue
  (`misete-gt-transcript-cue-timed`): each cue is a sentence and a
  phrase, words have no times, so word play and word following are
  off.  Furigana (TTML ruby text) never enters the text.
- Sites (Netflix, Prime Video) are known only to misete-gt (`misete-gt-browser-sites`);
  browser-gt offers generic request observers.  browser-gt is optional:
  only misete-gt-browser's commands need it (`ext:browser-gt` declares).
- Be defensive against the sites (bead memory
  `misete-gt-defensive-sites`): check every assumption about a site and
  report a mismatch with `display-warning`; never fail silently; test
  the failure paths.
- Restored punctuation may only add or remove characters matching
  `misete-gt-transcript-untimed-regexp`; anything else is rejected,
  so the per-character times stay valid.
- yomikun-gt is optional (`misete-gt-use-yomikun`); the reader turns on
  `yomikun-gt-minor-mode` (not just its parser), so yomikun-gt's
  features reach the reader as they are added.  It only adds text
  properties (`begin`, `end`, `yomikun-gt-morph`, ...) and overlays,
  inside `with-silent-modifications`, so it works on the read-only
  reader buffer.  It sends MeCab the text with line breaks turned into
  spaces, in chunks of up to 7,000 bytes.
- The real-yomikun test is opt-in: `MISETE_GT_YOMIKUN_LOAD_PATH`,
  `MISETE_GT_MECAB_DICT_DIR`, `MISETE_GT_MECAB_BINARY` (see readme).
- Tests are written with the code.  No test uses the network; tests
  needing a program skip when it is missing.  `make test`,
  `make check-ci`.
- User documentation follows `~/.emacs.d/ai/writing-style.md`: every
  sentence literally true, no figurative language.
