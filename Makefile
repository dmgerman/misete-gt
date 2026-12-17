# Makefile for misete-gt.
#
# Package-specific settings only; every shared rule lives in
# Makefile.common, which is an identical copy across the dmg packages.
# Run `make help' for the target list, and see the header of
# Makefile.common for what each variable below controls.

PACKAGE = misete-gt

# In byte-compile order: each file requires only those before it.
EL_FILES = misete-gt-library.el misete-gt-process.el misete-gt-transcribe.el \
           misete-gt-transcript.el misete-gt-subtitles.el misete-gt-punctuate.el \
           misete-gt-mpv.el misete-gt-player.el misete-gt-browser.el \
           misete-gt-annotate.el misete-gt-reader.el misete-gt.el

# No runtime dependencies: only built-in libraries.  `package-lint' is
# the lint tool itself.
DEPS = package-lint

# The helpers first: the test files require them.
TEST_FILES = test/misete-gt-test-helpers.el test/misete-gt-library-test.el \
             test/misete-gt-process-test.el test/misete-gt-transcribe-test.el \
             test/misete-gt-transcript-test.el test/misete-gt-punctuate-test.el \
             test/misete-gt-mpv-test.el \
             test/misete-gt-reader-test.el test/misete-gt-word-test.el \
             test/misete-gt-follow-test.el test/misete-gt-annotate-test.el \
             test/misete-gt-subtitles-test.el test/misete-gt-browser-test.el \
             test/misete-gt-browser-player-test.el \
             test/misete-gt-test.el

# Emacs 31 only for now (user, 2026-12-16).
CI_EMACS_LIST = $(EMACS_31)

INFO_SRC = readme.org

include Makefile.common
