# The Morphism Zoo
#
#   make            snippets, build, test and bundle
#   make snippets   regenerate src/Zoo/Generated/Snippets.purs from the markers
#   make check-snippets   fail if the committed snippets are stale
#   make test       spago test (results, observed = plain, laws, cover edges)
#   make bundle     public/bundle.js (carrying Specimen's stylesheet), plus Sigil's
#   make check      headless Chrome: every plate through every frame (check.mjs)
#   make plates     web-sized copies of the Tenniel scans, in public/plates/web/

SIGIL_CSS    := ../../purescript-hylograph-libs/purescript-sigil/sigil.css

.PHONY: all snippets check-snippets build test bundle styles check plates

all: snippets build test bundle

snippets:
	node tools/snippets.mjs

check-snippets:
	@node tools/snippets.mjs $(TMPDIR)/zoo-snippets.purs > /dev/null
	@diff -u src/Zoo/Generated/Snippets.purs $(TMPDIR)/zoo-snippets.purs \
	  && echo "snippets: up to date" \
	  || (echo "snippets: STALE — run make snippets"; exit 1)

build: check-snippets
	spago build

test: check-snippets
	spago test

# Sigil's stylesheet, copied (not edited) beside the page. Specimen's comes
# from the package itself (Specimen.Style), put into the head by Zoo.Main.
styles:
	mkdir -p public/vendor
	cp $(SIGIL_CSS) public/vendor/sigil.css

bundle: check-snippets styles
	spago bundle

check: bundle
	node check.mjs

# The scans stay as they came; the page uses copies at most 900px on a side.
plates:
	mkdir -p public/plates/web
	for scan in public/plates/*.jpg; do sips -Z 900 -s formatOptions 72 "$$scan" --out public/plates/web/ > /dev/null; done
