;;;; scribe.asd — first-class text rendering in pure Common Lisp.
(asdf:defsystem :scribe
  :description "First-class text rendering in pure Common Lisp: sfnt/OpenType
parsing, OpenType-Layout shaping, analytic-coverage rasterization, and
gamma-correct linear-light compositing. No FFI, no FreeType, no HarfBuzz."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("brotli-pure" "cram")   ; cram = the DEFLATE/zlib inflate (WOFF1 tables)
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "packages")
     (:file "blend")     ; DONE: gamma-correct linear-light compositing + canvas + PNG
     (:file "font")      ; DONE: sfnt kernel + head/maxp/hhea (strong-tier)
     (:file "woff")      ; DONE: WOFF/WOFF2 web-font decompression -> sfnt
     (:file "tables/hmtx")  ; W1 swarm units (one file per table)
     (:file "tables/os_2")
     (:file "tables/post")
     (:file "tables/name")
     (:file "cmap")      ; DONE: cmap header kernel + format 6 (strong-tier)
     (:file "tables/cmap-0")   ; W2 swarm units
     (:file "tables/cmap-4")
     (:file "tables/cmap-12")
     (:file "cff")       ; DONE: CFF/Type2 charstring outlines (strong-tier)
     (:file "var")       ; DONE: fvar/avar/gvar variable fonts
     (:file "glyf")      ; DONE: glyf/loca outlines + cmap dispatch (strong-tier)
     (:file "raster")    ; DONE: analytic-coverage rasterizer (quad + cubic)
     (:file "shape")     ; glyph-pos struct
     (:file "otl")       ; DONE: GSUB/GPOS shaping — kerning + ligatures (strong-tier)
     (:file "hint")      ; WIP: TrueType bytecode hinting (grid-fit small text)
     (:file "match")     ; DONE: CSS font-family matching over the shipped faces
     (:file "color")      ; DONE: COLR v0 / CPAL colour glyphs (layered vector emoji)
     (:file "threads"))))  ; WITH-THREAD-STATE: text on a thread that is not main (modus)
  :in-order-to ((test-op (test-op "scribe/test"))))

;;; The offline gate suite: tables, cmap, shaping and WOFF1 against vendored oracle
;;; vectors (fontTools, HarfBuzz) and the redistributable corpus fonts.  No Python.
(asdf:defsystem :scribe/test
  :depends-on (:scribe)
  :serial t
  :components ((:module "inspect"
                :serial t
                :components ((:file "table-test")   ; per-table fields vs fontTools' ttx
                             (:file "cmap-test")    ; cmap subtables vs the oracle's mappings
                             (:file "shape-test")   ; GSUB/GPOS vs HarfBuzz
                             (:file "woff-test")    ; WOFF1 round trip (zlib via cram)
                             (:file "run-all"))))   ; every gate above, counted
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call :scribe.gates :run)))
