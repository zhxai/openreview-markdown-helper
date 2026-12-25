;; OpenReview Markdown Helper: the window.
;; Copyright (C) 2026  The OpenReview Markdown Helper authors
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <https://www.gnu.org/licenses/>.

#lang racket/gui
;; app.rkt — the window.
;;
;;   racket app.rkt                    run from the sources
;;   raco exe --gui -o helper app.rkt  build a stand-alone program
;;
;; Left: the Markdown + LaTeX rebuttal. Right: the text to paste into
;; OpenReview (see core.rkt). Bottom: OpenReview's character count, a
;; one-line summary of the changes and, if there are any, notices.
;;
;; The only thing that is remembered between runs is the language chosen in
;; the "Language" menu; it is stored in language.txt next to the program.

(require racket/class racket/list racket/string racket/file racket/path
         ffi/unsafe
         (prefix-in core: "core.rkt")
         (prefix-in i18n: "i18n.rkt")
         "sample.rkt")

;; ---------------------------------------------------------------------------
;; the remembered language
;; ---------------------------------------------------------------------------

(define language-file-name "language.txt")

(define (program-dir)
  (path-only (simplify-path (path->complete-path (find-system-path 'run-file)))))

(define (language-file) (build-path (program-dir) language-file-name))

(define (remember-language! code)
  (with-handlers ([exn:fail? void])      ; a read-only directory is not an error
    (display-to-file code (language-file) #:exists 'replace)))

;; the language of the operating system, when it is one of ours
(define primary-language->code
  (hash #x04 "zh" #x09 "en" #x0a "es" #x16 "pt" #x10 "it" #x0c "fr" #x19 "ru" #x07 "de" #x1d "sv"))

(define (windows-language)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (eq? (system-path-convention-type) 'windows)
         (let ([get-user-default-ui-language
                (get-ffi-obj "GetUserDefaultUILanguage" (ffi-lib "kernel32.dll") (_fun -> _uint16))])
           (hash-ref primary-language->code (bitwise-and (get-user-default-ui-language) #x3ff) #f)))))

(define (locale-language)
  (define locale (or (getenv "LC_ALL") (getenv "LC_MESSAGES") (getenv "LANG") (getenv "LANGUAGE")))
  (and locale
       (let ([code (string-downcase (substring locale 0 (min 2 (string-length locale))))])
         (and (member code i18n:languages) (string-copy code)))))

(define (remembered-language)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (file-exists? (language-file))
         (let ([code (string-trim (file->string (language-file)))])
           (and (i18n:language-code? code) code)))))

(define lang (or (remembered-language) (windows-language) (locale-language) "en"))

(define (tr key) (i18n:tr lang key))
(define (trf key detail) (i18n:format-template (tr key) detail))

;; ---------------------------------------------------------------------------
;; fonts and styles
;; ---------------------------------------------------------------------------

(define bold-font (send the-font-list find-or-create-font 13 'default 'normal 'bold))

;; Style deltas are configured through the low-level setters (set-family,
;; set-face, set-weight-on and the colour-shift objects) on purpose: the
;; convenience methods set-delta, set-delta-face and set-delta-foreground
;; print the delta object straight to the process's stdout, and a window-only
;; program on Windows opens a console window for it as soon as anything is
;; written there.

(define (colored-delta red green blue [bold? #f])
  (define d (new style-delta%))
  (send d set-family 'default)
  (send (send d get-foreground-mult) set 0 0 0)      ; absolute colour:
  (send (send d get-foreground-add) set red green blue) ;  multiply by 0, then add
  (when bold? (send d set-weight-on 'bold))
  d)

;; The editors use a sans-serif monospace face. Racket's generic "modern"
;; family is Courier New on Windows — a serif face — so a concrete face is
;; picked per platform, most preferred first. A face that is not installed
;; silently falls back to the generic family font; its metrics are then the
;; same as those of a certainly-missing face, which is how availability is
;; detected below (Racket has no portable "is this face installed?" query).
(define sans-mono-faces
  (case (system-path-convention-type)
    [(windows) '("Consolas" "Cascadia Mono" "DejaVu Sans Mono" "Liberation Mono" "Noto Sans Mono")]
    [(macosx) '("Menlo" "Monaco" "PT Mono" "DejaVu Sans Mono" "Noto Sans Mono")]
    [else '("DejaVu Sans Mono" "Noto Sans Mono" "Liberation Mono" "Ubuntu Mono"
                        "Source Code Pro" "Hack" "Fira Code" "JetBrains Mono" "Inconsolata")]))

;; the size of the editor's default font is kept
(define editor-font-size
  (send (send (send (send (new text%) get-style-list) basic-style) get-font) get-size))

(define measure-dc (new bitmap-dc% [bitmap (make-object bitmap% 1 1)]))
(define probe-text "The quick brown fox jumps over the lazy dog. 0123456789 il1|O0")

(define (probe-width face)
  (define font (send the-font-list find-or-create-font editor-font-size face 'modern 'normal 'normal))
  (define-values (width height descent space) (send measure-dc get-text-extent probe-text font #t))
  width)

(define fallback-width (probe-width "No such font - openreview-markdown"))
(define (installed-face? face) (not (= (probe-width face) fallback-width)))

(define editor-face
  (for/or ([face (in-list sans-mono-faces)])
    (and (installed-face? face) face)))

(define mono-delta (new style-delta%))
(send mono-delta set-family 'modern)
(when editor-face (send mono-delta set-face editor-face))
(define notice-delta (colored-delta 255 140 0))        ; DarkOrange
(define notice-head-delta (colored-delta 255 140 0 #t))

;; ---------------------------------------------------------------------------
;; editors
;; ---------------------------------------------------------------------------

;; replace the whole content; the result is read-only unless lock? is #f
(define (set-editor-text! t str [delta #f] [lock? #t])
  (send t lock #f)
  (send t erase)
  (send t insert str)
  (when delta
    (send t change-style delta 0 (send t last-position)))
  (send t set-position 0)
  (send t lock lock?))

;; the input editor reports every change, typed or programmatic
(define input-text%
  (class text%
    (define/augment (on-change) (queue-recompute!))
    (super-new)))

(define input-text (new input-text%))
(define output-text (new text%))
(define notices-text (new text%))
(for ([t (in-list (list input-text output-text notices-text))])
  (send t auto-wrap #t))
(send input-text set-max-undo-history 500)
(send output-text lock #t)
(send notices-text lock #t)

;; ---------------------------------------------------------------------------
;; the window
;; ---------------------------------------------------------------------------

(define app-frame%
  (class frame%
    ;; Ctrl+Shift+C anywhere in the window copies the result
    (define/override (on-subwindow-char receiver event)
      (if (and (send event get-control-down)
               (send event get-shift-down)
               (member (send event get-key-code) '(#\c #\C #\u0003)))
          (begin (copy-output!) #t)
          (super on-subwindow-char receiver event)))
    (super-new)))

(define frame (new app-frame%
                  [label (tr 'title)]
                  [width 1180] [height 760]
                  [min-width 880] [min-height 480]))

;; ---- menu bar: only "Language" ----

(define menu-bar (new menu-bar% [parent frame]))
(define language-menu (new menu% [label "&Language"] [parent menu-bar]))
(define language-items
  (for/hash ([code (in-list i18n:languages)])
    (values code
            (new checkable-menu-item%
                 [label (hash-ref i18n:language-names code)]
                 [parent language-menu]
                 [callback (lambda (item event) (set-language! code))]))))

;; ---- toolbar (the window title bar already carries the program name) ----

(define top (new vertical-panel% [parent frame] [stretchable-height #f]
                 [spacing 6] [alignment '(left top)]))

(define toolbar (new horizontal-panel% [parent top] [stretchable-height #f]
                     [spacing 6] [alignment '(left center)]))
;; a trailing space: native buttons measure a translated label a few pixels
;; too narrow, which would clip the "…"
(define (button-label key) (string-append (tr key) " "))
;; All buttons get the same fixed width: the widest label of the nine
;; languages ("Сохранить…") is 79 px in the default control font, and a
;; fixed width makes the buttons independent of the unreliable re-measuring
;; that native buttons do (or do not do) after their label is translated.
(define button-width 130)

(define (make-toolbar-button key style callback)
  (new button% [parent toolbar] [label (button-label key)] [min-width button-width]
       [style style] [callback callback]))
(define button-load (make-toolbar-button 'button-load '() (lambda (b e) (load-file!))))
(define button-save (make-toolbar-button 'button-save '() (lambda (b e) (save-result!))))
(define button-example (make-toolbar-button 'button-example '() (lambda (b e) (replace-input! sample))))
(define button-clear (make-toolbar-button 'button-clear '() (lambda (b e) (replace-input! ""))))
;; the copy button is the default button (it gets the focus ring)
(define button-copy (make-toolbar-button 'button-copy '(border) (lambda (b e) (copy-output!))))

;; transient messages ("Copied", "Saved …") get a row of their own so that a
;; long text can never squeeze the buttons
(define status-message (new message% [parent top] [label ""] [auto-resize #t]
                            [stretchable-width #t]))

(define status-timer (new timer% [interval #f]
                          [notify-callback (lambda () (send status-message set-label ""))]))

(define (show-status! text [error? #f])
  (send status-message set-label text)
  (send status-message set-color (if error? "red" "ForestGreen"))
  (send status-timer stop)
  (unless (string=? text "")
    (send status-timer start 4000 #t)))

;; ---- options ----

(define options (new horizontal-panel% [parent top] [stretchable-height #f]
                      [spacing 12] [alignment '(left center)]))
;; native check boxes do not grow when their label is translated later: give
;; them room for the longest translation right away
(define check-escape (new check-box% [parent options] [label (tr 'opt-escape-math)] [value #t]
                          [min-width 200]
                          [callback (lambda (c e) (queue-recompute!))]))
(define check-breaks (new check-box% [parent options] [label (tr 'opt-hard-breaks)] [value #t]
                          [min-width 240]
                          [callback (lambda (c e) (queue-recompute!))]))
(define option-spacer (new vertical-pane% [parent options] [stretchable-height #f] [min-height 18]))
(void option-spacer)
(define limit-label (new message% [parent options] [label (tr 'label-limit)] [auto-resize #t]))
(define limit-choice
  (new choice% [parent options] [label ""] [choices (list "2000" "5000" (tr 'label-custom))]
       [selection 1] [min-width 120]
       [callback (lambda (c e) (update-limit!))]))
(define limit-field
  (new text-field% [parent options] [label ""] [init-value "5000"] [min-width 64]
       [stretchable-width #f] [enabled #f]
       [callback (lambda (t e) (update-limit!))]))

;; ---- the two editors ----

(define main (new horizontal-panel% [parent frame] [spacing 8] [alignment '(left top)]))

(define (editor-column title)
  (define column (new vertical-panel% [parent main] [stretchable-width #t] [stretchable-height #t]
                      [spacing 4] [alignment '(left top)]))
  (define head (new horizontal-panel% [parent column] [stretchable-height #f] [alignment '(left center)]))
  (define heading (new message% [parent head] [label title] [font bold-font] [auto-resize #t]))
  (define gap (new horizontal-pane% [parent head] [stretchable-width #t] [min-width 4]))
  (void gap)
  (define info (new message% [parent head] [label ""] [auto-resize #t]))
  (define canvas (new editor-canvas% [parent column] [style '(no-hscroll)]
                      [horizontal-inset 6] [vertical-inset 6]))
  (values head heading info canvas))

(define-values (input-head input-title lines-message input-canvas) (editor-column (tr 'panel-input)))
(define-values (output-head output-title _output-info output-canvas) (editor-column (tr 'panel-output)))
(send input-canvas set-editor input-text)
(send output-canvas set-editor output-text)

;; ---- bottom: character count, summary, notices ----

(define bottom (new vertical-panel% [parent frame] [stretchable-height #f]
                     [spacing 4] [alignment '(left center)]))

(define counter-row (new horizontal-panel% [parent bottom] [stretchable-height #f]
                         [spacing 10] [alignment '(left center)]))
(define counter-label (new message% [parent counter-row] [label (tr 'counter-label)] [auto-resize #t]))
(define counter-value (new message% [parent counter-row] [label ""] [auto-resize #t]
                           [font bold-font] [color "ForestGreen"]))
(define counter-gauge (new gauge% [parent counter-row] [label ""] [range 1000]
                            [min-width 220] [stretchable-width #f]))
(define remaining-message (new message% [parent counter-row] [label ""] [auto-resize #t]
                               [color "ForestGreen"]))

(define summary-message (new message% [parent bottom] [label ""] [auto-resize #t]))

(define notices-canvas
  (new editor-canvas% [parent bottom] [editor notices-text] [style '(no-hscroll)]
       [min-height 66] [stretchable-height #f]
       [horizontal-inset 6] [vertical-inset 4]))

;; ---------------------------------------------------------------------------
;; computation
;; ---------------------------------------------------------------------------

(define recompute-timer (new timer% [interval #f] [notify-callback (lambda () (recompute!))]))

;; typing should stay responsive: recompute shortly after the last keystroke
(define (queue-recompute!)
  (send recompute-timer stop)
  (send recompute-timer start 150 #t))

(define (count-char s c)
  (for/sum ([x (in-string s)]) (if (char=? x c) 1 0)))

(define last-result #f)
(define cache-key #f)
(define limit 5000)

(define (recompute!)
  (define input (send input-text get-text))
  (define escape? (send check-escape get-value))
  (define hard-breaks? (send check-breaks get-value))
  (define key (list input escape? hard-breaks?))
  (unless (equal? key cache-key)
    (set! cache-key key)
    (set! last-result (core:transform input (core:opts escape? hard-breaks?)))
    (set-editor-text! output-text (core:result-text last-result) mono-delta)
    (send lines-message set-label (i18n:tr-count lang 'lines
                                                  (max 1 (+ 1 (count-char input #\newline)))))
    (update-bottom!)))

(define (update-limit!)
  (define selection (send limit-choice get-selection))
  (if (= selection 2)
      (let ([n (string->number (string-trim (send limit-field get-value)))])
        (when (exact-positive-integer? n) (set! limit n)))
      (begin
        (set! limit (if (= selection 0) 2000 5000))
        (send limit-field set-value (number->string limit))))
  (send limit-field enable (= selection 2))
  (update-bottom!))

(define (notice-separator) (if (string=? lang "zh") "：" ": "))

;; "Line 12: …" / "第 12 行：…" / "Notice: …"
(define (notice-line n)
  (define line (core:notice-line n))
  (string-append (if (= line 0) (tr 'notice-generic) (trf 'notice-line line))
                 (notice-separator)
                 (i18n:notice-text lang (core:notice-kind n) (core:notice-detail n))))

(define (update-bottom!)
  (define output (if last-result (core:result-text last-result) ""))
  (define used (core:openreview-len output))
  (define remaining (- limit used))
  (define color (cond [(< remaining 1) "red"] [(< remaining 150) "DarkOrange"] [else "ForestGreen"]))
  (send counter-value set-label (string-append (number->string used) " / " (number->string limit)))
  (send counter-value set-color color)
  (send remaining-message set-label (i18n:tr-count lang 'remaining remaining))
  (send remaining-message set-color color)
  (send counter-gauge set-value (inexact->exact (floor (* 1000 (min 1 (/ used (max limit 1)))))))
  (define summary (and last-result (core:result-summary last-result)))
  (define notices (if last-result (core:result-notices last-result) '()))
  (send summary-message set-label
        (if summary
            (i18n:summary-text lang
                               (core:summary-math-fixed summary)
                               (core:summary-hard-breaks summary)
                               (core:summary-other-fixes summary)
                               (length notices))
            ""))
  (send notices-canvas show (pair? notices))
  (when (pair? notices)
    (define lines (map notice-line notices))
    (define heads (map (lambda (l) (car (string-split l (notice-separator)))) lines))
    (set-editor-text! notices-text (string-join lines "\n") notice-delta)
    ;; the "Line n" / "Notice" prefix in bold
    (let loop ([position 0] [line lines] [head heads])
      (when (pair? line)
        (define end (+ position (string-length (car head))))
        (send notices-text change-style notice-head-delta position end)
        (loop (+ position (string-length (car line)) 1) (cdr line) (cdr head))))))

;; ---------------------------------------------------------------------------
;; actions
;; ---------------------------------------------------------------------------

(define (copy-output!)
  (define output (if last-result (core:result-text last-result) ""))
  (unless (string=? output "")
    (send the-clipboard set-clipboard-string output 0)
    (show-status! (tr 'status-copied))))

(define (replace-input! text)
  (set-editor-text! input-text text mono-delta #f)
  (set! cache-key #f)
  (recompute!))

(define (text-filters save?)
  (list (list (tr 'filter-text) (if save? "*.md;*.markdown;*.txt" "*.md;*.markdown;*.txt;*.tex"))
        (list (tr 'filter-any) "*.*")))

(define (load-file!)
  (define path (get-file (tr 'button-load) frame #f #f #f null (text-filters #f)))
  (when path
    (with-handlers ([exn:fail? (lambda (e) (show-status! (trf 'status-load-failed (exn-message e)) #t))])
      (replace-input! (file->string path))
      (show-status! (trf 'status-loaded (path->string path))))))

(define (save-result!)
  (define path (put-file (tr 'button-save) frame #f (tr 'default-filename) "md" null (text-filters #t)))
  (when path
    (with-handlers ([exn:fail? (lambda (e) (show-status! (trf 'status-save-failed (exn-message e)) #t))])
      (display-to-file (core:result-text last-result) path #:exists 'replace)
      (show-status! (trf 'status-saved (path->string path))))))

;; ---------------------------------------------------------------------------
;; switching the language
;; ---------------------------------------------------------------------------

(define (set-language! code)
  (unless (string=? code lang)
    (set! lang code)
    (remember-language! code))
  (for ([code* (in-list i18n:languages)])
    (send (hash-ref language-items code*) check (string=? code* code)))
  (send frame set-label (tr 'title))
  (send button-load set-label (button-label 'button-load))
  (send button-save set-label (button-label 'button-save))
  (send button-example set-label (button-label 'button-example))
  (send button-clear set-label (button-label 'button-clear))
  (send button-copy set-label (button-label 'button-copy))
  (send check-escape set-label (tr 'opt-escape-math))
  (send check-breaks set-label (tr 'opt-hard-breaks))
  (send limit-label set-label (tr 'label-limit))
  ;; choice% cannot rename an item: replace the last one ("Custom")
  (let ([selected (send limit-choice get-selection)])
    (send limit-choice delete 2)
    (send limit-choice append (tr 'label-custom))
    (send limit-choice set-selection selected))
  (send input-title set-label (tr 'panel-input))
  (send output-title set-label (tr 'panel-output))
  (send counter-label set-label (tr 'counter-label))
  ;; controls keep the size they were created with; handing the children back
  ;; to their containers makes them measure the new labels
  (for ([container (in-list (list input-head output-head counter-row toolbar options top bottom))])
    (send container change-children values))
  (set! cache-key #f)
  (recompute!))

;; ---------------------------------------------------------------------------
;; start
;; ---------------------------------------------------------------------------

(set-editor-text! input-text sample mono-delta #f)
(set-language! lang)                 ; applies the labels; writes nothing on the first run
(send frame show #t)
(send input-canvas focus)
