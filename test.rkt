;; OpenReview Markdown Helper: the test suite.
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

#lang racket/base
;; test.rkt — the test suite.
;;
;;   racket test.rkt      run everything, exit code 0 / 1
;;   raco test test.rkt   the same through rackunit's runner
;;
;; 1. the golden file tests/expected.txt must be reproduced byte for byte
;;    (every output in it was replayed through the real marked 15.0.6 and a
;;    port of MathJax's FindTeX);
;; 2. unit tests of the scanner, the transform, the notices, the summary
;;    and the character count;
;; 3. the demo text of the window has a golden output of its own.

(require rackunit racket/file racket/path racket/format racket/string racket/list
         "core.rkt" "sample.rkt")

;; the directory of this file, for `racket test.rkt` as well as `raco test`
(define here (path-only (simplify-path (syntax-source #'here))))
(define cases-path (build-path here "tests" "cases.txt"))
(define expected-path (build-path here "tests" "expected.txt"))
(define sample-expected-path (build-path here "tests" "sample-expected.txt"))

(define failures 0)
(define passed 0)

(define (expect got want [where ""])
  (unless (equal? got want)
    (define detail
      (if (and (string? got) (string? want))
          (let ([i (let loop ([i 0])
                     (if (or (>= i (string-length got)) (>= i (string-length want))
                             (not (char=? (string-ref got i) (string-ref want i))))
                         i
                         (loop (add1 i))))])
            (define (ctx s)
              (define a (max 0 (- i 30)))
              (define b (min (string-length s) (+ i 40)))
              (format "~a~s" (if (> a 0) "…" "") (substring s a b)))
            (format "first difference at char ~a\n     want: ~a\n      got: ~a" i (ctx want) (ctx got)))
          (format "\n     want: ~s\n      got: ~s" want got)))
    (raise (format "~a~a" where detail))))

(define (check name thunk)
  (with-handlers ([(lambda (e) #t)
                   (lambda (e)
                     (set! failures (add1 failures))
                     (printf "FAILED ~a\n  ~a\n" name (if (exn? e) (exn-message e) e)))])
    (thunk)
    (set! passed (add1 passed))))

;; ---------------------------------------------------------------------------
;; 1. golden outputs
;; ---------------------------------------------------------------------------

;; split a block file into ((name body-lines) …)
(define (parse-blocks text)
  (define blocks '())
  (define inside #f)
  (for ([line (in-list (string-split text "\n"))])
    (define l (if (string-suffix? line "\r") (substring line 0 (sub1 (string-length line))) line))
    (cond
      [(string-prefix? l "=====CASE ")
       (when inside (raise "CASE inside an open case"))
       (set! blocks (cons (list (string-trim (substring l 10)) '()) blocks))
       (set! inside #t)]
      [(string=? l "=====END")
       (unless inside (raise "END without CASE"))
       (set! inside #f)]
      [inside
       (define b (car blocks))
       (set! blocks (cons (list (car b) (append (cadr b) (list l))) (cdr blocks)))]
      [else (unless (string=? (string-trim l) "") (raise (format "stray line outside of a case: ~s" l)))]))
  (when inside (raise "unterminated case"))
  (reverse blocks))

(define (strip-suffix s suffix)
  (if (string-suffix? s suffix) (substring s 0 (- (string-length s) (string-length suffix))) s))

;; → (list name input opts)
(define (load-cases)
  (for/list ([b (in-list (parse-blocks (file->string cases-path)))])
    (define name (car b))
    (define body (cadr b))
    (define escape-math #t)
    (define hard-breaks #t)
    (define crlf #f)
    (define trailing-newline #f)
    (let loop ()
      (when (and (pair? body) (string-prefix? (car body) "@"))
        (define directive (car body))
        (set! body (cdr body))
        (cond
          [(string-prefix? directive "@opts ")
           (for ([kv (in-list (string-split (substring directive 6) ","))])
             (define parts (string-split kv "="))
             (define k (string-trim (car parts)))
             (define flag (string=? (string-trim (cadr parts)) "true"))
             (cond [(string=? k "escape_math") (set! escape-math flag)]
                   [(string=? k "hard_breaks") (set! hard-breaks flag)]
                   [else (raise (format "unknown option ~a" k))]))]
          [(string-prefix? directive "@flags ")
           (for ([flag (in-list (string-split (substring directive 7) ","))])
             (define f (string-trim flag))
             (cond [(string=? f "crlf") (set! crlf #t)]
                   [(string=? f "trailing-newline") (set! trailing-newline #t)]
                   [else (raise (format "unknown flag ~a" f))]))]
          [else (raise (format "unknown directive ~a" directive))])
        (loop)))
    (define sep (if crlf "\r\n" "\n"))
    (define input (string-join body sep))
    (define input* (if (and trailing-newline (not (string=? input ""))) (string-append input sep) input))
    (list name input* (opts escape-math hard-breaks))))

(define (load-expected)
  (for/list ([b (in-list (parse-blocks (file->string expected-path)))])
    (list (car b) (string-join (cadr b) "\n"))))

(define (golden)
  (define cases (load-cases))
  (define expected (load-expected))
  (expect (length cases) (length expected) "case count")
  (for ([c (in-list cases)] [e (in-list expected)])
    (define name (car c))
    (define input (cadr c))
    (define o (caddr c))
    (expect name (car e) "case order")
    (expect (result-text (transform input o)) (cadr e) name)))

(check "golden outputs (tests/expected.txt)" golden)

;; ---------------------------------------------------------------------------
;; 2. unit tests: scanner, transform, notices, summary, character count
;; ---------------------------------------------------------------------------

(define (scan-segs s)
  (define-values (segs issues) (scan s))
  segs)
(define (scan-issues s)
  (define-values (segs issues) (scan s))
  issues)
(define (kinds text) (map seg-kind (scan-segs text)))
(define math-kinds '(math-inline math-display math-paren math-bracket math-env math-ref))
(define (math-contents text)
  (for/list ([s (scan-segs text)] #:when (memv (seg-kind s) math-kinds))
    (substring text (seg-cstart s) (seg-cend s))))
(define (all-text? text) (for/and ([k (in-list (kinds text))]) (eq? k 'text)))

(define (out s) (result-text (transform s default-opts)))
(define (out-nb s) (result-text (transform s (opts #t #f))))

(define scan-tests
  (list
   (list "inline_math_basic"
    (lambda ()
      (expect (kinds "a $x_i$ b") '(text math-inline text))
      (expect (math-contents "a $x_i$ b") '("x_i"))
      (expect (scan-issues "a $x_i$ b") '())))
   (list "currency_pairs_as_math_like_real_mathjax"
    (lambda ()
      ;; MathJax v3 has no currency rule: this IS the formula "5 and "
      (expect (math-contents "costs $5 and $10 total") '("5 and "))
      (expect (math-contents "costs $ 5 $ today") '(" 5 "))))
   (list "display_math_wins_over_inline"
    (lambda ()
      (expect (kinds "$$x$$") '(math-display))
      (expect (math-contents "$$a$b$$") '("a$b"))))
   (list "escaped_dollar_does_not_close"
    (lambda ()
      (expect (math-contents #<<EOF
$a\$b$ c
EOF
              ) '("a\\$b"))
      (expect (all-text? #<<EOF
costs \$5 today
EOF
              ) #t)))
   (list "braces_must_balance_before_closing"
    (lambda ()
      (expect (math-contents #<<EOF
$\frac{a}{b}$
EOF
              ) '("\\frac{a}{b}"))
      (expect (math-contents #<<EOF
$\frac{a$ b$
EOF
              ) '(" b"))))
   (list "unclosed_inline_math_is_reported"
    (lambda ()
      (expect (kinds "a $x b") '(text))
      (expect (scan-issues "a $x b") '((unclosed-math 1 "$")))))
   (list "inline_math_cannot_cross_blank_line"
    (lambda ()
      (expect (all-text? "$a\n\nb$") #t)
      (expect (scan-issues "$a\n\nb$") '((unclosed-math 1 "$") (unclosed-math 3 "$")))))
   (list "display_math_crosses_blank_lines"
    (lambda ()
      (define t #<<EOF
$$
a = b

\alpha
$$
EOF
)
      (expect (kinds t) '(math-display))
      (expect (math-contents t) '("\na = b\n\n\\alpha\n"))
      (expect (math-contents "$$ oops\n\nstill math $$") '(" oops\n\nstill math "))
      (expect (all-text? "$$ never closed\n\nmore") #t)))
   (list "display_math_multiline"
    (lambda ()
      (expect (kinds #<<EOF
before
$$
a &= 1 \\
b &= 2
$$
after
EOF
              ) '(text math-display text))))
   (list "fence_protects_math"
    (lambda ()
      (define t "```\n$x_i$\n```\ndone")
      (expect (kinds t) '(code-fence text))
      (expect (scan-issues t) '((math-in-code 1)))
      ;; shell prompts are not TeX: no notice
      (expect (scan-issues "```\n$ ls -la\n```") '())))
   (list "unclosed_fence_runs_to_end"
    (lambda () (expect (kinds "```\n$x$\nstill code") '(code-fence))))
   (list "code_span_protects_dollar"
    (lambda ()
      (define t "use `$x_i$` here")
      (expect (kinds t) '(text code-span text))
      (expect (scan-issues t) '((math-in-code 1)))
      (expect (kinds "run `$HOME` now") '(text code-span text))))
   (list "code_span_needs_matching_run"
    (lambda ()
      (expect (all-text? "a ` b") #t)
      (expect (kinds "a ``x`y`` b") '(text code-span text))))
   (list "paren_and_bracket_math"
    (lambda ()
      (expect (math-contents #<<EOF
\(a+b\) end
EOF
              ) '("a+b"))
      (expect (math-contents #<<EOF
\[x\]
EOF
              ) '("x"))
      (expect (scan-issues #<<EOF
\(a+b
EOF
              ) '((unclosed-math 1 "\\(")))))
   (list "bare_environment_is_display_math"
    (lambda ()
      (define t #<<EOF
\begin{aligned}
a &= b \\
c &= d
\end{aligned}
EOF
)
      (expect (kinds t) '(math-env))
      (expect (scan-issues t) '())
      (expect (scan-issues "\\begin{itemize} never closed") '((unclosed-math 1 "begin")))
      ;; environment names must match
      (expect (all-text? "\\begin{align} x \\end{aligned}") #t)
      ;; crossing a blank line, even without any TeX command inside
      (expect (kinds #<<EOF
\begin{aligned}
a &= b

c &= 2
\end{aligned}
EOF
              ) '(math-env))))
   (list "bare_ref_is_math"
    (lambda ()
      (expect (kinds "see \\ref{eq:1} and \\eqref{eq:2}") '(text math-ref text math-ref))
      (expect (all-text? "\\reflex{x}") #t)))
   (list "indented_code_block"
    (lambda ()
      (expect (kinds "text\n\n    $x$\n\nmore") '(text code-indent text))
      ;; continuation paragraph of a list item is NOT code
      (expect (for/and ([k (in-list (kinds "1. point\n\n    continued $x_i$\n"))])
                (not (memv k '(code-fence code-indent code-span))))
              #t)))
   (list "indented_code_not_inside_paragraph"
    (lambda ()
      ;; 4 spaces after a paragraph line is just a lazy continuation
      (expect (for/and ([k (in-list (kinds "para line\n    - item $x$"))])
                (and (memv k '(text math-inline)) #t))
              #t)))
   (list "segments_cover_text_in_order"
    (lambda ()
      (define t "a `c` $m$ \\(p\\) $$d$$ \\begin{e}\\end{e} z")
      (define pos
        (for/fold ([pos 0]) ([s (scan-segs t)])
          (expect (seg-start s) pos "gap/overlap")
          (seg-end s)))
      (expect pos (string-length t))))))

(define transform-tests
  (list
   (list "normalizes_newlines" (lambda () (expect (out-nb "a\r\nb\rc\n") "a\nb\nc\n")))
   (list "letter_commands_are_left_alone"
    (lambda ()
      ;; only `\` + ASCII punctuation is eaten by marked
      (expect (out-nb #<<EOF
$\alpha + \frac{a}{b}$
EOF
              ) #<<EOF
$\alpha + \frac{a}{b}$
EOF
)
      (expect (out-nb "$98.2\\%$") "$98.2\\\\%$")
      (expect (out-nb "$\\{x\\}$") "$\\\\{x\\\\}$")
      (expect (out-nb "$a\\,b$") "$a\\\\,b$")))
   (list "doubles_line_breaks_in_math"
    (lambda ()
      ;; `\\` → the first backslash is always doubled; the second only when it
      ;; is followed by punctuation (a space would not be eaten by marked)
      (expect (out-nb #<<EOF
$$\begin{aligned} a &= 1 \\ b &= 2 \end{aligned}$$
EOF
              ) #<<EOF
$$\begin{aligned} a &= 1 \\\ b &= 2 \end{aligned}$$
EOF
)
      ;; `\\` at the end of a line: both are doubled, otherwise `\<newline>`
      ;; would become a hard break inside the formula
      (expect (out-nb "$$\na \\\\\nb\n$$") "$$\na \\\\\\\\\nb\n$$")))
   (list "emphasis_delimiters_are_escaped"
    (lambda ()
      (expect (out-nb #<<EOF
$\mathbf{x}_{i}$ and $\mathbf{y}_{j}$
EOF
              ) #<<EOF
$\mathbf{x}\_{i}$ and $\mathbf{y}\_{j}$
EOF
)
      (expect (out-nb "$a~b$ and $c~d$") "$a\\~b$ and $c\\~d$")
      (expect (out-nb #<<EOF
$\left(a*b\right)*c$
EOF
              ) #<<EOF
$\left(a\*b\right)\*c$
EOF
)))
   (list "delimiters_survive"
    (lambda ()
      (expect (out-nb "\\(a+b\\)") "\\\\(a+b\\\\)")
      (expect (out-nb "\\[x\\]") "\\\\[x\\\\]")))
   (list "links_do_not_form_inside_math"
    (lambda ()
      (expect (out-nb "$f[x](y)$ and $g[1](2)$") "$f\\[x](y)$ and $g\\[1](2)$")
      ;; plain subscripts keep their brackets
      (expect (out-nb "$a_{[i,j]}$ and $x^{[1]}$") "$a\\_{[i,j]}$ and $x^{[1]}$")))
   (list "reference_links_only_when_defined"
    (lambda ()
      (expect (out-nb "see $x^{[1]}$") "see $x^{[1]}$")
      (expect (out-nb "[1]: https://a.b\n\nsee $x^{[1]}$") "[1]: https://a.b\n\nsee $x^{\\[1]}$")))
   (list "line_start_hazards_in_display_math"
    (lambda ()
      (expect (out-nb #<<EOF
$$
# not a heading
- not a list
12. not a list
   + item
> not a quote
$$
EOF
              ) #<<EOF
$$
\# not a heading
\- not a list
12\. not a list
   \+ item
\> not a quote
$$
EOF
)
      ;; `#tag` / `1.5` are not block starts
      (define t "$$\n#1\n1.5\n$$")
      (expect (out-nb t) t)))
   (list "code_is_untouched"
    (lambda ()
      (define t "```\n$x_i$\n\\alpha\n```")
      (expect (out-nb t) t)
      (expect (out-nb "use `$x_i$` ok") "use `$x_i$` ok")))
   (list "trailing_whitespace_and_blank_lines_inside_display_math"
    (lambda ()
      (expect (out-nb "$$\na = b  \n$$") "$$\na = b\n$$")
      (expect (out-nb "$$\na = b\\\n$$") "$$\na = b\\\\\n$$")
      (expect (out-nb "$$\na\n\n\\alpha\n$$") "$$\na\n\\alpha\n$$")))
   (list "bare_environment_is_protected"
    (lambda ()
      (expect (out-nb #<<EOF
\begin{aligned}
a &= b \\
c &= d_1
\end{aligned}
EOF
              ) #<<EOF
\begin{aligned}
a &= b \\\\
c &= d\_1
\end{aligned}
EOF
)))
   (list "hard_breaks_appended_between_paragraph_lines"
    (lambda () (expect (out "first line\nsecond line\n\nnew paragraph")
                       "first line\\\nsecond line\n\nnew paragraph")))
   (list "hard_breaks_not_added_around_blocks"
    (lambda ()
      (expect (out "# Title\nnext") "# Title\nnext")
      (expect (out "para text\n- list item") "para text\n- list item")
      (expect (out "para text\n> quote") "para text\n> quote")
      (expect (out "para\n---\nmore") "para\n---\nmore")
      (define t "para\n| a | b |\n|---|---|\n| 1 | 2 |\nafter")
      (expect (out t) t)
      (define u "para\n```js\n$x$\n```\nafter")
      (expect (out u) u)))
   (list "hard_break_after_math_and_code"
    (lambda ()
      (expect (out "results below\n$$x=1$$") "results below\\\n$$x=1$$")
      (expect (out "value $x$ here\nnext line") "value $x$ here\\\nnext line")
      (expect (out "ends with math $x$\nnext line") "ends with math $x$\\\nnext line")))
   (list "list_items_keep_their_structure"
    (lambda ()
      (expect (out "- item one\n- item two") "- item one\n- item two")
      (expect (out "- item one\n  continued") "- item one\\\n  continued")
      (expect (out "> quoted text\n> more") "> quoted text\\\n> more")))
   (list "br_becomes_line_break"
    (lambda ()
      (expect (out "line1<br>line2") "line1\\\nline2")
      (expect (out "line1<br>\nline2") "line1\\\nline2")
      (expect (out "a<br><br>b") "a\\\n\nb")
      (expect (out "trailing<br>") "trailing")))
   (list "text_level_fixes"
    (lambda ()
      ;; `\$` would lose its backslash in marked and turn into a delimiter
      (expect (out-nb "costs \\$5 today") "costs \\\\$5 today")
      (expect (out-nb "costs \\\\$5 today") "costs \\\\$5 today")
      ;; one `~` is harmless, two form strikethrough (`\ref{fig}` is a formula
      ;; and is not touched: MathJax renders it as a reference)
      (expect (out-nb "Fig.~\\ref{fig} only") "Fig.~\\ref{fig} only")
      (expect (out-nb "Fig.~\\ref{fig} and p.~5") "Fig.\\~\\ref{fig} and p.\\~5")))
   (list "notices"
    (lambda ()
      (define (kinds-of input)
        (map notice-kind (result-notices (transform input default-opts))))
      (expect (for/and ([n (in-list (kinds-of "line1<br>line2"))]) (not (eq? n 'raw-html))) #t)
      (define o (transform "a <b>bold</b> b" default-opts))
      (expect (for/or ([n (in-list (result-notices o))])
                (and (eq? (notice-kind n) 'raw-html) (string=? (notice-detail n) "b")) #t)
              #t)
      (expect (kinds-of "see <https://example.com>") '())
      (define im (transform "![pic](https://a.com/p.png)" default-opts))
      (expect (for/or ([n (in-list (result-notices im))]) (eq? (notice-kind n) 'external-image)) #t)
      (define um (transform "a $x b" default-opts))
      (expect (for/or ([n (in-list (result-notices um))])
                (and (eq? (notice-kind n) 'unclosed-math) (string=? (notice-detail n) "$")
                     (= (notice-line n) 1)))
              #t)
      (define cm (transform "costs $5 and $10 total" default-opts))
      (expect (for/or ([n (in-list (result-notices cm))])
                (and (eq? (notice-kind n) 'dollar-amount) (string=? (notice-detail n) "$5 and $")))
              #t)
      (expect (and (memq 'math-in-code (kinds-of "use `$x_i$` here")) #t) #t)
      ;; the full notice list of one document, in order: scanner findings
      ;; first, then the per-segment notices (every raw tag is reported)
      (expect (result-notices (transform "a $x b\n\n<b>i</b> and \\\\ and ![p](https://h/x.png)\n\n```\n$x_i$\n```"
                                         default-opts))
              (list (notice 1 'unclosed-math "$")
                    (notice 5 'math-in-code "")
                    (notice 3 'raw-html "b")
                    (notice 3 'raw-html "b")
                    (notice 3 'double-backslash-text "")
                    (notice 3 'external-image "https://h/x.png")))))
   (list "summary_counts"
    (lambda ()
      (define s (result-summary (transform "text $a_i$ more\nline\n$$x\\\\y$$\n<br>z" default-opts)))
      (expect (summary-math-total s) 2)
      (expect (summary-math-inline s) 1)
      (expect (summary-math-display s) 1)
      (expect (summary-math-fixed s) 2)
      (expect (summary-br-converted s) 1)
      (expect (>= (summary-hard-breaks s) 2) #t)
      (expect (summary-has-changes? s) #t)
      (expect (summary-has-changes? (result-summary (transform "plain text\n" default-opts))) #f)
      ;; formulas that were only recognised are not a change
      (expect (summary-has-changes? (result-summary (transform "$a$" (opts #f #f)))) #f)))
   (list "escaping_disabled_leaves_math"
    (lambda ()
      (define o (opts #f #f))
      (expect (result-text (transform "$x_i$ and $y_j$" o)) "$x_i$ and $y_j$")
      (expect (and (memq 'escaping-disabled (map notice-kind (result-notices (transform "$x_i$" o)))) #t) #t)))))

(define counter-tests
  (list
   (list "ascii_same_everywhere" (lambda () (expect (utf16-len "hello") 5)))
   (list "cjk_bmp_same_everywhere" (lambda () (expect (utf16-len "你好世界") 4)))
   (list "emoji_differs"
    (lambda ()
      ;; 🙂 U+1F642: 1 char, 2 UTF-16 units
      (expect (utf16-len "\U0001F642") 2)
      (expect (utf16-len "𝐗") 2)))
   (list "mixed" (lambda () (expect (utf16-len "a\U0001F642b你好𝐗") 8)))
   (list "js_trim_trims_nbsp_and_zwnbsp"
    (lambda ()
      (expect (js-trim "\uFEFF\u00A0你好 \n") "你好")
      (expect (js-trim "  hi  ") "hi")))
   (list "openreview_count_trims_and_counts_utf16"
    (lambda ()
      ;; trailing newline does not count; emoji count double
      (expect (openreview-len "  hi \U0001F642\n") 5)
      ;; whitespace-only counts as zero
      (expect (openreview-len "   \n\t ") 0)))
   (list "openreview_counts_each_line_break_twice"
    (lambda ()
      ;; the textarea's API value carries CRLF, so a line break is 2 characters
      (expect (openreview-len "a\nb") 4)
      (expect (openreview-len "a\r\nb\rc") 7)
      ;; a 5-line answer: 4 line breaks count twice
      (define five "1. first line\n2. second line\n3. third line\n4. fourth line\n5. fifth line")
      (expect (openreview-len five) (+ (string-length five) 4))
      ;; inner blank lines count as 2 each as well
      (expect (openreview-len "a\n\nb") 6)))))

(for ([t (in-list scan-tests)]) (check (string-append "scan/" (car t)) (cadr t)))
(for ([t (in-list transform-tests)]) (check (string-append "transform/" (car t)) (cadr t)))
(for ([t (in-list counter-tests)]) (check (string-append "counter/" (car t)) (cadr t)))

;; ---------------------------------------------------------------------------
;; 3. the demo text of the window
;; ---------------------------------------------------------------------------

;; the golden file is compared exactly, only CRLF endings are tolerated
(define (read-golden path)
  (regexp-replace* #rx"\r\n?" (file->string path) "\n"))

(check "demo text (tests/sample-expected.txt)"
       (lambda ()
         (expect (result-text (transform sample default-opts)) (read-golden sample-expected-path))))

(printf "racket tests: ~a passed, ~a failed\n" passed failures)

(module+ main
  (exit (if (zero? failures) 0 1)))

(module+ test
  (check-true (zero? failures) (format "~a test(s) failed" failures)))
