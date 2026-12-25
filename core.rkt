;; OpenReview Markdown Helper: the transformation and the character count.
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
;; core.rkt — the transformation and OpenReview's character count.
;;
;; OpenReview renders a comment with marked 15.0.6 first and MathJax 3.2.2
;; afterwards (README.rst explains the details). marked knows nothing about
;; `$`, so every Markdown construct inside a formula has to be neutralised
;; before it gets there. This module finds the formulas with the same rules
;; MathJax's FindTeX uses and rewrites them so that MathJax finally sees
;; exactly the TeX that was written; the text around them is prepared for
;; marked as well.
;;
;; test.rkt checks that this code reproduces tests/expected.txt byte for
;; byte; every output in that file was replayed through the real marked
;; 15.0.6 and a port of MathJax's FindTeX.
;;
;; Strings are indexed by Racket chars, so text outside ASCII needs no
;; special handling.

(require racket/list racket/string)

(provide opts opts-escape-math opts-hard-breaks default-opts
         notice notice-line notice-kind notice-detail
         summary summary-math-total summary-math-inline summary-math-display
         summary-math-fixed summary-hard-breaks summary-br-converted
         summary-blank-lines-removed summary-dollar-protected
         summary-tilde-protected summary-other-fixes summary-has-changes?
         result result-text result-notices result-summary
         transform
         normalize-newlines js-trim utf16-len openreview-len scan
         seg seg-kind seg-start seg-end seg-cstart seg-cend seg-line)

(struct opts (escape-math hard-breaks) #:transparent)
(define default-opts (opts #t #t))

(struct notice (line kind detail) #:transparent)

(struct summary (math-total math-inline math-display math-fixed hard-breaks
                            br-converted blank-lines-removed dollar-protected tilde-protected)
  #:transparent #:mutable)

(define (make-summary) (summary 0 0 0 0 0 0 0 0 0))

(define (summary-other-fixes s)
  (+ (summary-br-converted s) (summary-blank-lines-removed s)
     (summary-dollar-protected s) (summary-tilde-protected s)))

(define (summary-has-changes? s)
  (not (= 0 (+ (summary-math-fixed s) (summary-hard-breaks s) (summary-other-fixes s)))))

(struct result (text notices summary) #:transparent)

;; scanner segment; kinds: text, code-fence, code-indent, code-span,
;; math-inline, math-display, math-paren, math-bracket, math-env, math-ref
(struct seg (kind start end cstart cend line) #:transparent)

;; ---------------------------------------------------------------------------
;; small string helpers (all index based; ranges are [from, to))
;; ---------------------------------------------------------------------------

(define (strlen s) (string-length s))
(define (ch s i) (string-ref s i))
;; char at i, or #f past the end
(define (char-at s i) (and (< i (strlen s)) (string-ref s i)))

(define (ascii-alpha? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
(define (ascii-digit? c) (char<=? #\0 c #\9))
(define (hex-digit? c) (or (ascii-digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F)))
(define (word-char? c) (or (ascii-alpha? c) (ascii-digit? c) (char=? c #\_)))

;; marked's escape rule accepts exactly `\` + ASCII punctuation
(define (ascii-punct? c)
  (and (char<=? #\! c #\~) (not (ascii-alpha? c)) (not (ascii-digit? c))))

(define (space-tab? c) (or (char=? c #\space) (char=? c #\tab)))

;; whitespace or end of string at j
(define (ws-or-end? s j)
  (or (>= j (strlen s)) (memv (ch s j) '(#\space #\tab #\newline))))

;; are all chars in [from, to) spaces / tabs?
(define (blank-run? s from to)
  (let loop ([j from])
    (or (>= j to) (and (space-tab? (ch s j)) (loop (add1 j))))))

;; is the line that starts at `at` empty or whitespace-only?
(define (blank-line-at? s at)
  (let loop ([j at])
    (cond [(>= j (strlen s)) #t]
          [(char=? (ch s j) #\newline) #t]
          [(space-tab? (ch s j)) (loop (add1 j))]
          [else #f])))

;; MathJax's `\s*`: spaces, tabs, newlines
(define (skip-ws s k)
  (let loop ([k k])
    (if (and (< k (strlen s)) (memv (ch s k) '(#\space #\tab #\newline #\return)))
        (loop (add1 k))
        k)))

;; index of the next newline at or after `at`, or the string length
(define (line-end s at)
  (let loop ([j at])
    (if (or (>= j (strlen s)) (char=? (ch s j) #\newline)) j (loop (add1 j)))))

(define (count-newlines s from to)
  (for/sum ([j (in-range from to)]) (if (char=? (ch s j) #\newline) 1 0)))

;; start of the line that contains position `upto`
(define (last-line-start s upto)
  (let loop ([j (sub1 upto)])
    (cond [(< j 0) 0]
          [(char=? (ch s j) #\newline) (add1 j)]
          [else (loop (sub1 j))])))

(define (starts-with-at? s i t)
  (define lt (strlen t))
  (and (<= (+ i lt) (strlen s))
       (let loop ([k 0])
         (or (>= k lt) (and (char=? (ch s (+ i k)) (ch t k)) (loop (add1 k)))))))

(define (string-prefix? s prefix) (starts-with-at? s 0 prefix))

(define (string-suffix? s suffix)
  (and (>= (strlen s) (strlen suffix))
       (string=? (substring s (- (strlen s) (strlen suffix))) suffix)))

;; index of c in s, at or after `from` and before `to`; #f when absent
(define (char-index s c from [to (strlen s)])
  (let loop ([j from])
    (cond [(>= j to) #f]
          [(char=? (ch s j) c) j]
          [else (loop (add1 j))])))

(define (occurs? s c from to)
  (and (char-index s c from to) #t))

;; split on a character, keeping every piece (unlike regexp-split, "a\n"
;; gives '("a" ""))
(define (split-keep s sep)
  (define n (strlen s))
  (let loop ([from 0] [acc '()])
    (define p (char-index s sep from))
    (if p
        (loop (add1 p) (cons (substring s from p) acc))
        (reverse (cons (substring s from n) acc)))))

;; marked's ` {0,3}` indentation
(define (strip-indent-at s start end)
  (let loop ([i start])
    (if (and (< i end) (char=? (ch s i) #\space) (< (- i start) 3))
        (loop (add1 i))
        i)))

;; marked `blockCode`: `^(?: {4}| {0,3}\t)[^\n]+`
(define (indent-ge4? s start end)
  (define sp
    (let loop ([i start])
      (if (and (< i end) (char=? (ch s i) #\space)) (loop (add1 i)) (- i start))))
  (or (>= sp 4)
      (and (<= sp 3) (< (+ start sp) end) (char=? (ch s (+ start sp)) #\tab))))

;; what follows a list marker (`- `, `* `, `+ `, `1. `, `1) ` …) as an index
;; into s, or #f  (mirrors math_scan::after_list_marker)
(define (after-list-marker s start end)
  (define p (strip-indent-at s start end))
  (and (< p end)
       (let ([k (cond
                  [(memv (ch s p) '(#\* #\+ #\-)) (add1 p)]
                  [(ascii-digit? (ch s p))
                   (let loop ([k p])
                     (if (and (< k end) (ascii-digit? (ch s k)) (< (- k p) 9))
                         (loop (add1 k))
                         (if (and (< k end) (memv (ch s k) '(#\. #\)))) (add1 k) #f)))]
                  [else #f])])
         (and k
              (or (>= k end) (memv (ch s k) '(#\space #\tab)))
              k))))

(define (list-marker-line? s start end)
  (and (after-list-marker s start end) #t))

;; marked `fences`: 3+ backticks (no backtick in the info string) or 3+ tildes
;; → (cons char run-length), or #f
(define (fence-open s start end)
  (define p (strip-indent-at s start end))
  (and (<= (+ p 3) end)
       (let ([c (ch s p)])
         (and (memv c '(#\` #\~))
              (let ([run (let loop ([k p])
                           (if (and (< k end) (char=? (ch s k) c)) (loop (add1 k)) (- k p)))])
                (and (>= run 3)
                     (not (and (char=? c #\`) (occurs? s #\` (+ p run) end)))
                     (cons c run)))))))

(define (fence-close? s start end c run)
  (define p (strip-indent-at s start end))
  (define k (let loop ([k p]) (if (and (< k end) (char=? (ch s k) c)) (loop (add1 k)) k)))
  (and (>= (- k p) run) (blank-run? s k end)))

;; a TeX command somewhere in [from, to)
(define (looks-like-tex? s from to)
  (let loop ([j from])
    (cond [(>= (add1 j) to) #f]
          [(and (char=? (ch s j) #\\) (ascii-alpha? (ch s (add1 j)))) #t]
          [else (loop (add1 j))])))

;; MathJax `FindTeX.findEnd`: search `close` from `from`, skipping `\X`
;; escapes, accepting it only at brace depth 0. With `stop-at-blank?` the
;; search fails on a blank line (marked ends the paragraph there).
(define (find-end s from close stop-at-blank?)
  (define n (strlen s))
  (define c0 (ch close 0))
  (let loop ([j from] [braces 0])
    (if (>= j n)
        #f
        (cond
          [(and (= braces 0) (char=? (ch s j) c0) (starts-with-at? s j close)) j]
          [(char=? (ch s j) #\\)
           ;; `\\(?:[a-zA-Z]|.)`: `.` never matches a newline
           (loop (+ j (if (and (< (add1 j) n) (not (char=? (ch s (add1 j)) #\newline))) 2 1)) braces)]
          [(char=? (ch s j) #\{) (loop (add1 j) (add1 braces))]
          [(char=? (ch s j) #\}) (loop (add1 j) (max 0 (sub1 braces)))]
          [(char=? (ch s j) #\newline)
           (if (and stop-at-blank? (blank-line-at? s (add1 j))) #f (loop (add1 j) braces))]
          [else (loop (add1 j) braces)]))))

;; MathJax `\begin\s*\{([^}]*)\}` … `\end\s*\{env\}` → (cons start end) of the
;; `\end{env}` token, or #f
(define (find-env-end s from env stop-at-blank?)
  (define n (strlen s))
  (define env-len (strlen env))
  (define (end-token j)
    (and (char=? (ch s j) #\\)
         (starts-with-at? s (add1 j) "end")
         (let ([k (skip-ws s (+ j 4))])
           (and (eqv? (char-at s k) #\{)
                (starts-with-at? s (add1 k) env)
                (eqv? (char-at s (+ (add1 k) env-len)) #\})
                (cons j (+ k env-len 2))))))
  (let loop ([j from] [braces 0])
    (if (>= j n)
        #f
        (let ([tok (and (= braces 0) (end-token j))])
          (if tok
              tok
              (cond
                [(char=? (ch s j) #\\)
                 (loop (+ j (if (and (< (add1 j) n) (not (char=? (ch s (add1 j)) #\newline))) 2 1)) braces)]
                [(char=? (ch s j) #\{) (loop (add1 j) (add1 braces))]
                [(char=? (ch s j) #\}) (loop (add1 j) (max 0 (sub1 braces)))]
                [(char=? (ch s j) #\newline)
                 (if (and stop-at-blank? (blank-line-at? s (add1 j))) #f (loop (add1 j) braces))]
                [else (loop (add1 j) braces)]))))))

;; does [from, to) contain a whole blank line between its line breaks?
(define (contains-blank-line? s from to)
  (let loop ([j from] [first? #t])
    (define p (char-index s #\newline j to))
    (and p
         (let ([blank (and (not first?) (blank-run? s j p))])
           (if blank #t (loop (add1 p) #f))))))

;; ---------------------------------------------------------------------------
;; the scanner: split the text into text / code / math segments
;; ---------------------------------------------------------------------------

;; → (values segments issues)
;; issues: (list 'unclosed-math line delim) | (list 'math-in-code line)
(define (scan text)
  (define n (strlen text))
  (define segs '())
  (define issues '())
  (define i 0)
  ;; `pending-start` / `pending-line` describe the plain-text range that is
  ;; still open (not the seg-start / seg-line accessors of the struct)
  (define pending-start 0)
  (define pending-line 1)
  (define line-start 0)
  (define prev-blank #t)
  (define prev-list #f)
  (define line 1)

  (define (push-issue! . x) (set! issues (cons x issues)))

  (define (flush! upto)
    (when (> upto pending-start)
      (set! segs (cons (seg 'text pending-start upto pending-start upto pending-line) segs)))
    (set! pending-start upto)
    (set! pending-line line))

  ;; emit a non-text segment [start, end) and move the cursor to `end`
  (define (finish! kind start end cs ce)
    (flush! start)
    (set! segs (cons (seg kind start end cs ce pending-line) segs))
    (define nl (count-newlines text start end))
    (set! line (+ line nl))
    (set! i end)
    (set! pending-start end)
    (set! pending-line line)
    (set! line-start (last-line-start text end))
    (when (> nl 0)
      (set! prev-blank #f)
      (set! prev-list #f)))

  (define (fence-end start c run)
    (let loop ([j (line-end text start)])
      (if (>= j n)
          n
          (let ([le (line-end text (add1 j))])
            (if (fence-close? text (add1 j) le c run)
                (if (< le n) (add1 le) le)
                (loop le))))))

  ;; end of the indented code block starting at `start`; trailing blank lines
  ;; are left out of the block
  (define (indented-end start)
    (define (go j end)
      (if (>= j n)
          end
          (let ([le (line-end text j)])
            (define after (if (< le n) (add1 le) le))
            (cond
              [(blank-run? text j le) (if (>= le n) end (go after end))]
              [(indent-ge4? text j le) (if (>= le n) after (go after after))]
              [else end]))))
    (go start start))

  ;; marked `inlineCode`: the closer is the next maximal run of the same length
  (define (code-span-end start run)
    (let loop ([j (+ start run)])
      (cond
        [(>= j n) #f]
        [(char=? (ch text j) #\newline)
         (if (blank-line-at? text (add1 j)) #f (loop (add1 j)))]
        [(char=? (ch text j) #\`)
         (define k (let l ([k j]) (if (and (< k n) (char=? (ch text k) #\`)) (l (add1 k)) k)))
         (if (= (- k j) run) k (loop k))]
        [else (loop (add1 j))])))

  ;; display-style math may cross blank lines (MathJax itself has no such
  ;; limit; only marked's paragraph split gets in the way, and the transform
  ;; removes the blank line afterwards). Inline math never does.
  (define (math-close from close display?)
    (or (find-end text from close #t)
        (and display? (find-end text from close #f))))

  (define (env-close from env)
    (or (find-env-end text from env #t) (find-env-end text from env #f)))

  (define (handle-begin!)
    ;; MathJax: \begin\s*\{([^}]*)\} … \end\s*\{env\}
    (define k (skip-ws text (+ i 6)))
    (define rel (and (eqv? (char-at text k) #\{) (char-index text #\} (add1 k))))
    (cond
      [(not rel) (set! i (add1 i))]
      [else
       (define env (substring text (add1 k) rel))
       (define r (env-close (add1 rel) env))
       (if r
           (finish! 'math-env i (cdr r) i (cdr r))
           (begin (push-issue! 'unclosed-math line "begin") (set! i (add1 i))))]))

  (define (handle-ref! after)
    ;; MathJax processRefs: \\(?:eq)?ref\s*\{[^}]*\}
    (define k (skip-ws text after))
    (define rel (and (eqv? (char-at text k) #\{) (char-index text #\} (add1 k))))
    (if (and rel (not (contains-blank-line? text i (+ rel 1))))
        (finish! 'math-ref i (+ rel 1) i (+ rel 1))
        (set! i after)))

  (define (inline!)
    (define c (ch text i))
    (cond
      [(char=? c #\`)
       (define rend (let loop ([k i]) (if (and (< k n) (char=? (ch text k) #\`)) (loop (add1 k)) k)))
       (define run (- rend i))
       (define e (code-span-end i run))
       (if e (finish! 'code-span i e rend (- e run)) (set! i rend))]
      [(char=? c #\$)
       (if (eqv? (char-at text (add1 i)) #\$)
           (let ([cs (math-close (+ i 2) "$$" #t)])
             (if cs
                 (finish! 'math-display i (+ cs 2) (+ i 2) cs)
                 (begin (push-issue! 'unclosed-math line "$$") (set! i (+ i 2)))))
           (let ([cs (math-close (+ i 1) "$" #f)])
             (if cs
                 (finish! 'math-inline i (+ cs 1) (+ i 1) cs)
                 (begin (push-issue! 'unclosed-math line "$") (set! i (add1 i))))))]
      [(and (char=? c #\\) (< (add1 i) n))
       (define c1 (ch text (add1 i)))
       (cond
         [(char=? c1 #\()
          (define cs (math-close (+ i 2) "\\)" #f))
          (if cs
              (finish! 'math-paren i (+ cs 2) (+ i 2) cs)
              (begin (push-issue! 'unclosed-math line "\\(") (set! i (+ i 2))))]
         [(char=? c1 #\[)
          (define cs (math-close (+ i 2) "\\]" #t))
          (if cs
              (finish! 'math-bracket i (+ cs 2) (+ i 2) cs)
              (begin (push-issue! 'unclosed-math line "\\[") (set! i (+ i 2))))]
         [(and (char=? c1 #\b) (starts-with-at? text (add1 i) "begin")) (handle-begin!)]
         [(or (and (char=? c1 #\r) (starts-with-at? text (add1 i) "ref"))
              (and (char=? c1 #\e) (starts-with-at? text (add1 i) "eqref")))
          (handle-ref! (if (char=? c1 #\e) (+ i 6) (+ i 4)))]
         ;; an escaped punctuation character (`\$`, `\\`, `` \` `` …) is never
         ;; a delimiter of its own: skip both
         [else (set! i (+ i (if (ascii-punct? c1) 2 1)))])]
      [(char=? c #\newline)
       (define blank (blank-run? text line-start i))
       (unless blank (set! prev-list (list-marker-line? text line-start i)))
       (set! prev-blank blank)
       (set! i (add1 i))
       (set! line-start i)
       (set! line (add1 line))]
      [else (set! i (add1 i))]))

  (let loop ()
    (when (< i n)
      (if (= i line-start)
          (let ([le (line-end text i)])
            (cond
              [(fence-open text i le)
               => (lambda (fo)
                    (define end (fence-end i (car fo) (cdr fo)))
                    (finish! 'code-fence i end i end)
                    (set! prev-blank #f)
                    (set! prev-list #f))]
              [(and prev-blank (not prev-list) (not (blank-run? text i le)) (indent-ge4? text i le))
               (define end (indented-end i))
               (finish! 'code-indent i end i end)
               (set! prev-blank #f)
               (set! prev-list #f)]
              [else (inline!)]))
          (inline!))
      (loop)))
  (flush! n)
  (set! segs (reverse segs))

  ;; TeX-looking content inside code: MathJax skips <code>/<pre>
  (for ([sg (in-list segs)])
    (when (memv (seg-kind sg) '(code-fence code-indent code-span))
      (define from (seg-start sg))
      (define to (seg-end sg))
      (define (within? c) (occurs? text c from to))
      (when (and (within? #\$)
                 (or (looks-like-tex? text from to) (within? #\^) (within? #\_)))
        (push-issue! 'math-in-code (seg-line sg)))))

  (values segs (reverse issues)))

;; ---------------------------------------------------------------------------
;; plain-text fixes
;; ---------------------------------------------------------------------------

;; `<br>`, `<br/>`, `<br />` … → tag length, or #f
(define (br-tag-len s i)
  (and (memv (char-at s (+ i 1)) '(#\b #\B))
       (memv (char-at s (+ i 2)) '(#\r #\R))
       (let ([k (let loop ([j (+ i 3)])
                  (if (memv (char-at s j) '(#\space #\tab)) (loop (add1 j)) j))])
         (define k2 (if (eqv? (char-at s k) #\/) (add1 k) k))
         (and (eqv? (char-at s k2) #\>) (add1 (- k2 i))))))

;; a raw HTML tag `<name …>` → (cons length name), or #f; autolinks such as
;; `<https://example.org>` or `<me@example.org>` are not tags
(define (html-tag s i)
  (define n (strlen s))
  (define j0 (if (eqv? (char-at s (+ i 1)) #\/) (+ i 2) (add1 i)))
  (define c0 (char-at s j0))
  (and c0 (ascii-alpha? c0)
       (let ([name-end
              (let loop ([j j0])
                (define c (char-at s j))
                (if (and c (or (ascii-alpha? c) (ascii-digit? c) (memv c '(#\- #\_ #\:))))
                    (loop (add1 j))
                    j))])
         (let loop ([j name-end] [q 0])
           (cond
             [(or (>= j n) (> (- j i) 200)) #f]
             [(and (char=? (ch s j) #\>) (= q 0))
              (define inner (substring s (+ i 1) j))
              (define autolink (or (occurs? inner #\: 0 (strlen inner)) (occurs? inner #\@ 0 (strlen inner))))
              (define taglike (or (occurs? inner #\space 0 (strlen inner)) (occurs? inner #\tab 0 (strlen inner))))
              (and (not (and autolink (not taglike)))
                   (cons (add1 (- j i)) (substring s j0 name-end)))]
             [(memv (ch s j) '(#\" #\'))
              (loop (add1 j)
                    (if (= q (char->integer (ch s j)))
                        0
                        (if (= q 0) (char->integer (ch s j)) q)))]
             [(char=? (ch s j) #\newline) #f]
             [else (loop (add1 j) q)])))))

;; `![alt](url "title")` → (cons length url), or #f
(define (image s i)
  (define n (strlen s))
  (define close-bracket
    (let loop ([j (+ i 2)])
      (if (or (>= j n) (char=? (ch s j) #\])) j (loop (if (char=? (ch s j) #\\) (+ j 2) (add1 j))))))
  (and (< close-bracket n)
       (eqv? (char-at s (add1 close-bracket)) #\()
       (let ([url-start (+ close-bracket 2)])
         (define k
           (let loop ([k url-start])
             (if (and (< k n) (not (memv (ch s k) '(#\) #\space #\tab #\newline))))
                 (loop (add1 k))
                 k)))
         ;; the URL must end at `)` or at a space followed by a title
         (and (< k n) (memv (ch s k) '(#\) #\space #\tab))
              (let ([end (char-index s #\) k)])
                (and end (cons (add1 (- end i)) (substring s url-start k))))))))

;; `~` characters that marked could pair into strikethrough
(define (count-active-tildes s from to)
  (let loop ([j from] [backslashes 0] [count 0])
    (if (>= j to)
        count
        (let ([c (ch s j)])
          (cond
            [(char=? c #\\) (loop (add1 j) (add1 backslashes) count)]
            [(char=? c #\~) (loop (add1 j) 0 (if (even? backslashes) (add1 count) count))]
            [else (loop (add1 j) 0 count)])))))

(define (trim-end-spaces s)
  (let loop ([e (strlen s)])
    (if (and (> e 0) (space-tab? (ch s (sub1 e)))) (loop (sub1 e)) (substring s 0 e))))

;; Apply the plain-text fixes:
;; * `<br>` → real line break (OpenReview displays raw HTML literally)
;; * `\$` → `\\$` (marked drops the backslash; MathJax `processEscapes` then
;;   turns the surviving `\$` into a literal dollar sign that is no delimiter)
;; * `~` → `\~` when two or more could form `~~strikethrough~~`
(define (process-text raw base-line doc-end? fix-tildes? sm push!)
  (define n (strlen raw))
  (define out (open-output-string))
  (define line base-line)
  (define run 0)
  (define tail "")
  ;; remember the last two characters written (for `out.ends_with(…)`)
  (define (emit! str)
    (display str out)
    (define t (string-append tail str))
    (set! tail (if (> (strlen t) 2) (substring t (- (strlen t) 2)) t)))

  (let loop ([i 0])
    (when (< i n)
      (define c (ch raw i))
      (cond
        [(char=? c #\newline) (emit! "\n") (set! line (add1 line)) (set! run 0) (loop (add1 i))]
        [(char=? c #\\)
         (set! run (add1 run))
         (define next (char-at raw (add1 i)))
         (cond
           [(and (eqv? next #\$) (= (modulo run 2) 1))
            (emit! "\\\\$")
            (set-summary-dollar-protected! sm (add1 (summary-dollar-protected sm)))
            (set! run 0)
            (loop (+ i 2))]
           [(and (eqv? next #\\) (= (modulo run 2) 1))
            (push! (notice line 'double-backslash-text ""))
            (emit! "\\\\")
            (set! run 0)
            (loop (+ i 2))]
           [(and next (ascii-punct? next))
            (emit! "\\")
            (emit! (string next))
            (set! run 0)
            (loop (+ i 2))]
           [else (emit! "\\") (loop (add1 i))])]
        [else
         (set! run 0)
         (cond
           [(char=? c #\~)
            (if fix-tildes?
                (begin
                  (emit! "\\~")
                  (set-summary-tilde-protected! sm (add1 (summary-tilde-protected sm))))
                (emit! "~"))
            (loop (add1 i))]
           [(char=? c #\<)
            (define bl (br-tag-len raw i))
            (cond
              [bl
               (cond
                 ;; nothing follows: a dangling hard break would show as "\"
                 [(and (= (+ i bl) n) doc-end?) (void)]
                 ;; <br><br> = empty line
                 [(string=? tail "\\\n") (emit! "\n") (set! line (add1 line))]
                 ;; collapse runs of <br>
                 [(string=? tail "\n\n") (void)]
                 [else
                  (emit! "\\")
                  (unless (eqv? (char-at raw (+ i bl)) #\newline)
                    (emit! "\n")
                    (set! line (add1 line)))])
               (set-summary-br-converted! sm (add1 (summary-br-converted sm)))
               (loop (+ i bl))]
              [(html-tag raw i)
               => (lambda (ht)
                    (push! (notice line 'raw-html (cdr ht)))
                    (emit! (substring raw i (+ i (car ht))))
                    (loop (+ i (car ht))))]
              [else (emit! "<") (loop (add1 i))])]
           [(and (char=? c #\!) (eqv? (char-at raw (add1 i)) #\[))
            (define im (image raw i))
            (if im
                (begin
                  (unless (string-prefix? (cdr im) "/images/")
                    (push! (notice line 'external-image (cdr im))))
                  (emit! (substring raw i (+ i (car im))))
                  (loop (+ i (car im))))
                (begin (emit! "!") (loop (add1 i))))]
           [else (emit! (string c)) (loop (add1 i))])])))
  (get-output-string out))

;; ---------------------------------------------------------------------------
;; math fixes
;; ---------------------------------------------------------------------------

;; Blank lines inside a display block are removed (marked would end the
;; paragraph there) and trailing whitespace on every line is dropped (two
;; trailing spaces or a backslash would become a `<br>` inside the formula).
(define (clean-math content display?)
  (if (not (occurs? content #\newline 0 (strlen content)))
      (values content 0)
      (let* ([lines (split-keep content #\newline)]
             [last (sub1 (length lines))])
        (define-values (kept removed)
          (for/fold ([kept '()] [removed 0]) ([l (in-list lines)] [idx (in-naturals)])
            (if (and display? (> idx 0) (< idx last) (blank-run? l 0 (strlen l)))
                (values kept (add1 removed))
                (values (cons (trim-end-spaces l) kept) removed))))
        (values (string-join (reverse kept) "\n") removed))))

;; `#{1,6}` followed by whitespace / end of line
(define (heading-like? s i)
  (define k (let loop ([k i]) (if (and (< k (strlen s)) (char=? (ch s k) #\#)) (loop (add1 k)) k)))
  (and (<= 1 (- k i) 6) (ws-or-end? s k)))

;; `-` / `+` list marker, or the start of `---` / `- - -`
(define (dash-like? s i)
  (or (ws-or-end? s (add1 i))
      (and (char=? (ch s i) #\-)
           (let loop ([k i] [dashes 0])
             (cond
               [(or (>= k (strlen s)) (char=? (ch s k) #\newline)) (>= dashes 3)]
               [(char=? (ch s k) #\-) (loop (add1 k) (add1 dashes))]
               [(space-tab? (ch s k)) (loop (add1 k) dashes)]
               [else #f])))))

;; index of the `.` / `)` of an ordered-list marker `12. ` starting at `i`
(define (ordered-marker s i)
  (define k (let loop ([k i])
              (if (and (< k (strlen s)) (ascii-digit? (ch s k)) (< (- k i) 9)) (loop (add1 k)) k)))
  (and (memv (char-at s k) '(#\. #\))) (ws-or-end? s (add1 k)) k))

;; would marked turn the `[` at `j` into a link `[text](url)`?
(define (link-like? s j0)
  (define n (strlen s))
  (let loop ([j j0])
    (cond
      [(>= j n) #f]
      [(char=? (ch s j) #\\) (loop (+ j 2))]
      [(char=? (ch s j) #\`)
       (define k (char-index s #\` (add1 j)))
       (if k (loop (add1 k)) #f)]
      [(char=? (ch s j) #\[)
       (let l ([k (add1 j)])
         (cond
           [(or (>= k n) (char=? (ch s k) #\[)) #f]   ; a nested `[` is never a link label
           [(char=? (ch s k) #\]) (loop (add1 k))]
           [else (l (+ k (if (char=? (ch s k) #\\) 2 1)))]))]
      [(char=? (ch s j) #\])
       (and (eqv? (char-at s (add1 j)) #\() (occurs? s #\) (+ j 2) n))]
      [else (loop (add1 j))])))

;; would marked turn the `[` at `from` into a reference link? Only when the
;; document defines that label.
(define (ref-like? s from defined)
  (define n (strlen s))
  (let loop ([j from])
    (cond
      [(or (>= j n) (char=? (ch s j) #\[)) #f]
      [(char=? (ch s j) #\])
       (define label (norm-label (substring s from j)))
       (cond
         [(eqv? (char-at s (add1 j)) #\[)
          (let l ([k (+ j 2)])
            (cond
              [(>= k n) #f]
              [(char=? (ch s k) #\])
               (define r (substring s (+ j 2) k))
               (hash-ref defined (if (string=? r "") label (norm-label r)) #f)]
              [else (l (+ k (if (char=? (ch s k) #\\) 2 1)))]))]
         [(eqv? (char-at s (add1 j)) #\() #f]
         [else (hash-ref defined label #f)])]
      [(char=? (ch s j) #\\) (loop (+ j 2))]
      [else (loop (add1 j))])))

;; marked normalizes reference labels: lower-cased, whitespace collapsed
(define (norm-label s)
  (define out (open-output-string))
  (define in-ws #f)
  (define started #f)
  (for ([c (in-string (string-downcase s))])
    (if (char-whitespace? c)
        (begin (when (and (not in-ws) started) (display " " out)) (set! in-ws #t))
        (begin (display c out) (set! in-ws #f) (set! started #t))))
  (trim-end-spaces (get-output-string out)))

;; s without the leading / trailing characters accepted by pred
(define (trim-with s pred)
  (define n (strlen s))
  (define a (let loop ([a 0]) (if (and (< a n) (pred (ch s a))) (loop (add1 a)) a)))
  (define b (let loop ([b n]) (if (and (> b a) (pred (ch s (sub1 b)))) (loop (sub1 b)) b)))
  (substring s a b))

;; `&amp;`-like sequences pass through marked untouched, a bare `&` does not
(define (entity-like? s j)
  (define n (strlen s))
  (define hash? (eqv? (char-at s j) #\#))
  (define k
    (if hash?
        (if (memv (char-at s (add1 j)) '(#\x #\X))
            (let l ([k (+ j 2)] [cnt 0])
              (if (and (< k n) (hex-digit? (ch s k)) (< cnt 6)) (l (add1 k) (add1 cnt)) k))
            (let l ([k (add1 j)] [cnt 0])
              (if (and (< k n) (ascii-digit? (ch s k)) (< cnt 7)) (l (add1 k) (add1 cnt)) k)))
        (let l ([k j] [cnt 0])
          (if (and (< k n) (word-char? (ch s k)) (< cnt 64)) (l (add1 k) (add1 cnt)) k))))
  (and (or hash? (> k j)) (eqv? (char-at s k) #\;)))

;; `$5 and $` / `$1,000$`: MathJax has no currency rule, so this is a formula
;; on OpenReview. Only used to raise a notice.
(define (currency-like? content)
  (define t (trim-with content char-whitespace?))
  (define n (strlen t))
  (and (> n 0)
       (ascii-digit? (ch t 0))
       (not (for/or ([c (in-string content)])
              (memv c '(#\\ #\^ #\_ #\= #\{ #\} #\( #\) #\+ #\- #\* #\/))))
       (let ([k (let loop ([k 0])
                  (if (and (< k n) (or (ascii-digit? (ch t k)) (memv (ch t k) '(#\, #\.))))
                      (loop (add1 k))
                      k))])
         (or (= k n)
             (and (< k n) (char=? (ch t k) #\space)
                  (let l ([m (add1 k)])
                    (cond [(>= m n) #f] [(ascii-alpha? (ch t m)) #t] [else (l (add1 m))])))))))

;; Neutralize every markdown construct inside one formula. Every inserted
;; backslash is consumed by marked's escape rule, which accepts exactly
;; `\` + ASCII punctuation; `\alpha`, `\frac`, … are left alone to keep the
;; text (and the character count) close to what the user wrote.
(define (escape-math content defined)
  (define n (strlen content))
  (define out (open-output-string))
  ;; still inside the first three columns of a line, where block constructs start
  (define lsz #t)
  (define col 0)
  (let loop ([i 0])
    (when (< i n)
      (define c (ch content i))
      (define (next!) (loop (add1 i)))
      (cond
        ;; `\` + punctuation is eaten by marked; a `\` right before the
        ;; closing delimiter (or before a newline) would eat that instead
        [(char=? c #\\)
         (define nx (char-at content (add1 i)))
         (define eaten (or (not nx) (ascii-punct? nx) (char=? nx #\newline)))
         (display (if eaten "\\\\" "\\") out)
         (set! lsz #f)
         (next!)]
        [(memv c '(#\_ #\* #\~ #\< #\> #\` #\$))
         (display "\\" out) (display c out)
         (set! lsz #f)
         (next!)]
        [(char=? c #\[)
         (display (if (or (link-like? content (add1 i)) (ref-like? content (add1 i) defined)) "\\[" "[") out)
         (set! lsz #f)
         (next!)]
        [(char=? c #\&)
         (when (entity-like? content (add1 i)) (display "\\" out))
         (display "&" out)
         (set! lsz #f)
         (next!)]
        [(and lsz (char=? c #\#) (heading-like? content i))
         (display "\\#" out)
         (set! lsz #f)
         (next!)]
        [(and lsz (memv c '(#\- #\+)) (dash-like? content i))
         (display "\\" out) (display c out)
         (set! lsz #f)
         (next!)]
        [(and lsz (ascii-digit? c))
         (define dot (ordered-marker content i))
         (if dot
             (begin
               (display (substring content i dot) out)
               (display "\\" out)
               (display (ch content dot) out)
               (set! lsz #f)
               (loop (add1 dot)))
             (begin (display c out) (set! lsz #f) (next!)))]
        [(char=? c #\newline)
         (display "\n" out)
         (set! lsz #t)
         (set! col 0)
         (next!)]
        [(char=? c #\space)
         (display " " out)
         (set! col (add1 col))
         (when (> col 3) (set! lsz #f))
         (next!)]
        [else
         (display c out)
         (set! lsz #f)
         (next!)])))
  (get-output-string out))

;; ---------------------------------------------------------------------------
;; link reference definitions (`[1]: https://…`) anywhere in the text
;; ---------------------------------------------------------------------------

;; the normalized label of a definition line, or #f
(define (ref-def-label s start end)
  (define p (strip-indent-at s start end))
  (and (< p end)
       (char=? (ch s p) #\[)
       (let loop ([j (add1 p)])
         (cond
           [(or (>= j end) (char=? (ch s j) #\[)) #f]
           [(char=? (ch s j) #\])
            (and (eqv? (char-at s (add1 j)) #\:)
                 (let ([k (let l ([k (+ j 2)])
                            (if (and (< k end) (memv (ch s k) '(#\space #\tab))) (l (add1 k)) k))])
                   ;; the definition must have a destination on the same line
                   (and (< k end) (norm-label (substring s (add1 p) j)))))]
           [(char=? (ch s j) #\\) (loop (+ j 2))]
           [else (loop (add1 j))]))))

(define (collect-ref-defs src segs)
  (define set (make-hash))
  (define b (strlen src))
  (let loop ([ls 0] [prev-blank #t])
    (when (<= ls b)
      (define le (line-end src ls))
      (unless (and (= ls le) (= le b))
        (define in-text?
          (for/or ([sg (in-list segs)])
            (and (<= (seg-start sg) ls) (< ls (seg-end sg)) (eq? (seg-kind sg) 'text))))
        (when (and in-text? prev-blank)
          (define lbl (ref-def-label src ls le))
          (when lbl (hash-set! set lbl #t)))
        (unless (>= le b) (loop (add1 le) (blank-run? src ls le))))))
  set)

;; ---------------------------------------------------------------------------
;; assembly with hard line breaks
;; ---------------------------------------------------------------------------

(define (strip-upto-3-spaces s)
  (substring s (strip-indent-at s 0 (strlen s))))

(define (blockquote-start? s) (string-prefix? (strip-upto-3-spaces s) ">"))

(define (heading? s)
  (define t (strip-upto-3-spaces s))
  (define hashes
    (let loop ([k 0]) (if (and (< k (strlen t)) (char=? (ch t k) #\#)) (loop (add1 k)) k)))
  (and (<= 1 hashes 6)
       (let ([c (char-at t hashes)]) (or (not c) (memv c '(#\space #\tab))))))

(define (hr? s)
  (define t (strip-upto-3-spaces s))
  (and (> (strlen t) 0)
       (memv (ch t 0) '(#\- #\* #\_))
       (let ([first (ch t 0)])
         (and (>= (for/sum ([c (in-string t)]) (if (char=? c first) 1 0)) 3)
              (for/and ([c (in-string t)]) (or (char=? c first) (space-tab? c)))))))

(define (fence-start? s) (and (fence-open s 0 (strlen s)) #t))

(define (setext-underline? s)
  (define t (trim-end-spaces (strip-upto-3-spaces s)))
  (and (> (strlen t) 0)
       (let ([c0 (ch t 0)])
         (and (or (char=? c0 #\=) (char=? c0 #\-))
              (for/and ([c (in-string t)]) (char=? c c0))))))

(define (def? s) (and (ref-def-label s 0 (strlen s)) #t))

(define (html-block-start? s)
  (define t (strip-upto-3-spaces s))
  (and (>= (strlen t) 2)
       (string-prefix? t "<")
       (let ([c (ch t 1)]) (or (char=? c #\/) (ascii-alpha? c) (memv c '(#\! #\?))))))

;; marked `gfmTable` alignment row: `---|:---:`
(define (table-delim-row? s)
  (define t0 (trim-end-spaces (strip-upto-3-spaces s)))
  (define t1 (if (string-prefix? t0 "|") (substring t0 1) t0))
  (define t (if (string-suffix? t1 "|") (substring t1 0 (sub1 (strlen t1))) t1))
  (and (> (strlen t) 0)
       (for/and ([cell (in-list (split-keep t #\|))])
         (define c0 (trim-end-spaces (string-trim cell #px"^[ \t]+")))
         (define c1 (if (string-prefix? c0 ":") (substring c0 1) c0))
         (define c2 (if (string-suffix? c1 ":") (substring c1 0 (sub1 (strlen c1))) c1))
         (and (> (strlen c2) 0) (for/and ([c (in-string c2)]) (char=? c #\-))))))

;; 'blank, 'paragraph (may receive a hard break at its end) or 'other (heading,
;; rule, table, HTML, definition…: a `\` there would stay literal)
(define (classify line)
  ;; unwrap blockquote markers: `> text` holds an ordinary paragraph line
  (define s
    (let loop ([s line])
      (define r (strip-upto-3-spaces s))
      (define next (if (string-prefix? r ">")
                       (let ([rest (substring r 1)])
                         (if (string-prefix? rest " ") (substring rest 1) rest))
                       r))
      (if (= (strlen next) (strlen s)) next (loop next))))
  (define t (strip-upto-3-spaces s))
  (cond
    [(blank-run? t 0 (strlen t)) 'blank]
    [(or (heading? t) (hr? t) (fence-start? t) (def? t) (html-block-start? t)
         (table-delim-row? t) (setext-underline? t)) 'other]
    [else
     (define rest (after-list-marker t 0 (strlen t)))
     (cond
       [(not rest) 'paragraph]
       [(blank-run? t rest (strlen t)) 'other]
       [else 'paragraph])]))

(define (strip-quote-markers s)
  (let loop ([s s])
    (define r (strip-upto-3-spaces s))
    (if (string-prefix? r ">")
        (let ([rest (substring r 1)])
          (loop (if (string-prefix? rest " ") (substring rest 1) rest)))
        s)))

;; is `line` the continuation of the paragraph that `cur` belongs to? #f
;; means a new block starts there (so no hard break after `cur`)
(define (continues-paragraph? cur line)
  (define cur-q (blockquote-start? cur))
  (define next-q (blockquote-start? line))
  (cond
    ;; a blockquote interrupts the paragraph
    [(and next-q (not cur-q)) #f]
    [else
     ;; compare quote interiors when both lines are quoted
     (define inner (strip-upto-3-spaces (if next-q (strip-quote-markers line) line)))
     (and (not (list-marker-line? inner 0 (strlen inner)))
          (eq? (classify inner) 'paragraph))]))

(define (tableish line)
  (define t (trim-with line space-tab?))
  (and (occurs? t #\| 0 (strlen t))
       (or (string-prefix? t "|") (string-suffix? t "|"))
       #t))

;; `header` followed by an alignment row: a table starts there (GFM lets
;; tables interrupt a paragraph)
(define (starts-table? header after)
  (and (tableish header) (table-delim-row? after)))

(define (ends-with-break? line)
  (or (string-suffix? line "\\")
      (let loop ([k (sub1 (strlen line))] [sp 0])
        (cond [(or (< k 0) (not (char=? (ch line k) #\space))) (>= sp 2)]
              [else (loop (sub1 k) (add1 sp))]))))

;; item kinds: 'text, 'inline (formula / code span), 'block (code block)
(struct item (kind text) #:transparent)

;; Concatenate the items, appending a GFM hard break `\` at the end of
;; paragraph lines that are followed by more paragraph text. Block-level
;; lines (headings, tables, rules, code) and the interior lines of a display
;; formula never get one: marked would render the backslash literally there
;; or split the formula with a `<br>`.
(define (assemble items hard-breaks? sm)
  ;; each output line: (vector (reversed parts) ends-with-nl? ends-inside-item?)
  (define lines (list (vector '() #f #f)))
  (define (cur) (car lines))
  (for ([it (in-list items)])
    (define kind (item-kind it))
    (let loop ([s (item-text it)])
      (define p (char-index s #\newline 0))
      (if p
          (begin
            (when (> p 0)
              (let ([v (cur)])
                (vector-set! v 0 (cons (cons kind (substring s 0 p)) (vector-ref v 0)))))
            (let ([v (cur)])
              (vector-set! v 1 #t)
              (when (eq? kind 'inline) (vector-set! v 2 #t)))
            (set! lines (cons (vector '() #f #f) lines))
            (loop (substring s (add1 p))))
          (unless (string=? s "")
            (let ([v (cur)])
              (vector-set! v 0 (cons (cons kind s) (vector-ref v 0))))))))
  (define ls (map (lambda (v) (vector (reverse (vector-ref v 0)) (vector-ref v 1) (vector-ref v 2)))
                  (reverse lines)))
  (define texts (map (lambda (v) (apply string-append (map cdr (vector-ref v 0)))) ls))
  (define count (length ls))
  (define out (open-output-string))
  (for ([v (in-list ls)] [t (in-list texts)] [li (in-naturals)])
    (for ([pr (in-list (vector-ref v 0))]) (display (cdr pr) out))
    (when (vector-ref v 1)
      (define next (list-ref texts (add1 li)))
      (define prev-tableish
        (and (> li 0)
             (let ([pt (list-ref texts (sub1 li))]) (or (tableish pt) (table-delim-row? pt)))))
      (define next-starts-table
        (and (< (+ li 2) count) (starts-table? next (list-ref texts (+ li 2)))))
      (define next-has-block
        (for/or ([pr (in-list (vector-ref (list-ref ls (add1 li)) 0))]) (eq? (car pr) 'block)))
      (define cur-has-block
        (for/or ([pr (in-list (vector-ref v 0))]) (eq? (car pr) 'block)))
      (define add
        (and hard-breaks?
             (not (vector-ref v 2))
             (not cur-has-block)
             (eq? (classify t) 'paragraph)
             (not (ends-with-break? t))
             (not (table-delim-row? next))
             (not next-starts-table)
             (not (and (tableish t) (or (tableish next) prev-tableish)))
             (continues-paragraph? t next)
             (not next-has-block)))
      (when add
        (display "\\" out)
        (set-summary-hard-breaks! sm (add1 (summary-hard-breaks sm))))
      (display "\n" out)))
  (get-output-string out))

;; ---------------------------------------------------------------------------
;; the transform
;; ---------------------------------------------------------------------------

(define (normalize-newlines s) (regexp-replace* #rx"\r\n?" s "\n"))

(define (display-math-kind? k) (and (memv k '(math-display math-bracket math-env)) #t))

(define (transform input o)
  (define src (normalize-newlines input))
  (define-values (segs scan-issues) (scan src))
  (define sm (make-summary))
  (define notices '())
  (define (push! n) (set! notices (cons n notices)))

  ;; ---- document-level facts ----
  (define defined-refs (collect-ref-defs src segs))
  (define active-tildes
    (for/sum ([sg (in-list segs)])
      (if (eq? (seg-kind sg) 'text) (count-active-tildes src (seg-start sg) (seg-end sg)) 0)))
  ;; a lone `~` cannot form strikethrough; two of them can
  (define fix-tildes? (>= active-tildes 2))

  ;; an unclosed formula yields a second stray delimiter later in the text;
  ;; one notice per delimiter kind is enough
  (define reported (make-hash))
  (for ([iss (in-list scan-issues)])
    (if (eq? (car iss) 'unclosed-math)
        (unless (hash-ref reported (caddr iss) #f)
          (hash-set! reported (caddr iss) #t)
          (push! (notice (cadr iss) 'unclosed-math (caddr iss))))
        (push! (notice (cadr iss) 'math-in-code ""))))

  (define items '())
  (define risky-unescaped #f)
  (define src-len (strlen src))

  (for ([sg (in-list segs)])
    (define kind (seg-kind sg))
    (define raw (substring src (seg-start sg) (seg-end sg)))
    (cond
      [(eq? kind 'text)
       (define doc-end? (= (seg-end sg) src-len))
       (set! items
             (cons (item 'text (process-text raw (seg-line sg) doc-end? fix-tildes? sm push!)) items))]
      [(memv kind '(code-fence code-indent))
       (set! items (cons (item 'block raw) items))]
      [(eq? kind 'code-span)
       (set! items (cons (item 'inline raw) items))]
      [else
       (set-summary-math-total! sm (add1 (summary-math-total sm)))
       (if (display-math-kind? kind)
           (set-summary-math-display! sm (add1 (summary-math-display sm)))
           (set-summary-math-inline! sm (add1 (summary-math-inline sm))))
       (define content (substring src (seg-cstart sg) (seg-cend sg)))
       (when (and (eq? kind 'math-inline) (currency-like? content))
         (push! (notice (seg-line sg) 'dollar-amount (string-append "$" content "$"))))
       (define out raw)
       (if (opts-escape-math o)
           (let*-values ([(clean removed) (clean-math content (display-math-kind? kind))])
             (set-summary-blank-lines-removed! sm (+ (summary-blank-lines-removed sm) removed))
             (define escaped (escape-math clean defined-refs))
             (define piece
               (case kind
                 [(math-inline) (string-append "$" escaped "$")]
                 [(math-display) (string-append "$$" escaped "$$")]
                 [(math-paren) (string-append "\\\\(" escaped "\\\\)")]
                 [(math-bracket) (string-append "\\\\[" escaped "\\\\]")]
                 [else escaped]))
             (unless (string=? piece raw)
               (set-summary-math-fixed! sm (add1 (summary-math-fixed sm))))
             (set! out piece))
           (when (for/or ([c (in-string content)])
                   (memv c '(#\_ #\* #\~ #\< #\> #\` #\\ #\[ #\$ #\#)))
             (set! risky-unescaped #t)))
       (set! items (cons (item 'inline out) items))]))

  (when (and risky-unescaped (not (opts-escape-math o)))
    (push! (notice 0 'escaping-disabled "")))

  (define text (assemble (reverse items) (opts-hard-breaks o) sm))
  (result text (reverse notices) sm))

;; ---------------------------------------------------------------------------
;; character count (components/EditorComponents/TextAreaWidget.js)
;; ---------------------------------------------------------------------------

;; JavaScript's String.prototype.trim() whitespace (WhiteSpace ∪ LineTerminator)
(define js-ws-chars
  (list #\tab #\newline (integer->char #x0B) (integer->char #x0C) #\return #\space
        (integer->char #xA0) (integer->char #x1680)
        (integer->char #x2000) (integer->char #x2001) (integer->char #x2002)
        (integer->char #x2003) (integer->char #x2004) (integer->char #x2005)
        (integer->char #x2006) (integer->char #x2007) (integer->char #x2008)
        (integer->char #x2009) (integer->char #x200A)
        (integer->char #x2028) (integer->char #x2029) (integer->char #x202F)
        (integer->char #x205F) (integer->char #x3000) (integer->char #xFEFF)))

(define (js-trim s)
  (define n (strlen s))
  (define (ws? c) (and c (memv c js-ws-chars)))
  (define a (let loop ([a 0]) (if (and (< a n) (ws? (ch s a))) (loop (add1 a)) a)))
  (define b (let loop ([b n]) (if (and (> b a) (ws? (ch s (sub1 b)))) (loop (sub1 b)) b)))
  (substring s a b))

;; JavaScript `str.length`: UTF-16 code units (an astral character counts 2)
(define (utf16-len s)
  (for/sum ([c (in-string s)]) (if (> (char->integer c) #xFFFF) 2 1)))

;; OpenReview's editor counter: `convertToString(value)?.trim()?.length` on the
;; textarea's API value, in which browsers normalize every line break to CRLF,
;; so each line break counts as two characters.
(define (openreview-len s)
  (define t (js-trim (normalize-newlines s)))
  (+ (utf16-len t) (count-newlines t 0 (strlen t))))
