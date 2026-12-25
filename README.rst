============================================================
 OpenReview Markdown Helper
============================================================

A small desktop program for writing comments on `OpenReview
<https://openreview.net/>`_ with Markdown and LaTeX. Paste your text on the
left; on the right you get the same text rewritten so that OpenReview shows
every formula exactly as you wrote it, together with the number of
characters OpenReview's editor will count.

Running the program
-------------------

The program is written in `Racket <https://racket-lang.org>`_ and needs a
Racket installation that includes the ``racket/gui`` library (the full
distribution from https://racket-lang.org does). Then, in this directory::

    racket app.rkt

To get a program that starts without an installed Racket::

    raco exe --gui -o OpenReviewMarkdownHelper app.rkt
    raco distribute OpenReviewMarkdownHelper-dist OpenReviewMarkdownHelper

(On Windows both commands end with ``OpenReviewMarkdownHelper.exe``.)

The window has two text areas: your text on the left, the result on the
right. *Open...* loads a file into the left pane, *Save...* saves the
result, *Example* shows a demo rebuttal, and *Copy* (or ``Ctrl+Shift+C``)
copies the result to the clipboard. Two options are on by default: *Protect
formulas* and *Keep line breaks*. Below the text the program shows the
character count (limit 2000, 5000 or your own number), a one-line summary of
the changes and, if there are any, notices with line numbers.

The *Language* menu offers English, Español, Português, Italiano, Français,
Русский, Deutsch, Svenska and 中文. The choice is stored in ``language.txt``
next to the program; nothing else is remembered between starts.

How OpenReview renders a comment
--------------------------------

A comment goes through four stages (as of December 2026):

#. The text of the comment box is saved as it was typed.
#. **marked** 15.0.6 turns the Markdown into HTML (``gfm: true``,
   ``breaks: false``). Raw HTML is escaped and shown as literal text, and
   only images uploaded to the site (addresses starting with ``/images/``)
   are displayed.
#. **DOMPurify** removes what is not on its allow-list.
#. **MathJax** 3.2.2 looks for TeX in the resulting text: inline ``$...$``
   and ``\(...\)``, displayed ``$$...$$`` and ``\[...\]``.
   ``processEscapes``, ``processEnvironments`` and ``processRefs`` are on,
   so ``\$`` is a literal dollar sign, a bare ``\begin{...}...\end{...}``
   is a displayed formula, and ``\ref{eq:1}`` or ``\eqref{eq:1}`` alone is
   a formula. ``code`` and ``pre`` elements are skipped.

What breaks formulas
--------------------

**Markdown is parsed first, and it does not know about math.** To marked, a
formula is ordinary text. ``_``, ``*`` and ``~`` make emphasis, bold face
and strikethrough; ``<`` and ``>`` can be taken for HTML; a backtick starts
code; ``$`` ends the formula; ``[x](y)`` becomes a link and ``[1]`` a
reference link when ``[1]: ...`` is defined; ``&amp;`` becomes ``&``.

**A formula has to stay in one paragraph.** marked ends a paragraph at a
blank line, and MathJax only searches within one text node. A formula cut
in two by a blank line, by a line starting with ``#``, ``- ``, ``+ ``,
``1. ``, ``1) `` or ``>``, or by a line break (two spaces or a backslash at
the end of a line) is shown as raw text with its dollar signs.

**One backslash is swallowed before punctuation.** marked removes the
backslash of a backslash followed by an ASCII punctuation character; a
backslash before a letter is kept. So ``\alpha``, ``\frac`` and ``\text``
survive, but ``\{``, ``\}``, ``\%``, ``\,``, ``\\`` (the row separator)
and the delimiters ``\(..\)`` and ``\[..\]`` lose one backslash. ``98.2\%``
arrives as ``98.2%``, and in TeX the percent sign comments out the rest of
the line, the closing ``$`` included. ``\(x\)`` arrives as ``(x)``, which
is not a formula at all.

**A dollar sign is always a delimiter.** MathJax 3 has no exception for
money: ``$5 and $10`` typesets ``5 and`` as a formula. A literal dollar sign
has to arrive at MathJax as ``\$``; since marked strips the backslash from
``\$``, the text has to say ``\\$``.

**Other line breaks.** With ``breaks: false`` a single line break in a
paragraph is rendered as a space. ``<br>`` does not help, because raw HTML
is shown as text.

**The character count** is ``value.trim().length`` of the comment box:
leading and trailing whitespace is ignored, every character outside the
Basic Multilingual Plane (emoji, bold math letters) counts as two, and every
line break counts as two, because the value of a text area contains CRLF.
The raw Markdown is counted, LaTeX commands included.

What the helper changes
-----------------------

Inside formulas
~~~~~~~~~~~~~~~

.. list-table::
   :header-rows: 1
   :widths: 30 32 38

   * - You write
     - marked would make it
     - The helper writes
   * - ``\alpha``, ``\frac``, ``\text``, ``\begin``
     - unchanged
     - the same
   * - ``\{``, ``\}``, ``\%``, ``\,``, ``\(x\)``, ``\[x\]``
     - ``{``, ``}``, ``%``, ``,``, ``(x)``, ``[x]``
     - ``\\{``, ``\\}``, ``\\%``, ``\\,``, ``\\(x\\)``, ``\\[x\\]``
   * - ``\\`` at the end of a row
     - a single backslash
     - ``\\\\``
   * - ``_``, ``*``, ``~``, ``<``, ``>``, ``$``, a backtick
     - emphasis, strikethrough, HTML, code or the end of the formula
     - the same character with a backslash in front (``\_``, ``\*``,
       ``\~``, ``\<``, ``\>``, ``\$``)
   * - ``[x](y)``; ``[1]`` when ``[1]: ...`` is defined
     - a link, a reference link
     - ``\[x](y)``, ``\[1]``
   * - ``&amp;`` and similar entities
     - the character
     - ``\&amp;``
   * - ``#``, ``-``, ``+``, ``1.`` or ``1)`` at the start of a line
     - a heading, list items
     - ``\#``, ``\-``, ``\+``, ``1\.``, ``1\)``
   * - a blank line inside ``$$...$$``
     - two paragraphs, no formula
     - the blank line is removed
   * - spaces or a tab at the end of a formula line
     - a line break inside the formula
     - removed

Every inserted backslash stands before an ASCII punctuation character, so
marked removes exactly that one, and MathJax receives the TeX that was
typed. Commands such as ``\alpha`` are left alone, so the text stays close
to what you wrote.

The text you type::

    The accuracy is 98.2\% with $p < 0.05$ and $\text{Acc}_{ours}$:

    $$
    \begin{aligned}
    F_1 &= \frac{2PR}{P + R} \\
    \Delta &= 2.1\%
    \end{aligned}
    $$

The text for OpenReview::

    The accuracy is 98.2\% with $p \< 0.05$ and $\text{Acc}\_{ours}$:

    $$
    \begin{aligned}
    F\_1 &= \frac{2PR}{P + R} \\\\
    \Delta &= 2.1\\%
    \end{aligned}
    $$

In the running text
~~~~~~~~~~~~~~~~~~~

* ``<br>`` becomes a line break.
* ``\$`` becomes ``\\$``.
* When the text contains two or more tildes, every ``~`` becomes ``\~``,
  because marked strikes through the text between two of them.
* A single line break inside a paragraph gets a backslash at the end of the
  line. Headings, tables, code and the inside of displayed formulas are
  left alone. (*Keep line breaks*.)

Notices
~~~~~~~

What cannot be repaired is reported with its line number: a formula
delimiter without a matching end (usually a blank line inside the formula),
a formula inside code, an HTML tag, an image that was not uploaded to the
site, ``\\`` in running text, something that looks like a dollar amount, and
*Protect formulas* switched off while formulas contain Markdown characters.

Tests
-----

::

    racket test.rkt
    raco test test.rkt i18n.rkt sample.rkt

49 texts in ``tests/cases.txt`` must produce ``tests/expected.txt`` byte for
byte, the demo text must produce ``tests/sample-expected.txt``, and unit
tests cover the scanner, the transformation and the character count. A case
starts with ``=====CASE name``, may be followed by ``@opts
escape_math=false,hard_breaks=false`` or ``@flags crlf,trailing-newline``,
and ends with ``=====END``; the files must keep LF line endings.

Every expected output was replayed through OpenReview's pipeline with the
real ``marked`` 15.0.6 and a port of MathJax's ``FindTeX``: all 69 formulas
survive, whereas 16 of the 49 cases would lose formulas without the
transformation.

Limitations
-----------

The findings describe OpenReview's web client as published in December 2026
and may become outdated. Only the front-end was examined; the server's
final check of the length is unknown. The helper imitates Markdown where it
must, but it is not marked, so unusual Markdown may need a look by hand. The
program was written and tested on Windows with Racket 9.3.

License
-------

This program is free software: you can redistribute it and/or modify it
under the terms of the `GNU General Public License
<https://www.gnu.org/licenses/gpl-3.0.html>`_ as published by the Free
Software Foundation, either version 3 of the License, or (at your option)
any later version. It is distributed without any warranty; see the file
``LICENSE``.

Development model
-----------------

The source code of this project was written by **GLM-5.4**, the development
model, working as a coding agent under the direction of the author. The same
model analysed OpenReview's web client and derived the rules described
above; the test corpus is what verifies them.
