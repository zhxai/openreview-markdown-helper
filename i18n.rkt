;; OpenReview Markdown Helper: the user-visible strings in nine languages.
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
;; i18n.rkt — every user-visible string in the nine supported languages.
;;
;; Templates contain `{0}`; counted items have one to three forms
;; (one / few / many) and plural-index picks the right one for the language.
;; Labels of buttons and options are deliberately short so that the tool bar
;; fits in every language.

(require racket/list racket/string)

(provide languages language-names language-code?
         tr tr-count format-template
         summary-text notice-text)

(define languages '("en" "es" "pt" "it" "fr" "ru" "de" "sv" "zh"))

;; always shown in the language itself
(define language-names
  (hash "en" "English"
        "es" "Español"
        "pt" "Português"
        "it" "Italiano"
        "fr" "Français"
        "ru" "Русский"
        "de" "Deutsch"
        "sv" "Svenska"
        "zh" "中文"))

(define (language-code? x) (and (member x languages) #t))

(define table
  (hash
   "en"
   (hash 'title "OpenReview Markdown Helper"
         'button-load "Open…"
         'button-save "Save…"
         'button-example "Example"
         'button-clear "Clear"
         'button-copy "Copy"
         'opt-escape-math "Protect formulas"
         'opt-hard-breaks "Keep line breaks"
         'label-limit "Character limit"
         'label-custom "Custom"
         'panel-input "① Enter your rebuttal (Markdown + LaTeX)"
         'panel-output "② Result — paste into OpenReview"
         'status-copied "Copied — paste it into OpenReview"
         'status-loaded "Opened {0}"
         'status-load-failed "Could not read the file: {0}"
         'status-saved "Saved {0}"
         'status-save-failed "Could not save: {0}"
         'filter-text "Text"
         'filter-any "Any file"
         'default-filename "rebuttal-for-openreview.md"
         'counter-label "OpenReview characters"
         'summary-prefix "Summary: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "nothing to change, no issues found"
         'no-changes "nothing to change"
         'no-issues "no issues found"
         'notice-line "Line {0}"
         'notice-generic "Notice"
         'notice-unclosed-math "Math delimiter {0} has no matching end (a formula must not contain a blank line) and will not be rendered"
         'notice-math-in-code "Formulas inside code are not rendered (MathJax skips code)"
         'notice-raw-html "The HTML tag <{0}> is shown as literal text"
         'notice-external-image "External images are not displayed (OpenReview only shows images uploaded to the site)"
         'notice-double-backslash "\\\\ in running text is displayed as a single backslash"
         'notice-dollar-amount "{0} looks like a dollar amount: OpenReview renders it as a formula. Write it as \\\\$ (two backslashes and $)"
         'notice-escaping-disabled "Formula escaping is switched off: Markdown characters inside formulas may break the rendering"
         'lines '("{0} line" "{0} lines")
         'remaining '("{0} remaining")
         'math-fixed '("{0} formula fixed" "{0} formulas fixed")
         'hard-breaks '("{0} hard line break" "{0} hard line breaks")
         'other-fixes '("{0} other fix" "{0} other fixes")
         'notices '("{0} notice" "{0} notices"))
   "es"
   (hash 'title "Asistente de Markdown para OpenReview"
         'button-load "Abrir…"
         'button-save "Guardar…"
         'button-example "Ejemplo"
         'button-clear "Borrar"
         'button-copy "Copiar"
         'opt-escape-math "Proteger fórmulas"
         'opt-hard-breaks "Mantener saltos de línea"
         'label-limit "Límite de caracteres"
         'label-custom "Personalizado"
         'panel-input "① Escriba su réplica (Markdown + LaTeX)"
         'panel-output "② Resultado — péguelo en OpenReview"
         'status-copied "Copiado: ya puede pegarlo en OpenReview"
         'status-loaded "Abierto: {0}"
         'status-load-failed "No se pudo leer el archivo: {0}"
         'status-saved "Guardado: {0}"
         'status-save-failed "No se pudo guardar: {0}"
         'filter-text "Texto"
         'filter-any "Cualquier archivo"
         'default-filename "replica-para-openreview.md"
         'counter-label "Caracteres de OpenReview"
         'summary-prefix "Resumen: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "nada que cambiar, no se encontraron problemas"
         'no-changes "nada que cambiar"
         'no-issues "no se encontraron problemas"
         'notice-line "Línea {0}"
         'notice-generic "Aviso"
         'notice-unclosed-math "El delimitador {0} no tiene cierre (una fórmula no puede contener una línea en blanco) y no se renderizará"
         'notice-math-in-code "Las fórmulas dentro de código no se renderizan (MathJax ignora el código)"
         'notice-raw-html "La etiqueta HTML <{0}> se muestra como texto literal"
         'notice-external-image "Las imágenes externas no se muestran (OpenReview solo muestra imágenes subidas al sitio)"
         'notice-double-backslash "\\\\ en el texto se muestra como una sola barra invertida"
         'notice-dollar-amount "{0} parece una cantidad en dólares: OpenReview lo renderiza como fórmula. Escríbalo como \\\\$ (dos barras invertidas y $)"
         'notice-escaping-disabled "El escape de fórmulas está desactivado: los caracteres de Markdown dentro de las fórmulas pueden romper el renderizado"
         'lines '("{0} línea" "{0} líneas")
         'remaining '("{0} restantes")
         'math-fixed '("{0} fórmula corregida" "{0} fórmulas corregidas")
         'hard-breaks '("{0} salto forzado" "{0} saltos forzados")
         'other-fixes '("{0} otra corrección" "{0} otras correcciones")
         'notices '("{0} aviso" "{0} avisos"))
   "pt"
   (hash 'title "Assistente de Markdown para OpenReview"
         'button-load "Abrir…"
         'button-save "Salvar…"
         'button-example "Exemplo"
         'button-clear "Limpar"
         'button-copy "Copiar"
         'opt-escape-math "Proteger fórmulas"
         'opt-hard-breaks "Manter quebras de linha"
         'label-limit "Limite de caracteres"
         'label-custom "Personalizado"
         'panel-input "① Digite sua réplica (Markdown + LaTeX)"
         'panel-output "② Resultado — cole no OpenReview"
         'status-copied "Copiado — já pode colar no OpenReview"
         'status-loaded "Aberto: {0}"
         'status-load-failed "Não foi possível ler o arquivo: {0}"
         'status-saved "Salvo: {0}"
         'status-save-failed "Não foi possível salvar: {0}"
         'filter-text "Texto"
         'filter-any "Qualquer arquivo"
         'default-filename "resposta-para-openreview.md"
         'counter-label "Caracteres do OpenReview"
         'summary-prefix "Resumo: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "nada a alterar, nenhum problema encontrado"
         'no-changes "nada a alterar"
         'no-issues "nenhum problema encontrado"
         'notice-line "Linha {0}"
         'notice-generic "Aviso"
         'notice-unclosed-math "O delimitador {0} não tem fechamento (uma fórmula não pode conter uma linha em branco) e não será renderizado"
         'notice-math-in-code "Fórmulas dentro de código não são renderizadas (o MathJax ignora código)"
         'notice-raw-html "A tag HTML <{0}> é exibida como texto literal"
         'notice-external-image "Imagens externas não são exibidas (o OpenReview só mostra imagens enviadas para o site)"
         'notice-double-backslash "\\\\ no texto é exibido como uma única barra invertida"
         'notice-dollar-amount "{0} parece um valor em dólares: o OpenReview o renderiza como fórmula. Escreva como \\\\$ (duas barras invertidas e $)"
         'notice-escaping-disabled "O escape de fórmulas está desativado: caracteres de Markdown dentro de fórmulas podem quebrar a renderização"
         'lines '("{0} linha" "{0} linhas")
         'remaining '("{0} restantes")
         'math-fixed '("{0} fórmula corrigida" "{0} fórmulas corrigidas")
         'hard-breaks '("{0} quebra de linha forçada" "{0} quebras de linha forçadas")
         'other-fixes '("{0} outra correção" "{0} outras correções")
         'notices '("{0} aviso" "{0} avisos"))
   "it"
   (hash 'title "Assistente Markdown per OpenReview"
         'button-load "Apri…"
         'button-save "Salva…"
         'button-example "Esempio"
         'button-clear "Cancella"
         'button-copy "Copia"
         'opt-escape-math "Proteggi formule"
         'opt-hard-breaks "Mantieni a capo"
         'label-limit "Limite di caratteri"
         'label-custom "Personalizzato"
         'panel-input "① Inserisci la tua risposta (Markdown + LaTeX)"
         'panel-output "② Risultato — incolla in OpenReview"
         'status-copied "Copiato: puoi incollarlo in OpenReview"
         'status-loaded "Aperto: {0}"
         'status-load-failed "Impossibile leggere il file: {0}"
         'status-saved "Salvato: {0}"
         'status-save-failed "Impossibile salvare: {0}"
         'filter-text "Testo"
         'filter-any "Qualsiasi file"
         'default-filename "risposta-per-openreview.md"
         'counter-label "Caratteri OpenReview"
         'summary-prefix "Riepilogo: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "nessuna modifica necessaria, nessun problema rilevato"
         'no-changes "nessuna modifica necessaria"
         'no-issues "nessun problema rilevato"
         'notice-line "Riga {0}"
         'notice-generic "Avviso"
         'notice-unclosed-math "Il delimitatore {0} non ha chiusura (una formula non può contenere una riga vuota) e non verrà renderizzata"
         'notice-math-in-code "Le formule dentro il codice non vengono renderizzate (MathJax ignora il codice)"
         'notice-raw-html "Il tag HTML <{0}> viene mostrato come testo letterale"
         'notice-external-image "Le immagini esterne non vengono mostrate (OpenReview mostra solo le immagini caricate sul sito)"
         'notice-double-backslash "\\\\ nel testo viene mostrato come una singola barra rovesciata"
         'notice-dollar-amount "{0} sembra un importo in dollari: OpenReview lo renderizza come formula. Scrivilo come \\\\$ (due barre rovesciate e $)"
         'notice-escaping-disabled "L'escape delle formule è disattivato: i caratteri Markdown dentro le formule possono compromettere la resa"
         'lines '("{0} riga" "{0} righe")
         'remaining '("{0} rimanenti")
         'math-fixed '("{0} formula corretta" "{0} formule corrette")
         'hard-breaks '("{0} interruzione di riga" "{0} interruzioni di riga")
         'other-fixes '("{0} altra correzione" "{0} altre correzioni")
         'notices '("{0} avviso" "{0} avvisi"))
   "fr"
   (hash 'title "Assistant Markdown pour OpenReview"
         'button-load "Ouvrir…"
         'button-save "Enregistrer…"
         'button-example "Exemple"
         'button-clear "Effacer"
         'button-copy "Copier"
         'opt-escape-math "Protéger les formules"
         'opt-hard-breaks "Garder les sauts de ligne"
         'label-limit "Limite de caractères"
         'label-custom "Personnalisé"
         'panel-input "① Saisissez votre réponse (Markdown + LaTeX)"
         'panel-output "② Résultat — à coller dans OpenReview"
         'status-copied "Copié — vous pouvez le coller dans OpenReview"
         'status-loaded "Ouvert : {0}"
         'status-load-failed "Impossible de lire le fichier : {0}"
         'status-saved "Enregistré : {0}"
         'status-save-failed "Impossible d'enregistrer : {0}"
         'filter-text "Texte"
         'filter-any "Tous les fichiers"
         'default-filename "reponse-pour-openreview.md"
         'counter-label "Caractères OpenReview"
         'summary-prefix "Résumé : "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "rien à modifier, aucun problème détecté"
         'no-changes "rien à modifier"
         'no-issues "aucun problème détecté"
         'notice-line "Ligne {0}"
         'notice-generic "Remarque"
         'notice-unclosed-math "Le délimiteur {0} n'a pas de fin (une formule ne doit pas contenir de ligne vide) et ne sera pas rendue"
         'notice-math-in-code "Les formules dans du code ne sont pas rendues (MathJax ignore le code)"
         'notice-raw-html "La balise HTML <{0}> est affichée comme texte brut"
         'notice-external-image "Les images externes ne sont pas affichées (OpenReview n'affiche que les images déposées sur le site)"
         'notice-double-backslash "\\\\ dans le texte est affiché comme une seule barre oblique inverse"
         'notice-dollar-amount "{0} ressemble à un montant en dollars : OpenReview le rend comme une formule. Écrivez-le \\\\$ (deux barres obliques inverses et $)"
         'notice-escaping-disabled "L'échappement des formules est désactivé : les caractères Markdown dans les formules peuvent casser le rendu"
         'lines '("{0} ligne" "{0} lignes")
         'remaining '("{0} restants")
         'math-fixed '("{0} formule corrigée" "{0} formules corrigées")
         'hard-breaks '("{0} saut de ligne forcé" "{0} sauts de ligne forcés")
         'other-fixes '("{0} autre correction" "{0} autres corrections")
         'notices '("{0} remarque" "{0} remarques"))
   "ru"
   (hash 'title "Помощник Markdown для OpenReview"
         'button-load "Открыть…"
         'button-save "Сохранить…"
         'button-example "Пример"
         'button-clear "Очистить"
         'button-copy "Копировать"
         'opt-escape-math "Защита формул"
         'opt-hard-breaks "Переносы строк"
         'label-limit "Лимит символов"
         'label-custom "Свой"
         'panel-input "① Введите ответ рецензентам (Markdown + LaTeX)"
         'panel-output "② Результат — вставьте в OpenReview"
         'status-copied "Скопировано — можно вставить в OpenReview"
         'status-loaded "Открыт: {0}"
         'status-load-failed "Не удалось прочитать файл: {0}"
         'status-saved "Сохранено: {0}"
         'status-save-failed "Не удалось сохранить: {0}"
         'filter-text "Текст"
         'filter-any "Все файлы"
         'default-filename "otvet-dlya-openreview.md"
         'counter-label "Символов по OpenReview"
         'summary-prefix "Сводка: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "изменений не требуется, проблем не найдено"
         'no-changes "изменений не требуется"
         'no-issues "проблем не найдено"
         'notice-line "Строка {0}"
         'notice-generic "Замечание"
         'notice-unclosed-math "У разделителя {0} нет закрывающей пары (формула не может содержать пустую строку) — она не будет отображаться"
         'notice-math-in-code "Формулы внутри кода не отображаются (MathJax пропускает код)"
         'notice-raw-html "HTML-тег <{0}> отображается как обычный текст"
         'notice-external-image "Внешние изображения не отображаются (OpenReview показывает только изображения, загруженные на сайт)"
         'notice-double-backslash "\\\\ в тексте отображается как одна обратная косая черта"
         'notice-dollar-amount "{0} похоже на сумму в долларах: OpenReview отобразит это как формулу. Запишите как \\\\$ (две обратные косые черты и $)"
         'notice-escaping-disabled "Экранирование формул отключено: символы Markdown внутри формул могут нарушить отображение"
         'lines '("{0} строка" "{0} строки" "{0} строк")
         'remaining '("осталось: {0}")
         'math-fixed '("исправлена {0} формула" "исправлено {0} формулы" "исправлено {0} формул")
         'hard-breaks '("{0} жёсткий разрыв строки" "{0} жёстких разрыва строки" "{0} жёстких разрывов строки")
         'other-fixes '("{0} другая правка" "{0} другие правки" "{0} других правок")
         'notices '("{0} замечание" "{0} замечания" "{0} замечаний"))
   "de"
   (hash 'title "Markdown-Assistent für OpenReview"
         'button-load "Öffnen…"
         'button-save "Speichern…"
         'button-example "Beispiel"
         'button-clear "Leeren"
         'button-copy "Kopieren"
         'opt-escape-math "Formeln schützen"
         'opt-hard-breaks "Zeilenumbrüche behalten"
         'label-limit "Zeichenlimit"
         'label-custom "Eigene"
         'panel-input "① Rebuttal eingeben (Markdown + LaTeX)"
         'panel-output "② Ergebnis — in OpenReview einfügen"
         'status-copied "Kopiert – jetzt in OpenReview einfügen"
         'status-loaded "{0} geöffnet"
         'status-load-failed "Datei konnte nicht gelesen werden: {0}"
         'status-saved "{0} gespeichert"
         'status-save-failed "Speichern fehlgeschlagen: {0}"
         'filter-text "Text"
         'filter-any "Alle Dateien"
         'default-filename "rebuttal-fuer-openreview.md"
         'counter-label "OpenReview-Zeichen"
         'summary-prefix "Zusammenfassung: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "nichts zu ändern, keine Probleme gefunden"
         'no-changes "nichts zu ändern"
         'no-issues "keine Probleme gefunden"
         'notice-line "Zeile {0}"
         'notice-generic "Hinweis"
         'notice-unclosed-math "Zum Begrenzer {0} gehört kein schließendes Zeichen (eine Formel darf keine Leerzeile enthalten); sie wird nicht dargestellt"
         'notice-math-in-code "Formeln in Code werden nicht dargestellt (MathJax überspringt Code)"
         'notice-raw-html "Das HTML-Tag <{0}> wird als wörtlicher Text angezeigt"
         'notice-external-image "Externe Bilder werden nicht angezeigt (OpenReview zeigt nur auf die Website hochgeladene Bilder)"
         'notice-double-backslash "\\\\ im Fließtext wird als einzelner Backslash angezeigt"
         'notice-dollar-amount "{0} sieht nach einem Dollarbetrag aus: OpenReview stellt ihn als Formel dar. Schreiben Sie \\\\$ (zwei Backslashes und $)"
         'notice-escaping-disabled "Das Escaping von Formeln ist ausgeschaltet: Markdown-Zeichen in Formeln können die Darstellung stören"
         'lines '("{0} Zeile" "{0} Zeilen")
         'remaining '("{0} übrig")
         'math-fixed '("{0} Formel korrigiert" "{0} Formeln korrigiert")
         'hard-breaks '("{0} harter Umbruch" "{0} harte Umbrüche")
         'other-fixes '("{0} sonstige Korrektur" "{0} sonstige Korrekturen")
         'notices '("{0} Hinweis" "{0} Hinweise"))
   "sv"
   (hash 'title "Markdown-assistent för OpenReview"
         'button-load "Öppna…"
         'button-save "Spara…"
         'button-example "Exempel"
         'button-clear "Rensa"
         'button-copy "Kopiera"
         'opt-escape-math "Skydda formler"
         'opt-hard-breaks "Behåll radbrytningar"
         'label-limit "Teckengräns"
         'label-custom "Egen"
         'panel-input "① Skriv in ditt svar (Markdown + LaTeX)"
         'panel-output "② Resultat — klistra in i OpenReview"
         'status-copied "Kopierat — klistra in i OpenReview"
         'status-loaded "Öppnade {0}"
         'status-load-failed "Kunde inte läsa filen: {0}"
         'status-saved "Sparade {0}"
         'status-save-failed "Kunde inte spara: {0}"
         'filter-text "Text"
         'filter-any "Alla filer"
         'default-filename "svar-for-openreview.md"
         'counter-label "OpenReview-tecken"
         'summary-prefix "Sammanfattning: "
         'list-sep ", "
         'tail-sep " — "
         'no-changes-clean "inget att ändra, inga problem hittades"
         'no-changes "inget att ändra"
         'no-issues "inga problem hittades"
         'notice-line "Rad {0}"
         'notice-generic "Obs"
         'notice-unclosed-math "Formelavgränsaren {0} har inget slut (en formel får inte innehålla en tom rad) och renderas inte"
         'notice-math-in-code "Formler i kod renderas inte (MathJax hoppar över kod)"
         'notice-raw-html "HTML-taggen <{0}> visas som ordagrann text"
         'notice-external-image "Externa bilder visas inte (OpenReview visar bara bilder som laddats upp till webbplatsen)"
         'notice-double-backslash "\\\\ i löpande text visas som ett enda omvänt snedstreck"
         'notice-dollar-amount "{0} ser ut som ett dollarbelopp: OpenReview renderar det som en formel. Skriv det som \\\\$ (två omvända snedstreck och $)"
         'notice-escaping-disabled "Escape för formler är avstängt: Markdown-tecken i formler kan förstöra renderingen"
         'lines '("{0} rad" "{0} rader")
         'remaining '("{0} kvar")
         'math-fixed '("{0} formel rättad" "{0} formler rättade")
         'hard-breaks '("{0} hård radbrytning" "{0} hårda radbrytningar")
         'other-fixes '("{0} övrig rättning" "{0} övriga rättningar")
         'notices '("{0} notis" "{0} notiser"))
   "zh"
   (hash 'title "OpenReview Markdown 助手"
         'button-load "载入"
         'button-save "保存"
         'button-example "示例"
         'button-clear "清空"
         'button-copy "复制"
         'opt-escape-math "公式转义修复"
         'opt-hard-breaks "单换行 → 硬换行"
         'label-limit "字符上限"
         'label-custom "自定义"
         'panel-input "① 输入 Rebuttal（Markdown + LaTeX）"
         'panel-output "② 处理结果 — 粘贴到 OpenReview"
         'status-copied "已复制，可直接粘贴到 OpenReview"
         'status-loaded "已载入 {0}"
         'status-load-failed "读取失败: {0}"
         'status-saved "已保存 {0}"
         'status-save-failed "保存失败: {0}"
         'filter-text "文本"
         'filter-any "所有文件"
         'default-filename "rebuttal-for-openreview.md"
         'counter-label "OpenReview 字符数"
         'summary-prefix "修改摘要："
         'list-sep "，"
         'tail-sep "；"
         'no-changes-clean "无需修改，未发现问题"
         'no-changes "无需修改"
         'no-issues "未发现问题"
         'notice-line "第 {0} 行"
         'notice-generic "提示"
         'notice-unclosed-math "公式起始符 {0} 找不到配对的结束符（公式中间不能有空行），不会被渲染"
         'notice-math-in-code "代码里的公式不会被渲染（MathJax 跳过 code）"
         'notice-raw-html "HTML 标签 <{0}> 会原样显示为文字"
         'notice-external-image "外部图片不会显示（OpenReview 只支持站内图片）"
         'notice-double-backslash "正文中的 \\\\ 会显示成单个反斜杠"
         'notice-dollar-amount "{0} 疑似美元金额：OpenReview 会把它当作公式渲染；金额请写成 \\\\$ 形式（两个反斜杠加 $）"
         'notice-escaping-disabled "公式转义修复已关闭，公式里的 Markdown 特殊字符可能破坏渲染"
         'lines '("{0} 行")
         'remaining '("剩余 {0}")
         'math-fixed '("修复公式 {0} 处")
         'hard-breaks '("硬换行 {0} 处")
         'other-fixes '("其他修正 {0} 处")
         'notices '("提示 {0} 条"))))

(define (catalog lang)
  (hash-ref table lang
            (lambda ()
              (error 'i18n "no strings for language ~a" lang))))

;; replace every {0} in a template
(define (format-template template arg)
  (string-replace template "{0}" (if (string? arg) arg (number->string arg))))

(define (tr lang key)
  (hash-ref (catalog lang) key
            (lambda () (error 'i18n "missing string ~a for ~a" key lang))))

;; which of the forms fits the number in this language
(define (plural-index lang n forms)
  (define count (length forms))
  (cond
    [(= count 1) 0]
    [(string=? lang "ru")
     (define mod10 (modulo n 10))
     (define mod100 (modulo n 100))
     (cond
       [(and (= mod10 1) (not (= mod100 11))) 0]
       [(and (<= 2 mod10 4) (not (<= 12 mod100 14))) (min 1 (- count 1))]
       [else (- count 1)])]
    [else (if (= n 1) 0 (- count 1))]))

(define (tr-count lang key n)
  (define forms (hash-ref (catalog lang) key))
  (format-template (list-ref forms (plural-index lang n forms)) n))

;; The one-line modification summary.
(define (summary-text lang math-fixed hard-breaks other-fixes notice-count)
  (define parts
    (append (if (> math-fixed 0) (list (tr-count lang 'math-fixed math-fixed)) '())
            (if (> hard-breaks 0) (list (tr-count lang 'hard-breaks hard-breaks)) '())
            (if (> other-fixes 0) (list (tr-count lang 'other-fixes other-fixes)) '())))
  (define tail
    (if (= notice-count 0) (tr lang 'no-issues) (tr-count lang 'notices notice-count)))
  (string-append
   (tr lang 'summary-prefix)
   (if (null? parts)
       (if (= notice-count 0)
           (tr lang 'no-changes-clean)
           (string-append (tr lang 'no-changes) (tr lang 'tail-sep) tail))
       (string-append (string-join parts (tr lang 'list-sep)) (tr lang 'tail-sep) tail))))

;; kind is one of the notice kinds of core.rkt; detail the kind-specific text
(define (notice-text lang kind detail)
  (define key
    (case kind
      [(unclosed-math) 'notice-unclosed-math]
      [(math-in-code) 'notice-math-in-code]
      [(raw-html) 'notice-raw-html]
      [(external-image) 'notice-external-image]
      [(double-backslash-text) 'notice-double-backslash]
      [(dollar-amount) 'notice-dollar-amount]
      [(escaping-disabled) 'notice-escaping-disabled]
      [else (error 'i18n "unknown notice kind ~a" kind)]))
  (format-template (tr lang key) detail))

(module+ test
  (require rackunit)
  (define (has? s part) (and (regexp-match (regexp-quote part) s) #t))
  ;; every language offers exactly the strings of the reference
  (define reference (hash-ref table "en"))
  (for ([lang (in-list languages)])
    (define catalog (hash-ref table lang))
    (define (without-number s) (regexp-replace* #px"[0-9]+" s ""))
    (check-equal? (sort (hash-keys catalog) symbol<?) (sort (hash-keys reference) symbol<?) lang)
    (for ([key (in-hash-keys reference)])
      (check-equal? (list? (hash-ref reference key)) (list? (hash-ref catalog key))
                    (format "~a: ~a must have the same shape" lang key)))
    (for ([key (in-list '(lines remaining math-fixed hard-breaks other-fixes notices))])
      (define forms (hash-ref catalog key))
      (for ([n (in-list '(0 1 2 3 5 11 21 22 25 101 111 121))])
        (check-true (string? (tr-count lang key n)) (format "~a ~a ~a" lang key n))))
    ;; zero takes the plural form everywhere
    (check-equal? (without-number (tr-count lang 'math-fixed 0))
                  (without-number (tr-count lang 'math-fixed 5)))
    (check-true (has? (tr-count lang 'hard-breaks 1) "1"))
    (check-true (has? (format-template (tr lang 'notice-raw-html) "b") "<b>"))
    (check-true (has? (summary-text lang 3 5 1 2) (tr-count lang 'math-fixed 3)))
    (check-true (has? (summary-text lang 0 0 0 2) (tr-count lang 'notices 2)))
    (check-true (has? (summary-text lang 0 0 0 0) (tr lang 'summary-prefix)))
    ;; the labels of the tool bar stay short in every language
    (for ([key (in-list '(button-load button-save button-example button-clear button-copy
                            opt-escape-math opt-hard-breaks label-limit label-custom))])
      (check-true (<= (string-length (tr lang key)) 25) (format "~a: ~a too long" lang key))))
  ;; Russian picks one / few / many
  (check-equal? (tr-count "ru" 'math-fixed 1) "исправлена 1 формула")
  (check-equal? (tr-count "ru" 'math-fixed 3) "исправлено 3 формулы")
  (check-equal? (tr-count "ru" 'math-fixed 11) "исправлено 11 формул")
  (check-equal? (tr-count "en" 'math-fixed 1) "1 formula fixed")
  (check-equal? (tr-count "en" 'math-fixed 2) "2 formulas fixed")
  (check-equal? (tr-count "zh" 'math-fixed 2) "修复公式 2 处")
  (check-equal? (summary-text "zh" 3 5 1 0) "修改摘要：修复公式 3 处，硬换行 5 处，其他修正 1 处；未发现问题")
  (check-equal? (summary-text "zh" 0 0 0 0) "修改摘要：无需修改，未发现问题")
  (check-equal? (summary-text "zh" 0 0 0 2) "修改摘要：无需修改；提示 2 条")
  (check-equal? (summary-text "en" 3 0 0 1) "Summary: 3 formulas fixed — 1 notice"))
