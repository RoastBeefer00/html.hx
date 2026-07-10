(require (prefix-in helix. "helix/commands.scm"))
(require (prefix-in helix.static. "helix/static.scm"))

(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/treesitter.scm")

(require-builtin helix/core/text)

;; ─── document helpers ─────────────────────────────────────────────────────────

(define (current-doc-rope)
  (editor->text (editor->doc-id (editor-focus))))

(define (current-doc-id)
  (editor->doc-id (editor-focus)))

;; ─── tree-sitter helpers ──────────────────────────────────────────────────────

(define (find-ancestor-of-kind node kind)
  (let loop ([n node])
    (cond
      [(not n) #f]
      [(equal? (tsnode-kind n) kind) n]
      [else (loop (tsnode-parent n))])))

(define (find-named-child node kind)
  (let loop ([children (tsnode-named-children node)])
    (cond
      [(null? children) #f]
      [(equal? (tsnode-kind (car children)) kind) (car children)]
      [else (loop (cdr children))])))

;; ─── range computation ────────────────────────────────────────────────────────

;; Returns (start-char . end-char) for content between open and close tags, or #f.
(define (inner-tag-range)
  (define rope (current-doc-rope))
  (define tree (document->tree (current-doc-id)))
  (and rope tree
       (let* ([cursor-byte (rope-char->byte rope (cursor-position))]
              [root        (tstree->root tree)]
              [leaf        (tsnode-named-descendant-byte-range root cursor-byte cursor-byte)]
              [element     (find-ancestor-of-kind leaf "element")])
         (and element
              (let ([start-tag (find-named-child element "start_tag")]
                    [end-tag   (find-named-child element "end_tag")])
                (and start-tag end-tag
                     (let ([start-char (rope-byte->char rope (tsnode-end-byte start-tag))]
                           [end-char   (- (rope-byte->char rope (tsnode-start-byte end-tag)) 1)])
                       (and (<= start-char end-char)
                            (cons start-char end-char)))))))))

;; Returns (start-char . end-char) for the full element span, or #f.
(define (around-tag-range)
  (define rope (current-doc-rope))
  (define tree (document->tree (current-doc-id)))
  (and rope tree
       (let* ([cursor-byte (rope-char->byte rope (cursor-position))]
              [root        (tstree->root tree)]
              [leaf        (tsnode-named-descendant-byte-range root cursor-byte cursor-byte)]
              [element     (find-ancestor-of-kind leaf "element")])
         (and element
              (cons (rope-byte->char rope (tsnode-start-byte element))
                    (- (rope-byte->char rope (tsnode-end-byte element)) 1))))))

(define (apply-range! pair)
  (when pair
    (helix.static.set-current-selection-object!
      (helix.static.range->selection (helix.static.range (car pair) (cdr pair))))))

;; ─── text objects ─────────────────────────────────────────────────────────────

;; vit — select content between open and close tags
;;@doc
;; Select the content between an HTML/XML tag's open and close tags (vit).
(define (select-inner-tag)
  (define r (inner-tag-range))
  (apply-range! r)
  r)

;; vat — select the full element including its tags
;;@doc
;; Select a full HTML/XML element, including its tags (vat).
(define (select-around-tag)
  (define r (around-tag-range))
  (apply-range! r)
  r)

;; dit
;;@doc
;; Delete the content of an HTML/XML tag (dit).
(define (vim-delete-inner-tag)
  (when (select-inner-tag)
    (helix.clipboard-yank)
    (helix.static.delete_selection)))

;; dat
;;@doc
;; Delete a full HTML/XML element, including its tags (dat).
(define (vim-delete-around-tag)
  (when (select-around-tag)
    (helix.clipboard-yank)
    (helix.static.delete_selection)))

;; cit
;;@doc
;; Change the content of an HTML/XML tag (cit).
(define (vim-change-inner-tag)
  (when (select-inner-tag)
    (helix.clipboard-yank)
    (helix.static.change_selection)))

;; cat
;;@doc
;; Change a full HTML/XML element, including its tags (cat).
(define (vim-change-around-tag)
  (when (select-around-tag)
    (helix.clipboard-yank)
    (helix.static.change_selection)))

;; yit
;;@doc
;; Yank the content of an HTML/XML tag (yit).
(define (yank-inner-tag)
  (when (select-inner-tag)
    (helix.static.yank_main_selection_to_clipboard)
    (helix.static.flip_selections)
    (helix.static.collapse_selection)))

;; yat
;;@doc
;; Yank a full HTML/XML element, including its tags (yat).
(define (yank-around-tag)
  (when (select-around-tag)
    (helix.static.yank_main_selection_to_clipboard)
    (helix.static.flip_selections)
    (helix.static.collapse_selection)))

;; ─── auto close tags ─────────────────────────────────────────────────────────

(define html-void-elements
  (list "area" "base" "br" "col" "embed" "hr" "img" "input"
        "link" "meta" "param" "source" "track" "wbr"))

(define html-like-languages
  (list "html" "jsx" "tsx" "svelte" "vue" "xml" "handlebars" "html.handlebars"))

(define (html-like-language? lang)
  (and lang (member lang html-like-languages)))

;; rstml markup lives inside these rust macros (Leptos view!/html_view!, Dioxus rsx!).
(define rstml-macros (list "view" "html_view" "rsx"))

;; Text of a tree-sitter node.
(define (tsnode->string rope node)
  (rope->string
    (rope->slice rope
      (rope-byte->char rope (tsnode-start-byte node))
      (rope-byte->char rope (tsnode-end-byte node)))))

;; Name of a macro_invocation node (its first identifier child), or #f.
(define (macro-invocation-name rope node)
  (let loop ([cs (tsnode-named-children node)])
    (cond
      [(null? cs) #f]
      [(equal? (tsnode-kind (car cs)) "identifier") (tsnode->string rope (car cs))]
      [else (loop (cdr cs))])))

;; Is the char position inside a view!/html_view!/rsx! macro? Walks the primary
;; tree (always parsed, unlike the injection layer during insert), so it's
;; reliable while typing.
(define (in-rstml-macro? doc-id rope pos)
  (define tree (document->tree doc-id))
  (and tree
       (let* ([cb   (rope-char->byte rope pos)]
              [root (tstree->root tree)]
              [leaf (tsnode-named-descendant-byte-range root cb cb)])
         (let loop ([n leaf])
           (cond
             [(not n) #f]
             [(and (equal? (tsnode-kind n) "macro_invocation")
                   (let ([name (macro-invocation-name rope n)])
                     (and name (member name rstml-macros))))
              #t]
             [else (loop (tsnode-parent n))])))))

;; Extract the first whitespace-delimited word from a string.
(define (first-word str)
  (let loop ([i 0])
    (cond
      [(>= i (string-length str)) str]
      [(char-whitespace? (string-ref str i)) (substring str 0 i)]
      [else (loop (+ i 1))])))

;; Skip leading whitespace; return index of first non-whitespace char.
(define (skip-ws str)
  (let loop ([i 0])
    (cond
      [(>= i (string-length str)) i]
      [(char-whitespace? (string-ref str i)) (loop (+ i 1))]
      [else i])))

;; Scan backwards from pos-before-gt (the char just before '>') to find '<'.
;; Returns the tag name string if this looks like an auto-closeable opening tag,
;; or #f for closing tags, self-closing tags, comments, and void elements.
(define (scan-for-tag-name rope pos-before-gt)
  (let loop ([i pos-before-gt] [fuel 500])
    (cond
      [(or (< i 0) (= fuel 0)) #f]
      [else
       (define ch (rope-char-ref rope i))
       (cond
         [(not ch) #f]
         ;; Hit another '>' before finding '<' — not inside a tag
         [(char=? ch #\>) #f]
         [(char=? ch #\<)
          (define content-start (+ i 1))
          ;; pos-before-gt is the LAST tag-name char, so the content runs up to
          ;; and including it — slice's exclusive end is pos-before-gt + 1.
          (define content-end (+ pos-before-gt 1))
          (define content-len (- content-end content-start))
          (if (<= content-len 0)
              #f
              (let* ([raw     (rope->string (rope->slice rope content-start content-end))]
                     [ws-skip (skip-ws raw)]
                     [content (substring raw ws-skip (string-length raw))])
                (cond
                  ;; Closing, comment, or processing instruction
                  [(= (string-length content) 0) #f]
                  [(char=? (string-ref content 0) #\/) #f]
                  [(char=? (string-ref content 0) #\!) #f]
                  [(char=? (string-ref content 0) #\?) #f]
                  [else
                   ;; Self-closing: last non-whitespace char is '/'
                   (define last-idx (- (string-length content) 1))
                   (if (char=? (string-ref content last-idx) #\/)
                       #f
                       (let ([name (string-downcase (first-word content))])
                         (if (member name html-void-elements)
                             #f
                             name)))])))]
         [else (loop (- i 1) (- fuel 1))])])))

;; Hook callback: fires after every inserted char in insert mode.
(define (on-insert-char char)
  (when (char=? char #\>)
    (define doc-id (current-doc-id))
    (define rope (current-doc-rope))
    (when rope
      (define pos (cursor-position))
      ;; Fire in html-family files, or inside a rust view!/rsx!/html_view! macro
      ;; (detected via the primary tree, which is reliable while typing).
      (define lang (editor-document->language doc-id))
      (when (or (html-like-language? lang)
                (in-rstml-macro? doc-id rope (max 0 (- pos 1))))
        (define tag-name (scan-for-tag-name rope (- pos 2)))
        (when tag-name
          (define close-tag (string-append "</" tag-name ">"))
          (helix.static.insert_string close-tag)
          ;; Leave cursor between the open and close tags
          (define after-pos (cursor-position))
          (define target (- after-pos (string-length close-tag)))
          (helix.static.set-current-selection-object!
            (helix.static.range->selection (helix.static.range target target))))))))

;; Call once at startup (or on require) to activate auto-close.
;;@doc
;; Register the hook that auto-inserts a matching closing tag after typing '>' (called once from init.scm).
(define (enable-html-auto-close!)
  (register-hook 'post-insert-char on-insert-char))

;; ─── provide ──────────────────────────────────────────────────────────────────

(provide
  select-inner-tag
  select-around-tag
  vim-delete-inner-tag
  vim-delete-around-tag
  vim-change-inner-tag
  vim-change-around-tag
  yank-inner-tag
  yank-around-tag
  enable-html-auto-close!)
