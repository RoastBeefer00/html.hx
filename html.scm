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
    (set-current-selection-object!
      (range->selection (range (car pair) (cdr pair))))))

;; ─── text objects ─────────────────────────────────────────────────────────────

;; vit — select content between open and close tags
(define (select-inner-tag)
  (define r (inner-tag-range))
  (apply-range! r)
  r)

;; vat — select the full element including its tags
(define (select-around-tag)
  (define r (around-tag-range))
  (apply-range! r)
  r)

;; dit
(define (vim-delete-inner-tag)
  (when (select-inner-tag)
    (helix.clipboard-yank)
    (helix.static.delete_selection)))

;; dat
(define (vim-delete-around-tag)
  (when (select-around-tag)
    (helix.clipboard-yank)
    (helix.static.delete_selection)))

;; cit
(define (vim-change-inner-tag)
  (when (select-inner-tag)
    (helix.clipboard-yank)
    (helix.static.change_selection)))

;; cat
(define (vim-change-around-tag)
  (when (select-around-tag)
    (helix.clipboard-yank)
    (helix.static.change_selection)))

;; yit
(define (yank-inner-tag)
  (when (select-inner-tag)
    (helix.static.yank_main_selection_to_clipboard)
    (helix.static.flip_selections)
    (helix.static.collapse_selection)))

;; yat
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
  (list "html" "jsx" "tsx" "svelte" "vue" "xml" "handlebars" "html.handlebars"
        "rstml")) ; rstml = Leptos view! macros injected into rust

(define (html-like-language? lang)
  (and lang (member lang html-like-languages)))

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
          (define content-len (- pos-before-gt content-start))
          (when (> content-len 0)
            (define raw (rope->string (rope->slice rope content-start pos-before-gt)))
            (define ws-skip (skip-ws raw))
            (define content (substring raw ws-skip (string-length raw)))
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
                         name)))]))]
         [else (loop (- i 1) (- fuel 1))])])))

;; Hook callback: fires after every inserted char in insert mode.
(define (on-insert-char char)
  (when (char=? char #\>)
    (define doc-id (current-doc-id))
    (define rope (current-doc-rope))
    (when rope
      (define pos (cursor-position))
      ;; Use the language of the injection *layer* at the cursor, not the
      ;; primary doc language — so it fires for rstml inside a .rs view! macro
      ;; (where the primary language is "rust"), as well as .html/.jsx/etc.
      (define cb (rope-char->byte rope (max 0 (- pos 1))))
      (define layer-tree (document->tree-byte-range doc-id cb cb))
      (define lang (and layer-tree (tstree->language layer-tree)))
      (when (html-like-language? lang)
        (define tag-name (scan-for-tag-name rope (- pos 2)))
        (when tag-name
          (define close-tag (string-append "</" tag-name ">"))
          (insert_string close-tag)
          ;; Leave cursor between the open and close tags
          (define after-pos (cursor-position))
          (define target (- after-pos (string-length close-tag)))
          (set-current-selection-object!
            (range->selection (range target target))))))))

;; Call once at startup (or on require) to activate auto-close.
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
