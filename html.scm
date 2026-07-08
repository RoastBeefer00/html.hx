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

;; ─── provide ──────────────────────────────────────────────────────────────────

(provide
  select-inner-tag
  select-around-tag
  vim-delete-inner-tag
  vim-delete-around-tag
  vim-change-inner-tag
  vim-change-around-tag
  yank-inner-tag
  yank-around-tag)
