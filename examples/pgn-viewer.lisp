;;; XXX: inlining structure accessors and disabling type checking
(setf %:*enable-inline* t)
(defmacro sl-struct::assert-struct (_thing _name))

(load "lib/queen.lisp")
(load "lib/dom.lisp")
(load "lib/datetime.lisp")

(defpackage :pgn-viewer
  (:use #:sl)
  (:local-nicknames (#:q #:queen))
  (:import-from #:dom #:esc))

(in-package :pgn-viewer)

(dom:load-css "./examples/pgn-viewer.css")

(defparameter *autoplay-timeout* 1000)

(defgeneric display-game (pgn))

(defmethod display-game (pgn)
  (display-game (let ((q:*unicode* t))
                  (q:parse-pgn pgn :ext-moves t))))

(defmethod display-game ((pgn cons))
  (time (%display-game pgn)))

(defun %display-game (pgn)
  (let* ((dlg (dom:make-dialog 850 550
                               :content (make-layout pgn)
                               :class-name "pgn-viewer"))
         (thread nil)
         (start-fen (get-header pgn "FEN" q:+fen-start+))
         (current-fen start-fen)
         (current-move nil)
         (el-board (dom:query dlg "._board"))
         (el-pieces (dom:query dlg "._pieces"))
         (el-moves (dom:query dlg "._moves-list"))
         (transitions 0))
    (setf (dom:style dlg "left") "40px"
          (dom:style dlg "bottom") "60px")
    (dom:focus dlg)
    (labels
        ((on-close (target event)
           (throw 'exit-thread nil))

         (on-reverse (button)
           (dom:toggle-class el-board "reverse"))

         (piece-element (index)
           (dom:query el-pieces (piece-selector index)))

         (goto-move (move fen-before fen-after)
           (highlight-move move)
           (cond
             ((string= current-fen fen-before)
              (let* ((from (q:move-from move))
                     (to (q:move-to move))
                     (white (q:move-white? move))
                     (capture (when (q:move-capture? move)
                                (q:move-captured-index move)))
                     (piece (piece-element from)))
                (when (q:move-promote? move)
                  (let* ((q:*unicode* nil)
                         (promo-piece (q:move-promoted-piece move))
                         (promo-char (q:piece-char promo-piece))
                         (el (dom:from-html
                              #x❰<div class="piece fade-out" \
                                      data-index='❰to❱' \
                                      data-piece='❰promo-char❱'></div>❱)))
                    (dom:append-to el-pieces el)
                    (dom:trigger-reflow el)
                    (dom:remove-class el "fade-out")
                    (dom:add-class piece "fade-out")))
                (cond
                  (capture
                   (let ((capture (piece-element capture)))
                     (dom:add-class capture "fade-out")))
                  ((q:move-oo? move)
                   (let ((rook (piece-element (if white
                                                  #.(q:field-index "H1")
                                                  #.(q:field-index "H8")))))
                     (setf (dom:dataset rook :index)
                           (if white
                               #.(q:field-index "F1")
                               #.(q:field-index "F8")))))
                  ((q:move-ooo? move)
                   (let ((rook (piece-element (if white
                                                  #.(q:field-index "A1")
                                                  #.(q:field-index "A8")))))
                     (setf (dom:dataset rook :index)
                           (if white
                               #.(q:field-index "D1")
                               #.(q:field-index "D8"))))))
                (setf (dom:dataset piece :index) to
                      (dom:style piece :z-index) (+ 10 (incf transitions)))))
             (t
              (morph-to-fen el-pieces fen-after)))
           (setf current-fen fen-after
                 current-move move))

         (on-move-click (target event)
           (highlight-clear)
           (setf (dom:checked target) t)
           (dom:scroll-into-view (dom:parent-element target))
           (goto-move (parse-integer (dom:dataset target :move))
                      (dom:dataset target :fen-before)
                      (dom:dataset target :fen-after)))

         (on-animation-end (target event)
           (unless (dom:has-animations el-pieces)
             (let ((g (q:make-game)))
               (q:reset-from-fen g current-fen)
               (setf (dom:inner-html el-pieces)
                     (pieces-html (q:game-board g)))
               (highlight-check g)
               (highlight-move))))

         (highlight-clear ()
           (dom:do-query (el el-pieces ".piece.highlight")
             (dom:remove-element el)))

         (highlight-move (&optional (move current-move))
           (when move
             (highlight-fields (list (q:move-from move)
                                     (q:move-to move))
                               "target")))

         (highlight-fields (indexes classes)
           (dom:append-to
            el-pieces
            (dom:from-html
             (loop for idx in indexes strcat
                   #x❰<div class="piece highlight ❰classes❱"
                           data-index='❰idx❱'></div>❱))))

         (highlight-check (g)
           (when (q:attacked? g)
             (highlight-fields (list (q:king-index g)) "check")))

         (reset ()
           (setf current-fen start-fen
                 current-move nil)
           (highlight-clear)
           (morph-to-fen el-pieces current-fen)
           (dom:do-query (el dlg "input[name='move']")
             (setf (dom:checked el) nil))
           (setf (dom:scroll-top (dom:query dlg "._cont-list")) 0))

         (next-move (backwards)
           (let* ((curr (dom:query dlg "input[name='move']:checked"))
                  (cont (if curr
                            (dom:closest curr "._variant, ._moves-list")
                            el-moves))
                  (move-elements (dom:query-all cont ":scope > ._move input[name='move']"))
                  (index (position-if #'dom:checked
                                      (if backwards
                                          (setf move-elements
                                                (nreverse move-elements))
                                          move-elements))))
             (when (and backwards index
                        (dom:has-class cont "_variant")
                        (= index (1- (length move-elements))))
               (setf move-elements (dom:query-all el-moves "input[name='move']")
                     index (position-if #'dom:checked
                                        (if backwards
                                            (setf move-elements
                                                  (nreverse move-elements))
                                            move-elements))))
             (cond
               ((and (not index) (not backwards))
                (on-move-click (car move-elements) nil)
                (cdr move-elements))
               ((not index)
                (reset)
                nil)
               ((< (incf index) (length move-elements))
                (let ((next (elt move-elements index)))
                  (on-move-click next nil)
                  (< (1+ index) (length move-elements))))
               (backwards
                (reset)
                move-elements))))

         (on-start (button)
           (reset))

         (on-end (button)
           (let ((moves (nreverse (dom:query-all dlg "input[name='move']"))))
             (on-move-click (car moves) nil)))

         (on-prev (button)
           (next-move t))

         (on-next (button)
           (next-move nil))

         (toggle-play (btn)
           (rotatef (dom:inner-text btn)
                    (dom:dataset btn :toggle))
           (dom:toggle-class btn "pressed"))

         (on-play (button)
           (when (next-move nil)
             (toggle-play button)
             (let ((timer))
               (dom:with-events (dlg
                                 ("keydown" :signal :play-keydown))
                 (labels
                     ((signal ()
                        (sl-thread:send thread :play-next))
                      (restart-timer ()
                        (clear-timeout timer)
                        (setf timer (set-timeout *autoplay-timeout* #'signal)))
                      (next ()
                        (if (next-move nil)
                            (restart-timer)
                            'play-done))
                      (stop ()
                        (clear-timeout timer)
                        'play-done)
                      (exit (&rest _)
                        (stop)
                        (throw 'exit-thread nil))
                      (action (btn event)
                        (cond
                          ((eq btn button)
                           (dom:prevent-default event)
                           (stop))
                          (t
                           (restart-timer)
                           (on-action btn event))))
                      (on-move (&rest args)
                        (restart-timer)
                        (apply #'on-move-click args))
                      (keydown (target event)
                        (labels ((notf-timeout ()
                                   (ymacs:signal-info (format nil "Speed: ~,2Fs"
                                                              (/ *autoplay-timeout* 1000))
                                                      :timeout 1000 :anchor button)))
                          (case (dom:key event)
                            ("Space"
                             (dom:prevent-default event)
                             (dom:stop-immediate-propagation event)
                             (stop))
                            ("0"
                             (setf *autoplay-timeout* 1000)
                             (notf-timeout))
                            (("+" "=")
                             (setf *autoplay-timeout* (/ *autoplay-timeout* 1.25))
                             (notf-timeout))
                            ("-"
                             (setf *autoplay-timeout* (* *autoplay-timeout* 1.25))
                             (notf-timeout))
                            (t
                             (when (on-keydown target event)
                               (restart-timer)))))))
                   (let ((receivers (make-hash
                                     :close          #'exit
                                     :play-keydown   #'keydown
                                     :play-next      #'next
                                     :action         #'action
                                     :move           #'on-move
                                     :animation-end  #'on-animation-end)))
                     (restart-timer)
                     (loop until (eq 'play-done (sl-thread:receive receivers)))
                     (toggle-play button)))))))

         (active-blink (el)
           (dom:add-class el "active")
           (clear-timeout (dom:dataset el :timer))
           (setf (dom:dataset el :timer)
                 (set-timeout 100 (lambda ()
                                    (dom:remove-class el "active")))))

         (on-keydown (target event)
           (case (dom:key event)
             (("Escape" "q")
              (dom:prevent-default event)
              (dom:close-dialog dlg))
             ("r"
              (dom:prevent-default event)
              (dom:close-dialog dlg)
              (display-game pgn))
             ("d"
              (when (dom:meta-key event)
                (ymacs:focus-editor)))
             (t
              (let ((btn (dom:query dlg #❰button[data-key~="❰(dom:key event)❱"]❱)))
                (when btn
                  (on-action btn event)
                  t)))))

         (on-fen (target)
           (if (dom:clipboard-write-text current-fen)
               (ymacs:signal-info "FEN copied" :timeout 1000 :anchor target)
               (ymacs:signal-info "Didn't work (permissions?)" :timeout 3000)))

         (on-action (el event)
           (active-blink el)
           (dom:prevent-default event)
           (dom:stop-immediate-propagation event)
           (ecase (dom:dataset el :action)
             ("reverse" (on-reverse el))
             ("start" (on-start el))
             ("prev" (on-prev el))
             ("next" (on-next el))
             ("end" (on-end el))
             ("fen" (on-fen el))
             ("play" (on-play el))))

         (coords-to-index (rel-x rel-y)
           (multiple-value-bind (board-x board-y board-width board-height)
               (dom:bounding-client-rect el-board)
             (declare (ignore board-x board-y))
             (let* ((col (floor (* 8 (/ rel-x board-width))))
                    (row (- 7 (floor (* 8 (/ rel-y board-height))))))
               (when (and (typep col '(integer 0 7))
                          (typep row '(integer 0 7)))
                 (q:board-index row col)))))

         (on-new-move (move san fen-before)
           (let* ((move-elements (dom:query-all dlg "input[name='move']"))
                  (index (position-if #'dom:checked move-elements))
                  (curr (if index (elt move-elements index)))
                  (el (if (and index (< index (1- (length move-elements))))
                          (elt move-elements (1+ index))
                          (car move-elements)))
                  (variant (when curr (dom:closest curr "._variant"))))
             (cond
               ((and el (string= current-fen (dom:dataset el :fen-after)))
                ;; the next move from the list has been manually played, so
                ;; just select it and stop here.
                (setf (dom:checked el) t)
                (return-from on-new-move nil))
               (variant
                ;; if we're inside an alternate variant, bulldoze
                ;; the rest of it.
                (dom:remove-after (dom:closest curr "label"))
                (dom:remove-after (dom:closest curr "._move"))
                (cond
                  ((q:move-white? move)
                   (let* ((html #x❰<div class='move _move'>\
                                     ❰(move-html move san fen-before current-fen)❱\
                                   </div>❱)
                          (el (dom:from-html html)))
                     (dom:insert-after (dom:closest curr "._move") el)
                     (setf (dom:checked (dom:query el "input[name='move']")) t)))
                  (t
                   (let* ((html (move-html move san fen-before current-fen))
                          (el (dom:from-html html)))
                     (dom:insert-after (dom:closest curr "label") el)
                     (setf (dom:checked (dom:query el "input[name='move']")) t)))))
               (t
                (let* ((html #x❰<div class='variant _variant'>\
                                  <div class='move _move'>\
                                    ❰(unless (q:move-white? move)
                                       #x❰<label class='white'>..</label>❱)❱\
                                    ❰(move-html move san fen-before current-fen)❱\
                                  </div>\
                                </div>❱)
                       (el (dom:from-html html)))
                  (if curr
                      (dom:insert-after (dom:closest curr "._move") el)
                      (dom:prepend-to el-moves el))
                  (setf (dom:checked (dom:query el "input[name='move']")) t))))))

         (on-piece-mousedown (piece event)
           (let* ((index (parse-integer (dom:dataset piece :index)))
                  (g (q:reset-from-fen (q:make-game) current-fen))
                  (all-moves (q:game-compute-moves g))
                  (moves (or (remove index all-moves :test-not #'eql :key #'q:move-from)
                             (return-from on-piece-mousedown nil)))
                  (reversed (dom:has-class el-board "reverse"))
                  (start-x (dom:client-x event))
                  (start-y (dom:client-y event))
                  (target-field nil))
             (dom:prevent-default event)
             (dom:stop-immediate-propagation event)
             (dom:add-class piece "dragging")
             (dom:with-events (dom:document
                               ("mousemove" :capture t :signal :drag-move)
                               ("mouseup" :capture t :signal :drag-done))
               (multiple-value-bind (board-x board-y board-width board-height)
                   (dom:bounding-client-rect el-board)
                 (multiple-value-bind (piece-x piece-y piece-width piece-height)
                     (dom:bounding-client-rect piece el-board)
                   (labels
                       ((on-move (target ev)
                          (let* ((diff-x (- (dom:client-x ev) start-x))
                                 (diff-y (- (dom:client-y ev) start-y))
                                 (drag-x (+ piece-x diff-x))
                                 (drag-y (+ piece-y diff-y)))
                            (when reversed
                              (setf drag-x (- board-width drag-x piece-width)
                                    drag-y (- board-height drag-y piece-height)))
                            (setf (dom:style piece :translate)
                                  (format nil "~Fpx ~Fpx" drag-x drag-y))
                            (let ((index (coords-to-index
                                          (+ drag-x (/ piece-width 2))
                                          (+ drag-y (/ piece-height 2)))))
                              (unless (eql index target-field)
                                (highlight-clear)
                                (cond
                                  ((member index moves :key #'q:move-to)
                                   (setf target-field index)
                                   (highlight-fields (list index) "target"))
                                  (t
                                   (setf target-field nil)))))))
                        (apply-move (move)
                          (dom:remove-class piece "dragging")
                          (setf (dom:style piece :translate) nil)
                          (let* ((san (let ((q:*unicode* t))
                                        (q:game-san g move all-moves)))
                                 (fen-before current-fen))
                            (q:game-move g move)
                            (setf current-fen (q:game-fen g)
                                  current-move move)
                            (setf (dom:dataset piece :index) target-field
                                  (dom:style piece :z-index) 10)
                            (morph-to-fen el-pieces current-fen)
                            (on-new-move move san fen-before)))
                        (on-done (target ev)
                          (unless target-field
                            (dom:remove-class piece "dragging")
                            (setf (dom:style piece :translate) nil)
                            (return-from on-done 'drag-done))
                          (let* ((moves (remove target-field moves :test-not #'= :key #'q:move-to)))
                            (cond
                              ((cdr moves)
                               (let ((move (select-promotion piece moves)))
                                 (if move
                                     (apply-move move)
                                     (progn
                                       (highlight-clear)
                                       (dom:remove-class piece "dragging")
                                       (setf (dom:style piece :translate) nil)))))
                              (t
                               (apply-move (car moves)))))
                          'drag-done))
                     (loop with drag-receivers = (make-hash
                                                  :drag-move #'on-move
                                                  :drag-done #'on-done)
                           until (eq 'drag-done (sl-thread:receive drag-receivers)))))))))

         (select-promotion (dragged-piece moves)
           (let* ((q:*unicode* nil)

                  ;; XXX: which one looks more readable, this:
                  (html #x❰<div class='promotions ❰(if (q:move-white? (car moves)) "white" "black")❱'>\
                             ❰(loop for move in moves strcat
                                    #x❰<div class='piece' data-move='❰move❱' \
                                            data-piece='❰move | q:move-promoted-piece | q:piece-char❱'>\
                                       </div>❱)❱\
                           </div>❱)

                  ;; XXX: or this: ?
                  ;; (html2 (format nil "<div class='promotions ~:[black~;white~]'>~{~
                  ;;                       <div class='piece' data-move='~D' data-piece='~C'></div>~
                  ;;                     ~}</div>"
                  ;;                (q:move-white? (car moves))
                  ;;                (loop for move in moves
                  ;;                      collect move
                  ;;                      collect (q:piece-char (q:move-promoted-piece move)))))

                  (cont (dom:from-html html)))
             (dom:append-to el-board cont)
             (dom:with-events (dlg
                               ("click" :selector ".promotions > .piece" :signal :promo-piece)
                               ("click" :signal :promo-quit)
                               ("keydown" :signal :promo-keydown))
               (let ((receivers
                      (make-hash
                       :close #'on-close
                       :action (lambda (btn event)
                                 (when (eql (dom:dataset btn :action) "reverse")
                                   (on-action btn event)))
                       :promo-piece (lambda (el event)
                                      (dom:stop-immediate-propagation event)
                                      (dom:prevent-default event)
                                      `(done-promo ,(parse-integer (dom:dataset el :move))))
                       :promo-keydown (lambda (_ event)
                                        (case (dom:key event)
                                          ("Escape" '(done-promo nil))
                                          (("q" "Q")
                                           `(done-promo ,(find-if #'q:is-queen? moves
                                                                  :key #'q:move-promoted-piece)))
                                          (("r" "R")
                                           `(done-promo ,(find-if #'q:is-rook? moves
                                                                  :key #'q:move-promoted-piece)))
                                          (("b" "B")
                                           `(done-promo ,(find-if #'q:is-bishop? moves
                                                                  :key #'q:move-promoted-piece)))
                                          (("k" "K")
                                           `(done-promo ,(find-if #'q:is-knight? moves
                                                                  :key #'q:move-promoted-piece)))))
                       :promo-quit (lambda (el event)
                                     ;; for some reason we immediately get a "click" on the dragged piece.
                                     ;; we must ignore that one.
                                     (unless (eq el dragged-piece)
                                       (dom:stop-immediate-propagation event)
                                       (dom:prevent-default event)
                                       '(done-promo nil))))))
                 (loop for result = (sl-thread:receive receivers)
                       do (when (and (consp result)
                                     (eq 'done-promo (car result)))
                            (dom:remove-element cont)
                            (return (cadr result)))))))))

      (reset)

      (labels
          ((main ()
             (%:%catch-all-errors)
             (sl-thread:without-interrupts
               (dom:with-events
                 (dlg
                  ("close" :signal :close)
                  ("click" :selector "[data-action]" :signal :action)
                  ("mousedown" :selector "._pieces > [data-piece]" :signal :piece-mousedown)
                  ("input" :selector "input[name='move']" :signal :move)
                  ("keydown" :signal :keydown)
                  ("transitionend" :signal :animation-end))
                 (catch 'exit-thread
                   (loop with receivers = (make-hash
                                           :close            #'on-close
                                           :action           #'on-action
                                           :move             #'on-move-click
                                           :animation-end    #'on-animation-end
                                           :keydown          #'on-keydown
                                           :piece-mousedown  #'on-piece-mousedown)
                         do (handler-case
                                (sl-thread:receive receivers)
                              (error (err)
                                (format *error-output* "!ERROR: ~A~%" err)))))
                 (format *error-output*
                         "Thread exit ~A~%"
                         (sl-thread:current-thread))))))

        (setf thread (sl-thread:make-thread #'main))))))

(defun get-header (pgn name &optional default)
  (let* ((headers (getf pgn :headers))
         (cell (assoc (string name) headers
                      :test #'string-equal)))
    (if cell
        (cdr cell)
        default)))

(defun piece-selector (index)
  #❰.piece[data-index="❰index❱"]:not(.fade-out, ._morph)❱)

(defun morph-to-fen (el-pieces fen)
  (let* ((q:*unicode* nil)
         (g (q:make-game))
         (board (q:game-board g)))
    (q:reset-from-fen g fen)

    ;; 1. pieces already in-place should stay so.
    (dom:do-query (el el-pieces ".piece[data-piece]:not(.fade-out)")
      (let ((index (parse-integer (dom:dataset el :index)))
            (piece (q:char-piece (svref (dom:dataset el :piece) 0))))
        (when (= piece (q:board-get board index))
          (q:board-set board index 0)
          (dom:add-class el "_morph"))))

    ;; 2. any non-zero board fields should now be resolved.
    (labels
        ((distance-to (row col)
           (lambda (el)
             (q:with-row-col ((parse-integer (dom:dataset el :index))
                              re ce)
               (let ((rd (- row re))
                     (cd (- col ce)))
                 (+ (* rd rd) (* cd cd)))))))
      (q:board-foreach
       board
       (lambda (piece row col index)
         (let* ((pchar (q:piece-char piece))
                (el (sort (dom:query-all
                           el-pieces
                           #❰.piece[data-piece="❰pchar❱"]:not(.fade-out, ._morph)❱)
                          #'<
                          :key (distance-to row col))))
           ;; 2.1. maybe the piece we want is somewhere..
           (cond
             (el
              (setf el (or (dolist (el el)
                             (let ((i (parse-integer (dom:dataset el :index))))
                               (cond
                                 ((q:is-pawn? piece)
                                  (when (= col (logand i 7))
                                    (return el)))
                                 ((q:is-bishop? piece)
                                  (let ((diff (abs (- i index))))
                                    (when (or (zerop (mod diff 15))
                                              (zerop (mod diff 17)))
                                      (return el)))))))
                           (car el)))
              (setf (dom:dataset el :index) index)
              (dom:add-class el "_morph"))
             (t
              ;; 2.2. not found, we need to invent it.
              (setf el (dom:from-html
                        #x❰<div class="piece _morph fade-out" \
                                data-index="❰index❱" \
                                data-piece="❰pchar❱"></div>❱))
              (dom:append-to el-pieces el)
              (dom:trigger-reflow el)
              (dom:remove-class el "fade-out")))))))

    ;; 3. any unused elements (not _morph) should disappear
    (dom:do-query (el el-pieces ".piece[data-piece]:not(.fade-out)")
      (cond
        ((dom:has-class el "_morph")
         (dom:remove-class el "_morph"))
        (t
         (dom:add-class el "fade-out"))))))

(defun make-layout (pgn)
  (let* ((game (getf pgn :game))
         (title (format nil #x❰<div><b>~A</b> [~A~A] - <b>~A</b> [~A~A] (~A)</div>❱
                        (esc (get-header pgn "White" "White"))
                        (esc (get-header pgn "WhiteElo" "?"))
                        (esc (get-header pgn "WhiteRatingDiff" ""))
                        (esc (get-header pgn "Black" "Black"))
                        (esc (get-header pgn "BlackElo" "?"))
                        (esc (get-header pgn "BlackRatingDiff" ""))
                        (esc (get-header pgn "Result" "*"))))
         (html #x❰
           <div class='layout'>
             <div class='cont-board'>
               <div class='board _board'>
                 ❰#.(loop for i across "abcdefgh" strcat
                          #x❰<div class="notation file file-❰i❱"></div>❱)❱
                 ❰#.(loop for i across "12345678" strcat
                          #x❰<div class="notation rank rank-❰i❱"></div>❱)❱
                 <div class='_pieces'></div>
               </div>
             </div>
             <div class='cont-ctrl'>
               <button data-action='reverse' data-key='ArrowUp' title='Reverse board'>↑↓</button>
               <div style='padding-left: 20px'></div>
               <button data-action='start' data-key='Home' title='Start position'>⏮</button>
               <button data-action='prev' data-key='ArrowLeft' title='Previous move'>❮</button>
               <button data-action='play' data-key='Space' title='Play' data-toggle='⏸'>▶</button>
               <button data-action='next' data-key='ArrowRight' title='Next move'>❯</button>
               <button data-action='end' data-key='End' title='Last position'>⏭</button>
               <div style='padding-left: 20px'></div>
               <button data-action='fen' data-key='F f C c' title='Copy FEN to clipboard'>F</button>
             </div>
             <div class='cont-list _cont-list'>
               <div class='event-info _info'></div>
               <form>❰pgn | moves-html❱</form>
             </div>
             <div class='cont-title _drag-dialog'>❰title❱</div>
           </div>❱)
         (node (dom:from-html html))
         (info (dom:query node "._info")))
    (labels ((add-info (name &key (label name) (trans nil))
               (let ((value (get-header pgn name)))
                 (when value
                   (when (regexp-test value #/^https?:\/\//)
                     (setf value
                           #x❰<a target='_blank' href='❰value | esc❱'>\
                                ❰value | esc❱\
                              </a>❱))
                   (when trans
                     (setf value (funcall trans value)))
                   (let ((el (dom:from-html
                              #x❰<span class='name'>❰label❱</span>\
                                 <span class='value'>❰value❱</span>❱)))
                     (dom:append-to info el))))))
      (add-info "Event")
      (add-info "Site")
      (add-info "Date"
                :trans (lambda (val)
                         (aif (get-header pgn "UTCTime")
                              (format nil "~A (~A)" val it)
                              val)))
      (add-info "White"
                :trans (lambda (val)
                         (aif (get-header pgn "WhiteElo")
                              (format nil "~A [~A~@[~A~]]" val it
                                      (get-header pgn "WhiteRatingDiff"))
                              val)))
      (add-info "Black"
                :trans (lambda (val)
                         (aif (get-header pgn "BlackElo")
                              (format nil "~A [~A~@[~A~]]" val it
                                      (get-header pgn "BlackRatingDiff"))
                              val)))
      (add-info "Result"
                :trans (lambda (val)
                         (case val
                           ("1-0" "white wins")
                           ("0-1" "black wins")
                           ("1/2-1/2" "draw")
                           (t val))))
      (add-info "Termination" :label "Term"
                :trans (lambda (val) (format nil "~A termination" val))))
    node))

(defun pieces-html (board)
  (with-output-to-string (output)
    (let ((q:*unicode* nil))
      (q:board-foreach
       board
       (lambda (piece row col index)
         (declare (ignore row col))
         (write-string #x❰<div class='piece' data-index='❰index❱' \
                               data-piece='❰piece | q:piece-char❱'></div>❱
                       output))))))

(defun move-html (move san fen-before fen-after)
  #x❰<label class='❰(if (q:move-white? move) "white" "black")❱'>\
       <input name='move' type='radio' \
              data-fen-before='❰fen-before❱' \
              data-fen-after='❰fen-after❱' \
              data-move='❰move❱' />\
       ❰(regexp-replace san #/[♟♞♚♝♜♛♙♘♔♗♖♕]/g
                        #x❰<span class='piece' data-piece='$&'></span>❱)❱\
     </label>❱)

(defun %moves-html (moves &key (index 0))
  (with-output-to-string (out)
    (let ((last-move nil)
          (has-wrapper nil))
      (labels
          ((index (index)
             (write-string #x❰<span class='index'>❰index❱.</span>❱ out))
           (wrap ()
             (unwrap)
             (setf has-wrapper t)
             (write-string #x❰<div class='move _move'>❱ out))
           (unwrap ()
             (when has-wrapper
               (write-string #x❰</div>❱ out)
               (setf has-wrapper nil))))
        (dolist (m moves)
          (cond
            ((eq :move (car m))
             (let ((san (getf m :san))
                   (fen-before (getf m :fen-before))
                   (fen-after (getf m :fen-after))
                   (move (getf m :move)))
               (setf last-move move)
               (cond
                 ((q:move-white? move)
                  (wrap)
                  (index (incf index))
                  (write-string (move-html move san fen-before fen-after) out))
                 (t
                  (unless has-wrapper
                    (wrap)
                    (index index)
                    (write-string #x❰<label class='white'>..</label>❱ out))
                  (write-string (move-html move san fen-before fen-after) out)
                  (unwrap)))))
            ((eq :variant (car m))
             (unwrap)
             (write-string #x❰<div class='variant _variant'>\
                                ❰(%moves-html (cdr m)
                                              :index (if (q:move-white? last-move)
                                                         (1- index)
                                                         index))❱\
                              </div>❱
                           out))))
        (unwrap)))))

(defun moves-html (pgn)
  #x❰<div class='moves-list _moves-list'>\
       ❰(%moves-html (getf pgn :moves))❱\
     </div>❱)

(defun test ()
  (display-game (sl-stream:open-url "examples/test.pgn")))

(defun lichess (&optional (user "vlbz"))
  (display-game (sl-stream:open-url (format nil "https://lichess.org/api/games/user/~A?max=1" user))))

(defun lichess-game (game-id)
  (display-game (sl-stream:open-url (format nil "https://lichess.org/game/export/~A" game-id))))

(defun lichess-test-json (&key (user "vlbz") (max 20))
  (let ((in
         (sl-stream:open-url (format nil "https://lichess.org/api/games/user/~A?max=~D&moves=0" user max)
                             :headers '(:accept "application/x-ndjson"))))
    (loop for line = (read-line in nil)
          while line do (format t "~A~%" line))))

(defun lichess-load-many (&key (user "vlbz") (max 20))
  (let ((in
         (sl-stream:open-url (format nil "https://lichess.org/api/games/user/~A?max=~D&moves=0" user max)
                             :headers '(:accept "application/x-ndjson"))))
    (loop for line = (read-line in nil)
          while line
          for data = (%:json-parse line)
          for id = (gethash "id" data)
          do (lichess-game id))))

(defun lichess-list-user-games (&key (user "vlbz") (count 20))
  (let* ((cont (dom:from-html "<div class='game-list'></div>"))
         (dlg (dom:make-dialog 500 600 :content cont)))
    ))

(defun make-pieces-css ()
  (with-output-to-string (out)
    (loop for row from 0 to 7 do
          (loop for col from 0 to 7
                for index = (q:board-index row col)
                do (format out "&[data-index='~D'] { translate: ~F% ~F% }~%"
                           index
                           (* col 100)
                           (* (- 7 row) 100))))))

(defun test-promo ()
  (display-game "1. e4 Nf6 2. e5 d5 3. exd6 Ne4 4. dxc7 Nxf2 5. c7d8q"))
