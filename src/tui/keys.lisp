;;;; keys.lisp --- input material: dialog search, keybinds, composer catalogs,
;;;; and paste normalization. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Pure material the shells consume:
;;;;   - dialog search   the tokenized, tiered fuzzy matcher every dialog
;;;;                     filters AND ranks through (matches scattered
;;;;                     subsequences and scores how well they matched)
;;;;   - keybinds        declarative default keymap resolved through user
;;;;                     config overrides
;;;;   - file catalog    the @-mention workspace walk (fixed skip list, no
;;;;                     .gitignore parsing)
;;;;   - frontmatter     the SKILL.md parser the import cell reads
;;;;   - paste collapse  normalization plus 10-line / 1000-char collapse bounds

(in-package #:nodecode.evolved)

;;; --- dialog search ---------------------------------------------------------
;;;
;;; A query is tokenized on blanks; every token must answer the row, over the
;;; fields the row exposes. A token answers a field in one of five tiers — the
;;; whole field, its prefix, a substring opening a word, a substring anywhere,
;;; a fuzzy subsequence — and the row's score is the sum of its tokens'.
;;;
;;; The score is a rank, not only a filter: SEARCH-SCORE says both whether a
;;; row survives (NIL, or a number) and where it belongs among the survivors.
;;; Within a tier it says nothing, deliberately — the caller sorts stably, so
;;; a list whose own order already means something (a session's recency, a
;;; provider's grouping) is lifted, never scrambled.

(defparameter *max-dialog-search-chars* 128
  "Bound on one dialog's search buffer.")

(defun search-separator-p (ch)
  "The word-boundary set: the punctuation names are built out of, so
`select-model', `select_model', `select model' and `select/model' all read
as the same two words."
  (member ch '(#\Space #\Tab #\Return #\Newline #\/ #\\ #\_ #\- #\. #\:)))

(defun search-word-start-p (text index)
  "Whether TEXT's character at INDEX opens a word: the first character, the
one after a separator, or the upper of a camelCase hump."
  (and (< index (length text))
       (or (zerop index)
           (search-separator-p (char text (1- index)))
           (and (upper-case-p (char text index))
                (not (upper-case-p (char text (1- index))))))))

(defun search-subsequence-p (needle haystack &key word-starts &aux (pos 0))
  "Whether NEEDLE's characters appear in HAYSTACK in order, case
insensitively — the fuzzy match itself."
  ;; Separators in NEEDLE are ignored,
  ;; so `select-model' and `selectmodel' ask the same question. WORD-STARTS
  ;; restricts every character to a word start, which is what lets an acronym
  ;; (`sm') answer `select-model' without letting it answer every string that
  ;; happens to carry an s somewhere before an m.
  (loop for ch across needle
        always (or (search-separator-p ch)
                   (loop for at from pos below (length haystack)
                         thereis (and (char-equal ch (char haystack at))
                                      (or (not word-starts) (search-word-start-p haystack at))
                                      (setf pos (1+ at)))))))

(defun search-lead-tier (needle field at)
  "The tier NEEDLE found AT FIELD's start earns: the whole field 5, its prefix 4."
  (and (eql at 0) (if (= (length needle) (length field)) 5 4)))

(defun search-score (search fields)
  "How well a row exposing FIELDS answers SEARCH — the number it ranks by,
or NIL when it does not answer at all: every query token must answer some
field, and one unmatched token rejects the row."
  ;; The row's score is the sum of its tokens', so a row answering a token
  ;; outright outranks one answering it by a scattered subsequence. A blank
  ;; query scores every row 0, which leaves the caller's own order untouched.
  ;; FIELDS are in priority order.
  (loop for token in (split-words search)
        for count below 16              ; the bound on tokens one query contributes
        ;; Four points a tier per field TOKEN answers, one less per earlier field.
        for scores = (loop for field in fields
                           for index from 0
                           for at = (search token field :test #'char-equal)
                           for tier = (cond
                                        ((zerop (length field)) nil)
                                        ((search-lead-tier token field at))
                                        (at (if (search-word-start-p field at) 3 2))
                                        ;; Then with separators dropped: `gpt5' finds "gpt-5".
                                        (t
                                         (let* ((bare (remove-if #'search-separator-p token))
                                                (plain (remove-if #'search-separator-p field))
                                                (bat (and (plusp (length bare))
                                                          (search bare plain :test #'char-equal))))
                                           (cond ((search-lead-tier bare plain bat))
                                                 ((search-subsequence-p token field
                                                                        :word-starts t)
                                                  3)
                                                 (bat 2)
                                                 ((search-subsequence-p token field) 1)))))
                           when tier collect (- (* 4 tier) index))
        unless scores return nil
        sum (reduce #'max scores)))

;;; --- keybinds -------------------------------------------------------------

(defstruct (key-chord (:constructor key-chord (code &key ctrl alt shift)))
  "One configured key: CODE is a character (letters stored lowercase) or a
key keyword (:enter :tab :escape :backspace :delete :up :down :left
:right :home :end :page-up :page-down)."
  code ctrl alt shift)

(nlk:access (chord key-chord))

;;; A label is a config spelling too: spellings are matched ignoring case.
(defparameter +key-names+
  '((:enter "Enter") (:tab "Tab") (:escape "Esc" "escape")
    (:backspace "Backspace") (:delete "Delete" "del") (:insert "Insert" "ins")
    (:up "Up") (:down "Down") (:left "Left") (:right "Right") (#\Space "Space")
    (:page-up "PgUp" "pageup")
    (:page-down "PgDn" "pagedown" "pgdown")
    (:home "Home") (:end "End")
    (:f1 "F1") (:f2 "F2") (:f3 "F3") (:f4 "F4") (:f5 "F5") (:f6 "F6") (:f7 "F7") (:f8 "F8")
    (:f9 "F9") (:f10 "F10") (:f11 "F11") (:f12 "F12"))
  "The named keys: (CODE LABEL . CONFIG-SPELLINGS), including paging/home/end
names that actions
bind, with the label writeKeySpecLabel prints for each.")

(defun parse-key-chord (text &aux (trimmed (nlk:trimmed (or text ""))) ctrl alt shift code)
  "Parse a `+`-joined key chord: modifier parts (ctrl/alt/shift; mod = ctrl)
around one key part."
  ;; "none" disables the action (returns :none); malformed input returns NIL.
  ;; Supports named keys including pgup/pgdn/home/end.
  (cond
    ((string-equal trimmed "none") :none)
    (t
     (dolist (raw (uiop:split-string trimmed :separator "+"))
       (let ((part (string-trim '(#\Space #\Tab) raw)))
         (cond
           ((member part '("ctrl" "mod") :test #'string-equal) (setf ctrl t))
           ((string-equal part "alt") (setf alt t))
           ((string-equal part "shift") (setf shift t))
           ((null code)
            (setf code (or (car (find-if (lambda (row) (member part (cdr row) :test #'string-equal))
                                         +key-names+))
                           (and (= 1 (length part)) (char-downcase (char part 0)))
                           (return-from parse-key-chord nil))))
           (t (return-from parse-key-chord nil)))))
     (when code
       (key-chord code :ctrl ctrl :alt alt :shift shift)))))

(defparameter +hint-arrow-keys+ '(("←" . :left) ("→" . :right) ("↑" . :up) ("↓" . :down))
  "The arrow glyphs a key hint names an arrow key by.")

(defun hint-key-press (label &aux (label (nlk:trimmed (or label ""))))
  "The key press the key hint LABEL names -- `esc', `enter', `ctrl+f', `→',
a lowercase letter -- as a fresh message, the one a terminal sends for it;
NIL for a label naming no single key: `↑↓', `up/down', `type', prose."
  ;; A click on a key's hint is that key (DIALOG-PANEL-ROWS, PAINT-KEYS). A
  ;; hint is written in lowercase, so a capital -- the first word of a
  ;; sentence a dialog says there instead -- names no key.
  (let ((chord (if-let (arrow (cdr (assoc label +hint-arrow-keys+ :test #'string=)))
                 (key-chord arrow)
                 (and (string= label (string-downcase label)) (parse-key-chord label)))))
    (when (and (key-chord-p chord)
               (or (keywordp chord.code) (standard-char-p chord.code)))
      (nlt:make-key-press-msg
       :code chord.code
       :mod (logior (if chord.ctrl nlt:+mod-ctrl+ 0) (if chord.alt nlt:+mod-alt+ 0)
                    (if chord.shift nlt:+mod-shift+ 0))
       :text (if (and (characterp chord.code) (not chord.ctrl) (not chord.alt))
                 (string chord.code)
                 "")))))

(defun hint-key-label-p (word)
  "Whether WORD, a key hint's first word, is a cap's: one key HINT-KEY-PRESS
knows, a run of arrow glyphs (`↑↓', `←→'), those joined by `/' (`up/down',
`del/ctrl+x'), or `type', the letters a search reads -- the caps a sheet
names too (PAINT-KEYS)."
  ;; Broader than HINT-KEY-PRESS, which answers one key: a cap may name a
  ;; pair, and only a cap naming one key is a click target.
  (flet ((key-p (part)
           (and (plusp (length part))
                (or (every (lambda (char) (assoc (string char) +hint-arrow-keys+ :test #'string=))
                           part)
                    (and (hint-key-press part) t)))))
    (or (equal word "type")
        (every #'key-p (uiop:split-string (or word "") :separator "/")))))

;;; One row per action the shells dispatch.
(defparameter *keybind-actions*
  '((:quit "Quit" ("ctrl+q" "ctrl+d"))
    (:submit "Submit message" ("enter"))
    ;; Tab is deliberately double-booked: submit-turn-queue wins only while
    ;; a turn runs - the gateway shell checks it ahead of accept-suggestion.
    (:submit-turn-queue "Submit turn-queue message" ("tab"))
    (:insert-newline "Insert newline" ("shift+enter" "alt+enter" "ctrl+j"))
    (:accept-suggestion "Accept suggestion" ("tab"))
    (:history-previous "Previous prompt / suggestion" ("up"))
    (:history-next "Next prompt / suggestion" ("down"))
    ;; Up/Down walk the prompt ring one entry at a time; this opens the whole
    ;; ring in a dialog. Ctrl+R is free (Ctrl+P is the palette, Ctrl+O the
    ;; tool cards, Ctrl+F the dialog height) and is the history chord an
    ;; operator already has in their fingers.
    (:history-dialog "Browse every past prompt" ("ctrl+r"))
    ;; Opens or closes the /sessions picker. Ctrl+S is unowned in both
    ;; dispatch ladders (the base update and the gateway shell's), and raw mode
    ;; clears IXON (term/terminal.lisp), so the terminal never eats it as the XOFF
    ;; flow-control character.
    (:sessions-dialog "Open or close the sessions picker" ("ctrl+s"))
    ;; F2 is the rename key file managers taught, and free: a picker's typing
    ;; is its search, so a letter cannot open the name field.
    (:rename "Rename the highlighted session in the sessions picker" ("f2"))
    (:toggle-viewport "Switch Developer / Standard viewport" ("ctrl+o"))
    ;; Ctrl+F while a dialog is open: the docked panel takes every row the
    ;; window can give it (TOGGLE-DIALOG-FULLSCREEN).
    (:toggle-dialog-fullscreen "Expand dialog to full height" ("ctrl+f"))
    (:page-up "Scroll transcript up" ("pgup"))
    (:page-down "Scroll transcript down" ("pgdn"))
    (:scroll-home "Jump to transcript top" ("home"))
    (:scroll-end "Jump to transcript bottom" ("end"))
    (:help "Open keyboard help" ("?"))
    ;; Ctrl+P on an empty composer inserts "/" - the command palette IS the
    ;; slash dropdown under another binding.
    (:open-command-palette "Open command palette" ("ctrl+p"))
    ;; Image paste is a regular bound action so it needs no separate fixed row.
    (:paste-image "Paste image from clipboard" ("ctrl+v" "ctrl+alt+v"))
    (:copy-selection "Copy selection" ("ctrl+shift+c"))
    ;; Ctrl+Y marks the transcript from the keyboard (TRANSCRIPT-SELECT-KEY):
    ;; y is the copy key of vi, tmux's copy mode and Codex's select mode. The
    ;; composer's yank shares the chord and wins it while the kill ring holds
    ;; something to paste (frame.lisp).
    (:select-transcript "Select transcript text with the keyboard" ("ctrl+y")))
  "The declarative default keymap: (ACTION LABEL DEFAULT-CHORD-STRINGS).")

;;; The composer's editing actions, in the same table shape and the same
;;; override document: what EDITOR-HANDLE-KEY used to test as a literal, so a
;;; move or a delete is rebindable. The ids are pi's tui.editor.* set under a
;;; nodecode name, and the defaults are the chords that set gives an operator's
;;; fingers — which is why Home/End here mean the line, not the transcript:
;;; the shell reads its own scroll-home/scroll-end only while the composer is
;;; empty, so both reach their surface.
;;;
;;; Two families the Zig port never had are here because the keymap made them
;;; cheap to expose: the kill ring (Ctrl+K and Ctrl+U always killed; now the
;;; text they took can be yanked back) and undo.
(defparameter *editor-actions*
  '((:editor-cursor-up "Move cursor up a row" ("up"))
    (:editor-cursor-down "Move cursor down a row" ("down"))
    (:editor-cursor-left "Move cursor left" ("left" "ctrl+b"))
    (:editor-cursor-right "Move cursor right" ("right" "ctrl+f"))
    (:editor-cursor-word-left "Move cursor a word left" ("alt+left" "ctrl+left" "alt+b"))
    (:editor-cursor-word-right "Move cursor a word right" ("alt+right" "ctrl+right" "alt+f"))
    (:editor-cursor-line-start "Move to line start" ("home" "ctrl+a"))
    (:editor-cursor-line-end "Move to line end" ("end" "ctrl+e"))
    (:editor-cursor-doc-start "Move to the start of the message" ("ctrl+home"))
    (:editor-cursor-doc-end "Move to the end of the message" ("ctrl+end"))
    (:editor-delete-char-backward "Delete character backward" ("backspace"))
    (:editor-delete-char-forward "Delete character forward" ("delete" "ctrl+d"))
    ;; Alt+Backspace and Ctrl+Delete are the spellings a terminal sends for the
    ;; same gesture on either side of the Alt/Mod split; both are the port's.
    (:editor-delete-word-backward "Delete word backward"
     ("ctrl+w" "alt+backspace" "ctrl+backspace"))
    (:editor-delete-word-forward "Delete word forward"
     ("alt+d" "alt+delete" "ctrl+delete"))
    (:editor-delete-to-line-start "Delete to line start" ("ctrl+u"))
    (:editor-delete-to-line-end "Delete to line end" ("ctrl+k"))
    (:editor-transpose-chars "Transpose the characters around the cursor" ("ctrl+t"))
    (:editor-capitalize-word "Capitalize the word after the cursor" ("alt+c"))
    (:editor-lowercase-word "Lowercase the word after the cursor" ("alt+l"))
    (:editor-uppercase-word "Uppercase the word after the cursor" ("alt+u"))
    (:editor-yank "Paste the last killed text" ("ctrl+y"))
    (:editor-yank-pop "Cycle to an older kill" ("alt+y"))
    ;; Ctrl+_ is the byte a terminal sends for Ctrl+- without the kitty
    ;; protocol (0x1F), so both spellings name the one gesture there.
    (:editor-undo "Undo the last edit" ("ctrl+-" "ctrl+_")))
  "The composer's default keymap: (ACTION LABEL DEFAULT-CHORD-STRINGS).")

(defun keybind-action-entries ()
  "Every action row in force, the shell's before the composer's."
  (append *keybind-actions* *editor-actions*))

(define-startup-parameter *keybinds-path*
  (home "keybinds.json")
  "Where user keybind overrides live: a JSON object of action name (snake
case, e.g. \"toggle_viewport\" or \"editor_cursor_line_end\") to one
config chord string or to an array of them — pi's keybindings.json shape. An
empty array unbinds the action, as does \"none\". A key that is a slash line
(\"/codeblocks\") binds the line; any other name no table knows is reported by
/hotkeys. NIL disables overrides; tests bind.")

(defun keybind-normalized-name (name)
  "NAME in the document's spelling: lower case, snake case. The tables spell
SUBMIT-TURN-QUEUE as `submit_turn_queue', but the same action reads as
`editor-undo' everywhere an operator meets it — /hotkeys, a notice, this
manual — so a document writing either is a document naming the action."
  (substitute #\_ #\- (string-downcase (or name ""))))

(defun keybind-action-name (action)
  "ACTION's spelling in the override document: its name in snake case."
  (keybind-normalized-name (symbol-name action)))

(defun keybind-entry-name (entry)
  "ENTRY's name in the document — an ACTION's snake case, or the name an
unknown entry spelled."
  (if (keywordp entry) (keybind-action-name entry) entry))

(defun keybind-line-p (entry)
  "Whether ENTRY, a name of the document, is a slash line and not an action."
  (and (stringp entry) (eql 0 (position #\/ entry))))

(defun parse-key-spec (spec)
  "The chords SPEC configures: one config string, or a JSON array of them.
`:none for an empty array, or a \"none\" among them — the action unbinds —
and NIL when nothing in SPEC parses, which leaves the defaults standing (the
Zig fromConfigEntries skip-on-parse-failure rule)."
  ;; pi takes a list of combos for one action and an empty list for no key at
  ;; all; the Zig shape took one string and the word "none". Both read here —
  ;; and an empty array has to say :none out loud, since nothing in it parses.
  (cond
    ((stringp spec)
     (let ((chord (parse-key-chord spec)))
       (cond ((eq chord :none) :none)
             ((key-chord-p chord) (list chord)))))
    ((and (vectorp spec) (zerop (length spec))) :none)
    ((vectorp spec)
     (let ((texts (coerce spec 'list)))
       (when (every #'stringp texts)
         (if (some (lambda (text) (eq :none (parse-key-chord text))) texts)
             :none
             (let ((chords (remove-if-not #'key-chord-p (mapcar #'parse-key-chord texts))))
               (and chords chords))))))))

(defun load-keybind-overrides (&aux (path *keybinds-path*))
  "The persisted override document as an alist (ACTION . SPEC), SPEC a config
chord string or a JSON array of them, sorted by name. A key that is a slash
line (\"/codeblocks\") rides along as (LINE . SPEC)."
  ;; Unreadable state is ignored: keybinds are convenience, never worth
  ;; refusing the shell over. A name the tables do not know rides along as
  ;; itself, so a typo can be reported (KEYBIND-PROBLEMS) instead of vanishing.
  (when path
    (with-handlers ((error () nil))
      (let ((document (nlk:decode-json (nlk:read-text path))))
        (when (hash-table-p document)
          (let ((known (make-hash-table :test #'equal))
                (rows '()))
            (loop for (action) in (keybind-action-entries)
                  do (setf (gethash (keybind-action-name action) known) action))
            (maphash (lambda (name spec)
                       ;; Either spelling names the action: `editor-undo' and
                       ;; `editor_undo' are one entry to the tables.
                       (push (cons (or (gethash (keybind-normalized-name name) known)
                                       (nlk:trimmed name))
                                  spec)
                             rows))
                     document)
            (sort rows (lambda (a b)
                         (string-lessp (keybind-entry-name (car a))
                                       (keybind-entry-name (car b)))))))))))

(defparameter +keybind-source-key+ :keybind-source
  "The entry a resolved keymap files its own KEYBINDS-STAMP under — never an
action name, so no reader of a chord can meet it. It is how a reader tells
whether that keymap still speaks for the tables and the document now in
force, which is what makes a keybind row defined into a running image, or a
keybinds.json just edited, reach the keyboard at the next keystroke instead
of a relaunch (REFRESH-MODEL-KEYMAP). A keymap whose stamp already matches is
the caller's own — a test, a cell — and is left alone.")

(defparameter +keybind-slash-key+ :keybind-slash-lines
  "The entry RESOLVE-KEYBINDS files the slash-line bindings under: a list of
(KEY-CHORD . LINE), never an action name.")

(defun keybind-slash-lines (keymap)
  "KEYMAP's slash-line bindings, (KEY-CHORD . LINE) sorted by line."
  (gethash +keybind-slash-key+ keymap))

(defun function-key-p (code)
  "Whether CODE is one of F1-F12, a key no typing makes."
  (and (member code +key-names+ :key #'car)
       (keywordp code)
       (char= #\F (char (symbol-name code) 0))
       (every #'digit-char-p (subseq (symbol-name code) 1))))

(defun key-chords-overlap-p (a b)
  "Whether one key press could match both chords A and B."
  ;; KEY-CHORD-MATCHES-P lets a letter's case stand in for shift, so a
  ;; letter chord with shift and one without both answer a capital. A
  ;; capital comes only without ctrl (ESC Y for alt+shift+y): a terminal
  ;; sends ctrl+shift+y as the control code ctrl+y is, or, under the kitty
  ;; protocol the shell asks for, as y with ctrl and shift. So with ctrl
  ;; the shift decides, as it does for every key that is not a letter.
  (flet ((same (reader) (eq (not (funcall reader a)) (not (funcall reader b)))))
    (let ((code (key-chord-code a)) (other (key-chord-code b)))
      (and (same #'key-chord-ctrl) (same #'key-chord-alt)
           (if (characterp code)
               (and (characterp other) (char-equal code other)
                    (or (and (alpha-char-p code) (not (key-chord-ctrl a)))
                        (same #'key-chord-shift)))
               (and (eq code other) (same #'key-chord-shift)))))))

(defun resolve-keybinds (&optional (overrides (load-keybind-overrides)))
  "The resolved keymap: ACTION -> list of KEY-CHORD, and the slash-line
bindings under +KEYBIND-SLASH-KEY+."
  ;; An override replaces every default chord for its action; "none" or `[]'
  ;; unbinds it; a spec nothing parses keeps the defaults. An entry naming
  ;; neither an action nor a slash line configures nothing.
  (let ((keymap (make-hash-table :test #'eq)))
    (loop for (action nil defaults) in (keybind-action-entries)
          do (setf (gethash action keymap)
                   (remove-if-not #'key-chord-p (mapcar #'parse-key-chord defaults))))
    (loop for (action . spec) in overrides
          for chords = (parse-key-spec spec)
          when (keywordp action)
            do (cond ((eq chords :none) (setf (gethash action keymap) '()))
                     (chords (setf (gethash action keymap) chords))))
    ;; A slash line binds only a chord that parses, that typing does not make,
    ;; and that no action holds once the overrides are in: a built-in action
    ;; wins its chord, so a binding never takes a key the shell already
    ;; answers to, and the binding is read ahead of the editor, so a chord
    ;; without ctrl or alt would take a key from the draft.
    (setf (gethash +keybind-slash-key+ keymap)
          (loop for (line . spec) in overrides
                for chords = (and (keybind-line-p line) (parse-key-spec spec))
                when (consp chords)
                  nconc (loop for chord in chords
                              when (and (or chord.ctrl chord.alt (function-key-p chord.code))
                                        (loop for (action) in *keybind-actions*
                                              never (find chord (gethash action keymap)
                                                          :test #'key-chords-overlap-p)))
                                collect (cons chord line))))
    (setf (gethash +keybind-source-key+ keymap) (keybinds-stamp))
    keymap))

(defun key-chord-canonical (chord)
  "CHORD as a value two equal gestures share: a letter's case stands in for
shift (KEYBIND-MATCHES-P's rule), so Alt+A and Alt+Shift+A are one chord."
  (list (if (and (characterp chord.code) (alpha-char-p chord.code))
            (char-downcase chord.code)
            chord.code)
        (and chord.ctrl t) (and chord.alt t) (and chord.shift t)))

(defparameter +keybind-intended-shares+
  '((:submit-turn-queue . :accept-suggestion))
  "The pairs one table binds to one chord on purpose: the shell's ladder reads
Tab by context (it queues only while a turn runs), so a shared chord there is
the design, not a mistake.")

(defun keybind-intended-share-p (first-action second-action)
  "Whether the two actions share a chord by design."
  (flet ((row-p (row) (and (eq (car row) first-action) (eq (cdr row) second-action))))
    (or (some #'row-p +keybind-intended-shares+)
        (some (lambda (row) (and (eq (car row) second-action) (eq (cdr row) first-action)))
              +keybind-intended-shares+))))

(defun keybind-conflicts (keymap)
  "The chords KEYMAP binds to two actions of one table: an override may make a
clash its table has no precedence for, so the earlier row is all that fires.
=> (FIRST-ACTION SECOND-ACTION CHORD-LABEL), shell clashes then composer ones.
The two tables may share a chord freely — which table reads a key is the
ladder's business, not the keymap's."
  (loop for table in (list *keybind-actions* *editor-actions*)
        nconc (let ((owner (make-hash-table :test #'equal))
                    (clashes '()))
                (dolist (row table (nreverse clashes))
                  (dolist (chord (gethash (first row) keymap))
                    (let ((other (gethash (key-chord-canonical chord) owner)))
                      (when (and other
                                 (not (eq other (first row)))
                                 (not (keybind-intended-share-p other (first row))))
                        (push (list other (first row) (key-chord-label chord)) clashes))
                      (setf (gethash (key-chord-canonical chord) owner) (first row))))))))

(defun keybind-problems (&optional (overrides (load-keybind-overrides)))
  "What the override document says the keymap cannot honour: a name no table
knows, a spec whose every chord fails to parse. => (NAME REASON) rows."
  (loop for (entry . spec) in overrides
        if (not (or (keywordp entry) (keybind-line-p entry)))
          collect (list entry "no such action")
        else when (null (parse-key-spec spec))
          collect (list (keybind-entry-name entry) "no key parses")))

(defun keybind-document-stamp (path)
  "What the document at PATH looked like: its write date and its size. The
write date alone is a whole second, and a script editing keybinds.json twice
inside one second would leave the keymap reading the first version."
  (when path
    (ignore-errors
      (list (file-write-date path)
            (with-open-file (in path :element-type '(unsigned-byte 8))
              (file-length in))))))

(defun keybinds-stamp ()
  "What a resolved keymap is a function of: the two action tables in force and
the override document's stamp — so an edited keybinds.json, or a keybind row
defined into a running image, lands at the next keystroke."
  (list *keybind-actions* *editor-actions* *keybinds-path*
        (keybind-document-stamp *keybinds-path*)))

(defvar *resolved-keybinds* nil
  "The (STAMP . KEYMAP) the tables and the document last resolved to.")

(defun resolved-keybinds (&optional (stamp (keybinds-stamp)))
  "KEYMAP for the action tables and override document now in force, re-resolved
only when one of them changed: a keystroke pays one EQUAL, not a resolve."
  (if (and *resolved-keybinds* (equal (car *resolved-keybinds*) stamp))
      (cdr *resolved-keybinds*)
      (let ((keymap (resolve-keybinds)))
        (setf *resolved-keybinds* (cons stamp keymap))
        keymap)))

;;; Input decoder conventions for the chord table above: 0x09 arrives as Tab
;;; and 0x0D as Enter with no modifiers (a legacy
;;; terminal cannot say Ctrl+Enter, so the ctrl bit on those bytes would be
;;; an encoding artifact), 0x08 keeps its ctrl bit (a real gesture, distinct
;;; from DEL), and 0x0A is Ctrl+J — Enter sends CR in raw mode, so an LF can
;;; only be that chord, which is the whole point of the "ctrl+j" default.
;;; Where the terminal honours SHELL-VIEW's kitty disambiguation (CSI >1u)
;;; every chord arrives fully modified; a kitty-reported Ctrl+Enter keeps
;;; its ctrl bit and matches no default.

(defun key-chord-matches-p (chord code mod &aux (spec-code chord.code))
  "Whether the pressed CODE+MOD is CHORD."
  (flet ((agrees (bit flag) (eq (not (nlt:mod-contains mod bit)) (not flag))))
    (let ((shifted (agrees nlt:+mod-shift+ chord.shift)))
      (and (agrees nlt:+mod-ctrl+ chord.ctrl)
           (agrees nlt:+mod-alt+ chord.alt)
           ;; A letter's case stands in for shift either way.
           (if (characterp spec-code)
               (and (characterp code) (char-equal spec-code code)
                    (or (not (alpha-char-p code)) (upper-case-p code) shifted))
               (and (eq spec-code code) shifted))))))

(defun keybind-matches-p (keymap action code mod)
  "Whether the pressed key dispatches ACTION under KEYMAP."
  (some (lambda (chord) (key-chord-matches-p chord code mod))
        (gethash action keymap)))

(defun keybind-slash-line (keymap code mod)
  "The slash line KEYMAP binds to the pressed CODE+MOD, else NIL."
  (cdr (find-if (lambda (chord) (key-chord-matches-p chord code mod))
                (keybind-slash-lines keymap) :key #'car)))

(defun key-chord-label (chord &aux (code chord.code)
                                   (row (assoc code +key-names+)))
  "Display label for a key chord: Ctrl+Alt+Shift prefixes then
the base key name."
  (format nil "~:[~;Ctrl+~]~:[~;Alt+~]~:[~;Shift+~]~a"
          chord.ctrl chord.alt chord.shift
          (cond (row (second row))
                ((characterp code) (string (char-upcase code)))
                (t (string-capitalize (symbol-name code))))))

(defun keybind-line-label (keymap line)
  "Every chord KEYMAP binds to the slash LINE itself joined with \" / \", or
NIL when no key runs it (KEYBIND-SLASH-LINES)."
  (when-let (chords (loop for (chord . bound) in (keybind-slash-lines keymap)
                          when (equal bound line) collect chord))
    (format nil "~{~a~^ / ~}" (mapcar #'key-chord-label chords))))

(defun keybind-chords-label (keymap action &key (unbound "Unbound"))
  "Every bound chord for ACTION joined with \" / \" — the help dialog's key
column."
  ;; UNBOUND is what an action with no chord answers; NIL asks for a
  ;; deliberately empty answer instead, which is what a surface that shows a
  ;; chord only when there is one (the / dropdown's hotkey lane) means by a
  ;; command 'having' a hotkey.
  (if-let (chords (gethash action keymap))
    (format nil "~{~a~^ / ~}" (mapcar #'key-chord-label chords))
    unbound))

;;; --- workspace file catalog ------------------------------------------------

(defun file-catalog-skip-name-p (name)
  "Hidden entries and fixed build/vendor directories skipped by the workspace
walk (no .gitignore parsing - the skip list is the filter)."
  (or (zerop (length name))
      (char= (char name 0) #\.)
      (member name '("bazel-bin" "bazel-out" "bazel-testlogs" "node_modules"
                     "target" "zig-cache" "zig-out")
              :test #'string=)))

(defparameter *file-catalog-max-entries* 2048
  "The most workspace files the @ catalog holds.")

(defun workspace-file-catalog (root &key (max-entries *file-catalog-max-entries*) (max-depth 10)
                                    &aux (entries '()) (count 0))
  "Relative paths of the workspace files @-mentions complete against:
hidden and vendored names skipped, depth and entry bounded, sorted
case-insensitively."
  ;; Breadth first, a folder's files before the folders under it: a bound that
  ;; cuts the walk short drops the deepest files, never one beside the
  ;; operator. The depth-first walk this replaced spent the whole bound inside
  ;; the first deep folder and left the workspace's own top files out.
  ;; LEVEL is one depth's folders as (DIR . RELATIVE), RELATIVE NIL at the root.
  (flet ((entry (relative name) (format nil "~@[~a/~]~a" relative name)))
    (loop with level = (list (cons (uiop:ensure-directory-pathname root) nil))
          for depth from 0 to max-depth
          while level
          do (let ((next '()))
               (loop for (dir . relative) in level
                     do (dolist (path (ignore-errors (uiop:directory-files dir)))
                          (let ((name (nlk:folder-name path)))
                            (cond ((>= count max-entries) (return-from workspace-file-catalog
                                                            (sort entries #'string-lessp)))
                                  ((file-catalog-skip-name-p name))
                                  (t (push (entry relative name) entries) (incf count)))))
                        (when (< depth max-depth)
                          (dolist (sub (ignore-errors (uiop:subdirectories dir)))
                            (let ((name (nlk:folder-name sub)))
                              (unless (file-catalog-skip-name-p name)
                                (push (cons sub (entry relative name)) next))))))
               (setf level (nreverse next)))))
  (sort entries #'string-lessp))

(defparameter *path-listing-max-entries* 4096
  "The most entries one folder's listing keeps for an @ path token.")

(defun path-listing (folder &aux (entries '()) (count 0))
  "FOLDER's own entries for an @ path token (`@~/', `@../', `@/'), one level
and no skip list, as (NAME . FOLDERP) sorted case-insensitively: hidden names
are kept, since the typed name decides whether they show. Bounded by
*PATH-LISTING-MAX-ENTRIES*; NIL when FOLDER cannot be read."
  ;; A missing or unreadable folder is what a half-typed path names on most
  ;; keystrokes, so it answers no rows rather than an error toast.
  (flet ((take (paths folderp)
           (dolist (path paths)
             (when (>= count *path-listing-max-entries*) (return))
             (push (cons (nlk:folder-name path) folderp) entries)
             (incf count))))
    (take (ignore-errors (uiop:subdirectories folder)) t)
    (take (ignore-errors (uiop:directory-files folder)) nil))
  (sort entries #'string-lessp :key #'car))

;;; --- SKILL.md frontmatter --------------------------------------------------
;;; The import cell reads another harness's SKILL.md name and description
;;; through this one parser.

(defun frontmatter-block (text &aux (length (length text)))
  "(LINES . BODY): the lines between TEXT's leading `---' line and the next
one, each without the CR before its LF, and the text after that line; NIL
when TEXT opens with no such block."
  ;; Only the block is split: without this, the whole text would be split twice
  ;; for every memory file of a home to learn whether it opened with one.
  (flet ((line-end (start) (or (position #\Newline text :start start) length))
         (line (start end)
           (subseq text start (if (and (< end length) (> end start)
                                       (char= #\Return (char text (1- end))))
                                  (1- end)
                                  end))))
    (let ((opening (line-end 0)))
      (when (and (< opening length) (string= "---" (nlk:trimmed (line 0 opening))))
        (loop with lines = '()
              for start = (1+ opening) then (1+ end)
              for end = (line-end start)
              for line = (line start end)
              when (string= "---" (nlk:trimmed line))
                return (cons (nreverse lines) (subseq text (min length (1+ end))))
              do (push line lines)
              until (= end length))))))

(defun frontmatter-field (lines dotted-key)
  "The raw value of DOTTED-KEY (\"name\" or \"metadata.short-description\")
across LINES, with `#` comments stripped and one level of section nesting
tracked; a block scalar value reads as its joined
lines."
  (let* ((dot (position #\. dotted-key))
         (want-section (and dot (subseq dotted-key 0 dot)))
         (want-key (if dot (subseq dotted-key (1+ dot)) dotted-key))
         (section ""))
    (loop for (raw . rest) on lines
          for line = (nlk:trimmed (subseq raw 0 (or (position #\# raw) (length raw))))
          for colon = (position #\: line)
          do (cond
               ((zerop (length line)))
               ((char= (char line (1- (length line))) #\:)
                (setf section (nlk:trimmed (subseq line 0 (1- (length line))))))
               ((and colon
                     (string-equal (string-trim '(#\Space #\Tab) (subseq line 0 colon)) want-key)
                     (or (null want-section)
                         (string-equal section want-section)))
                (let* ((value (string-trim '(#\Space #\Tab #\" #\') (subseq line (1+ colon))))
                       ;; A YAML block scalar: the lines indented under its key, space-joined.
                       (text (if (member value '("|" ">" "|-" ">-" "|+" ">+") :test #'string=)
                                 (format nil "~{~a~^ ~}"
                                         (loop for next in rest
                                               for trimmed = (nlk:trimmed next)
                                               while (or (zerop (length trimmed))
                                                         (member (char next 0)
                                                                 '(#\Space #\Tab)))
                                               when (plusp (length trimmed)) collect trimmed))
                                 value)))
                  (when (plusp (length text))
                    (return text))))))))

(defun parse-skill-frontmatter (text)
  "=> (values NAME DESCRIPTION) from SKILL.md frontmatter, or NIL."
  ;; The description resolves through the frontmatter fallback chain.
  (when-let (lines (car (frontmatter-block text)))
    (let ((name (one-line (frontmatter-field lines "name")))
          (description
            (one-line
             (or (frontmatter-field lines "metadata.short-description")
                 (frontmatter-field lines "short-description")
                 (frontmatter-field lines "description")))))
      (when (and (<= 1 (length name) 64) (<= 1 (length description) 1024))
        (values name description)))))

;;; --- paste normalization ---------------------------------------------------

(defparameter *paste-collapse-max-lines* 10
  "Maximum pasted lines before collapsing to a [Paste #N] marker.")

(defparameter *paste-collapse-max-chars* 1000
  "Maximum pasted characters before collapsing to a [Paste #N] marker.")

(defun pictured-text (text)
  "TEXT as the composer takes it in: CR and CRLF collapse to LF, and every
other control codepoint becomes its Control Picture; its blanks stay."
  ;; The editor wraps at the renderer's widths — an ESC sequence at zero
  ;; columns — while the composer row paints through the display authority at
  ;; one column per control, so a raw control would overflow the box on a
  ;; full line. Pictured here, it wraps, paints, and reaches the model as the
  ;; one visible thing the operator saw in the box.
  (map 'string (lambda (ch) (if (char= ch #\Newline) ch (display-glyph ch)))
       (ppcre:regex-replace-all "\\r\\n?" text (string #\Newline))))

(defun normalize-pasted-text (text)
  "CR and CRLF collapse to LF; outer blanks trim; every other control
codepoint becomes its Control Picture."
  ;; The paste is one composer ingress that can carry a control; a status
  ;; row's draft (frame.lisp TAKE-STATUS-ROW) is the other, and keeps its
  ;; blanks.
  (string-trim '(#\Space #\Tab #\Newline) (pictured-text text)))
