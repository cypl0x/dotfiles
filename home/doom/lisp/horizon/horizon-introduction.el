;;; horizon-introduction.el --- The kinds an introduction can be of -*- lexical-binding: t; -*-

;;; Commentary:

;; A course begins with an introduction, and there is more than one way to
;; begin: half a minute or a full theory, a story or an encyclopedia
;; article, a thing to play with or a paper to read.  This file is the
;; library of those ways.
;;
;; A kind is no template.  It is a brief for the model: what this way of
;; beginning is after, how long it may be, whether it needs a picture.
;; The model still composes the introduction from the parts, for this
;; learner and this course; the kind only says in which spirit.  The
;; learner chooses a kind, changes it with a wish in their own words, or
;; adds kinds of their own to `horizon-introduction-kinds'.
;;
;; Most kinds are a view made of parts.  The kinds with :document are
;; something to read at length: an Org file, or a PDF made from it, which
;; opens in the PDF reader of this Emacs.
;;
;; Which kind a new course begins with is learned: the one chosen most
;; often (`horizon-introduction-kind').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)

(defgroup horizon-introduction nil "How a course begins." :group 'horizon)

(defconst horizon-introduction-groups
  '((short . "Short")
    (applied . "Applied")
    (theory . "Theory")
    (narrative . "Told")
    (reference . "For reference")
    (visual . "To see and try")
    (document . "To read at length"))
  "The groups the kinds of introduction are shown in, in order.")

(defcustom horizon-introduction-kinds
  '((standard short "Why, where, what"
     "Two minutes: why it is worth it, where it is used, what the course leads to, one picture."
     :words (60 . 450) :figure t
     :brief "What it holds, in an order and a form of your choosing:
- Why this is worth their time. Open with something concrete that shows what the subject is good for: a small story, a striking case, a before and after, a question the course will answer. Not a definition, not praise of the subject, not \"In this course you will\".
- Where it is used: two to four use cases, each concrete (who does what with it, and what they gain), fitted to what the learner said they want it for.
- What the course leads to: what they will be able to do at its end that they cannot do now, and the way there in a few stations.
- Where it begins for them: a sentence or two that take up what they answered. What they know already is not taught again; say where the course starts instead.
- At least one picture that carries the central idea of the subject, or its surprising side, better than words do. Prefer an illustration to a dry diagram: a `scene` that shows the subject as a thing made of parts, each of which says under the mouse what it stands for, opens a course better than boxes and arrows. Bind it to a slider or a choice where something depends on something, so that there is a thing to try before the first lesson. Say in one sentence what to look at.
- Two minutes of reading: 150 to 300 words in all texts together. One idea per text part, headings to find the way, a table for things side by side.")
    (brief short "Brief"
     "Half a minute: three sentences and nothing else."
     :words (25 . 130) :figure nil
     :brief "Half a minute of reading, 40 to 90 words in all. Three things, one sentence each: what the subject is good for (concrete, no definition), what the learner can do at the end of the course, and where it begins for them. No headings. A picture only if one small picture says it faster than the sentences; otherwise none.")
    (glance short "At a glance"
     "One table and one picture; almost no running text."
     :words (30 . 220) :figure t
     :brief "Almost no running text: at most two sentences. One table that puts the subject on a page (rows are the things that matter, columns what one needs to know of each), one picture of the central idea, and three stats (stat parts) with the numbers worth remembering. 60 to 150 words in all.")
    (card short "Cheat sheet"
     "The whole subject on one card: the handful of rules, names and keys."
     :words (60 . 400) :figure nil
     :brief "A cheat sheet of the subject before it is learned: the handful of rules, names, formulas or keys the course will make their own, as terms and tables, grouped under three or four headings. Each entry a few words. One line at the top says how to use the card: it will make sense lesson by lesson. A picture only if the subject has one canonical picture.")
    (questions short "Questions first"
     "The five questions a newcomer asks, each answered in two sentences."
     :words (120 . 450) :figure nil
     :brief "The five or six questions someone new to this asks first (what is it, do I need it, how long until it is useful, what is hard about it, what do I need to know before, what comes after), each as a small heading with an answer of two sentences, honest and concrete, fitted to this learner. Use fold parts, so that the questions can be read first.")
    (practical applied "Practical"
     "What you do with it on Monday: tasks, tools, results."
     :words (120 . 450) :figure t
     :brief "Only what one does with it. Open with a task from the learner's own field, as they described it, and how it goes with and without the subject. Then three concrete things they will be able to do after the course, each with what goes in, what comes out and how long it takes. Name the tools. No history, no theory, no definitions. One picture: the working sequence as a flow, or a before and after as a chart. 150 to 300 words.")
    (cases applied "Use cases"
     "Five people who use it, and what each gains."
     :words (150 . 500) :figure t
     :brief "Five short portraits of who uses the subject and for what: a role, the situation, what they do with it, what they gain, in three sentences each; chosen as far apart from each other as the subject allows, one of them from the learner's own field. Close with one sentence on which of them the course leads towards. One picture that orders the cases: a graph or a chart. Mark the portraits as examples, not as real persons.")
    (example applied "One worked example"
     "One case from beginning to end, with every step shown."
     :words (150 . 550) :figure t
     :brief "One example, small and real, carried from beginning to end: the situation, then each step with what is done and why, then the result. Show the sequence as a flow, which is the picture here, or as a steps part with a flow, chart or plot beside it, and show the intermediate results (a table, code, numbers). The learner is not to understand every step yet: say at the end which lesson makes which step their own. No general statements before the example.")
    (project applied "A project"
     "What we build together, and how each lesson adds a piece."
     :words (120 . 450) :figure t
     :brief "Set up one thing to build or work out over the whole course, something this learner would want to have at the end. Say what it is and what it will do, then how the units of the course each add a piece to it. One picture of the finished thing or of how its pieces fit (a flow, a graph or a drawing). 150 to 300 words.")
    (problem applied "A problem first"
     "Something you cannot solve yet; the course is the way to its solution."
     :words (100 . 400) :figure t
     :brief "Begin with one problem the learner cannot solve yet but can fully understand: state it concretely, with numbers or a case. Let them see why the obvious approach fails (a picture bound to a slider or a choice, so that they can try the obvious approach and watch it fail). Do not solve it. Close with what in the course will solve it and when they will come back to it.")
    (mistakes applied "Mistakes and misconceptions"
     "What nearly everyone gets wrong at first, and why."
     :words (150 . 500) :figure nil
     :brief "The four or five things nearly everyone gets wrong about the subject at first. For each: what people believe, why it is tempting, what is the case instead; as a table or as pairs side by side. Choose them by what this learner said they know: the mistakes of their level. Close with one sentence on how the course guards against them.")
    (handson visual "Something to play with"
     "One thing to try, bound to sliders; few words."
     :words (40 . 250) :figure t
     :brief "Few words, one thing to try. Build one model of the central idea of the subject from a picture (plot, chart, drawing, scene or graph) bound to two or three sliders or choices, with a text beside it that reacts to what is set (expressions, `when`). Say in one sentence what to try and in one what to watch for; put a question under it that they can answer by playing, without checking it. 60 to 150 words.")
    (pictures visual "Mostly pictures"
     "Three or four pictures with a caption each."
     :words (40 . 260) :figure t
     :brief "Three or four pictures of different kinds (of scene, flow, graph, plot, chart, timeline, drawing), each with a caption of one or two sentences that says what to look at: what the subject is, how its central idea works, where it is used, where the course leads. No other running text.")
    (numbers visual "In numbers"
     "The subject in six numbers and two charts."
     :words (60 . 300) :figure t
     :brief "The subject in numbers: six stats that surprise or orient (how much, how fast, how many, how often), each with a few words on what it means, and two charts that compare. Only numbers you are sure of; where a number is an order of magnitude or an example, say so. One closing sentence on what the numbers mean for this learner.")
    (journey visual "The journey"
     "The way through the course as a map: stations and what each unlocks."
     :words (80 . 350) :figure t
     :brief "The course as a way: one flow or graph of its stations (not the lessons one by one: the capabilities), and for each station one line on what it unlocks and what it needs. Mark where this learner starts, given what they know already, and what the last station makes possible.")
    (theory theory "Full theory"
     "The whole frame before the first lesson: terms, laws, how they hang together."
     :words (500 . 1600) :figure t
     :brief "The full theoretical frame of the subject, to be read in ten minutes: its basic terms with exact definitions, the laws or principles that hold between them, the central results and why they hold (the argument in a few steps, with formulas where the subject has them), and the limits of the theory. Sections with headings; terms as terms parts; formulas in code parts; at least two pictures (a graph of how the terms depend on each other and one plot or diagram of a central result). 700 to 1300 words. At the level this learner said they have: no step skipped that they could not fill in themselves.")
    (principles theory "From first principles"
     "Built up from what you surely know, one step at a time."
     :words (250 . 900) :figure t
     :brief "Build the central idea of the subject from what this learner surely knows, in five to eight steps, each following from the one before, each one sentence of claim and one or two of reason. Number the steps (a steps part). End at the point where the course begins. One picture that grows with the argument, or shows its last step.")
    (formal theory "Formal"
     "Definitions, notation, statements: as a mathematician would begin."
     :words (200 . 900) :figure nil
     :brief "Begin as a rigorous text does: the notation, then numbered definitions, then the central statements of the subject as propositions, each with a remark on what it says in plain words and one example. No motivation beyond one opening sentence. Use code parts for notation. A picture only where it is part of a definition.")
    (map theory "The big picture"
     "A map of the field: what borders on what, and where this course sits."
     :words (120 . 500) :figure t
     :brief "A map of the field the subject belongs to: one graph with the neighbouring subjects, what this one builds on and what builds on it, with a line of information on every node. Then three short paragraphs: where the course sits on the map, what it leaves out on purpose, and where one can go afterwards.")
    (compare theory "Compared with what you know"
     "The new thing set beside something familiar: what carries over, what does not."
     :words (120 . 500) :figure nil
     :brief "Set the subject beside the thing this learner knows best that is like it (take it from what they said about themselves; if they said nothing, something from everyday life). A table side by side: what carries over, what is different, what has no counterpart. Then say where the comparison breaks, in two sentences: that is where the course spends its time.")
    (needs theory "What you need and what you get"
     "What is assumed, what is taught, what stays out."
     :words (100 . 400) :figure nil
     :brief "A contract in three short lists: what the course assumes (and how to tell whether one has it: one test question each, not checked), what it teaches (as things one can do), and what it leaves out on purpose. Then one sentence on the effort: how many lessons, how long each.")
    (story narrative "A story"
     "A short story in which the subject decides how it ends."
     :words (150 . 600) :figure nil
     :brief "Tell a short story, a person in a situation with something at stake, in which the subject decides how it ends. Concrete, present tense, no moral. It is invented: do not pass it off as real. After it, three sentences: what in the story the subject was, and what of it the course teaches. A picture only if the story turns on something that is seen.")
    (history narrative "How it came to be"
     "The problem that made it necessary, and the steps that led here."
     :words (150 . 600) :figure t
     :brief "How the subject came to be: the problem that made it necessary, the three to five steps that led to what it is now, and what each step solved. A timeline part carries the dates. Only dates, names and events you are sure of; where you are not, say \"around\" or leave it out. Close with what of this history one still meets today.")
    (people narrative "The people behind it"
     "Three people who shaped it, and the question each of them asked."
     :words (150 . 550) :figure nil
     :brief "Three people who shaped the subject: who, when, the question each asked and the answer they found, in four sentences each. Only persons and facts you are sure of. Close with which of their questions the course takes up.")
    (dialogue narrative "A dialogue"
     "A sceptic asks, someone who knows answers."
     :words (150 . 600) :figure nil
     :brief "A dialogue between a sceptic, who asks what this learner might ask (\"why not just …?\", \"is this not the same as …?\", \"when would I ever …?\"), and someone who works with the subject and answers briefly and concretely. Six to ten turns, each a quote part that names who speaks. The sceptic is not stupid and is not converted at the end: one question stays open, and the course answers it.")
    (myths narrative "Myths and facts"
     "Five things said about it, and what is true of each."
     :words (120 . 450) :figure nil
     :brief "Five things commonly said about the subject. For each: the saying, whether it is true, false or half true, and why in two sentences. As a table or pairs. Include one that is true although it sounds wrong.")
    (open narrative "Open questions"
     "What is not settled: where people who know it disagree."
     :words (120 . 500) :figure nil
     :brief "What is not settled about the subject: three questions on which people who know it disagree, or which nobody can answer yet. For each, the positions in a sentence each and what hangs on it. Say plainly where you are not sure what the state of the debate is. Close with what the course gives them to form a view of their own.")
    (article reference "Encyclopedia article"
     "As an encyclopedia would have it: a lead, sections, see also."
     :words (350 . 1300) :figure t
     :brief "An encyclopedia article on the subject, in that neutral, dense style: a lead paragraph that defines the subject and says why it matters; then sections (as fits: definition and terms, how it works, history in short, applications, variants, limits and criticism); a table of facts beside the lead (an infobox: a table part); one picture or diagram; and at the end \"See also\": the neighbouring subjects in a list. Third person, no address to the reader, no opinion. Only what you are sure of; no invented references. 500 to 1000 words.")
    (textbook reference "Textbook opening"
     "As a good textbook opens a chapter: aims, a motivating case, an outline."
     :words (200 . 700) :figure t
     :brief "As a good textbook opens its chapter: learning aims (three to five, as things one can do), a motivating case of half a page, the key terms in a box, an outline of what follows, and what the reader should have ready. One figure with a caption.")
    (lecture reference "Lecture notes"
     "As the first lecture: an agenda, the main lines, what to take away."
     :words (200 . 800) :figure t
     :brief "The notes of a first lecture: an agenda of four or five points, then each point in a few lines (statements, not sentences), one diagram as it would be on the board, and at the end \"Take away\": three sentences to remember.")
    (glossary reference "The words of the subject"
     "The fifteen terms you will meet, each in one plain sentence."
     :words (120 . 600) :figure nil
     :brief "The twelve to eighteen terms of the subject this course uses, in the order in which they build on each other, not alphabetically: each with one plain sentence, and where it helps the word it is often confused with. A terms part, grouped under two or three headings. One line at the top: no need to learn them now.")
    (sources reference "Where to read on"
     "The books, papers and sites worth knowing, and what each is good for."
     :words (100 . 500) :figure nil
     :brief "Where one reads on: five to eight works (books, papers, documentation, sites) that people who know the subject would name, each with one sentence on what it is good for and for whom. Only works you are sure exist, with author and title exactly; no page numbers, no links you would have to guess. If you are not sure of enough of them, name fewer and say so. Order: where to begin, where to go deep, where to look things up.")
    (essay document "An essay"
     "A few pages to read at length: an Org file of yours."
     :document org
     :brief "An essay of 900 to 1500 words that makes one claim about the subject (why it matters, what it changes, what is commonly misunderstood about it) and argues it, with examples from the learner's field. Sections with headings, no lists where prose does it.")
    (paper document "A paper (PDF)"
     "Written like a scientific paper and set as a PDF: abstract, sections, references."
     :document pdf
     :brief "A paper of 1500 to 2500 words on the subject, in the form of a scientific survey: title, abstract (120 words), introduction, three to five sections that lay out the subject (terms and definitions, how it works, results, applications), a section on limits and open questions, a conclusion, and references. Formulas in LaTeX between \\( \\) or \\[ \\], and mathematical signs (as for less or equal, arrows, times) only inside formulas as LaTeX commands; tables as Org tables with a caption (#+caption:); figures only as tables or described in words, no images. References: only works you are sure exist, author, title, year; cite them in the text by author and year. If you are sure of none, leave the section out and say in the conclusion that the paper cites from memory.")
    (handout document "A handout (PDF)"
     "Two pages to print and keep beside the keyboard."
     :document pdf
     :brief "A handout of at most two printed pages: the subject in boxes. What it is in three sentences; the central rules or formulas; a table of the most used things; the usual mistakes; where to look things up. Short lines, tables rather than prose. Mathematical signs only inside formulas, as LaTeX commands between \\( \\)."))
  "The library of ways an introduction can be written.
Each entry is (NAME GROUP LABEL WHAT . PLIST).  NAME is a symbol, GROUP
one of `horizon-introduction-groups', LABEL and WHAT are for the learner
(what it is called and what it is).  PLIST holds :brief (what the model
is told about this way of beginning), :words (a cons of the fewest and
the most words its texts may have together), :figure (non-nil: it must
have a picture) and :document (`org' or `pdf': not a view of parts but
something to read at length, written as an Org file, as a PDF set from
it).  Kinds of your own go here too."
  :type '(repeat sexp))

(defcustom horizon-introduction-kind 'learned
  "The kind of introduction a new course begins with.
A name from `horizon-introduction-kinds', or `learned': the kind you
chose most often so far, the usual one until you chose twice."
  :type 'symbol)

(defun horizon-introduction-kind (name)
  "The kind NAME as a plist with :name, :group, :label, :what and the rest; or nil."
  (if (eq name 'own)
      ;; Not in the library: the learner said in their own words how the
      ;; course is to begin, and that wish is all the brief there is.
      (list :name 'own :label "In your own words" :what "as the learner says below"
            :words '(20 . 1600) :figure nil
            :brief "The learner says in their own words how this course is to begin; it is at the end of what you are told. Follow that. Where they say nothing about length, 150 to 300 words; a picture where one carries something.")
    (when-let* ((entry (assq name horizon-introduction-kinds)))
      (append (list :name (nth 0 entry) :group (nth 1 entry) :label (nth 2 entry) :what (nth 3 entry))
              (nthcdr 4 entry)))))

(defun horizon-introduction-kind-names (&optional documents)
  "The names of the kinds: the views of parts, or with DOCUMENTS those to read."
  (cl-loop for entry in horizon-introduction-kinds
           when (eq (and (plist-get (nthcdr 4 entry) :document) t) (and documents t))
           collect (car entry)))

(defun horizon-introduction-chosen (name)
  "Count that the learner chose the kind NAME."
  (let ((counts (copy-tree (horizon-pref :introduction-kinds))))
    (setf (alist-get name counts) (1+ (or (alist-get name counts) 0)))
    (horizon-set-pref :introduction-kinds counts)))

(defun horizon-introduction-default-kind ()
  "The name of the kind a new course begins with."
  (let ((set horizon-introduction-kind))
    (cond ((and (not (eq set 'learned)) (assq set horizon-introduction-kinds)) set)
          (t (let* ((counts (cl-remove-if-not
                             (lambda (cell)
                               (and (memq (car cell) (horizon-introduction-kind-names))
                                    (>= (cdr cell) 2)))
                             (horizon-pref :introduction-kinds)))
                    (most (car (sort (copy-sequence counts) (lambda (a b) (> (cdr a) (cdr b)))))))
               (or (car most) 'standard))))))

(provide 'horizon-introduction)
;;; horizon-introduction.el ends here
