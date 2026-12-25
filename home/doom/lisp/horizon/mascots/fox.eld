;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Ember"
 :wish "a little orange fox sitting, with a bushy white-tipped tail that sways"
 :parts
 (("shadow" . "<ellipse cx='70' cy='102' rx='34' ry='4' fill='#8a8f98' opacity='0.45'/>")
  ("tail" . "<path d='M80 97 C98 102 122 94 124 70 C125 56 119 45 110 38 C110 48 102 54 98 63 C94 74 90 82 78 86 Z' fill='#e8782a'/><path d='M124 70 C125 56 119 45 110 38 C110 48 102 54 98 63 C102 61 105 66 109 63 C113 67 118 64 124 70 Z' fill='#fff4e6' stroke='#d9b896' stroke-width='1' stroke-linejoin='round'/>")
  ("body" . "<path d='M56 56 C46 68 42 84 44 95 C45 101 50 102 56 102 L84 102 C92 102 96 98 95 90 C94 76 90 64 82 56 Z' fill='#f08a35'/><path d='M95 90 C94 80 84 76 78 84 C74 91 77 99 82 102 L84 102 C92 102 96 98 95 90 Z' fill='#e8782a'/><path d='M58 60 C57 74 61 84 69 88 C77 84 81 74 80 60 Z' fill='#fff4e6'/><path d='M71 84 L79 84 L79 97 L71 97 Z' fill='#f08a35'/><rect x='69' y='95' width='13' height='7' rx='3.5' fill='#6b3a24'/>")
  ("paw" . "<path d='M57 78 C57 74 67 74 67 78 L67 97 L57 97 Z' fill='#e8782a'/><rect x='55' y='95' width='13' height='7' rx='3.5' fill='#6b3a24'/>")
  ("head" . "<path d='M46 34 L43 9 C43 7 45 6 47 8 L64 24 Z' fill='#f08a35'/><path d='M92 34 L95 9 C95 7 93 6 91 8 L74 24 Z' fill='#f08a35'/><path d='M49 27 L47 14 L57 23 Z' fill='#6b3a24'/><path d='M89 27 L91 14 L81 23 Z' fill='#6b3a24'/><path d='M69 20 C54 20 45 29 41 45 C48 55 59 65 69 67 C79 65 90 55 97 45 C93 29 84 20 69 20 Z' fill='#f08a35'/><path d='M41 45 C48 55 59 65 69 67 C79 65 90 55 97 45 C88 43 77 45 69 53 C61 45 50 43 41 45 Z' fill='#fff4e6'/><path d='M64 56 C64 53 74 53 74 56 C74 59 71 61 69 61 C67 61 64 59 64 56 Z' fill='#3a2420'/>")
  ("eyes_open" . "<ellipse cx='56' cy='41' rx='3.6' ry='4.6' fill='#3a2420'/><ellipse cx='82' cy='41' rx='3.6' ry='4.6' fill='#3a2420'/><circle cx='57.3' cy='39.3' r='1.3' fill='#ffffff'/><circle cx='83.3' cy='39.3' r='1.3' fill='#ffffff'/>")
  ("eyes_happy" . "<path d='M51 43 Q56 35 61 43 M77 43 Q82 35 87 43' fill='none' stroke='#3a2420' stroke-width='2.6' stroke-linecap='round'/>")
  ("eyes_shut" . "<path d='M51 41 Q56 46 61 41 M77 41 Q82 46 87 41' fill='none' stroke='#3a2420' stroke-width='2.4' stroke-linecap='round'/>")
  ("blush" . "<ellipse cx='50' cy='48.5' rx='3.8' ry='2.2' fill='#f59a8c'/><ellipse cx='88' cy='48.5' rx='3.8' ry='2.2' fill='#f59a8c'/>")
  ("bubble" . "<path d='M106 6 L126 6 Q132 6 132 12 L132 24 Q132 30 126 30 L114 30 L105 35 L107 30 Q100 30 100 24 L100 12 Q100 6 106 6 Z' fill='#f4c542' stroke='#a87a10' stroke-width='1.2' stroke-linejoin='round'/>")
  ("dot" . "<circle cx='108' cy='18' r='2.5' fill='#3a2420'/>")
  ("z" . "<path d='M101 24 L109 24 L101 34 L109 34' fill='none' stroke='#5b8fd6' stroke-width='2.8' stroke-linecap='round' stroke-linejoin='round'/>"))
 :made-of
 (glad
  (("shadow" "tail" "body" "paw" "head" "blush" "eyes_open")
   ("shadow" "tail rotate(7 82 94)" "body translate(0 -2)" "paw translate(0 -2) rotate(65 62 78)" "head translate(0 -3)" "blush translate(0 -3)" "eyes_happy translate(0 -3)")
   ("shadow" "tail" "body translate(0 -2)" "paw translate(0 -2) rotate(95 62 78)" "head translate(0 -3) rotate(-3 69 60)" "blush translate(0 -3) rotate(-3 69 60)" "eyes_happy translate(0 -3) rotate(-3 69 60)")
   ("shadow" "tail rotate(-6 82 94)" "body" "paw rotate(65 62 78)" "head" "blush" "eyes_happy"))
  waiting
  (("shadow" "tail" "body" "paw" "head" "eyes_open" "bubble" "dot")
   ("shadow" "tail rotate(4 82 94)" "body" "paw" "head rotate(3 69 60)" "eyes_open rotate(3 69 60)" "bubble" "dot" "dot translate(8 0)")
   ("shadow" "tail rotate(6 82 94)" "body" "paw" "head rotate(3 69 60)" "eyes_open rotate(3 69 60)" "bubble" "dot" "dot translate(8 0)" "dot translate(16 0)")
   ("shadow" "tail rotate(3 82 94)" "body" "paw" "head" "eyes_shut" "bubble" "dot" "dot translate(8 0)" "dot translate(16 0)"))
  asleep
  (("shadow" "tail rotate(5 82 94)" "body" "paw" "head translate(0 6) rotate(-6 69 60)" "eyes_shut translate(0 6) rotate(-6 69 60)" "z")
   ("shadow" "tail rotate(6 82 94)" "body" "paw" "head translate(0 7) rotate(-6 69 60)" "eyes_shut translate(0 7) rotate(-6 69 60)" "z translate(3 -5)")
   ("shadow" "tail rotate(7 82 94)" "body" "paw" "head translate(0 8) rotate(-6 69 60)" "eyes_shut translate(0 8) rotate(-6 69 60)" "z translate(6 -10)" "z translate(38 13) scale(0.6)")
   ("shadow" "tail rotate(6 82 94)" "body" "paw" "head translate(0 7) rotate(-6 69 60)" "eyes_shut translate(0 7) rotate(-6 69 60)" "z translate(10 -15)" "z translate(40 8) scale(0.65)"))))
