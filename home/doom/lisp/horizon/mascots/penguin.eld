;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Pip"
 :wish "a penguin with a red scarf that flaps its flippers"
 :parts
 (("feet" . "<path d='M52 97 C44 98 40 102 42 105 L64 105 C67 101 64 97 60 96 Z' fill='#f29a2e'/><path d='M88 97 C96 98 100 102 98 105 L76 105 C73 101 76 97 80 96 Z' fill='#f29a2e'/>")
  ("body" . "<path d='M70 12 C88 12 95 26 94 42 C100 54 102 66 100 78 C98 94 86 100 70 100 C54 100 42 94 40 78 C38 66 40 54 46 42 C45 26 52 12 70 12 Z' fill='#3f6194' stroke='#86a8d6' stroke-width='1.5'/><ellipse cx='70' cy='76' rx='20' ry='21' fill='#f6f3ea'/><path d='M70 27 C74 21 90 22 90 35 C90 46 80 50 70 50 C60 50 50 46 50 35 C50 22 66 21 70 27 Z' fill='#f6f3ea'/>")
  ("flipperL" . "<path d='M46 56 C38 60 30 72 29 84 C29 89 34 89 37 85 C43 78 48 70 50 62 C51 57 49 55 46 56 Z' fill='#34527f' stroke='#86a8d6' stroke-width='1.5' stroke-linejoin='round'/>")
  ("flipperR" . "<path d='M94 56 C102 60 110 72 111 84 C111 89 106 89 103 85 C97 78 92 70 90 62 C89 57 91 55 94 56 Z' fill='#34527f' stroke='#86a8d6' stroke-width='1.5' stroke-linejoin='round'/>")
  ("scarfTail" . "<path d='M77 54 L87 53 L90 75 L80 77 Z' fill='#c62f36'/><path d='M79.3 69 L89.2 67.5 L89.7 71 L79.7 72.5 Z' fill='#f7c9c4'/><path d='M81 76 L81.5 80 M85 75.5 L85.5 79.5 M89 75 L89.5 79' stroke='#c62f36' stroke-width='2' stroke-linecap='round'/>")
  ("scarf" . "<path d='M45 47 C58 54 82 54 95 47 C98 50 98 55 95 58 C82 64 58 64 45 58 C42 55 42 50 45 47 Z' fill='#e2404a'/><path d='M49 54 C60 59 74 59 82 57' fill='none' stroke='#b9282f' stroke-width='1.5' stroke-linecap='round'/><circle cx='83' cy='56' r='5.5' fill='#e2404a' stroke='#b9282f' stroke-width='1.2'/>")
  ("beak" . "<path d='M64 38 C67 35.5 73 35.5 76 38 C75 42 72 44.5 70 44.5 C68 44.5 65 42 64 38 Z' fill='#f29a2e'/>")
  ("beakOpen" . "<path d='M65 39 L75 39 C75 45 72.5 48 70 48 C67.5 48 65 45 65 39 Z' fill='#b9282f'/><path d='M63 38 C66 34.5 74 34.5 77 38 C75 41 72 42 70 42 C68 42 65 41 63 38 Z' fill='#f29a2e'/>")
  ("cheeks" . "<ellipse cx='56' cy='41' rx='3.6' ry='2.3' fill='#f5a3a0'/><ellipse cx='84' cy='41' rx='3.6' ry='2.3' fill='#f5a3a0'/>")
  ("eyesOpen" . "<ellipse cx='60' cy='33' rx='3.2' ry='4' fill='#1f2a3d'/><ellipse cx='80' cy='33' rx='3.2' ry='4' fill='#1f2a3d'/><circle cx='61.2' cy='31.4' r='1.2' fill='#ffffff'/><circle cx='81.2' cy='31.4' r='1.2' fill='#ffffff'/>")
  ("eyesHappy" . "<path d='M56 35 Q60 28.5 64 35 M76 35 Q80 28.5 84 35' fill='none' stroke='#1f2a3d' stroke-width='2.4' stroke-linecap='round'/>")
  ("eyesShut" . "<path d='M56 33 Q60 37.5 64 33 M76 33 Q80 37.5 84 33' fill='none' stroke='#1f2a3d' stroke-width='2.2' stroke-linecap='round'/>")
  ("bubble" . "<path d='M110 8 L128 8 Q134 8 134 14 L134 24 Q134 30 128 30 L112 30 L102 36 L105 27 Q104 26 104 24 L104 14 Q104 8 110 8 Z' fill='#f7d774' stroke='#b98a1d' stroke-width='1.5' stroke-linejoin='round'/>")
  ("dots" . "<circle cx='112' cy='19' r='2.3' fill='#5b430c'/><circle cx='119' cy='19' r='2.3' fill='#5b430c'/><circle cx='126' cy='19' r='2.3' fill='#5b430c'/>")
  ("zSmall" . "<path d='M100 28 L106 28 L100 35 L106 35' fill='none' stroke='#7a8fd0' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'/>")
  ("zBig" . "<path d='M112 12 L121 12 L112 22 L121 22' fill='none' stroke='#7a8fd0' stroke-width='2.6' stroke-linecap='round' stroke-linejoin='round'/>"))
 :made-of
 (glad
  (("feet" "body" "flipperL rotate(20 46 60)" "flipperR rotate(-20 94 60)" "scarfTail" "scarf" "cheeks" "beak" "eyesOpen")
   ("feet translate(0 -3)" "body translate(0 -4)" "flipperL translate(0 -4) rotate(70 46 60)" "flipperR translate(0 -4) rotate(-70 94 60)" "scarfTail translate(0 -4) rotate(-10 82 55)" "scarf translate(0 -4)" "cheeks translate(0 -4)" "beakOpen translate(0 -4)" "eyesHappy translate(0 -4)")
   ("feet translate(0 -7)" "body translate(0 -8)" "flipperL translate(0 -8) rotate(110 46 60)" "flipperR translate(0 -8) rotate(-110 94 60)" "scarfTail translate(0 -8) rotate(-22 82 55)" "scarf translate(0 -8)" "cheeks translate(0 -8)" "beakOpen translate(0 -8)" "eyesHappy translate(0 -8)")
   ("feet translate(0 -3)" "body translate(0 -4)" "flipperL translate(0 -4) rotate(50 46 60)" "flipperR translate(0 -4) rotate(-50 94 60)" "scarfTail translate(0 -4) rotate(-12 82 55)" "scarf translate(0 -4)" "cheeks translate(0 -4)" "beakOpen translate(0 -4)" "eyesHappy translate(0 -4)"))
  waiting
  (("feet" "body" "flipperL" "flipperR" "scarfTail" "scarf" "beak" "eyesOpen" "bubble")
   ("feet" "body" "flipperL rotate(95 46 60)" "flipperR" "scarfTail rotate(-4 82 55)" "scarf" "beak" "eyesOpen translate(1.5 -1)" "bubble" "dots")
   ("feet" "body" "flipperL rotate(120 46 60)" "flipperR" "scarfTail" "scarf" "beakOpen" "eyesOpen translate(1.5 -1)" "bubble translate(0 -1.5)" "dots translate(0 -1.5)")
   ("feet" "body" "flipperL rotate(95 46 60)" "flipperR" "scarfTail rotate(-4 82 55)" "scarf" "beak" "eyesShut" "bubble" "dots"))
  asleep
  (("feet" "body" "flipperL" "flipperR" "scarfTail" "scarf" "beak" "eyesShut")
   ("feet" "body translate(0 1)" "flipperL translate(0 1) rotate(3 46 60)" "flipperR translate(0 1) rotate(-3 94 60)" "scarfTail translate(0 1)" "scarf translate(0 1)" "beak translate(0 1)" "eyesShut translate(0 1)" "zSmall")
   ("feet" "body translate(0 2)" "flipperL translate(0 2) rotate(6 46 60)" "flipperR translate(0 2) rotate(-6 94 60)" "scarfTail translate(0 2) rotate(2 82 55)" "scarf translate(0 2)" "beak translate(0 2)" "eyesShut translate(0 2)" "zSmall translate(2 -3)" "zBig translate(0 3)")
   ("feet" "body translate(0 1)" "flipperL translate(0 1) rotate(3 46 60)" "flipperR translate(0 1) rotate(-3 94 60)" "scarfTail translate(0 1)" "scarf translate(0 1)" "beak translate(0 1)" "eyesShut translate(0 1)" "zBig translate(4 -4)"))))
