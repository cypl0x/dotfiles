;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Steamy"
 :wish "a steaming cup of tea with a face; the steam curls"
 :parts
 (("saucer" . "<ellipse cx='66' cy='100' rx='46' ry='6.5' fill='#c9793f'/><ellipse cx='66' cy='98' rx='46' ry='6' fill='#eba564'/><ellipse cx='66' cy='97.5' rx='27' ry='3' fill='#c9793f'/>")
  ("handle" . "<path d='M98 56 C120 51 121 80 91 80' fill='none' stroke='#2f7f86' stroke-width='10' stroke-linecap='round'/><path d='M98 56 C120 51 121 80 91 80' fill='none' stroke='#4fb3b5' stroke-width='6' stroke-linecap='round'/>")
  ("cup" . "<path d='M30 46 C30 74 40 96 54 96 L78 96 C92 96 102 74 102 46 Z' fill='#4fb3b5' stroke='#2f7f86' stroke-width='2.5' stroke-linejoin='round'/><path d='M37 56 C38 70 42 80 47 86' fill='none' stroke='#8ad6d3' stroke-width='4' stroke-linecap='round'/><ellipse cx='66' cy='46' rx='36' ry='8' fill='#8ad6d3' stroke='#2f7f86' stroke-width='2.5'/><ellipse cx='66' cy='47' rx='30' ry='5' fill='#b8662b'/><path d='M46 46.5 Q55 43.8 66 44' fill='none' stroke='#e09a55' stroke-width='1.8' stroke-linecap='round'/>")
  ("cheeks" . "<ellipse cx='47' cy='75' rx='4.5' ry='3' fill='#f58f86'/><ellipse cx='85' cy='75' rx='4.5' ry='3' fill='#f58f86'/>")
  ("eyes_open" . "<ellipse cx='54' cy='67' rx='3.8' ry='4.8' fill='#17343a'/><ellipse cx='78' cy='67' rx='3.8' ry='4.8' fill='#17343a'/><circle cx='55.4' cy='65' r='1.4' fill='#ffffff'/><circle cx='79.4' cy='65' r='1.4' fill='#ffffff'/>")
  ("eyes_happy" . "<path d='M49.5 69 Q54 62 58.5 69 M73.5 69 Q78 62 82.5 69' fill='none' stroke='#17343a' stroke-width='2.8' stroke-linecap='round'/>")
  ("eyes_shut" . "<path d='M49.5 67 Q54 71.5 58.5 67 M73.5 67 Q78 71.5 82.5 67' fill='none' stroke='#17343a' stroke-width='2.6' stroke-linecap='round'/>")
  ("smile" . "<path d='M58.5 74 Q66 77 73.5 74 Q72 84 66 84 Q60 84 58.5 74 Z' fill='#17343a' stroke='#17343a' stroke-width='1.5' stroke-linejoin='round'/><path d='M62 81.3 Q66 78 70 81.3 Q68.5 83.3 66 83.3 Q63.5 83.3 62 81.3 Z' fill='#f58f86'/>")
  ("mouth_small" . "<path d='M62 77 Q66 80 70 77' fill='none' stroke='#17343a' stroke-width='2.4' stroke-linecap='round'/>")
  ("mouth_sleep" . "<ellipse cx='66' cy='78' rx='2.4' ry='2' fill='#17343a'/>")
  ("steam_mid" . "<path d='M66 38 C57 32 75 26 66 19 C59 13 67 6 72 10 C75 13 71 16 69 14' fill='none' stroke='#8fa6b8' stroke-width='3.6' stroke-linecap='round'/>")
  ("steam_left" . "<path d='M49 38 C42 33 55 28 48 22 C43 17 49 12 53 15 C55 17 52 20 50 18' fill='none' stroke='#8fa6b8' stroke-width='3.2' stroke-linecap='round'/>")
  ("steam_right" . "<path d='M83 38 C76 33 90 28 83 22 C78 17 84 12 88 15 C90 17 87 20 85 18' fill='none' stroke='#8fa6b8' stroke-width='3.2' stroke-linecap='round'/>")
  ("wisp" . "<path d='M66 38 C61 35 71 31 66 27' fill='none' stroke='#8fa6b8' stroke-width='3' stroke-linecap='round'/>")
  ("bell" . "<path d='M112 34 C115 31 114 19 121 19 C128 19 127 31 130 34 Z' fill='#f0b429' stroke='#a87410' stroke-width='2' stroke-linejoin='round'/><circle cx='121' cy='37' r='2.6' fill='#a87410'/><circle cx='121' cy='17' r='2' fill='#a87410'/>")
  ("z_small" . "<path d='M88 31 L95 31 L88 39 L95 39' fill='none' stroke='#8a7fd6' stroke-width='2.6' stroke-linecap='round' stroke-linejoin='round'/>")
  ("z_big" . "<path d='M103 14 L113 14 L103 25 L113 25' fill='none' stroke='#8a7fd6' stroke-width='3.2' stroke-linecap='round' stroke-linejoin='round'/>"))
 :made-of
 (glad
  (("saucer" "steam_left" "steam_mid" "steam_right" "handle" "cup" "cheeks" "eyes_open" "smile")
   ("saucer" "steam_left translate(0 -5) rotate(-5 49 38)" "steam_mid translate(0 -4) rotate(5 66 38)" "steam_right translate(0 -5) rotate(5 83 38)" "handle translate(0 -4)" "cup translate(0 -4)" "cheeks translate(0 -4)" "eyes_happy translate(0 -4)" "smile translate(0 -4)")
   ("saucer" "steam_left rotate(5 49 38)" "steam_mid rotate(-5 66 38)" "steam_right rotate(-5 83 38)" "handle" "cup" "cheeks" "eyes_happy" "smile")
   ("saucer" "steam_left translate(0 -3)" "steam_mid translate(0 -2) rotate(3 66 38)" "steam_right translate(0 -3)" "handle translate(0 -2)" "cup translate(0 -2)" "cheeks translate(0 -2)" "eyes_open translate(0 -2)" "smile translate(0 -2)"))
  waiting
  (("saucer" "steam_mid" "handle" "cup" "cheeks" "eyes_open translate(1.5 -1)" "mouth_small" "bell rotate(-12 121 17)")
   ("saucer" "steam_mid rotate(5 66 38)" "handle" "cup" "cheeks" "eyes_open translate(1.5 -1)" "mouth_small" "bell rotate(12 121 17)")
   ("saucer" "steam_mid translate(0 -2)" "handle" "cup" "cheeks" "eyes_shut" "mouth_small" "bell")
   ("saucer" "steam_mid rotate(-5 66 38)" "handle" "cup" "cheeks" "eyes_open" "mouth_small" "bell"))
  asleep
  (("saucer" "handle" "cup" "cheeks" "eyes_shut" "mouth_sleep")
   ("saucer" "wisp" "handle" "cup" "cheeks" "eyes_shut translate(0 0.8)" "mouth_sleep" "z_small")
   ("saucer" "wisp translate(0 -4) rotate(6 66 38)" "handle" "cup" "cheeks" "eyes_shut translate(0 0.8)" "mouth_sleep translate(0 0.8)" "z_small translate(2 -4)" "z_big")
   ("saucer" "handle" "cup" "cheeks" "eyes_shut" "mouth_sleep" "z_big translate(3 -5)"))))
