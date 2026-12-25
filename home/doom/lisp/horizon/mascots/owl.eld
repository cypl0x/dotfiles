;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Hoot"
 :wish "a small round owl with big eyes and tufted ears; it blinks, and flaps a wing when glad"
 :parts
 (("feet" . "<g fill='none' stroke='#e08a1e' stroke-width='3.5' stroke-linecap='round'><path d='M58 97v6M52 104l6-4 6 4M58 100v5'/><path d='M82 97v6M76 104l6-4 6 4M82 100v5'/></g>")
  ("body" . "<path d='M42 38L38 13Q50 17 59 26Z' fill='#8a5a34'/><path d='M98 38L102 13Q90 17 81 26Z' fill='#8a5a34'/><path d='M45 30L43 19Q49 22 54 27Z' fill='#d9a066'/><path d='M95 30L97 19Q91 22 86 27Z' fill='#d9a066'/><ellipse cx='70' cy='61' rx='37' ry='39' fill='#a9713f'/><ellipse cx='70' cy='77' rx='24' ry='21' fill='#efd3a4'/><g fill='none' stroke='#c08a52' stroke-width='2.2' stroke-linecap='round'><path d='M57 74q3 4 6 0M67 74q3 4 6 0M77 74q3 4 6 0'/><path d='M62 82q3 4 6 0M72 82q3 4 6 0'/><path d='M67 90q3 4 6 0'/></g><circle cx='55' cy='47' r='16' fill='#efd3a4'/><circle cx='85' cy='47' r='16' fill='#efd3a4'/>")
  ("beak" . "<path d='M65 54Q70 51 75 54L70 64Z' fill='#e08a1e'/>")
  ("wing_left" . "<path d='M37 52Q24 64 29 84Q31 89 35 85Q45 74 43 57Z' fill='#7a4d2b'/><path d='M33 70q3 3 6 1M32 77q3 2 5 0' fill='none' stroke='#b98350' stroke-width='2' stroke-linecap='round'/>")
  ("wing_right" . "<path d='M103 52Q116 64 111 84Q109 89 105 85Q95 74 97 57Z' fill='#7a4d2b'/><path d='M107 70q-3 3-6 1M108 77q-3 2-5 0' fill='none' stroke='#b98350' stroke-width='2' stroke-linecap='round'/>")
  ("eyes_open" . "<circle cx='55' cy='47' r='12' fill='#ffffff'/><circle cx='85' cy='47' r='12' fill='#ffffff'/><circle cx='55' cy='47' r='10' fill='#f5b82e'/><circle cx='85' cy='47' r='10' fill='#f5b82e'/>")
  ("pupils" . "<circle cx='56' cy='47' r='6' fill='#2b1d14'/><circle cx='84' cy='47' r='6' fill='#2b1d14'/><circle cx='58' cy='44.5' r='2.2' fill='#ffffff'/><circle cx='86' cy='44.5' r='2.2' fill='#ffffff'/>")
  ("eyes_shut" . "<g fill='none' stroke='#4a2e1a' stroke-width='3' stroke-linecap='round'><path d='M45 47q10 8 20 0'/><path d='M75 47q10 8 20 0'/></g>")
  ("z_small" . "<path d='M104 30h7l-7 8h7' fill='none' stroke='#5b8fd6' stroke-width='2.5' stroke-linecap='round' stroke-linejoin='round'/>")
  ("z_big" . "<path d='M117 12h10l-10 12h10' fill='none' stroke='#5b8fd6' stroke-width='3' stroke-linecap='round' stroke-linejoin='round'/>"))
 :made-of
 (glad
  (("feet" "body" "wing_left" "wing_right" "eyes_open" "pupils" "beak")
   ("feet" "body translate(0 -3)" "wing_left translate(0 -3)" "wing_right translate(0 -3) rotate(-50 101 56)" "eyes_open translate(0 -3)" "pupils translate(0 -3)" "beak translate(0 -3)")
   ("feet" "body translate(0 -3)" "wing_left translate(0 -3)" "wing_right translate(0 -3) rotate(-95 101 56)" "eyes_shut translate(0 -3)" "beak translate(0 -3)")
   ("feet" "body" "wing_left" "wing_right rotate(-50 101 56)" "eyes_open" "pupils" "beak"))
  waiting
  (("feet" "body" "wing_left" "wing_right" "eyes_open" "pupils translate(-3 0)" "beak")
   ("feet" "body" "wing_left" "wing_right" "eyes_open" "pupils translate(3 0)" "beak")
   ("feet" "body" "wing_left" "wing_right" "eyes_shut" "beak")
   ("feet" "body" "wing_left" "wing_right" "eyes_open" "pupils translate(0 -3)" "beak"))
  asleep
  (("feet" "body translate(0 2)" "wing_left translate(0 2)" "wing_right translate(0 2)" "eyes_shut translate(0 2)" "beak translate(0 2)")
   ("feet" "body translate(0 1)" "wing_left translate(0 1)" "wing_right translate(0 1)" "eyes_shut translate(0 1)" "beak translate(0 1)" "z_small")
   ("feet" "body translate(0 1)" "wing_left translate(0 1)" "wing_right translate(0 1)" "eyes_shut translate(0 1)" "beak translate(0 1)" "z_small translate(1 -3)" "z_big")
   ("feet" "body translate(0 2)" "wing_left translate(0 2)" "wing_right translate(0 2)" "eyes_shut translate(0 2)" "beak translate(0 2)" "z_big translate(2 -4)"))))
