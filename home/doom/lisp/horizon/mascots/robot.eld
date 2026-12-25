;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Blink"
 :wish "a small friendly robot with a round head, one antenna with a light that blinks, and short arms"
 :parts
 (("legs" . "<rect x='55' y='92' width='10' height='9' fill='#6b7f94'/><rect x='75' y='92' width='10' height='9' fill='#6b7f94'/><rect x='50' y='99' width='17' height='7' rx='3.5' fill='#e08a3c'/><rect x='73' y='99' width='17' height='7' rx='3.5' fill='#e08a3c'/>")
  ("torso" . "<rect x='64' y='66' width='12' height='8' fill='#6b7f94'/><rect x='50' y='70' width='40' height='25' rx='9' fill='#4a9fc4' stroke='#2f6f8f' stroke-width='2'/><rect x='60' y='77' width='20' height='11' rx='3' fill='#2b4256'/><circle cx='66' cy='82.5' r='2.2' fill='#f2b84b'/><circle cx='74' cy='82.5' r='2.2' fill='#6fd6a0'/>")
  ("head" . "<rect x='40' y='38' width='8' height='14' rx='3' fill='#e08a3c'/><rect x='92' y='38' width='8' height='14' rx='3' fill='#e08a3c'/><circle cx='70' cy='44' r='25' fill='#5fb4d8' stroke='#2f6f8f' stroke-width='2'/><rect x='51' y='33' width='38' height='25' rx='11' fill='#2b4256'/>")
  ("antenna" . "<path d='M70 20V11' stroke='#6b7f94' stroke-width='3' stroke-linecap='round' fill='none'/><rect x='64' y='17' width='12' height='4' rx='2' fill='#6b7f94'/><circle cx='70' cy='9' r='4.5' fill='#a8783a'/>")
  ("light" . "<circle cx='70' cy='9' r='4.5' fill='#ffb52e'/><path d='M62 9H59M78 9H81M64 4L62 2M76 4L78 2' stroke='#e89a1c' stroke-width='2' stroke-linecap='round' fill='none'/>")
  ("armLeft" . "<path d='M51 77L42 85' stroke='#6b7f94' stroke-width='6' stroke-linecap='round' fill='none'/><circle cx='40' cy='87' r='5' fill='#e08a3c'/>")
  ("armRight" . "<path d='M89 77L98 85' stroke='#6b7f94' stroke-width='6' stroke-linecap='round' fill='none'/><circle cx='100' cy='87' r='5' fill='#e08a3c'/>")
  ("eyesOpen" . "<circle cx='61' cy='43' r='4.5' fill='#8df0e0'/><circle cx='79' cy='43' r='4.5' fill='#8df0e0'/><circle cx='62.5' cy='41.5' r='1.4' fill='#ffffff'/><circle cx='80.5' cy='41.5' r='1.4' fill='#ffffff'/>")
  ("eyesShut" . "<path d='M57 43Q61 46 65 43M75 43Q79 46 83 43' stroke='#8df0e0' stroke-width='2.2' stroke-linecap='round' fill='none'/>")
  ("smile" . "<path d='M64 50Q70 56 76 50' stroke='#8df0e0' stroke-width='2.2' stroke-linecap='round' fill='none'/>")
  ("mouthSmall" . "<path d='M67 52H73' stroke='#8df0e0' stroke-width='2.2' stroke-linecap='round' fill='none'/>")
  ("z" . "<path d='M98 26H106L98 35H106' stroke='#8a8fd0' stroke-width='2.6' stroke-linecap='round' stroke-linejoin='round' fill='none'/>"))
 :made-of
 (glad
  (("legs" "armLeft" "armRight rotate(-80 89 77)" "torso" "antenna" "light" "head" "eyesOpen" "smile")
   ("legs" "armLeft translate(0 -3)" "armRight translate(0 -3) rotate(-105 89 77)" "torso translate(0 -3)" "antenna translate(0 -3)" "head translate(0 -3)" "eyesOpen translate(0 -3)" "smile translate(0 -3)")
   ("legs" "armLeft" "armRight rotate(-80 89 77)" "torso" "antenna" "light" "head" "eyesShut" "smile")
   ("legs" "armLeft translate(0 -3)" "armRight translate(0 -3) rotate(-60 89 77)" "torso translate(0 -3)" "antenna translate(0 -3)" "head translate(0 -3)" "eyesOpen translate(0 -3)" "smile translate(0 -3)"))
  waiting
  (("legs" "armLeft" "armRight" "torso" "antenna" "light" "head" "eyesOpen" "mouthSmall")
   ("legs" "armLeft" "armRight" "torso" "antenna" "head" "eyesOpen translate(2 -1)" "mouthSmall")
   ("legs" "armLeft" "armRight rotate(-20 89 77)" "torso" "antenna rotate(4 70 44)" "light rotate(4 70 44)" "head rotate(4 70 44)" "eyesOpen rotate(4 70 44)" "mouthSmall rotate(4 70 44)")
   ("legs" "armLeft" "armRight" "torso" "antenna" "head" "eyesShut" "mouthSmall"))
  asleep
  (("legs" "armLeft rotate(-15 51 77)" "armRight rotate(15 89 77)" "torso" "antenna translate(0 2)" "head translate(0 2)" "eyesShut translate(0 3)" "mouthSmall translate(0 2)" "z")
   ("legs" "armLeft rotate(-15 51 77)" "armRight rotate(15 89 77)" "torso" "antenna translate(0 3)" "head translate(0 3)" "eyesShut translate(0 4)" "mouthSmall translate(0 3)" "z translate(6 -8)")
   ("legs" "armLeft rotate(-15 51 77)" "armRight rotate(15 89 77)" "torso" "antenna translate(0 3)" "head translate(0 3)" "eyesShut translate(0 4)" "mouthSmall translate(0 3)" "z translate(12 -16)" "z translate(0 2)"))))
