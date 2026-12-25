;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Boo"
 :wish "a friendly little ghost that hovers up and down"
 :parts
 (("shadow" . "<ellipse cx=\"70\" cy=\"103\" rx=\"24\" ry=\"3.5\" fill=\"#8a86a8\" opacity=\"0.55\"/>")
  ("body" . "<path d=\"M42 86 L42 48 C42 29 54 17 70 17 C86 17 98 29 98 48 L98 86 Q93.500 95 88.700 87 Q84 80 79.300 87 Q74.700 95 70 87 Q65.300 80 60.700 87 Q56 95 51.300 87 Q46.500 80 42 86 Z\" fill=\"#dcd6ff\" stroke=\"#6f62b5\" stroke-width=\"2.5\" stroke-linejoin=\"round\"/><path d=\"M50 46 C50 36 55 29 62 26\" fill=\"none\" stroke=\"#ffffff\" stroke-width=\"3.5\" stroke-linecap=\"round\"/><ellipse cx=\"53\" cy=\"58\" rx=\"4.500\" ry=\"2.800\" fill=\"#f59ab5\"/><ellipse cx=\"87\" cy=\"58\" rx=\"4.500\" ry=\"2.800\" fill=\"#f59ab5\"/>")
  ("armL" . "<path d=\"M45 60 C37 60 31 65 31 71 C31 76 37 77 40 74 C42 72 44 71 47 71 Z\" fill=\"#dcd6ff\" stroke=\"#6f62b5\" stroke-width=\"2.5\" stroke-linejoin=\"round\"/>")
  ("armR" . "<path d=\"M95 60 C103 60 109 65 109 71 C109 76 103 77 100 74 C98 72 96 71 93 71 Z\" fill=\"#dcd6ff\" stroke=\"#6f62b5\" stroke-width=\"2.5\" stroke-linejoin=\"round\"/>")
  ("eyesOpen" . "<ellipse cx=\"60\" cy=\"48\" rx=\"4.200\" ry=\"5.800\" fill=\"#2f2858\"/><ellipse cx=\"80\" cy=\"48\" rx=\"4.200\" ry=\"5.800\" fill=\"#2f2858\"/><circle cx=\"61.500\" cy=\"45.500\" r=\"1.600\" fill=\"#ffffff\"/><circle cx=\"81.500\" cy=\"45.500\" r=\"1.600\" fill=\"#ffffff\"/>")
  ("eyesShut" . "<path d=\"M55 48 Q60 52.500 65 48 M75 48 Q80 52.500 85 48\" fill=\"none\" stroke=\"#2f2858\" stroke-width=\"2.500\" stroke-linecap=\"round\"/>")
  ("smile" . "<path d=\"M62.500 59 Q70 62 77.500 59 Q76 69 70 69 Q64 69 62.500 59 Z\" fill=\"#2f2858\"/><path d=\"M66 66.500 Q70 63.500 74 66.500 Q72.500 69 70 69 Q67.500 69 66 66.500 Z\" fill=\"#f59ab5\"/>")
  ("mouthSmall" . "<path d=\"M66 62 Q70 65 74 62\" fill=\"none\" stroke=\"#2f2858\" stroke-width=\"2.300\" stroke-linecap=\"round\"/>")
  ("bubble" . "<path d=\"M107 13 H127 Q132 13 132 18 V32 Q132 37 127 37 H114 L105 43 L107 37 Q102 37 102 32 V18 Q102 13 107 13 Z\" fill=\"#ffd166\" stroke=\"#a86f00\" stroke-width=\"2\" stroke-linejoin=\"round\"/>")
  ("dots" . "<circle cx=\"110\" cy=\"25\" r=\"2.200\" fill=\"#5c3d00\"/><circle cx=\"117\" cy=\"25\" r=\"2.200\" fill=\"#5c3d00\"/><circle cx=\"124\" cy=\"25\" r=\"2.200\" fill=\"#5c3d00\"/>")
  ("z" . "<path d=\"M101 30 H110 L101 41 H110\" fill=\"none\" stroke=\"#8f7fe0\" stroke-width=\"3\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("shadow" "armL" "armR" "body" "eyesOpen" "smile")
   ("shadow translate(7 10.3) scale(0.9)" "armL translate(0 -5)" "armR translate(0 -5) rotate(-50 95 65)" "body translate(0 -5)" "eyesOpen translate(0 -5)" "smile translate(0 -5)")
   ("shadow translate(14 20.6) scale(0.8)" "armL translate(0 -10)" "armR translate(0 -10) rotate(-80 95 65)" "body translate(0 -10)" "eyesShut translate(0 -10)" "smile translate(0 -10)")
   ("shadow translate(7 10.3) scale(0.9)" "armL translate(0 -5)" "armR translate(0 -5) rotate(-50 95 65)" "body translate(0 -5)" "eyesOpen translate(0 -5)" "smile translate(0 -5)"))
  waiting
  (("shadow" "armL" "armR" "body" "eyesOpen" "mouthSmall" "bubble" "dots")
   ("shadow translate(3.5 5.15) scale(0.95)" "armL translate(0 -3)" "armR translate(0 -3) rotate(-25 95 65)" "body translate(0 -3)" "eyesOpen translate(1.5 -4)" "mouthSmall translate(0 -3)" "bubble translate(0 -2)" "dots translate(0 -4)")
   ("shadow translate(7 10.3) scale(0.9)" "armL translate(0 -5)" "armR translate(0 -5)" "body translate(0 -5)" "eyesShut translate(0 -5)" "mouthSmall translate(0 -5)" "bubble translate(0 -3)" "dots translate(0 -3)"))
  asleep
  (("shadow" "armL translate(0 3)" "armR translate(0 3)" "body translate(0 3)" "eyesShut translate(0 5)" "mouthSmall translate(0 4)" "z translate(0 4)")
   ("shadow" "armL translate(0 2)" "armR translate(0 2)" "body translate(0 2)" "eyesShut translate(0 4)" "mouthSmall translate(0 3)" "z translate(5 -4)" "z translate(35 14) scale(0.7)")
   ("shadow translate(3.5 5.15) scale(0.95)" "armL translate(0 1)" "armR translate(0 1)" "body translate(0 1)" "eyesShut translate(0 3)" "mouthSmall translate(0 2)" "z translate(11 -13)" "z translate(15 5) scale(0.9)"))))
