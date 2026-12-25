;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Squiggle"
 :wish "a purple octopus with curly arms that wave"
 :parts
 (("legs" . "<g fill=\"none\" stroke-width=\"7\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><g stroke=\"#7d45c9\"><path d=\"M52 66 C52 80 44 90 34 94 C24 98 16 92 19 85 C22 79 30 81 28 87\"/><path d=\"M88 66 C88 80 96 90 106 94 C116 98 124 92 121 85 C118 79 110 81 112 87\"/></g><g stroke=\"#9b5de5\"><path d=\"M63 68 C64 82 63 92 57 99 C52 105 43 102 45 95 C47 90 53 92 51 96\"/><path d=\"M77 68 C76 82 77 92 83 99 C88 105 97 102 95 95 C93 90 87 92 89 96\"/></g></g><g fill=\"#d9bcfa\"><circle cx=\"63\" cy=\"80\" r=\"1.5\"/><circle cx=\"61\" cy=\"88\" r=\"1.5\"/><circle cx=\"77\" cy=\"80\" r=\"1.5\"/><circle cx=\"79\" cy=\"88\" r=\"1.5\"/><circle cx=\"47\" cy=\"83\" r=\"1.5\"/><circle cx=\"93\" cy=\"83\" r=\"1.5\"/></g>")
  ("head" . "<path d=\"M42 64 C34 48 36 14 70 14 C104 14 106 48 98 64 C95 76 45 76 42 64 Z\" fill=\"#9b5de5\"/><path d=\"M48 34 C50 26 55 22 61 20\" fill=\"none\" stroke=\"#d9bcfa\" stroke-width=\"4\" stroke-linecap=\"round\"/><g fill=\"#7d45c9\"><circle cx=\"82\" cy=\"22\" r=\"3\"/><circle cx=\"90\" cy=\"30\" r=\"2.2\"/><circle cx=\"80\" cy=\"30\" r=\"1.6\"/></g><g fill=\"#f58ac0\"><ellipse cx=\"49\" cy=\"57\" rx=\"4.5\" ry=\"2.8\"/><ellipse cx=\"91\" cy=\"57\" rx=\"4.5\" ry=\"2.8\"/></g>")
  ("waveL" . "<path d=\"M46 60 C32 62 24 54 22 42 C20 30 8 28 7 38 C6 46 15 47 15 41\" fill=\"none\" stroke=\"#8b50d8\" stroke-width=\"7\" stroke-linecap=\"round\"/><g fill=\"#d9bcfa\"><circle cx=\"33\" cy=\"58\" r=\"1.5\"/><circle cx=\"26\" cy=\"52\" r=\"1.5\"/><circle cx=\"22\" cy=\"43\" r=\"1.5\"/></g>")
  ("waveR" . "<path d=\"M94 60 C108 62 116 54 118 42 C120 30 132 28 133 38 C134 46 125 47 125 41\" fill=\"none\" stroke=\"#8b50d8\" stroke-width=\"7\" stroke-linecap=\"round\"/><g fill=\"#d9bcfa\"><circle cx=\"107\" cy=\"58\" r=\"1.5\"/><circle cx=\"114\" cy=\"52\" r=\"1.5\"/><circle cx=\"118\" cy=\"43\" r=\"1.5\"/></g>")
  ("restL" . "<path d=\"M46 62 C34 62 27 69 18 69 C7 69 5 57 12 55 C19 54 20 62 15 62\" fill=\"none\" stroke=\"#8b50d8\" stroke-width=\"7\" stroke-linecap=\"round\"/>")
  ("restR" . "<path d=\"M94 62 C106 62 113 69 122 69 C133 69 135 57 128 55 C121 54 120 62 125 62\" fill=\"none\" stroke=\"#8b50d8\" stroke-width=\"7\" stroke-linecap=\"round\"/>")
  ("eyes" . "<g fill=\"#ffffff\"><ellipse cx=\"58\" cy=\"46\" rx=\"7\" ry=\"8\"/><ellipse cx=\"82\" cy=\"46\" rx=\"7\" ry=\"8\"/></g>")
  ("pupils" . "<g fill=\"#2b1647\"><circle cx=\"59\" cy=\"47\" r=\"4\"/><circle cx=\"81\" cy=\"47\" r=\"4\"/></g><g fill=\"#ffffff\"><circle cx=\"60.5\" cy=\"45.3\" r=\"1.4\"/><circle cx=\"82.5\" cy=\"45.3\" r=\"1.4\"/></g>")
  ("eyesShut" . "<path d=\"M52 46 Q58 51 64 46 M76 46 Q82 51 88 46\" fill=\"none\" stroke=\"#2b1647\" stroke-width=\"2.6\" stroke-linecap=\"round\"/>")
  ("smile" . "<path d=\"M62 57 Q70 60 78 57 Q77 67 70 67 Q63 67 62 57 Z\" fill=\"#2b1647\"/><path d=\"M66 64 Q70 60.5 74 64 Q72 66.5 70 66.5 Q68 66.5 66 64 Z\" fill=\"#f58ac0\"/>")
  ("mouthSmall" . "<path d=\"M65 60 Q70 63 75 60\" fill=\"none\" stroke=\"#2b1647\" stroke-width=\"2.4\" stroke-linecap=\"round\"/>")
  ("mouthSleep" . "<ellipse cx=\"70\" cy=\"61\" rx=\"2.8\" ry=\"3\" fill=\"#2b1647\"/>")
  ("alert" . "<path d=\"M20 6 C30 6 36 12 36 20 C36 24 34 27 32 29 L36 36 L27 33 C25 34 22 34 20 34 C10 34 4 28 4 20 C4 12 10 6 20 6 Z\" fill=\"#f5b82e\"/><path d=\"M20 12 L20 21\" stroke=\"#2b1647\" stroke-width=\"4\" stroke-linecap=\"round\"/><circle cx=\"20\" cy=\"27.5\" r=\"2.3\" fill=\"#2b1647\"/>")
  ("z" . "<path d=\"M106 28 L114 28 L106 38 L114 38\" fill=\"none\" stroke=\"#a77bea\" stroke-width=\"3\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("waveL" "waveR" "legs" "head" "eyes" "pupils" "smile")
   ("waveL translate(0 -4) rotate(12 46 60)" "waveR translate(0 -4) rotate(-12 94 60)" "legs" "head translate(0 -4)" "eyes translate(0 -4)" "pupils translate(0 -4)" "smile translate(0 -4)")
   ("waveL rotate(-6 46 60)" "waveR rotate(6 94 60)" "legs" "head" "eyesShut" "smile")
   ("waveL translate(0 -4) rotate(12 46 60)" "waveR translate(0 -4) rotate(-12 94 60)" "legs" "head translate(0 -4)" "eyes translate(0 -4)" "pupils translate(0 -5)" "smile translate(0 -4)"))
  waiting
  (("restL" "waveR" "legs" "head" "eyes" "pupils" "mouthSmall" "alert")
   ("restL" "waveR rotate(-12 94 60)" "legs" "head" "eyes" "pupils translate(-2 -2)" "mouthSmall" "alert translate(0 -2)")
   ("restL" "waveR" "legs" "head" "eyesShut" "mouthSmall" "alert")
   ("restL" "waveR rotate(-12 94 60)" "legs" "head" "eyes" "pupils" "mouthSmall" "alert translate(0 -2)"))
  asleep
  (("restL" "restR" "legs" "head" "eyesShut" "mouthSleep" "z")
   ("restL translate(0 1)" "restR translate(0 1)" "legs" "head translate(0 1)" "eyesShut translate(0 1)" "mouthSleep translate(0 1)" "z translate(4 -7)")
   ("restL translate(0 2)" "restR translate(0 2)" "legs" "head translate(0 2)" "eyesShut translate(0 2)" "mouthSleep translate(0 2)" "z" "z translate(9 -15)")
   ("restL translate(0 1)" "restR translate(0 1)" "legs" "head translate(0 1)" "eyesShut translate(0 1)" "mouthSleep translate(0 1)" "z translate(4 -7)" "z translate(14 -21)"))))
