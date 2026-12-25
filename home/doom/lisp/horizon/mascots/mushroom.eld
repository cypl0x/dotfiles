;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Toadstool"
 :wish "a red mushroom with white dots, a face on its stem; it bounces"
 :parts
 (("shadow" . "<ellipse cx=\"70\" cy=\"103\" rx=\"25\" ry=\"3.5\" fill=\"#8a8f98\" fill-opacity=\"0.45\"/>")
  ("stem" . "<path d=\"M55 54 C55 68 49 80 49 90 C49 99 57 102 70 102 C83 102 91 99 91 90 C91 80 85 68 85 54 Z\" fill=\"#f3dfbf\" stroke=\"#8a5a3c\" stroke-width=\"2\" stroke-linejoin=\"round\"/><ellipse cx=\"57\" cy=\"84\" rx=\"3.6\" ry=\"2.3\" fill=\"#f0a08c\"/><ellipse cx=\"83\" cy=\"84\" rx=\"3.6\" ry=\"2.3\" fill=\"#f0a08c\"/>")
  ("cap" . "<path d=\"M28 56 C26 32 46 15 70 15 C94 15 114 32 112 56 C112 62 98 65 70 65 C42 65 28 62 28 56 Z\" fill=\"#d93636\" stroke=\"#8f1f24\" stroke-width=\"2\" stroke-linejoin=\"round\"/><path d=\"M38 59 C50 55 90 55 102 59 C94 62 84 63 70 63 C56 63 46 62 38 59 Z\" fill=\"#a8282c\"/><ellipse cx=\"68\" cy=\"29\" rx=\"9\" ry=\"7\" fill=\"#ffffff\"/><ellipse cx=\"45\" cy=\"41\" rx=\"6.5\" ry=\"6\" fill=\"#ffffff\"/><ellipse cx=\"92\" cy=\"39\" rx=\"7\" ry=\"6.5\" fill=\"#ffffff\"/><circle cx=\"70\" cy=\"47\" r=\"4.5\" fill=\"#ffffff\"/><circle cx=\"104\" cy=\"52\" r=\"3\" fill=\"#ffffff\"/><circle cx=\"35\" cy=\"53\" r=\"2.6\" fill=\"#ffffff\"/>")
  ("arm_left" . "<path d=\"M53 80 Q44 82 40 89\" fill=\"none\" stroke=\"#8a5a3c\" stroke-width=\"7\" stroke-linecap=\"round\"/><path d=\"M53 80 Q44 82 40 89\" fill=\"none\" stroke=\"#f3dfbf\" stroke-width=\"4\" stroke-linecap=\"round\"/>")
  ("arm_right" . "<path d=\"M87 80 Q96 82 100 89\" fill=\"none\" stroke=\"#8a5a3c\" stroke-width=\"7\" stroke-linecap=\"round\"/><path d=\"M87 80 Q96 82 100 89\" fill=\"none\" stroke=\"#f3dfbf\" stroke-width=\"4\" stroke-linecap=\"round\"/>")
  ("eyes_open" . "<ellipse cx=\"63\" cy=\"76\" rx=\"2.8\" ry=\"3.8\" fill=\"#3a2620\"/><ellipse cx=\"77\" cy=\"76\" rx=\"2.8\" ry=\"3.8\" fill=\"#3a2620\"/><circle cx=\"64\" cy=\"74.5\" r=\"1\" fill=\"#ffffff\"/><circle cx=\"78\" cy=\"74.5\" r=\"1\" fill=\"#ffffff\"/>")
  ("eyes_shut" . "<path d=\"M59.5 76 Q63 79 66.5 76 M73.5 76 Q77 79 80.5 76\" fill=\"none\" stroke=\"#3a2620\" stroke-width=\"1.8\" stroke-linecap=\"round\"/>")
  ("smile" . "<path d=\"M64 84 Q70 94 76 84 Z\" fill=\"#8f1f24\" stroke=\"#3a2620\" stroke-width=\"1.5\" stroke-linejoin=\"round\"/>")
  ("mouth_small" . "<path d=\"M67 87 Q70 89 73 87\" fill=\"none\" stroke=\"#3a2620\" stroke-width=\"1.8\" stroke-linecap=\"round\"/>")
  ("alert" . "<path d=\"M121 14 L129 14 L127 30 L123 30 Z\" fill=\"#e8962e\" stroke=\"#9a5a10\" stroke-width=\"1.2\" stroke-linejoin=\"round\"/><circle cx=\"125\" cy=\"36\" r=\"3\" fill=\"#e8962e\" stroke=\"#9a5a10\" stroke-width=\"1.2\"/>")
  ("z" . "<path d=\"M108 24 L116 24 L108 34 L116 34\" fill=\"none\" stroke=\"#5b8fd6\" stroke-width=\"2.6\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("shadow" "arm_left" "arm_right" "stem" "cap" "eyes_open" "smile")
   ("shadow translate(10.5 15.45) scale(0.85)" "arm_left translate(0 -7) rotate(50 53 80)" "arm_right translate(0 -7) rotate(-50 87 80)" "stem translate(0 -7)" "cap translate(0 -8)" "eyes_open translate(0 -7)" "smile translate(0 -7)")
   ("shadow translate(21 30.9) scale(0.7)" "arm_left translate(0 -12) rotate(80 53 80)" "arm_right translate(0 -12) rotate(-80 87 80)" "stem translate(0 -12)" "cap translate(0 -13)" "eyes_shut translate(0 -12)" "smile translate(0 -12)")
   ("shadow" "arm_left rotate(20 53 80)" "arm_right rotate(-20 87 80)" "stem" "cap translate(0 3)" "eyes_open translate(0 1)" "smile translate(0 1)"))
  waiting
  (("shadow" "arm_left" "arm_right rotate(-60 87 80)" "stem" "cap" "eyes_open" "mouth_small" "alert")
   ("shadow" "arm_left" "arm_right rotate(-85 87 80)" "stem" "cap rotate(2 70 60)" "eyes_open translate(1 0)" "mouth_small" "alert translate(0 -3)")
   ("shadow" "arm_left" "arm_right rotate(-60 87 80)" "stem" "cap" "eyes_shut" "mouth_small" "alert")
   ("shadow" "arm_left" "arm_right rotate(-85 87 80)" "stem" "cap rotate(-2 70 60)" "eyes_open translate(-1 0)" "mouth_small" "alert translate(0 -3)"))
  asleep
  (("shadow" "arm_left" "arm_right" "stem" "cap translate(0 3)" "eyes_shut translate(0 2)" "mouth_small translate(0 1)" "z translate(2 0)")
   ("shadow" "arm_left" "arm_right" "stem" "cap translate(0 2)" "eyes_shut translate(0 2)" "mouth_small translate(0 1)" "z translate(6 -7)")
   ("shadow" "arm_left" "arm_right" "stem" "cap translate(0 1)" "eyes_shut translate(0 2)" "mouth_small translate(0 1)" "z translate(10 -14)" "z translate(2 0)")
   ("shadow" "arm_left" "arm_right" "stem" "cap translate(0 2)" "eyes_shut translate(0 2)" "mouth_small translate(0 1)" "z translate(14 -20)" "z translate(6 -7)"))))
