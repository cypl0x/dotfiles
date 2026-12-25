;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Prickle"
 :wish "a cactus in a clay pot with a face and one pink flower; it sways a little"
 :parts
 (("pot" . "<path d=\"M50 86H90L85 106Q84.500 108 82 108H58Q55.500 108 55 106Z\" fill=\"#C8693F\"/><path d=\"M51 88H89L88 93H52Z\" fill=\"#A85230\"/><rect x=\"45\" y=\"78\" width=\"50\" height=\"11\" rx=\"3\" fill=\"#DB7F52\"/><path d=\"M60 100Q65 96 70 100T80 100\" fill=\"none\" stroke=\"#F0B48E\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("body" . "<rect x=\"50\" y=\"25\" width=\"40\" height=\"68\" rx=\"20\" fill=\"#4CA866\"/><path d=\"M61 30V41M70 28V41M79 30V41M61 70V80M70 70V80M79 70V80\" fill=\"none\" stroke=\"#35854D\" stroke-width=\"2\" stroke-linecap=\"round\"/><path d=\"M54 43L57 45M86 43L83 45M54 70L57 68M86 70L83 68M65 34L66 37M75 34L74 37\" fill=\"none\" stroke=\"#E9F2C4\" stroke-width=\"1.500\" stroke-linecap=\"round\"/><ellipse cx=\"57.500\" cy=\"58\" rx=\"3.500\" ry=\"2.200\" fill=\"#F29AA8\"/><ellipse cx=\"82.500\" cy=\"58\" rx=\"3.500\" ry=\"2.200\" fill=\"#F29AA8\"/>")
  ("arm_left" . "<path d=\"M55 65H43Q36 65 36 58V52\" fill=\"none\" stroke=\"#43995C\" stroke-width=\"11\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/><path d=\"M35 51L37 53M38 60L40 58M47 64L48 66\" fill=\"none\" stroke=\"#E9F2C4\" stroke-width=\"1.500\" stroke-linecap=\"round\"/>")
  ("arm_right" . "<path d=\"M85 60H97Q104 60 104 53V44\" fill=\"none\" stroke=\"#43995C\" stroke-width=\"11\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/><path d=\"M103 43L105 45M102 53L104 51M93 59L94 61\" fill=\"none\" stroke=\"#E9F2C4\" stroke-width=\"1.500\" stroke-linecap=\"round\"/>")
  ("flower" . "<g fill=\"#F0609E\"><circle cx=\"70\" cy=\"14\" r=\"4.800\"/><circle cx=\"76.700\" cy=\"18.800\" r=\"4.800\"/><circle cx=\"74.100\" cy=\"26.700\" r=\"4.800\"/><circle cx=\"65.900\" cy=\"26.700\" r=\"4.800\"/><circle cx=\"63.300\" cy=\"18.800\" r=\"4.800\"/></g><circle cx=\"70\" cy=\"21\" r=\"4\" fill=\"#FFD257\"/>")
  ("flower_closed" . "<path d=\"M70 12Q78 19 74 27H66Q62 19 70 12Z\" fill=\"#F0609E\"/><path d=\"M70 14Q73 20 70 27\" fill=\"none\" stroke=\"#C43F7B\" stroke-width=\"1.500\" stroke-linecap=\"round\"/><path d=\"M63 23Q66 28 70 25Q74 28 77 23Q76 30 70 30Q64 30 63 23Z\" fill=\"#35854D\"/>")
  ("eyes_open" . "<circle cx=\"62\" cy=\"51\" r=\"3.600\" fill=\"#1F3328\"/><circle cx=\"78\" cy=\"51\" r=\"3.600\" fill=\"#1F3328\"/><circle cx=\"63.200\" cy=\"49.700\" r=\"1.200\" fill=\"#FFFFFF\"/><circle cx=\"79.200\" cy=\"49.700\" r=\"1.200\" fill=\"#FFFFFF\"/>")
  ("eyes_shut" . "<path d=\"M58.500 51Q62 54 65.500 51M74.500 51Q78 54 81.500 51\" fill=\"none\" stroke=\"#1F3328\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("mouth_smile" . "<path d=\"M64.500 58H75.500Q74.500 65.500 70 65.500Q65.500 65.500 64.500 58Z\" fill=\"#1F3328\"/><path d=\"M67 63.500Q70 61 73 63.500Q72 65.500 70 65.500Q68 65.500 67 63.500Z\" fill=\"#F0708A\"/>")
  ("mouth_small" . "<path d=\"M66.500 61Q70 63 73.500 61\" fill=\"none\" stroke=\"#1F3328\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("mouth_sleep" . "<ellipse cx=\"70\" cy=\"61.500\" rx=\"2.200\" ry=\"1.800\" fill=\"#1F3328\"/>")
  ("alert" . "<path d=\"M120 18V31\" fill=\"none\" stroke=\"#E8952E\" stroke-width=\"5\" stroke-linecap=\"round\"/><circle cx=\"120\" cy=\"39.500\" r=\"2.900\" fill=\"#E8952E\"/>")
  ("z" . "<path d=\"M98 27H106L98 36H106\" fill=\"none\" stroke=\"#7F8CD0\" stroke-width=\"2.600\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("arm_left rotate(-3 70 86)" "arm_right rotate(-3 70 86)" "body rotate(-3 70 86)" "eyes_open rotate(-3 70 86)" "mouth_smile rotate(-3 70 86)" "flower rotate(-3 70 86)" "pot")
   ("arm_left translate(0 -3)" "arm_right translate(0 -3) rotate(-14 88 60)" "body translate(0 -3)" "eyes_open translate(0 -3)" "mouth_smile translate(0 -3)" "flower translate(0 -3) rotate(12 70 21)" "pot")
   ("arm_left rotate(3 70 86)" "arm_right rotate(3 70 86) rotate(10 88 60)" "body rotate(3 70 86)" "eyes_shut rotate(3 70 86)" "mouth_smile rotate(3 70 86)" "flower rotate(3 70 86)" "pot")
   ("arm_left translate(0 -3) rotate(8 52 65)" "arm_right translate(0 -3) rotate(-14 88 60)" "body translate(0 -3)" "eyes_open translate(0 -3)" "mouth_smile translate(0 -3)" "flower translate(0 -3) rotate(-12 70 21)" "pot"))
  waiting
  (("arm_left" "arm_right" "body" "eyes_open" "mouth_small" "flower" "pot" "alert")
   ("arm_left rotate(2 70 86)" "arm_right rotate(2 70 86)" "body rotate(2 70 86)" "eyes_open rotate(2 70 86) translate(2 -1)" "mouth_small rotate(2 70 86)" "flower rotate(2 70 86)" "pot" "alert translate(0 -3)")
   ("arm_left" "arm_right" "body" "eyes_shut" "mouth_small" "flower" "pot" "alert")
   ("arm_left rotate(-2 70 86)" "arm_right rotate(-2 70 86) rotate(-10 88 60)" "body rotate(-2 70 86)" "eyes_open rotate(-2 70 86)" "mouth_small rotate(-2 70 86)" "flower rotate(-2 70 86)" "pot" "alert translate(0 -3)"))
  asleep
  (("arm_left rotate(-3 70 86) rotate(-8 52 65)" "arm_right rotate(-3 70 86) rotate(12 88 60)" "body rotate(-3 70 86)" "eyes_shut rotate(-3 70 86)" "mouth_sleep rotate(-3 70 86)" "flower_closed rotate(-3 70 86)" "pot" "z")
   ("arm_left rotate(-4 70 86) rotate(-8 52 65)" "arm_right rotate(-4 70 86) rotate(12 88 60)" "body rotate(-4 70 86)" "eyes_shut rotate(-4 70 86)" "mouth_sleep rotate(-4 70 86)" "flower_closed rotate(-4 70 86)" "pot" "z translate(7 -7)" "z translate(-2 2)")
   ("arm_left rotate(-5 70 86) rotate(-8 52 65)" "arm_right rotate(-5 70 86) rotate(12 88 60)" "body rotate(-5 70 86)" "eyes_shut rotate(-5 70 86)" "mouth_sleep rotate(-5 70 86)" "flower_closed rotate(-5 70 86)" "pot" "z translate(16 -15)" "z translate(2 -1)")
   ("arm_left rotate(-4 70 86) rotate(-8 52 65)" "arm_right rotate(-4 70 86) rotate(12 88 60)" "body rotate(-4 70 86)" "eyes_shut rotate(-4 70 86)" "mouth_sleep rotate(-4 70 86)" "flower_closed rotate(-4 70 86)" "pot" "z translate(24 -21)" "z translate(9 -8)"))))
