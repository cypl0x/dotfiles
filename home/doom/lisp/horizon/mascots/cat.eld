;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Inky"
 :wish "a black cat with green eyes and a curled tail; it stretches when glad"
 :parts
 (("tail" . "<g fill=\"none\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><path d=\"M40 64C20 66 8 50 12 34C15 18 38 18 38 33C38 43 26 44 25 36\" stroke=\"#8b91a0\" stroke-width=\"10\"/><path d=\"M40 64C20 66 8 50 12 34C15 18 38 18 38 33C38 43 26 44 25 36\" stroke=\"#1b1b22\" stroke-width=\"6.5\"/></g>")
  ("leg" . "<path d=\"M82 62L83 94Q83 100 89 100L96 100Q100 95 94 93L95 62Z\" fill=\"#1b1b22\" stroke=\"#8b91a0\" stroke-width=\"1.8\" stroke-linejoin=\"round\"/>")
  ("body" . "<path d=\"M34 66C34 52 46 50 60 52C74 54 84 48 94 54C102 60 100 78 90 81C76 85 56 84 46 83C37 81 34 75 34 66Z\" fill=\"#1b1b22\" stroke=\"#8b91a0\" stroke-width=\"1.8\" stroke-linejoin=\"round\"/>")
  ("head" . "<path d=\"M84 42L85 18Q86 15 89 17L97 25Q102 24 107 25L115 17Q118 15 119 18L120 42C120 54 112 59 102 59C92 59 84 54 84 42Z\" fill=\"#1b1b22\" stroke=\"#8b91a0\" stroke-width=\"1.8\" stroke-linejoin=\"round\"/><path d=\"M88 22L93 27L88 32ZM116 22L111 27L116 32Z\" fill=\"#c77d8e\"/><path d=\"M99.5 47.5L104.5 47.5L102 50.5Z\" fill=\"#e08fa2\"/><path d=\"M102 50.5Q101 54.5 97.5 53M102 50.5Q103 54.5 106.5 53M89 49L77 47M89 52L78 54M115 49L127 47M115 52L126 54\" fill=\"none\" stroke=\"#8b91a0\" stroke-width=\"1.3\" stroke-linecap=\"round\"/>")
  ("eyes" . "<ellipse cx=\"94\" cy=\"40\" rx=\"5\" ry=\"5.5\" fill=\"#4fd06a\"/><ellipse cx=\"110\" cy=\"40\" rx=\"5\" ry=\"5.5\" fill=\"#4fd06a\"/><ellipse cx=\"94\" cy=\"40\" rx=\"1.8\" ry=\"4.3\" fill=\"#101014\"/><ellipse cx=\"110\" cy=\"40\" rx=\"1.8\" ry=\"4.3\" fill=\"#101014\"/><circle cx=\"95.8\" cy=\"37.8\" r=\"1.1\" fill=\"#ffffff\"/><circle cx=\"111.8\" cy=\"37.8\" r=\"1.1\" fill=\"#ffffff\"/>")
  ("shut" . "<path d=\"M89.5 40Q94 44.5 98.5 40M105.5 40Q110 44.5 114.5 40\" fill=\"none\" stroke=\"#4fd06a\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("z" . "<path d=\"M118 42L126 42L118 51L126 51\" fill=\"none\" stroke=\"#8b7bd8\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("tail" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg" "body" "head" "eyes")
   ("tail rotate(8 40 64)" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg" "body" "head translate(0 -2)" "shut translate(0 -2)")
   ("tail translate(3 -1)" "leg translate(-33 0)" "leg translate(-42 0)" "leg translate(16 10) rotate(-75 88 74)" "leg translate(10 14) rotate(-75 88 74)" "body rotate(16 44 74)" "head translate(6 26)" "shut translate(6 26)")
   ("tail translate(3 -1) rotate(10 40 64)" "leg translate(-33 0)" "leg translate(-42 0)" "leg translate(19 10) rotate(-75 88 74)" "leg translate(13 14) rotate(-75 88 74)" "body rotate(17 44 74)" "head translate(8 28)" "eyes translate(8 28)"))
  waiting
  (("tail translate(-3 11)" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg translate(-3 0)" "body translate(0 8) rotate(-22 46 74)" "head translate(-6 -4)" "eyes translate(-6 -4)")
   ("tail translate(-3 11) rotate(8 40 64)" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg translate(-3 0)" "body translate(0 8) rotate(-22 46 74)" "head translate(-6 -4) rotate(8 102 56)" "eyes translate(-6 -4) rotate(8 102 56)")
   ("tail translate(-3 11) rotate(4 40 64)" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg translate(-3 0) rotate(-50 88 68)" "body translate(0 8) rotate(-22 46 74)" "head translate(-6 -4) rotate(8 102 56)" "eyes translate(-6 -4) rotate(8 102 56)")
   ("tail translate(-3 11)" "leg translate(-33 0)" "leg translate(-9 0)" "leg translate(-42 0)" "leg translate(-3 0)" "body translate(0 8) rotate(-22 46 74)" "head translate(-6 -4)" "shut translate(-6 -4)"))
  asleep
  (("body translate(0 16)" "tail translate(0 15) rotate(62 40 64) translate(80 0) scale(-1 1)" "head translate(-4 40)" "shut translate(-4 40)" "z")
   ("body translate(0 12) scale(1 1.05)" "tail translate(0 14) rotate(62 40 64) translate(80 0) scale(-1 1)" "head translate(-4 39)" "shut translate(-4 39)" "z translate(3 -7)")
   ("body translate(0 12) scale(1 1.05)" "tail translate(0 14) rotate(62 40 64) translate(80 0) scale(-1 1)" "head translate(-4 39)" "shut translate(-4 39)" "z" "z translate(6 -16)")
   ("body translate(0 16)" "tail translate(0 15) rotate(62 40 64) translate(80 0) scale(-1 1)" "head translate(-4 40)" "shut translate(-4 40)" "z translate(3 -7)" "z translate(8 -26)"))))
