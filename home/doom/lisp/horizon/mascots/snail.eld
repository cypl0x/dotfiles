;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Spira"
 :wish "a snail with a spiral shell and long eye stalks"
 :parts
 (("body" . "<path d=\"M10 98 C22 94 26 82 42 80 L78 80 C90 80 92 72 94 62 C96 52 106 49 114 52 C126 56 127 70 122 80 C118 92 108 98 96 98 Z\" fill=\"#8cc56a\" stroke=\"#4d8a3f\" stroke-width=\"2.5\" stroke-linejoin=\"round\"/><path d=\"M26 93 H98\" fill=\"none\" stroke=\"#6aa850\" stroke-width=\"2.5\" stroke-linecap=\"round\"/><ellipse cx=\"101\" cy=\"70\" rx=\"4\" ry=\"2.6\" fill=\"#f09a8c\"/><ellipse cx=\"119\" cy=\"70\" rx=\"3.4\" ry=\"2.6\" fill=\"#f09a8c\"/>")
  ("shell" . "<circle cx=\"54\" cy=\"58\" r=\"30\" fill=\"#e89a55\" stroke=\"#a8552a\" stroke-width=\"2.5\"/><path d=\"M54 58 a4 4 0 0 1 8 0 a8 8 0 0 1 -16 0 a12 12 0 0 1 24 0 a16 16 0 0 1 -32 0 a20 20 0 0 1 40 0 a24 24 0 0 1 -24 24\" fill=\"none\" stroke=\"#a8552a\" stroke-width=\"3\" stroke-linecap=\"round\"/>")
  ("stalks" . "<path d=\"M104 57 Q103 42 97 28 M114 57 Q116 42 122 28\" fill=\"none\" stroke=\"#4d8a3f\" stroke-width=\"7\" stroke-linecap=\"round\"/><path d=\"M104 58 Q103 42 97 28 M114 58 Q116 42 122 28\" fill=\"none\" stroke=\"#8cc56a\" stroke-width=\"3.5\" stroke-linecap=\"round\"/>")
  ("eyes" . "<circle cx=\"97\" cy=\"26\" r=\"7\" fill=\"#ffffff\" stroke=\"#4d8a3f\" stroke-width=\"2\"/><circle cx=\"122\" cy=\"26\" r=\"7\" fill=\"#ffffff\" stroke=\"#4d8a3f\" stroke-width=\"2\"/>")
  ("pupils" . "<circle cx=\"98\" cy=\"26\" r=\"3.4\" fill=\"#2b2f3a\"/><circle cx=\"123\" cy=\"26\" r=\"3.4\" fill=\"#2b2f3a\"/><circle cx=\"99.2\" cy=\"24.8\" r=\"1.1\" fill=\"#ffffff\"/><circle cx=\"124.2\" cy=\"24.8\" r=\"1.1\" fill=\"#ffffff\"/>")
  ("lids" . "<circle cx=\"97\" cy=\"26\" r=\"7\" fill=\"#8cc56a\" stroke=\"#4d8a3f\" stroke-width=\"2\"/><circle cx=\"122\" cy=\"26\" r=\"7\" fill=\"#8cc56a\" stroke=\"#4d8a3f\" stroke-width=\"2\"/><path d=\"M93 26 Q97 30 101 26 M118 26 Q122 30 126 26\" fill=\"none\" stroke=\"#2b2f3a\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("smile" . "<path d=\"M104 72 Q110 82 116 72 Z\" fill=\"#8a3340\" stroke=\"#2b2f3a\" stroke-width=\"1.8\" stroke-linejoin=\"round\"/>")
  ("mouth" . "<path d=\"M106 75 Q110 77 114 75\" fill=\"none\" stroke=\"#2b2f3a\" stroke-width=\"2\" stroke-linecap=\"round\"/>")
  ("mark" . "<circle cx=\"56\" cy=\"14\" r=\"9\" fill=\"#f2b632\" stroke=\"#a8701a\" stroke-width=\"2\"/><path d=\"M56 9 V15\" stroke=\"#2b2f3a\" stroke-width=\"2.6\" stroke-linecap=\"round\"/><circle cx=\"56\" cy=\"19\" r=\"1.5\" fill=\"#2b2f3a\"/>")
  ("z1" . "<path d=\"M107 20 H114 L107 28 H114\" fill=\"none\" stroke=\"#7a8fd0\" stroke-width=\"2.4\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>")
  ("z2" . "<path d=\"M121 9 H131 L121 20 H131\" fill=\"none\" stroke=\"#7a8fd0\" stroke-width=\"2.8\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"))
 :made-of
 (glad
  (("stalks" "body" "shell" "eyes" "pupils" "smile")
   ("stalks rotate(-6 109 60)" "body" "shell translate(0 -3)" "eyes rotate(-6 109 60)" "pupils rotate(-6 109 60)" "smile")
   ("stalks" "body" "shell" "lids" "smile")
   ("stalks rotate(6 109 60)" "body" "shell translate(0 -3)" "eyes rotate(6 109 60)" "pupils rotate(6 109 60)" "smile"))
  waiting
  (("stalks" "body" "shell" "eyes" "pupils" "mouth" "mark")
   ("stalks" "body" "shell" "eyes" "pupils translate(-3.5 -1)" "mouth" "mark translate(0 -2)")
   ("stalks" "body" "shell" "lids" "mouth" "mark")
   ("stalks rotate(-4 109 60)" "body" "shell" "eyes rotate(-4 109 60)" "pupils translate(-3.5 -1) rotate(-4 109 60)" "mouth" "mark translate(0 -2)"))
  asleep
  (("stalks translate(0 28) scale(1 0.5)" "body" "shell" "lids translate(0 14)" "mouth")
   ("stalks translate(0 28) scale(1 0.5)" "body" "shell translate(0 -1)" "lids translate(0 14)" "mouth" "z1")
   ("stalks translate(0 29.5) scale(1 0.47)" "body" "shell translate(0 -1)" "lids translate(0 15)" "mouth" "z1 translate(0 -3)" "z2")
   ("stalks translate(0 29.5) scale(1 0.47)" "body" "shell" "lids translate(0 15)" "mouth" "z2 translate(1 -4)"))))
