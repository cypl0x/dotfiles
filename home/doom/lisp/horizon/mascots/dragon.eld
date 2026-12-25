;;; A mascot that comes with Horizon, as data.  -*- lisp-data -*-
;; Drawn by the model as any mascot is (`horizon-mascot-make'), from the wish below.
(:name "Puff"
 :wish "a tiny green dragon with small wings; a small puff of smoke when glad"
 :parts
 (("tail" . "<path d='M54 86 C42 100 24 100 19 84 L26 82 C30 90 42 87 50 74 Z' fill='#4cc271' stroke='#1f7a45' stroke-width='2' stroke-linejoin='round'/><path d='M22 86 L11 82 L19 69 L31 79 Z' fill='#f2a541' stroke='#b86f1c' stroke-width='2' stroke-linejoin='round'/>")
  ("wingL" . "<path d='M52 70 L22 46 Q21 56 25 62 Q31 61 33 68 Q40 67 42 75 Q48 74 52 78 Z' fill='#f2a541' stroke='#b86f1c' stroke-width='2' stroke-linejoin='round'/><path d='M50 71 L25 62 M50 72 L33 68' fill='none' stroke='#b86f1c' stroke-width='1.5' stroke-linecap='round'/>")
  ("wingR" . "<path d='M80 70 L112 52 Q112 61 107 66 Q101 65 99 71 Q93 70 90 77 Q84 75 80 78 Z' fill='#f2a541' stroke='#b86f1c' stroke-width='2' stroke-linejoin='round'/><path d='M82 71 L107 66 M82 72 L99 71' fill='none' stroke='#b86f1c' stroke-width='1.5' stroke-linecap='round'/>")
  ("body" . "<ellipse cx='66' cy='79' rx='21' ry='22' fill='#4cc271' stroke='#1f7a45' stroke-width='2'/><ellipse cx='69' cy='82' rx='13' ry='17' fill='#f6e09a'/><path d='M58 76 H80 M57 83 H81 M59 90 H79' fill='none' stroke='#d9b85c' stroke-width='1.5' stroke-linecap='round'/><ellipse cx='54' cy='100' rx='10' ry='5' fill='#4cc271' stroke='#1f7a45' stroke-width='2'/><ellipse cx='80' cy='100' rx='10' ry='5' fill='#4cc271' stroke='#1f7a45' stroke-width='2'/><path d='M52 71 Q50 80 57 83' fill='none' stroke='#1f7a45' stroke-width='8' stroke-linecap='round'/><path d='M52 71 Q50 80 57 83' fill='none' stroke='#4cc271' stroke-width='4.5' stroke-linecap='round'/>")
  ("arm" . "<path d='M80 72 L88 82' fill='none' stroke='#1f7a45' stroke-width='8' stroke-linecap='round'/><path d='M80 72 L88 82' fill='none' stroke='#4cc271' stroke-width='4.5' stroke-linecap='round'/>")
  ("head" . "<path d='M52 29 L46 14 L61 24 Z M76 23 L86 11 L87 28 Z' fill='#f6e09a' stroke='#b86f1c' stroke-width='2' stroke-linejoin='round'/><path d='M62 24 L68 14 L75 24 Z' fill='#f2a541' stroke='#b86f1c' stroke-width='2' stroke-linejoin='round'/><path d='M45 41 C45 27 56 21 69 21 C84 21 94 29 94 42 C98 47 97 58 86 61 C78 63 68 62 62 59 C51 58 45 51 45 41 Z' fill='#4cc271' stroke='#1f7a45' stroke-width='2'/><ellipse cx='79' cy='51' rx='15' ry='8' fill='#7ddb97'/><circle cx='75' cy='47' r='1.5' fill='#1f7a45'/><circle cx='87' cy='47' r='1.5' fill='#1f7a45'/><ellipse cx='54' cy='49' rx='4' ry='2.5' fill='#f79a8b'/>")
  ("eyesOpen" . "<ellipse cx='63' cy='37' rx='6' ry='7' fill='#ffffff' stroke='#1f7a45' stroke-width='1'/><ellipse cx='82' cy='36' rx='5.5' ry='6.5' fill='#ffffff' stroke='#1f7a45' stroke-width='1'/><circle cx='65' cy='38' r='3.8' fill='#20303a'/><circle cx='83' cy='37' r='3.6' fill='#20303a'/><circle cx='66.3' cy='36.3' r='1.3' fill='#ffffff'/><circle cx='84.3' cy='35.3' r='1.3' fill='#ffffff'/>")
  ("eyesShut" . "<path d='M57 38 Q63 43 69 38 M77 37 Q82 42 88 37' fill='none' stroke='#20303a' stroke-width='2.2' stroke-linecap='round'/>")
  ("smile" . "<path d='M70 53 Q80 61 91 52 Q80 55 70 53 Z' fill='#a83a44' stroke='#1f7a45' stroke-width='1.8' stroke-linejoin='round'/>")
  ("mouthSmall" . "<path d='M76 55 Q81 53.5 86 55' fill='none' stroke='#1f7a45' stroke-width='2' stroke-linecap='round'/>")
  ("smokeSmall" . "<g fill='#9aa7b5'><circle cx='102' cy='43' r='3.5'/><circle cx='107' cy='40' r='4'/></g>")
  ("smokeBig" . "<g fill='#9aa7b5'><circle cx='109' cy='31' r='5.5'/><circle cx='117' cy='29' r='6.5'/><circle cx='113' cy='23' r='6'/></g><path d='M111 27 Q115 23 118 27' fill='none' stroke='#74828f' stroke-width='1.5' stroke-linecap='round'/>")
  ("zSmall" . "<path d='M101 40 H108 L101 48 H108' fill='none' stroke='#7a8fd6' stroke-width='2.5' stroke-linecap='round' stroke-linejoin='round'/>")
  ("zBig" . "<path d='M113 20 H123 L113 32 H123' fill='none' stroke='#7a8fd6' stroke-width='3' stroke-linecap='round' stroke-linejoin='round'/>"))
 :made-of
 (glad
  (("tail" "wingL" "wingR" "body" "arm" "head" "eyesOpen" "smile")
   ("tail translate(0 -4) rotate(5 50 84)" "wingL translate(0 -4) rotate(14 52 72)" "wingR translate(0 -4) rotate(-10 80 72)" "body translate(0 -4)" "arm translate(0 -4) rotate(-70 80 72)" "head translate(0 -4)" "eyesOpen translate(0 -4)" "smile translate(0 -4)" "smokeSmall")
   ("tail" "wingL rotate(-8 52 72)" "wingR rotate(8 80 72)" "body" "arm rotate(-95 80 72)" "head" "eyesShut" "smile" "smokeSmall translate(1 -3)" "smokeBig")
   ("tail translate(0 -2) rotate(5 50 84)" "wingL translate(0 -2) rotate(10 52 72)" "wingR translate(0 -2) rotate(-8 80 72)" "body translate(0 -2)" "arm translate(0 -2) rotate(-70 80 72)" "head translate(0 -2)" "eyesOpen translate(0 -2)" "smile translate(0 -2)" "smokeBig translate(3 -8)"))
  waiting
  (("tail" "wingL rotate(-12 52 72)" "wingR rotate(12 80 72)" "body" "arm" "head" "eyesOpen" "mouthSmall")
   ("tail rotate(7 50 84)" "wingL rotate(-12 52 72)" "wingR rotate(12 80 72)" "body" "arm" "head rotate(5 68 60)" "eyesOpen rotate(5 68 60)" "mouthSmall rotate(5 68 60)")
   ("tail" "wingL rotate(-12 52 72)" "wingR rotate(12 80 72)" "body" "arm rotate(-60 80 72)" "head rotate(5 68 60)" "eyesShut rotate(5 68 60)" "mouthSmall rotate(5 68 60)")
   ("tail rotate(7 50 84)" "wingL rotate(-12 52 72)" "wingR rotate(12 80 72)" "body" "arm rotate(-85 80 72)" "head" "eyesOpen" "mouthSmall"))
  asleep
  (("tail" "wingL rotate(-32 52 72)" "wingR rotate(34 80 72)" "body" "arm" "head translate(1 11) rotate(6 68 60)" "eyesShut translate(1 11) rotate(6 68 60)" "mouthSmall translate(1 11) rotate(6 68 60)")
   ("tail" "wingL rotate(-30 52 72)" "wingR rotate(32 80 72)" "body" "arm" "head translate(1 10) rotate(6 68 60)" "eyesShut translate(1 10) rotate(6 68 60)" "mouthSmall translate(1 10) rotate(6 68 60)" "zSmall")
   ("tail" "wingL rotate(-28 52 72)" "wingR rotate(30 80 72)" "body" "arm" "head translate(1 9) rotate(6 68 60)" "eyesShut translate(1 9) rotate(6 68 60)" "mouthSmall translate(1 9) rotate(6 68 60)" "zSmall translate(2 -4)" "zBig")
   ("tail" "wingL rotate(-30 52 72)" "wingR rotate(32 80 72)" "body" "arm" "head translate(1 10) rotate(6 68 60)" "eyesShut translate(1 10) rotate(6 68 60)" "mouthSmall translate(1 10) rotate(6 68 60)" "zBig translate(3 -7)"))))
