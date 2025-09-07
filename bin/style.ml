open Notty

(* UI styling functions *)
let title = A.(fg lightcyan ++ st bold)
let subtitle = A.(fg white)
let text = A.(fg lightblack)
let error = A.(fg lightred)
let separator = A.(fg lightblack)

(* Chart-specific styling functions *)
let chart_title colour = A.(fg colour ++ st bold)
let chart_border colour = A.(fg colour)
let chart_content colour = A.(fg colour)

(* Chart colours *)
let chart_colours =
  [|
    A.lightred;
    A.lightgreen;
    A.lightblue;
    A.lightyellow;
    A.lightmagenta;
    A.lightcyan;
    A.red;
    A.green;
    A.blue;
    A.magenta;
    A.cyan;
    A.yellow;
    A.white;
    A.lightblack;
  |]
