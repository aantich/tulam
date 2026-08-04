type DiagnosticColor = DiagnosticRed + DiagnosticGreen + DiagnosticBlue;

function incomplete(c:DiagnosticColor) : Bool = match
    | DiagnosticRed -> True;
