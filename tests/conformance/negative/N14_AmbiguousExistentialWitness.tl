type N14Hidden = exists (a:Type). { marker:Int };

function n14_ambiguous() : N14Hidden = { marker=42 };
