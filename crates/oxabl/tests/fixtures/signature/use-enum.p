USING pkg.*.

DEFINE VARIABLE eColour AS Colour NO-UNDO.
DEFINE VARIABLE eStyle AS Style NO-UNDO.
DEFINE VARIABLE total AS INT64 NO-UNDO.

eColour = Colour:Blue.
eStyle = Style:Bold OR Style:Under.
total = eColour:GetValue() + Colour:Green:GetValue() + eStyle:GetValue().
MESSAGE total STRING(eColour) STRING(eStyle) eStyle:IsFlagSet(Style:Italic).
