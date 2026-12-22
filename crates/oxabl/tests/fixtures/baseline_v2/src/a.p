&SCOPED-DEFINE folder "reports/"

DEFINE VARIABLE cName AS CHARACTER NO-UNDO.
DEFINE VARIABLE cKind AS CHARACTER NO-UNDO.

/* A span over two lines. */
RUN VALUE(cName +
          "-summary").

/* Two spans with one first line. */
RUN VALUE(cKind +
          "-first").
RUN VALUE(cKind +
          "-second").

/* A span that a macro reference cuts. */
RUN VALUE(cName +
          {&folder} +
          cKind).

/* A span that an include reference cuts. */
RUN VALUE(cName + {suffix.i} +
          cKind).

/* The same finding twice. */
RUN VALUE(cKind).
RUN VALUE(cKind).
