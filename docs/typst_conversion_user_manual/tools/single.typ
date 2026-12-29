// Compile one section on its own, for tools/compare.py:
//   typst compile --root <repo> --input section=/docs/user_manual/chapters/... single.typ out.pdf
// References to other sections are shown as "REF" instead of failing.
#import "/docs/user_manual/records.typ": record-rules
#set page(width: 40cm, height: auto, margin: 1cm)
#set text(hyphenate: false)
#set heading(numbering: none)
#set figure(numbering: none)
#show: record-rules
#show ref: [REF]
#include sys.inputs.section
