#Include "atlantis.ch"
Procedure DecodBox(cCade)
  Set Epoch To 1980
  Set Date  To French

  OL_AutoYield(.T.)

  If PCount() # 1
     ? "DecodBox <cCade>"
     Return
  EndIf

  Scroll(); cReturn:= ""
  For nI:= 1 To Len(cCade)
      cReturn+= Chr(Asc(SubS(cCade,nI,1))-17)
  Next
  ? cReturn

Return
