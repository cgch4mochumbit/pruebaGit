#Include "atlantis.ch"
Procedure Include(Source, Target)

  If PCount() # 2
     ? "Include <source> <target>"
     Return
  EndIf

  Netuse(target)
  Netuse(source)
  aFields(aName:= Array(FCount()))
  DbGotop()
  While !Eof()
     Select(target)
     If Recordadd()
        For nI:= 1 To FCount()
            If ascan(aName,Field(nI)) > 0
               Repl &(Field(nI)) With (source)->&(Field(nI))
            EndIf
        Next
        DbCommit(); DbUnlock()
     EndIf
     Select(source)
     DbSkip()
  End
  DbCloseall()

Return
