#Include "atlantis.ch"
Procedure Addreg(cFile,nPos)
  SET EPOCH TO 1980
  SET DATE  TO BRIT

  OL_AutoYield(.T.)

  If PCount() # 2
     ? "Addreg <cFile>,<nPos>"
     Return
  EndIf

  Scroll()
  Netuse(cFile)
  nRecC:= RecCount()
  nFil:= Row(); nPos:= Val(nPos); nNum:= 0

  While nPos <= nRecC
     @nFil,5 Say Str(nNum++,8)
     DbGoto(nPos)
     If Recordlock()
        Repl Imgflg With "0"
        DbCommit(); DbUnlock()
     EndIf
     nPos++
  End
  DbCloseall()

Return
