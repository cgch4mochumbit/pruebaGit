*---------------------------------------------------------------------------*
*- Programa    ¯ Tabfiles.Prg                                              -*  
*- Descripci¢n ¯ Crea una tabla en base a un array de archivos *.DBF.      -*
*- Fecha       ¯ 31.Ene.97                                                 -*  
*---------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TabFiles( cProc, nLine, cVar )
  Local cFile , cFecha , cNumDet, cFecDet
  Local cColor := SetColor() , sCreen := SaveScreen(0,0,24,79)
  Local oGet  := GetActive()
  Local cName := oGet:name 
  Local nlGet := Len( &cName ) , nRow  := oGet:row  , nCol  := oGet:col 
  Priva Fil , Fil1 , Col , Col1
  Priva lTabl  := lRet := TRUE , nCursor := SetCursor()
  Priva nSeekIte := "" , nNewPos := nIteTab := nPos1 := 0

  SetKey(F4,"")
  If Len(aFiles) == 0
     Error("No Hay Elementos a Escoger")
  Else 
    Fil := 5 ; Col := 60 ; Col1 := 74 ; nCol += nlGet
    Fil1 := If( Len(aFiles) > 13, Fil + 13, Fil + ( Len(aFiles) + 1 ) )
    Window(Fil,Col,Fil1,Col1," Manifiestos ",C_TABLA)
    SetColor( C_TABLA )
    While lTabl
       Achoice(Fil+1,Col+1,Fil1-1,Col1-1,aFiles,,"MovKey",nIteTab)
    End
    Window()
    If     LastKey() == ENTER
       SetColor( cColor )
       cFile   := aFiles[nPos1]
       cFecDet := Right( cFile,Len( cFile )-RAT("-",cFile) )
       cNumDet := SubStr( cFile,1,AT("-",cFile) -1 )
       &(ReadVar()) := PadL(cNumDet,8)
       @nRow,nCol+1 Say 'Llego el '+AllTrim(cFecDet) Color C_NORMAL
       KeyB Chr(13)
    ElseIf LastKey() == ESC
       lRet := FALSE
    EndIf
    SetColor( cColor ) ; SetCursor( nCursor )
  EndIf
  SetKey(F4,{|| TabFiles()})
Return( lRet )

*---------------------------------------------------------------------------*
* Funci¢n que controla el movimiento el movimiento del cursor y la pulsa-   *
* ci¢n de cualquier tecla dentro del Achoice.                               *
*---------------------------------------------------------------------------*
Function MovKey( nModo, nPos, nPos2 )
   Priv nKey := Lastkey(), nResult := 2
   If     nModo == 1     //*------->  TOP
      nIteTab := Len(aFiles) ; nResult := 0
   ElseIf nModo == 2                         //*------->  BOT
      nIteTab := 1 ;  nResult := 0
   Else
      If nKey == ENTER
         nResult := 0 ; lTabl := FALSE ; nPos1 := nIteTab := nPos
      ElseIf Chr(nKey) >= Chr(48).And.Chr(nKey) <= Chr(122)
         KeyB Chr(nKey)
         nSeekIte := SeekTabla()
         nNewPos := ASCAN(aFiles,{ |cPar| cPar = nSeekIte})
         If nNewPos > 0 ; nIteTab := nNewPos ; Else ; nSeekIte := "" ; Tone(300,2) ; EndIf
         nResult := 0
      ElseIf nKey == ESC
         lTabl := FALSE ; nResult := 0
      EndIf
   EndIf
Return( nResult )
*---------------------------------------------------------------------------*
*-                                                                         -*  
*-                                                                         -*
*-                                                                         -*  
*---------------------------------------------------------------------------*
  FuncTion SeekTabla
    Local GetList := {} , nSpace := Col1-Col
    Local nGet    := Space( nSpace - 1 )
    Local fFil    := Fil1+1 , fnCol  := Col1 - nSpace

    Window(fFil,fnCol,fFil+2,fnCol+nSpace,,C_TABLA)
    @fFil+1,fnCol+1 Get nGet Pict "@!"
    SetCursor( ON ) ; Read ; SetCursor( OFF )
    If LastKey() == ESC ; nGet := Space( nSpace ) ; EndIf
    Window()
  Return( AllTrim( nGet ) )



