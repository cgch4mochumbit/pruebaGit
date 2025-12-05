*---------------------------------------------------------------------------*
*- Procedimiento  ¯ MTTO\                                                  -*
*- Autor          ¯                                                        -*
*- Fecha          ¯ 26 de Abril de 1993                                    -*
*-                                                                         -*
*---------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure CrtBrowse(nFil1,nCol1,nFil2,nCol2, cDbf, lModo, cFunctionPrn)
  Local nAuxfil1,nAuxcol1, lPrimero := TRUE, nH := 1, nR, cLista, cCampDb
  Priva nDfil1:=nFil1+1, nDcol1, nDfil2:=nFil2-1, nDcol2, cEliminado := "2"
  Priva cCestado :="", cCrtAud:="", lInsert:=FALSE, lDelete:=FALSE, aIndexKey := {}
  Priva aDescri:={}, aPicture:={}, aCampos :={}, aLong := {}, aEstados
  Priva nMaximo:=70, nLongReg:=0 , aCampView :={}, nTruncado:= 0, aSayDes:= {}
  Priva lModoCrt := If(lModo == NIL, .T., .F.)
  Priva cImpFunction := If( cFunctionPrn == NIL, NIL, cFunctionPrn )

  If !NetUse(cDbf)
     Error("Error en Apertura de Archivo")  ; Return
  Endif
  *------------------------  Cargar Claves de Indexados -------------------*
  While TRUE
    DbsetOrder( nH )
    cLlaves := IndexKey(nH++)  ; cLista := ""
    If !Empty( cLlaves )
       While TRUE
         nR := At('+', cLlaves)
         If nR<>0
            cCampDb = Upper(Alltrim(Subs(cLlaves,1,nR-1)))
         Else
            cCampDb = Upper(Alltrim(cLlaves))
         Endif
         If     Subs(cCampDb,4,3) = "DES"
            cCampDb := 'Descripci¢n'
         ElseIf Subs(cCampDb,4,3) = "COD"
            cCampDb := 'Codigo'
         ElseIf Subs(cCampDb,4,3) = "ARA"
            cCampDb := 'Arancel'
         ElseIf Subs(cCampDb,4,3) = "TIP"
            cCampDb := 'Tipo'
         ElseIf Subs(cCampDb,4,3) = "RUC"
            cCampDb := 'Ruc'
         ElseIf Subs(cCampDb,4,3) = "DIR"
            cCampDb := 'Direci¢n'
         ElseIf Subs(cCampDb,4,3) = "NUM"
            cCampDb := 'Numero'
         ElseIf Subs(cCampDb,4,3) = "ANO"
            cCampDb := 'A¤o'
         ElseIf Subs(cCampDb,4,3) = "PAI"
            cCampDb := 'Pa¡s'
         ElseIf Subs(cCampDb,4,3) = "SIT"
            cCampDb := 'Status'
         Endif
         cLista  += cCampDb + ' + '
         cLlaves := Subs(cLlaves, nR+1)
         If nR=0  ;  Exit  ; Endif
       Enddo
       AADD(aIndexKey, Subs(cLista, 1, Len(cLIsta)-2))
    Else
       Exit
    Endif
  Enddo
  *------------------------                             -------------------*
  DbsetOrder( 1 )             // Primer Indexado
  aStruct  := DbStruct()
  For i=1 to Len(aStruct)
    If Subs(aStruct[i][1],4,3)="FLG" .OR. Subs(aStruct[i][1],4,3)="AUD"
       If     Subs(aStruct[i][1],4,3)="FLG"
              cCestado=aStruct[i][1]
       ElseIf Subs(aStruct[i][1],4,3)="AUD"
              cCrtAud =aStruct[i][1]
       Endif
       Loop
    Endif
    AADD( aCampos, aStruct[i][1])
    AADD( aLong  , If(aStruct[i][3]<6,6,aStruct[i][3])) // 6 Longitud del Campo
    If nLongReg+aLong[i]<74   //75
       AADD( aCampView, aStruct[i][1])
    ElseIf lPrimero
       nTruncado := nLongReg  ; lPrimero := FALSE
    Endif
    nLongReg += aLong[i]+3
  Next
  nLongReg := If(nTruncado>0, --nTruncado, --nLongReg)
  GetInformacion()
  Asize(aDescri , Len(aCampView))
  AADD(aCampView, 'If(&cCestado="2","*"," ")')
  AADD (aDescri  , Chr(31))
  nDcol1 := Int((80-nLongReg)/2)  -1
  nDCol2 := nDCol1 + nLongReg     -1
  ShowTecla({"Esc","F1","F5","F6","F7"}, {"Salir ","Ayuda ","Busca ",;
             "Ordena ","Imprimir"})
  Window(nDFil1-2,nDCol1-1,nDFil2+1, nDCol1+nLongReg+2)
  Dbedit(nDfil1-1,nDcol1,nDfil2,nDcol1+nLongReg+1,aCampView,"CrtFunBrow",aPicture,;
         aDescri, "ÄÂÄ", " ³ ")
  Window()
  ShowTecla()
  Use
Return


*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Function CrtFunBrow(nModo,nPos)
 Local nKey:=Lastkey(),J,M, Primero

 If Chr(nKey) $ Chr(ARROW_UPP) + Chr(ARROW_DOW) + Chr(PGUP) + Chr(PGDN)+;
                    Chr(31) + Chr(30)
   If Str(nModo,1,0) $ "12"
      Tone(250,0)
   Endif
 Endif
 If nModo < 4
   //
 ElseIf nKey=ENTER .And. lModoCrt
        If IndexOrd() > 1   // Indexado Por Otros Campos
           MultiBox("Para poder realizar modificaci¢n, Cambie el ordenamiento",;
                    " Verifique ", { " Ok "}, C_Intenso)
           Return( DB_CONTINUAR )
        Endif
        nRegActual   := Recno()
        nCampos := Len(aCampos)
        nFilImp := nFilAux := Int((25-nCampos)/2)
        cClave  := cLlave  := IndexKey()  ;  aClave := {}
        cDatReg := &cLlave ; lModoReg := TRUE
        While At('+', cClave) != 0
          AADD( aClave, Upper(Subs(cClave, 1, 6)))
          cClave := Subs(cClave, 8)
        Enddo
        AADD( aClave, Upper(cClave))
        nCampClaves := Len( aClave )
        ShowTecla( {"Esc"},{"Salir"} )
        Window(nFilImp-2, 10, nFilImp+nCampos+1,70, "Modificaci¢n de Datos")
        SetCursor( ON )  ; cMulti := "" ; Primero := TRUE
        For  k :=1 to Len(aCampos)
           n      := Alltrim(Str(k,2,0))
           cVar&n := &(aCampos[k])
           cPic&n := aPicture[k]
           If Ascan(aClave, aCampos[k]) != 0
              If Primero
                 cMulti  :=  'cVar'+n
                 Primero := FALSE
              Else
                 cMulti  +=  '+cVar'+n
              Endif
              If nCampClaves = 1
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n) .And. NoExiste( cVar&n )
              ElseIf aCampos[k] = aClave[ nCampClaves ]
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n) .And. NoExiste( &cMulti)
              Else
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n)
              Endif
           Else
              @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n
           Endif
        Next
        Read
        SetCursor( OFF )
        If !(Str(Lastkey()) $ Str(ESC) + Str(PGDN) + Str(PGUP))
           If (Multibox("Grabar el registro","Confirmaci¢n",{" Si "," No "}))=1
              If RecordLock()
                 For K := 1 to Len(aCampos)
                   n       := Alltrim(Str(k,2,0))
                   cCamReg := aCampos[k]
                   Repl &cCamReg With cVar&n
                 Next
                 && ImgFlg Upgade
                 If ASCAN(aStruct, {|aVal| aVal[1] == "IMGFLG"}) > 0
                    Repl IMGFLG With iIf( IMGFLG="0","0","1")
                 EndIf
                 DbUnlock()
              Endif
           Endif
        Endif
        Keyb Chr(65)
        Go nRegActual
        ShowTecla()
        Window()
        Return( DB_REFRESCAR )
 ElseIf nKey=INSERT .And. lModoCrt
        If IndexOrd() > 1   // Indexado Por Otros Campos
           MultiBox("Para poder realizar ingreso, Cambie el ordenamiento",;
                    " Verifique ", { " Ok "}, C_Intenso)
           Return( DB_CONTINUAR )
        Endif
        nRegActual   := Recno()
        DbGobottom() ;  DbSkip()
        nCampos := Len(aCampos)
        nFilImp := nFilAux := Int((25-nCampos)/2)
        cClave  := cLlave  := IndexKey()  ;  aClave := {} ; lModoReg := FALSE
        While At('+', cClave) != 0
          AADD( aClave, Upper(Subs(cClave, 1, 6)))
          cClave := Subs(cClave, 8)
        Enddo
        AADD( aClave, Upper(cClave))
        nCampClaves := Len( aClave )
        ShowTecla( {"Esc"},{"Salir"} )
        Window(nFilImp-2, 10, nFilImp+nCampos+1,70, "Ingreso de Datos")
        SetCursor( ON )   ; cMulti := "" ; Primero := TRUE
        For  k :=1 to Len(aCampos)
           n      := Alltrim(Str(k,2,0))
           cVar&n := &(aCampos[k])
           cPic&n := aPicture[k]
           If Ascan(aClave, aCampos[k]) != 0
              If Primero
                 cMulti  :=  'cVar'+n
                 Primero := FALSE
              Else
                 cMulti  +=  '+cVar'+n
              Endif
              If nCampClaves = 1
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n) .And. NoExiste( cVar&n )
              ElseIf aCampos[k] = aClave[ nCampClaves ]
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n) .And. NoExiste( &cMulti)
              Else
                 @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n ;
                                Valid !Empty(cVar&n)
              Endif
           Else
              @nFilAux++, 12 Say aSayDes[k]+" ¯ " Get cVar&n Pict cPic&n
           Endif
        Next
        Read
        SetCursor( OFF )
        If !(Str(Lastkey()) $ Str(ESC) + Str(PGDN) + Str(PGUP))
           If (Multibox("Grabar el registro","Confirmaci¢n",{" Si "," No "}))=1
              If RecordAdd()
                 For K := 1 to Len(aCampos)
                   n       := Alltrim(Str(k,2,0))
                   cCamReg := aCampos[k]
                   Repl &cCamReg With cVar&n
                 Next
                 && ImgFlg Upgade
                 If ASCAN(aStruct, {|aVal| aVal[1] == "IMGFLG"}) > 0
                    Repl IMGFLG With "0"
                 EndIf
                 DbUnlock()
              Endif


              ShowTecla()
              Window()
              Keyb Chr(65)
              Return( DB_REFRESCAR )
           Endif
        Endif
        Keyb Chr(65)
        Go nRegActual
        ShowTecla()
        Window()
 ElseIf nKey=DEL .And. lModoCrt
        nCampos := Len(aCampos)
        nFilImp := nFilAux := Int((25-nCampos)/2)    // 14,67
        Window(nFilImp-2, 10, nFilImp+nCampos+1,70, "Informaci¢n")
        For  k :=1 to Len(aCampos)
           n      := Alltrim(Str(k,2,0))
           cVar&n := &(aCampos[k])
           cPic&n := aPicture[k]
           @nFilAux  , 12    Say aSayDes[k]+" ¯ "
           @nFilAux++, Col() Say cVar&n Pict cPic&n
        Next
        cMessage:=If(&cCestado=cEliminado,"Reactivar el registro",;
                                          "Eliminar el registro")
        If (Multibox(cMessage ,"Confirmaci¢n",{" Si "," No "}))=1
           If Recordlock()
              Repl &cCestado With If(&cCestado=" ","2", If(&cCestado="2","3",;
                                  If(&cCestado="3","2",&cCestado)))
              Repl &cCrtAud  With PuchCod( CD_USUARIO )
              If ASCAN(aStruct, {|aVal| aVal[1] == "IMGFLG"}) > 0
                 Repl IMGFLG With iIf( IMGFLG="0","0","1")
              EndIf
              DbUnlock()
              Keyb Chr(65)
           Endif
        Endif
        Window()
 ElseIf nKey=F5                          // Busqueda
        If (nOrd:=Indexord()) > 0
           xBuscar(aIndexKey[nOrd])
           Keyb Chr(65)
        Endif
 ElseIf nKey=F6                          // Ordenar
        DbfSeleIndex( Alias() )
        Keyb Chr(65)
        Return( DB_REFRESCAR )
 ElseIf nKey=F7                          // Impresi¢n
        If cImpFunction == NIL
           DbfList()
        Else
           Do &cImpFunction
        EndIf
        Keyb Chr(65)
 ElseIf nKey=ESC
        lShowMenu := TRUE
        Return(DB_CANCELAR)
 Endif
Return( DB_CONTINUAR )


*---------------------------------------------------------------------------*
*- Procedimiento  ¯ MTTO\SELECCION DE INDEXADO                             -*
*- Autor          ¯                                                        -*
*- Fecha          ¯ 26 de Abril de 1993                                    -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure DbfSeleIndex( cFileDbf )
  Local nIndices, nI:=1, nSelect, aIndices:={}

  While TRUE
    DbsetOrder(nI)
    If !Empty(IndexKey(nI))
       AADD(aIndices,aIndexKey[nI++])
    Else
       Exit
    Endif
  Enddo
  If Len(aIndices) > 0
     nSelect := CreaTabla(aIndices,"Ordenar Por")
     If nSelect > 0
        DbsetOrder( nSelect )
     Endif
  Else
     Error("El archivo no puede ser ordenado")
  Endif
Return


*---------------------------------------------------------------------------*
*- Procedimiento  ¯ MTTO\BUSQUEDA                                          -*
*- Autor          ¯                                                        -*
*- Fecha          ¯ 26 de Abril de 1993                                    -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure DbfSearch()
  Local nFil1:=7, nCol1:=39, cExp:=Spac(50), nReg:=Recno(), lFound:=FALSE

  ReadExit( TRUE )
  Window(nFil1, nCol1, nFil1+5 ,nCol1+39, "Busqueda", C_Intenso)
  While TRUE
    @nFil1+1, nCol1+1  Say "Clave ÄÄ> "+Subs(IndexKey(IndexOrd()),1,28)
    @nFil1+2, nCol1+1  Say "Expresi¢n "
    @nFil1+2, nCol1+11 Prompt Subs(cExp,1,27)
    @nFil1+4, nCol1+10 Prompt " OK "
    @nFil1+4, nCol1+22 Prompt " Cancelar "
    Menu To nSelect
    If Lastkey()=ESC  ;   Exit  ;  Endif
    If nSelect=1
       @nFil1+2, nCol1+11 Get cExp Pict "@!S27"
       Read
       If Lastkey()=ESC  ;   Exit  ;  Endif
       nSelect := 2
    ElseIf nSelect=2
       If Empty( cExp )
          Error("No se Ingreso Informaci¢n")
          Loop
       Endif
       If Dbseek(Alltrim(cExp))
          lFound :=TRUE
          Exit
       Else
          lFound :=FALSE
          Error("No se Encontro Informaci¢n")
       Endif
    ElseIf nSelect=3
       Exit
    Endif
  Enddo
  Window()
  ReadExit( FALSE )
  If !lFound
      Go nReg
  Endif
Return


*---------------------------------------------------------------------------*
*- Procedimiento  ¯ MTTO\LISTADO                                           -*
*- Autor          ¯                                                        -*
*- Fecha          ¯ 26 de Abril de 1993                                    -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure DbfList()
  Local J, cReporte:="", nPag:=1, nLinea:=0, nFil1 := 10, nCol1:=14
  Priva nLongitud:=0,cRefere:="", nCopias := 1

  For J=1 to Len(aStruct)
    If Subs(aStruct[J][1],4,3)="FLG" .OR. Subs(aStruct[J][1],4,3)="AUD"
       Loop
    Endif
    If     aStruct[J][2]="C"
           If J=1
              cReporte += aStruct[J][1]+'+Spac(2)'
           Else
              cReporte += '+'+aStruct[J][1]+'+Spac(2)'
           Endif
    ElseIf aStruct[J][2]="N"
           If J=1
              cReporte +=  'Str('+aStruct[J][1]+','+Str(aStruct[J][3])+','+;
                            Str(aStruct[J][4])+')'+'+Spac(2)'
           Else
              cReporte += '+Str('+aStruct[J][1]+','+Str(aStruct[J][3])+','+;
                            Str(aStruct[J][4])+')'+'+Spac(2)'
           Endif
    ElseIf aStruct[J][2]="D"
           If J=1
              cReporte += 'Dtoc('+aStruct[J][1]+')'+'+Spac(2)'
           Else
              cReporte += '+Dtoc('+aStruct[J][1]+')'+'+Spac(2)'
           Endif
    Endif
    nLongitud += aStruct[J][3]+2
    cRefere +=aStruct[J][1]+Spac(aStruct[J][3]-4)
  Next
  nLongitud := If(nLongitud<55,55,nLongitud)
  cTempo    := FileTmp("TXT")
  Mensaje("Generando Reporte del Sistema", "Procesando", C_Accion)
  Print_On( cTempo )
  DbGotop()
  PrintCabecera( nPag )
  While !Eof()
     ? &cReporte
      nLinea++
      If nLinea>47
         ?  ; Eject
         nLinea :=0
         PrintCabecera( ++nPag )
      Endif
      DbSkip()
  Enddo

  EJect
  Print_Off()
  Mensaje()
  ViewFile(cTempo, nLongitud+10, 5,1,22,78 )
  DbGotop()
Return


Procedure PrintCabecera( nPag )
  Local cTitle

  cTitle := "REPORTE DE TABLAS DEL SISTEMA"
  ? DS_EMPRESA + Spac(nLongitud-Len(DS_EMPRESA)-17)+'Pagina ¯ '+Str(nPag,8,0)
  ? Spac(nLongitud-17)+'Fecha  ¯ '+Dtoc(Date())
  ? Spac((nLongitud-Len(cTitle))/2)+cTitle
  ?
  ? Repl('-',nLongitud)
  ? cRefere
  ? Repl('-',nLongitud)
Return


Function GetInformacion()
  Local  cArea:=Select()

  Sele ("Dsi005")
  For i:=1 to Len( aCampos )
     If Dbseek( aCampos[i] )
        AADD(aDescri, If(Len(Datdes)<aLong[i],Datdes,Subs(Datdes,1,aLong[i])))
        AADD(aPicture,If(Empty(Datpic),"",Alltrim(Datpic)))
        AADD(aSaydes, Datdes)
     Else
        AADD(aDescri, aCampos[i])
        AADD(aPicture,"")
        AADD(aSaydes, Spac(30))
     Endif
  Next
  Select( cArea )
Return( NIL )

Function NoExiste( cPatron )
  Local nReg := Recno()

  If DbSeek( cPatron )
     If lModoReg .And. cPatron == cDatReg
        Return( TRUE )
     Else
        ?? Chr( BEEP )
        MultiBox("Codigo ingresado ya existe ..", " Verifique ", { " Ok "}, C_Intenso)
        DbGoto( nReg )
        Return( FALSE )
     Endif
  Endif
  DbGoto( nReg )
Return( !Found() )
