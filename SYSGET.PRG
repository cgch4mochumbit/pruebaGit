*--------------------------------------------------------------------*
* NOMBRE      : SysGet            FECHA DE CREACION : 17/05/93       *
* AUTOR       : Jos‚ Mart¡n Mori Pretell                             *
* DESCRIPCION : Conjunto de Funciones usadas por el Comando Get...In *
* ULT.MODIFIC.: 28 de Mayo de 1993                                   *
*--------------------------------------------------------------------*

#Include "Inkey.ch"
#Include "Atlantis.ch"

   Memvar CD_EMPRESA, C_TABLA, nFila, nColu, cSubTabla
   Field  Datnom, Dattip, Datlon, Datdbf, Datcam, Datval
   Field  Daticd, Datids, Datgrl, Datltg, Grlsta, Grlcod

Procedure GetInit(cCampo, cVar)

   Local cAliasTmp := Alias()

   DbSelect(DICC_DATOS)
   If DbSeek(Upper(cCampo))
      If cVar == NIL
         If (Dattip == "C")
            cVar := Space(Datlon)
         Elseif (Dattip == "N")
            cVar := 0
         Elseif (Dattip == "D")
            cVar := Ctod("")
         Elseif (Dattip == "L")
            cVar := .F.
         Endif
      Endif
      If !Empty(Datgrl)     // Si el dato usa la Tabla General ... Filtrar
         (TAB_GENERAL)->( DbSetFilter({|| Grlsta == ACTIVO }) )
      Endif
   Endif
   DbSelect(cAliasTmp)

Return

Function GetPicture(cCampo)

   Local cPicture

   If (DICC_DATOS)->( DbSeek(Upper(cCampo)) )
      cPicture := Alltrim( (DICC_DATOS)->Datpic )
   Endif

Return(cPicture)

Function GetPreVal(cCampo, cClave, bWhen, lNuevo, cView, cRetu)

   Local lWhen := .F., oGet

   If (DICC_DATOS)->( DbSeek(Upper(cCampo)) )
      oGet  := Getactive()
      If !lNuevo
         oGet:cargo := cCampo
         cClave := If(cClave == NIL, "", cClave)
         SetKey(K_F4, {|| GetSelect(cCampo, cClave, cView, cRetu) })
      Endif
      lWhen := If(bWhen # NIL, Eval(bWhen), .T.)
   Endif

Return(lWhen)

Function GetPosVal(cCampo, cVar, cClave, lMostrar, nLongi, nFi, nCo,  ;
                   bValid, lNuevo, cView)

   Local  cAliasTmp := Alias(), nIndexTmp := Indexord(), cDbf, bFunc
   Local  cArchivo, nIndice, lValid := .T., cValida, cDesTabla

   cClave := If(cClave == NIL, "", cClave)
   DbSelect(DICC_DATOS)
   cDbf := Alltrim(Datdbf)
   cDbf := If(Len(cDbf) == 5, CD_EMPRESA, "") + cDbf
   If ( Lastkey() == K_UP )
      // No hace nada y regresa al Item anterior
   Elseif bValid # NIL     // Validaci¢n Programada
      If Empty(cAliasTmp)  // Tratando de validar en el area salvada
         lValid := Eval(bValid)
      Else
         lValid := (cAliasTmp)->( Eval(bValid) )
      Endif
   Elseif Empty(Datval)    // No hay Validaci¢n Explicita
      If !( Empty(cDbf) .Or. Empty(Daticd) )  // Hay Validac. Implicita
         lValid := Existe(cDbf, Val(Daticd), cClave+cVar)
      Elseif !Empty(Datgrl)
         lValid := Existe(TAB_GENERAL, 1, Datgrl+cVar)
      Endif
   Else                    // Si hay Validaci¢n Explicita
      cValida := "{|x|" + Alltrim(Datval) + "}"
      If Empty(cAliasTmp)  // Tratando de validar en el area salvada
         lValid := Eval(&cValida, cVar)
      Else
         lValid := (cAliasTmp)->( Eval(&cValida, cVar) )
      Endif
   Endif
   If lValid               // Validaci¢n Exitosa
      If lMostrar
         nFi := If(nFi==NIL, Row(), nFi)
         nCo := If(nCo==NIL, Col()+1, nCo)
         If !( Empty(cDbf) .Or. Empty(Daticd) .Or. Empty(Datcam) )
            @ nFi, nCo Say  ;
              GetShow(cClave+cVar, nLongi, cDbf, Val(Daticd),;
                     If( cView = NIL, Datcam, cView) )
         Elseif !Empty(Datgrl)
            @ nFi, nCo Say  ;
              GetShow(Datgrl+cVar, nLongi, TAB_GENERAL, 1, "Grlids")
         Endif
         Clear Type
      Endif
   Elseif bValid == NIL    // Validaci¢n Explicita o Implicita Erronea
      Tone(125,0)  ;  Clear Type
      If !( Empty(cDbf) .Or. Empty(Datids) .Or. Empty(Datcam) ) .Or. ;
         !Empty(Datgrl)
         bFunc := SetKey(K_F4, NIL)
         If !lNuevo
            Error("El Dato Ingresado No es V lido. Presione F4 para Tabla de Ayuda")
         Else
            Error("El Dato Ingresado No es V lido")
         Endif
         SetKey(K_F4, bFunc)
      Endif
   Endif
   Dbselect(cAliasTmp, nIndexTmp)

Return(lValid)

Function GetShow(cCodigo, nLong, cDbf, nIndex, cDescri)

   Local cAliasTmp := Alias(), nIndexTmp := IndexOrd()
   Local cRetorno := "", nIndTmp, nRecTmp

   DbSelectArea(cDbf)                       // Selec. Nueva Area
   nIndTmp := IndexOrd()                    // Salvando Indice Actual
   nRecTmp := Recno()                       // Salvando Posic. Actual
   DbSetOrder(nIndex)                       // Selec. Nuevo Indice
   DbSeek(cCodigo)
   cRetorno := If(nLong == NIL, &cDescri, Left(&cDescri, nLong))
   DbGoto(nRecTmp)                          // Restaurando Posici¢n
   DbSetOrder(nIndTmp)                      // Restaurando Indice Anterior
   DbSelect(cAliasTmp, nIndexTmp)           // Rest. Anterior Estado

Return(cRetorno)

Procedure GetSelect(cCampo, cClave, cView, Datcod1)

   Local cAliasTmp := Alias(), nIndexTmp := Indexord(), bFiltro, cColor
   Local cDbf, nIndex, cDescri, Datgrl1, oGet := Getactive(), nLong
   Local nMaxi := 0, nIndTmp, nRecTmp, bFuncion, bFuncBrowse
   Priva nFila, nColu, cSubTabla

   If Empty(oGet) .Or.             ;         // No hay get activo
      !(oGet:cargo == cCampo) .Or. ;         // No es un get de NewGet
      Empty( (DICC_DATOS)->(Datdbf+Datgrl) ) // El campo leido no tiene tabla
      Return
   Endif
   bFuncion := SetKey(K_F4, NIL)    // Salvando llamada con F8
   Dbselect(DICC_DATOS)
   If Empty( cSubTabla := Alltrim(Datgrl) )
      cDbf    := Alltrim(Datdbf)
      cDbf    := If(Len(cDbf) == 5, CD_EMPRESA, "") + cDbf
      nIndex  := Val(Datids)
      cDescri := If(cView=NIL, Datcam, cView)
      Datcod1 := If(Datcod1==NIL, Datnom, Datcod1)
   Else
      cDbf    := TAB_GENERAL
      nIndex  := 2
      cDescri := If(Empty(Datltg),"Grlids","Left(Grlids,"+Alltrim(Datltg)+")")
      Datcod1 := "Left(Grlicd,"+Alltrim(Str(Datlon))+")"
   Endif
   Dbselect(cDbf)
   nIndTmp := Indexord()  ;  nRecTmp := Recno()  // Salvando valores actuales
   Dbsetorder(nIndex)
   nLong := Len(&cDescri) + 3
   If Empty(cSubTabla)
      If (cClave == "")  // Sin clave Primaria
         Dbgotop()
         nMaxi := If(LastRec()>13, 13, LastRec())
      Else
         DbSeek(cClave)
         While ( &(IndexKey()) = cClave ) .And. (nMaxi < 13)
            nMaxi++  ;  DbSkip()
         Enddo
      Endif
   Else
      DbSeek(cSubTabla)
      While (Grlcod == cSubTabla) .And. (nMaxi < 13)
         nMaxi++  ;  DbSkip()
      Enddo
   Endif
   If (nMaxi == 0)
      Error("Lo Siento, No hay elementos a Elegir")
   Else
      cColor := SetColor(C_TABLA)
      Window(05,75-nLong,nMaxi+6,75," Tabla ")
      nFila := nMaxi+6  ;  nColu := 75-nLong
      bFuncBrowse := {|x,y| Fbusca(x,y)}
      If Empty(cSubTabla+cClave)   // Mostrar un DBF completo
         Browsing(06,76-nLong,nMaxi+5,74,{cDescri},,bFuncBrowse,"","")
      Else
         If !Empty(cClave)  // Usando Clave Primaria
            cSubTabla := cClave
            bFiltro   := {|| &(IndexKey()) = cSubTabla }
         Else
            bFiltro := {|| cSubTabla == Grlcod }
         Endif
         Browsing(06,76-nLong,nMaxi+5,74,{cDescri},,bFuncBrowse,"","",cSubTabla,bFiltro)
      Endif
      If ( Lastkey() == K_ENTER )
         If Set(27)
            Keyboard Chr(K_HOME) + Chr(K_CTRL_Y) + &(Datcod1) + Chr(K_ENTER)
         Else
            Keyboard Chr(K_HOME) + Chr(K_CTRL_Y) + &(Datcod1)
         Endif
      Endif
      Window()
      SetColor(cColor)
   Endif
   Dbsetorder(nIndTmp)  ; Dbgoto(nRecTmp)   // Restaurando valores anteriores
   Dbselect(cAliasTmp, nIndexTmp)
   SetKey(K_F4, bFuncion)           // Restaurando llamada con F8

Return

Static Function Fbusca(nModa, oBrowse)

   Local  nRetorno := 1, nTecla := Lastkey()
   Local  cTempo, nRegis, GetList, nCursor, cSegChar, cPicture

   If nModa == 0
      // No hacer nada en Absoluto
   Elseif (nTecla == K_ESC .Or. nTecla == K_ENTER)
      nRetorno := 0
   Elseif (nTecla > 31) // Si es un caracter Editable
      Window(nFila,nColu,nFila+2,75)
      @nFila,nColu Say "Ã" Color Intenso()
      @nFila,75    Say "´" Color Intenso()
      nCursor := Setcursor(1)
      GetList := {}
      cTempo  := Space(75-nColu-3)
      nRegis  := Recno()
      Keyboard Upper(Chr(nTecla))
      cSegChar := Substr(&(IndexKey()),Len(cSubTabla)+2,1)
      cPicture := "@K" + If(cSegChar < "a" .Or. cSegChar > "z", "!", "")
      If Empty(cSubTabla)
         DbSetOrder(Val((DICC_DATOS)->Datids))
      EndIf
      While .T.
         @nFila+1,nColu+2 Get cTempo Pict cPicture
         Read
         If Lastkey() == K_ESC
            Exit
         ElseIf Dbseek( cSubTabla+Rtrim(cTempo) )
            nRetorno := 2
            nRegis   := Recno()
            oBrowse:Gotop()
            Exit
         Else
            Tone(125,0)
         Endif
      Enddo
      If Empty(cSubTabla)
         DbSetOrder(Val((DICC_DATOS)->Datids))
      EndIf
      Dbgoto(nRegis)
      Setcursor(nCursor)
      Window()
   Endif

Return(nRetorno)

Function Existe(cDbf, nIndex, cCadBuscar)

   Local lResult, cAliasTmp := Alias(), nIndexTmp := IndexOrd()
   Local nIndTmp, nRecTmp

   nIndTmp := If(Empty(cDbf), NIL, (cDbf)->(IndexOrd()) )  // Salvando Index
   DbSelect(cDbf, nIndex)                                  // Cambiando Area.
   nRecTmp := Recno()                                      // Salvando Pos.
   lResult := Dbseek(cCadBuscar)                           // Buscando Cadena
   Dbgoto(nRecTmp)                                         // Restaura Pos.
   DbSelect(cDbf,nIndTmp)                                  // Restaura Index
   DbSelect(cAliasTmp, nIndexTmp)                          // Restaura Area.

Return(lResult)

Procedure DisplayGet(lMostrar, cCampo, cVar, cClave, cView, nFi, nCo, nLongi)

   Local cAliasTmp := Alias(), nIndexTmp := IndexOrd(), cDbf

   If lMostrar
      DbSelect( DICC_DATOS )
      If DbSeek(Upper(cCampo))
         nFi    := If(nFi==NIL, Row(), nFi)
         nCo    := If(nCo==NIL, Col()+1, nCo)
         cDbf   := Alltrim(Datdbf)
         cDbf   := If(Len(cDbf) == 5, CD_EMPRESA, "") + cDbf
         cClave := If(cClave == NIL, "", cClave)
         If !( Empty(cDbf) .Or. Empty(Daticd) .Or. Empty(Datcam) )
            @ nFi, nCo Say GetShow(cClave+cVar, nLongi, cDbf, Val(Daticd),;
                           If( cView = NIL, Datcam, cView) )
         Elseif !Empty(Datgrl)
            @ nFi, nCo Say GetShow(Datgrl+cVar, nLongi, TAB_GENERAL, 1, "Grlids")
         Endif
      Endif
      DbSelect(cAliasTmp, nIndexTmp)
   Endif

Return
