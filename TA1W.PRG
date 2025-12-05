*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1W                                                      *
* DESCRIPCION : Asignacion de CNT a Factura de Puerto                     *
* AUTOR(ES)   :
* DURACION    :
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"

Procedure Ta1w
  Priva lContinue := TRUE,  _CpeKey := ""
  Priva x:= 0, y:= 1
  Priva uuGoto:= 0, oSernum_2
  Priva aFiles:= { M_SERVICIO, TAB_GENERAL, M_CTN_EXP, M_CONTENEDORES, D_CPE_OP, T_RUBROS }

  If !aOpen(aFiles)
     aClose(aFiles)
     Return
  EndIf
  (T_RUBROS)->(DbSetFilter({ || !Empty(Ctacod_3) }))

  Select( D_CPE_OP )
  Window( 06, 05, 21, 74," Desglose Factura de Puerto",C_INTENSO,.F.)
  @09,05 Say "Ã" + Repli("Ä",68) + "´" Color C_INTENSO
  @08,07 Say "Ruc ¯"
  @08,44 Say "Documento ¯"
  @10,06 Say " It  Cant              Descripcion                      Importe  Ru "

  ShowTecla({"Esc"},{"Salir"})
  cScreen:= SaveScreen(10,06,20,73)
  While lContinue
    fCpeRuc:=Space(11); fCpeTpo:=Space(2); fCpeSer:=Space(4); fCpeDoc:=Space(8)
//  fCpeRuc:="20513462388"; fCpeTpo:="01"; fCpeSer:="F001"; fCpeDoc:="01081463"
    RestScreen(10,06,20,73,cScreen)
    @08,13 Get fCpeRuc In CpeRuc Show 15
    @08,56 Get fCpeTpo In CpeDoc
    @08,59 Get fCpeSer Pict "@!"
    @08,64 Get fCpeDoc Valid ChkDoc( @fCpeDoc )
    SetCursor( ON ) ; Read ; SetCursor( OFF)
    If Lastkey() # ESC
      _CpeKey = fCpeRuc+fCpeTpo+fCpeSer+fCpeDoc
      If dbSeek( _CpeKey )
        Ta1wBrowse()
      Else
        error("Documento No encontrado")
      EndIf
    Else
      lContinue:= .F.
    EndIf

  End
  Window()

Return


*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Ta1wBrowse()
  Local lWhile:= .T.
  Local bFuncti:= {|x,y| Ctrl1W(x,y)}

  Keyb Chr(30)
  aFields:= {"' '+IteIte+' '+Tran(IteCan,'@R 999999')+' '+Left(IteDes,43)+" +;
             "' '+Tran(IteTot,'@R 99,999.99')+' '+OsfRub+' '"}
  cBuscar:= _CpeKey
  bFiltro:= {|| CpeRuc+CpeTpo+CpeDoc == _CpeKey}
  Showtecla( {"Esc", "Tab","Barra", "Enter"},;
             {"Salir","Asignar Servicio","Asignar Rubro", "Asignar CTN"} )
  Browsing(11,06,20,73, aFields,, bFuncti,"","",cBuscar, bFiltro)
  Showtecla(); Scroll(11,06,20,73)

Return



*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Ctrl1W(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1, nAlt:= 0

  If nMod == 4 .and. uuGoto > 0
    oObj:Refreshall()
    While !oObj:stabilize()
    End
    DbGoto(uuGoto); uuGoto:= 0
    nReturn:= 2

  ElseIf nKey == ESC
    nReturn:=0

  ElseIf nKey == TAB .and. !Empty(Cpedoc)
    oSernum_2:= Sernum_2; lPuedeGrabar:= .T.

    Window(10,24,14,55," A¤adir Servicio ")
    ShowTecla({"Esc"}, {"Salir"})
    @12,27 Say "Servicio ¯" Get oSernum_2 In Sernum Valid If(!Empty(oSernum_2),Vis_Ok(@oSernum_2),.T.)
    SetCursor(ON); Read; SetCursor(OFF)
    If LastKey() <> ESC
       If !Empty(oSernum_2)
          If oSernum_2 == Sernum
             Error("Servicio "+oSernum_2+" debe ser distinto a "+Sernum+", verifique")
             lPuedeGrabar:= .F.
          EndIf
       EndIf
    EndIf

    If lPuedeGrabar .and. Recordlock()
       Repl Sernum_2 With oSernum_2
       Repl Imgflg With Flag(Imgflg,.F.)
       DbCommit(); DbUnlock()
       Multibox("Se "+If(Empty(oSernum_2),"quito","asocio")+" el servicio "+If(!Empty(oSernum_2),oSernum_2,"asociado") +" a este item"," Aviso ",,C_TABLA)
    EndIf

    Window(); Showtecla()
    nReturn:=2;  Keyb Chr(19)

  ElseIf nKey == INSERT
    nReturn:=2;  Keyb Chr(19)

  ElseIf nKey == ENTER .and. !Empty(IteIte)
    aCnts={};  _Cnts=""
    Cnts2Tab()
    nColor = SetColor()
    SetColor(C_TABLA)
    Window(04,58,12,75," Tabla ")
    Showtecla({"Esc","Barra"},{"Salir","(Des)Marcar"})
    Achoice(05,59,11,74,aCnts,,"CtrChoice",y)
    Window(); Showtecla()
    SetColor(nColor)
    Keyb Chr(19)

  ElseIf nKey == BARSPACE .and. !Empty(Cpedoc)
    _OsfRub:= OsfRub
    Window(12,24,16,54, " Asignacion Rubro " )
    ShowTecla({"Esc"}, {"Salir"})
    @14,26 Say"Rubro :" Get _OsfRub In OsfRub Show 10
    SetCursor(ON); Read; SetCursor(OFF)
    If LastKey() != ESC
      If Recordlock()
         Replace OsfRub With _OsfRub
       *-If Empty(ImgFlg)
       *-   Replace ImgFlg With "1"
       *-Endif
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      Endif
    EndIf
    Keyb Chr(19)
    ShowTecla()
    Window()

  Endif

Return(nReturn)


*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function CtrChoice(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2

   If     nModo == 1
      Tone(300,1); y:= 1
   ElseIf nModo == 2
      Tone(300,1); y:= Len(aCnts)
   Else
      If nKey == ESC
         nReturn:= 0; Keyb Chr(5)
      ElseIf nKey == BARSPACE
         aCnts[nPos]:= Left(aCnts[nPos],14)+If("*" $ aCnts[nPos]," ","*")
         nReturn:= 2
      ElseIf nKey == ENTER
         _Cnts:= "";  nCnts:=0
         For _nI:= 1 To Len(aCnts)
            If "*" $ aCnts[_nI]
               _Cnts+= Left(aCnts[_nI],11)+";"
               nCnts++
            EndIf
         Next
         If nCnts == IteCan
           If Recordlock()
              Replace CtnNum With Left(_Cnts,Len(_Cnts)-1)
              If Empty(ImgFlg)
                 Replace ImgFlg With "1"
              Endif
           Endif
           Keyb Chr(13)
           nReturn:= 0
         Else
           error("Seleccione "+ AllTrim(Trans(IteCan,"9999")) +" contenedores")
         EndIf
      EndIf
   EndIf

Return(nReturn)


*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function Cnts2Tab()
  Local _CtnNum:=CtnNum
  Local nT, nI, oBuscar
  Local aFile  := {}, aBuscar:= {}, aCondi:= {}
  Priva oCondi

  aadd(aFile,If(Left(Sernum,2) == "00",M_CTN_EXP, M_CONTENEDORES))
  aadd(aBuscar,SerNum+If(Left(Sernum,2) == "00","0","")); nT:= 1
  aadd(aCondi,"Sernum"+If(Left(Sernum,2) == "00","+If(!Empty(Cntmdi),'1','0')",""))

  If !Empty(Sernum_2)
     aadd(aFile,If(Left(Sernum_2,2) == "00",M_CTN_EXP, M_CONTENEDORES))
     aadd(aBuscar,Sernum_2+If(Left(Sernum_2,2) == "00","0","")); nT:= 2
     aadd(aCondi,"Sernum"+If(Left(Sernum_2,2) == "00","+If(!Empty(Cntmdi),'1','0')",""))
  EndIf

  For nI:= 1 To nT
      dbSelect( aFile[nI], 1 )
      oBuscar:= aBuscar[nI]; oCondi:= aCondi[nI]
      dbSeek(oBuscar)
      While oBuscar == &oCondi .and. !eof()
        If aScan(aCnts,CntNum) == 0
          _Tmp = CntNum+"-"+CntTam+" "
          If CntNum $ _CtnNum
            _Tmp = Left(_Tmp,14)+"*"
          EndIf
          aAdd(aCnts, _Tmp )
        EndIf
        dbskip()
      Enddo
  Next
  Select( D_CPE_OP )

Return( Len(aCnts) )


Function chkDoc( fCpeDoc )
  fCpeDoc := Padl( Val(fCpeDoc),8,"0" )
Return( .T. )
