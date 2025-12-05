*-------------------------------------------------------------------------*
* SISTEMA     : Terminal                                                  *
* UBICACION   : Consultas                                                 *
* PROGRAMA    : Ta4n                                                      *
* DESCRIPCION : Consulta de Mercaderias en Zonas del Terminal             *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : del 07/05/08 al 07/05/08                                  *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4n
   Local nNave:=1, lSelect:= .T., nCursor:= SetCursor(0)
   Local aNave:= {"A","B","C","D","E","F","G","H","I","J"}
   Priva cFtmp1, cFtmp2, cFiltmp1, cFiltmp2, lNoUpdate:= .F., cScreen
   Priva fSernum, aStr1, aStr2, lPrimero:= .T., cNave

   Priva aFiles := { M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA, T_TARIFA_SERV,;
                     M_CONTENEDOR, M_VEHICULOS, T_PUERTOS,T_TERMINALES, TAB_GENERAL }

   aStr1:={ {"Merite", "C", 3,0}, {"Mertpo", "C", 1,0}, {"Merblt", "N", 6,0},;
            {"Merclb", "C", 3,0}, {"Merclm", "C", 3,0}, {"Merdes", "C",30,0},;
            {"Merpes", "N",12,3}, {"Mervol", "N",10,3} }

   aStr2:={ {"Cntite", "C", 3,0}, {"Cntnum", "C",11,0}, {"Cnttam", "C", 2,0},;
            {"Cntclb", "C", 2,0}, {"Cntcne", "C", 1,0}, {"Cnttpo", "C", 1,0},;
            {"Cntsll", "C",18,0}, {"Cntblt", "N", 6,0}, {"Cntpbm", "N",10,3},;
            {"Cntvlm", "N",10,3}, {"Cntclm", "C", 3,0}, {"Cntdes", "C",30,0},;
            {"Cntdfl", "N", 2,0} }

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   cScreen := SaveScreen(5,2,22,78)
   ShowTecla({"Esc", "Enter", Chr(27)+Chr(24)+Chr(25)+Chr(26)}, {"Salir ", "Seleccionar ", "Desplazarse"})
   ShowAlmacen()
   DisplayNave( nNave, C_Tecla)
   While lSelect
      nKey:= Inkey(0)
      If Chr(nKey) $ Chr(4)+Chr(24)
         DisplayNave( nNave, C_Normal)
         nNave := If(nNave<10, nNave+1, 1)
         DisplayNave( nNave, C_Tecla)
      ElseIf Chr(nKey) $ Chr(5)+Chr(19)
         DisplayNave( nNave, C_Normal)
         nNave := If(nNave>1, nNave-1, 10)
         DisplayNave( nNave, C_Tecla)
      ElseIf nKey == 13
         cNave:= aNave[nNave]
         ProcTa4n()
      ElseIf nKey == 27
         lSelect:= .F.
      EndIf
   Enddo
   SetCursor(nCursor)
   ShowTecla()
   RestScreen(5,2,22,78, cScreen)

   If !lPrimero
      (cFiltmp1)->( DbCloseArea() )   ;   Ferase( cFtmp1 )
      (cFiltmp2)->( DbCloseArea() )   ;   Ferase( cFtmp2 )
   EndIf
   aClose( aFiles )

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ShowAlmacen()

   @05,02 Say "ÚÄÄÄÄÄÄÄÄÄÂÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
   @06,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³"
   @07,02 Say "³±±±.D.±±±³ ³±±±±±±±±±±±±±.C.±±±±±±±±±±±±±³±±±±±±±±±±±±±±±.B.±±±±±±±±±±±±±±±³"
   @08,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³"
   @09,02 Say "³±±±±±±±±±³ ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ³"
   @10,02 Say "ÃÄÄÄÄÄÄÄÄÄ´                                                                 ³"
   @11,02 Say "³±±±±±±±±±³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿         ÚÄÄÄ¿   ÚÄÄÄÄÄ¿   ÚÄÄÄÄÄ¿     ³"
   @12,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±±±±±±±±±±±±±±³ ÚÂÂÄ¿   ³±±±³   ³±±±±±³   ³±±±±±³     ³"
   @13,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±.G.±±±±±±±±±±³ ³³³X³   ³.H.³   ³±.I.±³   ³±.J.±³     ³"
   @14,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±±±±±±±±±±±±±±³ ÀÁ´X³   ³±±±³   ³±±±±±³   ³±±±±±³     ³"
   @15,02 Say "³±±±.E.±±±³ ³±±±±±±±±±±±±±±±±±±±±±±±³   ³X³   ³±±±³   ³±±±±±³   ³±±±±±³     ³"
   @16,02 Say "³±±±±±±±±±³ ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ   ³X³   ÀÄÄÄÙ   ÀÄÄÄÄÄÙ   ÀÄÄÄÄÄÙ     ³"
   @17,02 Say "³±±±±±±±±±³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿   ÀÄÙ                                 ³"
   @18,02 Say "³±±±±±±±±±³ ³±±±±±±±±±±.F.±±±±±±±±±±³         ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   @19,02 Say "³±±±±±±±±±³ ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ         ³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³"
   @20,02 Say "³±±±±±±±±±³                                   ³±±±±±±±±±±±±±.A.±±±±±±±±±±±±±³"
   @21,02 Say "³±±±±±±±±±³ ÚÄÄÂÄÄÂÄÄÂÄÄÄÂÄÄÄÂÄÄÂÄÄÄ¿ ÚÄÄ/ Ä¿ ³±±±±±±±±±±±±±±±±±±±±±±±±±±±±±³"
   @22,02 Say "ÀÄÄÄÄÄÄÄÄÄÁÄÁÄÄÁÄÄÁÄÄÁÄÄÄÁÄÄÄÁÄÄÁÄÄÄÁÄÙ     ÀÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure DisplayNave( nNave, cColor )
    Local cAuxC := SetColor( cColor )

    If     nNave == 1
           @19,49 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
           @20,49 Say "±±±±±±±±±±±±±.A.±±±±±±±±±±±±±"
           @21,49 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
    ElseIf nNave == 2
           @06,45 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
           @07,45 Say "±±±±±±±±±±±±±±±.B.±±±±±±±±±±±±±±±"
           @08,45 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
    ElseIf nNave == 3
           @06,15 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
           @07,15 Say "±±±±±±±±±±±±±.C.±±±±±±±±±±±±±"
           @08,15 Say "±±±±±±±±±±±±±±±±±±±±±±±±±±±±±"
    ElseIf nNave == 4
           @06,03 Say "±±±±±±±±±"
           @07,03 Say "±±±.D.±±±"
           @08,03 Say "±±±±±±±±±"
           @09,03 Say "±±±±±±±±±"
    ElseIf nNave == 5
           @11,03 Say "±±±±±±±±±"
           @12,03 Say "±±±±±±±±±"
           @13,03 Say "±±±±±±±±±"
           @14,03 Say "±±±±±±±±±"
           @15,03 Say "±±±.E.±±±"
           @16,03 Say "±±±±±±±±±"
           @17,03 Say "±±±±±±±±±"
           @18,03 Say "±±±±±±±±±"
           @19,03 Say "±±±±±±±±±"
           @20,03 Say "±±±±±±±±±"
           @21,03 Say "±±±±±±±±±"
    ElseIf nNave == 6
           @18,15 Say "±±±±±±±±±±.F.±±±±±±±±±±"
    ElseIf nNave == 7
           @12,15 Say "±±±±±±±±±±±±±±±±±±±±±±±"
           @13,15 Say "±±±±±±±±±±.G.±±±±±±±±±±"
           @14,15 say "±±±±±±±±±±±±±±±±±±±±±±±"
           @15,15 Say "±±±±±±±±±±±±±±±±±±±±±±±"
    ElseIf nNave == 8
           @12,49 Say "±±±"
           @13,49 Say ".H."
           @14,49 say "±±±"
           @15,49 Say "±±±"
    ElseIf nNave == 9
           @12,57 Say "±±±±±"
           @13,57 Say "±.I.±"
           @14,57 say "±±±±±"
           @15,57 Say "±±±±±"
    ElseIf nNave == 10
           @12,67 Say "±±±±±"
           @13,67 Say "±.J.±"
           @14,67 say "±±±±±"
           @15,67 Say "±±±±±"
    EndIf
    SetColor(cAuxC)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa4n()
   Local cScreen2:= SaveScreen(5,2,22,78)

   If !Existe(M_CONOCIMIENTO,6,cNave)
      Multibox("No existe mercaderia en esta Zona, verifique"," Mensaje ",,C_TABLA)
      Return
   EndIf

   aView1 := {"Sernum+' '+Conite +' ' + Conlin +' '+ Puecod +' '+ Left(Conhjo,21) +" +;
              "If(Conmdr != Conhjo, '*',' ') +' '+" +;
              "Conisa+Coninf+Connav+Condua  +' '+ Left(Concon,15) +' '+ ConExp +' '+" +;
              "DarItem(M_TRATOS,1, Sernum+Conite, 'Contrt') +" +;
              "iIf(Empty(TrfCod),'?',' ')+Consit" }

   aView2 := {"Merite +'   '+ If(Merblt>0, Tran(Merblt,'999,999'),Space(7)) +'   '+"+;
              "Merclb +'   '+ Merdes +' '" }
   aView3 := {"Cntite +'   '+ Tran(Cntnum,'@R XXXX-9999999') +'   '+" +;
              "Cnttam +'   '+ Cnttpo +'   '+ Left(Cntsll,8)  +'   '+" +;
              "If(Cntblt>0, Tran(Cntblt,'999,999'), Space(7))+'    '" }
   aView4 := {"Cntite +'   '+ Cntsll +' '+ Tran(Cntpbm, '999,999.99') +'  '+"+;
              "Tran(Cntvlm, '999,999.99') + Space(7) " }

   Mensaje("Espere un momento por favor", " Procesando ", C_Accion)

   If lPrimero
      cFtmp1 := FileTmp("DBF")  ;  cFiltmp1 := Left(cFtmp1, 8)
      cFtmp2 := FileTmp("DBF")  ;  cFiltmp2 := Left(cFtmp2, 8)
      DbCreate(cFiltmp1, aStr1) ;  DbCreate(cFiltmp2, aStr2)
      lPrimero := .F.

      If !NetUse(cFiltmp1,, FALSE) .Or. !NetUse(cFiltmp2,, FALSE)
         Return
      EndIf
   EndIf

   Mensaje()
   RestScreen(5,2,22,78, cScreen)
   Window(06,00,21,79," Mercaderia en Zona "+cNave+" ")
   @07, 01 Say "Servic Ite Lin Pto    Conocimiento Madre     SIN  " +;
               "Consignatario    Exp.  TrT " + Chr(31) Color C_Intenso
   ShowTecla({"Esc","Enter","Tab"}, {"Salir ","Cabecera","Detalle"})

   DbSelect( M_CONOCIMIENTO,6 )
   bFunct  := { |x, y| CtrTa4n(x, y) }
   bFiltro := { || cNave == Ubicod }
   Browsing(08,01,20,78, aView1,, bFunct,"","", cNave, bFiltro)
   Window(); ShowTecla()
   RestScreen(5,2,22,78, cScreen2)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa4n(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1, fConcra, fConfex
   Priva lViewCono := .T.

   If nModo == 0
      //
   ElseIf nKey == ENTER
      If !Empty(Conite)
         Ta4nPartida("2")
      Else
         Tone(125,0)
      EndIf
   ElseIf nKey == TAB
      If !Empty(Conite)
         fSernum:= Sernum
         Ta4nTratos()
      Else
         Tone(125,0)
      EndIf
   ElseIf nKey == ESC
      nAlt := MultiBox("¨ Salir de Zona "+cNave+" ?", " Confirme ",;
                        {" Si ", " No "}, C_Tabla)
      If nAlt == 1
         nResult := 0
      EndIf
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta4nPartida( cModoTrt )
    Priva fConlin, fPuecod, fConmdr, fConhjo, fConemb, fConcon, lInser:= .F.
    Priva fConnot, Condma1, Condma2, fConisa, fConinf, fConnav, cGet := " ", fUbicod, fCondua
    Priva fConclm, fContas, fContpd, fPuecod_1, fPuecod_2, Conobs1, Conobs2, fConcen

    If cModoTrt == "2"
       fConlin  := Conlin   ; fPuecod  := Puecod  ;  fConmdr := Conmdr
       fConhjo  := Conhjo   ; fConemb  := Conemb  ;  fConcon := Concon
       fConnot  := Connot   ; fConite  := Conite  ;  fConisa := Conisa
       fConinf  := Coninf   ; fConnav  := Connav  ;  nPointer:= Recno()
       fConclm  := Conclm   ; fContas  := Contas  ;  fContpd := Contpd; fCondua:= Condua
       fPuecod_1:= Puecod_1 ; fPuecod_2:= Puecod_2;  fConcen := Concen; fUbicod:= Ubicod
       Condma1 := Subs(Condma,  1,45)
       Condma2 := Subs(Condma, 46,45)
       Conobs1 := Subs(Conobs,  1,45)
       Conobs2 := Subs(Conobs, 46,45)
    EndIf

    cPad := fConite +' '
    ShowTecla({"Esc"}, {"Salir "})
    Window(04,12,24,67, " Conocimiento "+ cPad,,FALSE )
    @06,14 Say "Linea               ¯" Get fConlin In Conlin Show 26
    @07,14 Say "Puerto de Embarque  ¯" Get fPuecod In Pueco1 Show 23 Ret Puecod
    @08,14 Say "Puerto de Descarga  ¯" Get fPuecod_1 In Pueco1 Show 23 Ret Puecod
    @09,14 Say "Puerto de Destino   ¯" Get fPuecod_2 In Pueco1 Show 23 Ret Puecod
    @10,14 Say "Conocimiento Madre  ¯" Get fConmdr In Conmdr
    @11,14 Say "Conocimiento Hijo   ¯" Get fConhjo In Conhjo
    @12,14 Say "Embarcador          ¯" Get fConemb In Conemb
    @13,14 Say "Consignatario       ¯" Get fConcon In Concon
    @14,14 Say "Notificar A         ¯" Get fConnot In Connot
    @15,14 Say "Cobro Extra Naviera ¯" Get fConcen In Concen Key "N" Ret Tsecod Show 20
    @16,14 Say "Senasa/Infa/Nav/Dua ¯  . . "

    If &lADMIN .Or. &lADMI2
       @16,36 Get fConisa In Conisa
    Else
       @16,36 Say " " Color "I"
    EndIf

    If &lADMIN
       @16,38 Get fConinf In Coninf
       @16,40 Get fConnav In Connav
       @16,42 Get fCondua In Condua
    Else
       @16,38 Say " " Color "I"
       @16,40 Say " " Color "I"
       @16,42 Say " " Color "I"
    EndIf

    @16,42 Say "C.Mercaderia ¯" Get fConclm In Conclm Show 7
    @17,14 Say "Terminal Sal.¯" Get fContas In Contas Show 4 Ret Talcod
    @17,42 Say "Tp. Descarga ¯" Get fContpd In Contpd Show 7
    @18,14 Say "Marca / Contramarca :" Color C_Intenso
    @18,42 Say "Ubicacion    ¯" Get fUbicod In Ubicod Show 7
    @19,14 Get Condma1 Pict "@!"
    @20,14 Get Condma2 Pict "@!"
    @21,14 Say "Observaciones :" Color C_Intenso

    If &lADMIN .Or. &lADMI2
       @22,14 Get Conobs1 Pict "@!"
       @23,14 Get Conobs2 Pict "@!"
    Else
       @22,14 Say Spac(45) Color "I"
       @23,14 Say Spac(45) Color "I"
    EndIf

    If lViewCono
       Clear Gets
       @0,85 Get cGet   ;   Read
    EndIf
    Window() ; ShowTecla()

Return( lInser )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta4nTratos()
    Local nArea   := Select(), cScr01, cPadtrt
    Priva cTitGe1 := "Item Tip Bultos  Clb Clm        Descripci¢n           Peso       Volumen  "
    Priva cTitGe2 := "Item   Contenedor  Tam Tip Ce Tpc       Sello         Bultos   DF/Linea   "
    Priva cTitGe3 := "Item        Chasis          Peso       Volumen   Clb      Descripci¢n     "
    Priva lVentanas, lTratos := .T., fContrt  , nTblt , nTpeso, nTvolu
    Priva nVentana, nMaxWin, fConite := Conite, nItemB, nItemC, nItemV

    ShowTecla({"Esc"}, {"Salir "})
    Window(05,12,21,68, If(lViewCono, " Consulta de Detalle", " Detalle "))
    @06,14 Say "Trato  ¯"
    @07,14 Say "Bultos ¯          Peso ¯              Vol ¯"
    @08,12 Say "Ã" +Repl("Ä",55)+ "´" Color C_Intenso
    cScr01 := SaveScreen(07,12,21,68)
    While lTratos
       Select( M_TRATOS )  ;  cPadtrt := ""
       DbSeek( fSernum+fConite )
       DbEval({|| cPadtrt += Rtrim(Contrt)+'/' },,{|| fSernum+fConite==Sernum+Conite },,,.T.)

       RestScreen(07,12,21,68, cScr01)
       fContrt := Space(3)  ;  lVentanas := .T.
       nVentana:= 1         ;  nItemB := nItemC := nItemV := 0
       nTblt := nTpeso := nTvolu := 0
       @06,47 Say Padl(Left(cPadtrt, Len(cPadtrt)-1), 20) Color C_Intenso
       @06,23 Get fContrt In Contrt Show 20
       SetCursor( ON )
       Read
       SetCursor( OFF)
       If Lastkey() != ESC
          ShowTecla({"Esc","Tab"},{"Salir ","Alternar"})
          _CargaTrtCono()
          _DisplTrtCono()
          While lVentanas
             Ta4nWin01()
             If Lastkey() == ESC
                lVentanas := .F.
             EndIf
          Enddo
          ShowTecla()
       Else
          lTratos := .F.
       EndIf
    Enddo
    Window() ; ShowTecla()
    Select(nArea)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta4nWin01()
    Priva lExitBrow := TRUE, cAuxFile, nV := nVentana, nMaxWin, cTitGet, nGet
    Priva aSelect := { { cFiltmp1, cFiltmp2 }, { cFiltmp2, cFiltmp1 },;
                       { cFiltmp1 }, { cFiltmp2 } }, cCmp

    Priva aXY     := { { { 10,14,14,66 }, { 17,14,20,66 } },;
                       { { 10,14,17,66 }, { 20,14,20,66 } },;
                       { { 10,14,20,66 } }, { { 10,14,20,66 } } }

    If fContrt $ "LCL FL "
       cAuxFile := aSelect[1, nVentana]   ;   nT := 1   ;  nMaxWin := 2
       If nVentana == 1
          aView    := Aclone(aView2)      ;   nGet := 1
          cTitGet  := cTitGe1             ;   cCmp := "Merite"
       Else
          aView    := Aclone(aView3)      ;   nGet := 2
          cTitGet  := cTitGe2             ;   cCmp := "Cntite"
       EndIf
    ElseIf fContrt == "FCL"
       cAuxFile := aSelect[2, nVentana]   ;   nT := 2   ;  nMaxWin := 2
       If nVentana == 1
          aView    := Aclone(aView3)      ;   nGet := 2
          cTitGet  := cTitGe2             ;   cCmp := "Cntite"
       Else
          aView    := Aclone(aView2)      ;   nGet := 1
          cTitGet  := cTitGe1             ;   cCmp := "Merite"
       EndIf
    ElseIf fContrt == "STO"
       cAuxFile := aSelect[3, nVentana]   ;   nT := 3   ;  nMaxWin := 1
       aView    := Aclone(aView2)         ;   nGet := 1
       cTitGet  := cTitGe1                ;   cCmp := "Merite"
    ElseIf fContrt == "VEI"
       cAuxFile := aSelect[4, nVentana]   ;   nT := 4   ;  nMaxWin := 1
       aView    := Aclone(aView4)         ;   nGet := 3
       cTitGet  := cTitGe3                ;   cCmp := "Cntite"
    EndIf

    Select( cAuxFile )
    DbGotop()
    bFunct  := { |x, y| _FunWin01(x, y) }
    @07,23 Say Tran(If(fContrt=="VEI", nItemV, nTblt), '999,999') Color C_Intenso
    @07,38 Say Tran(nTpeso,'9,999,999.999') Color C_Intenso
    @07,58 Say Tran(nTvolu,'9,999.999') Color C_Intenso
    Browsing(aXy[nT,nV,1], aXy[nT,nV,2], aXy[nT,nV,3], aXy[nT,nV,4], aView,, bFunct,"","")

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function _FunWin01(nModo, oObj)
    Local nKey:= Lastkey(), nResult:= 1

    If nKey == TAB .And. nMaxWin > 1
       nVentana := If(nVentana<nMaxWin, nMaxWin, 1)
       nResult  := 0
    ElseIf nKey == ESC
        nResult := 0
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _DisplTrtCono()
    Local cTitle1 := "Item  Bultos   Clase           Descripci¢n          "
    Local cTitle2 := "Item   Contenedor   Tam  Tpc    Sello     Bultos    "
    Local cTitle3 := "Item        Chasis          Peso       Volumen      "

    If fContrt $ "LCL FL "
       @09, 14 Say cTitle1 Color C_Intenso
       @15, 12 Say "Ã" +Repl("Ä",55)+ "´" Color C_Intenso
       @16, 14 Say cTitle2 Color C_Intenso
       Select( cFiltmp2 )
       DbGotop()   ;  nF:= 17
       While nF<=20 .And. !Eof()
          @nF++, 14 Say Cntite +'   '+ Tran(Cntnum,'@R XXXX-9999999') +'   '+;
                        Cnttam +'   '+ Cnttpo +'   '+ Left(Cntsll,8)  +'   '+;
                        If(Cntblt>0, Tran(Cntblt,'999,999'), Space(7))+'   '
          DbSkip()
       Enddo
    ElseIf fContrt == "FCL"
       @09, 14 Say cTitle2 Color C_Intenso
       @18, 12 Say "Ã" +Repl("Ä",55)+ "´" Color C_Intenso
       @19, 14 Say cTitle1 Color C_Intenso
       Select( cFiltmp1 )
       @20, 14 Say Merite +'   '+ If(Merblt>0, Tran(Merblt,'999,999'),;
               Space(7))  +'   '+ Merclb +'   '+ Merdes
    ElseIf fContrt == "STO"
       @09, 14 Say cTitle1 Color C_Intenso
    ElseIf fContrt == "VEI"
       @09, 14 Say cTitle3 Color C_Intenso
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _CargaTrtCono()

    (cFiltmp1)->( __DbZap() )
    (cFiltmp2)->( __DbZap() )

    If fContrt $ "LCL FL  FCL STO"
       Select( M_MERCADERIA )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
          Select( cFiltmp1 )
          DbAppend()
          Repl Merite With (M_MERCADERIA)->Merite, Mertpo With (M_MERCADERIA)->Mertpo
          Repl Merblt With (M_MERCADERIA)->Merblt, Merclb With (M_MERCADERIA)->Merclb
          Repl Merclm With (M_MERCADERIA)->Merclm, Merdes With (M_MERCADERIA)->Merdes
          Repl Merpes With (M_MERCADERIA)->Merpes, Mervol With (M_MERCADERIA)->Mervol

          Select( M_MERCADERIA )  ;  nItemB ++  ;  nTvolu += Mervol
          nTblt += If(fContrt=="FCL",0,Merblt)  ;  nTpeso += Merpes
          DbSkip()
       Enddo
    EndIf

    If fContrt $ "LCL FL  FCL"
       Select( M_CONTENEDOR )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
          Select( cFiltmp2 )
          DbAppend()
          Repl Cntite With (M_CONTENEDOR)->Cntite, Cntnum With (M_CONTENEDOR)->Cntnum
          Repl Cnttam With (M_CONTENEDOR)->Cnttam, Cnttpo With (M_CONTENEDOR)->Cnttpo
          Repl Cntsll With If(!Empty((M_CONTENEDOR)->Cntsll_2),(M_CONTENEDOR)->Cntsll_2,(M_CONTENEDOR)->Cntsll)
          Repl Cntblt With (M_CONTENEDOR)->Cntblt
          Repl Cntclb With (M_CONTENEDOR)->Cntclb, Cntcne With (M_CONTENEDOR)->Cntcne
          Repl Cntdfl With (M_CONTENEDOR)->Cntdfl

          Select( M_CONTENEDOR )  ;  nItemC ++
          nTblt += If(fContrt=="FCL",Cntblt,0)
          DbSkip()
       Enddo
    EndIf

    If fContrt == "VEI"
       Select( M_VEHICULOS )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
          Select( cFiltmp2 )
          DbAppend()
          Repl Cntite With (M_VEHICULOS)->Veiite, Cntsll With (M_VEHICULOS)->Veichm
          Repl Cntpbm With (M_VEHICULOS)->Veipbm, Cntvlm With (M_VEHICULOS)->Veivlm
          Repl Cntclm With (M_VEHICULOS)->Veiclb, Cntdes With (M_VEHICULOS)->Veides

          Select( M_VEHICULOS )   ;  nItemV ++
          nTpeso += Veipbm        ;  nTvolu += Veivlm
          DbSkip()
       Enddo
    EndIf

Return
