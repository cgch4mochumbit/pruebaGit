*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1D                                                      *
* DESCRIPCION : Facturas Contenedores Vacios                              *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 23/07/96 al 23/07/96                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define   K_CTRL_W  23
Procedure Ta1D
   Priva lContinuar:=.T.,lPrimero:=.T.,nC20,nC40,aTcntf, fFacffa, fFactrt
   Priva cFileTmp := "", cScr1D, cModoFact, nCambio, fTmptot , fConlin
   Priva fFacnum, fSernum, fConite, fFacrfl, fAgecod, fAgeruc, fAgedes
   Priva fFacfua, fSernav, fServje, fSerflg, fSernma, fFacttr, fFactbf
   Priva fFactal, fFactpd, fFactdc, fFactma, fFactig, fFactot, fFactdf
   Priva fFacfre, fFactip, fFacfca, fFactls, fFactlq, fAgelin, xAgelin
   Priva fFactde, cView, cAlias, cKey, fTrfs_6, fTrfs_7, fTrfs_8, fTrfs_9

   Priva aFiles := { M_SERVICIOS , M_CON_VACIOS, M_CNT_VACIOS, TAB_GENERAL,;
                     T_LINEAS, M_FACTURAS, D_CNT_FACTURA, T_DOCUMENTOS,;
                     M_CLIENTES, T_AGENCIAS, T_TARIFA_SERV, T_CAMBIO,;
                     M_CONOCIMIENTO, M_CONTENEDOR, M_TARJAS, M_INGRESOS  }

   Priva cCadBrow := "Cntcrr +' '+ Tran(Cntnum, '@R !!!!-9999999') +' '+"+;
                     "Cnttam +' '+ Cnttra +' '+ Cntfca +' '+"+;
                     "If(Cnttdf=0,'   ',Tran(Cnttdf,'999'))+'  '+Cntman+' '+"+;
                     "Cntlvs +' '+ Cntlvq +' '+ Cntrtc", fClifac, fFactce

   Priva aStr := { {"Cntcrr", "C", 3, 0}, {"Cnttam", "C", 2, 0},;
                   {"Cnttpo", "C", 2, 0}, {"Cntnum", "C",11, 0},;
                   {"Cnttra", "C", 1, 0}, {"Cntfca", "C", 1, 0},;
                   {"Cntman", "C", 1, 0}, {"Cntlvs", "C", 1, 0},;
                   {"Cntlvq", "C", 1, 0}, {"Sernum", "C", 6, 0},;
                   {"Conite", "C", 3, 0}, {"Cntite", "C", 3, 0},;
                   {"Cnttdf", "N", 4, 0}, {"Cntfua", "D", 8, 0},;
                   {"Oldfua", "D", 8, 0}, {"Cntrtc", "C", 1, 0} }

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   nCambio := DarItem(T_CAMBIO, 1, Date(), "Tcavve")
   ShowTecla({"Esc"}, {"Salir"})
   Window(04,01,22,78, " Registro de Facturas CNT. Vacios ",,FALSE)
   @10, 01 To 22,40 Color C_Intenso
   @10, 01 Say "Ã" + Padc(" Detalle ",38,"Ä") +"Â" + Padc(" Conceptos ",37,"Ä") +"´" Color C_Intenso
   @19, 40 Say "Ã" + Repl("Ä",37) + "´" Color C_Intenso
   @22, 40 Say "Á" Color C_Intenso
   @05, 03 Say "Factura   ¯" + Space(40) + "F.Cancel ¯"
   @06, 03 Say "Tipo      ¯"
   @07, 03 Say "Cliente   ¯" + Space(32) + "Fact.¯"
   @08, 03 Say "Rubro     ¯" + Space(32) + "Al   ¯           T.C. ¯"
   @09, 03 Say "Servicio  ¯" + Space(32) + "T.20 ¯           T.40 ¯"
   @11, 03 Say "Nro. Contenedor  TM T A Dias M S Q R " Color C_Intenso
   @11, 42 Say "Descarga          ¯"
   @12, 42 Say "Tracci¢n          ¯"
   @13, 42 Say "Almacenaje        ¯"
   @14, 42 Say "Manipuleo         ¯"
   @15, 42 Say "Lavado Simple     ¯"
   @16, 42 Say "Lavado Quimico    ¯"
   @17, 42 Say "Trincaje          ¯"
   @18, 42 Say "Dscto (%)         ¯"
   @20, 42 Say "I.G.V.            ¯"
   @21, 42 Say "Total     S/.     ¯"
   cScr1D := SaveScreen(05,03,22,77)
   While lContinuar
      fFacnum  := Space(8) ;  nC20 := nC40 := 0  ;  fConlin := Space(3)
      cModoFact:= fFacrfl := Space(1) ;  fClifac := fSernum := Space(6)
      fAgecod  := fAgelin := Space(3) ;  fFacfre := fFacfua := Date()
      RestScreen(05,03,22,77, cScr1D) ;  fFacfca := Ctod("")
      @05, 15 Get fFacnum In Facnum Valid ChkFacCnt( @fFacnum )
      @06, 15 Get fFactip In Factip Show 20 Valid InitView()
      @07, 15 Get fAgelin In "&xAgelin" Show 25
      @07, 53 Get fClifac In Clicod Show 17 When fFactip == "G" ;
              Valid Empty(fClifac) .Or. Existe(M_CLIENTES,1,fClifac)
      @08, 15 Get fFacrfl In Facrfl Show 20 When fFactip == "L"
      @08, 53 Get fFacfua In Facfua When fFacrfl == "A"
      @09, 15 Get fSernum In Sernum When fFacrfl == "D"  View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg) ;
              Ret Sernum Alias M_SERVICIOS  ;
              Valid PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO,1,fSernum )

      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         If lPrimero
            cFiletmp := Left(FileTmp("DBF"), 8)
            DbCreate(cFiletmp, aStr)
            If !NetUse(cFiletmp,, .F.)
               Return
            EndIf
            lPrimero := .F.
         EndIf

         @4,2 Say Padc(If(cModoFact=='2', " Consulta de Facturas",;
                                          " Registro de Facturas"),;
                                            76, 'Ä') Color C_Intenso

         fFacnum := If(Empty(fFacnum), GenCodigo("4", FALSE), fFacnum)
         aTcntf  := {{0,0}, {0,0}, {0,0}, {0,0}, {0,0}, {0,0}, {0,0}, {0,0}}
         ( cFiletmp )->( __DbZap() )

         Mensaje("Espere un momento por favor", " Procesando ", C_Accion)
         If fFacrfl = 'R'
            @17, 42 Say "Consumo Electrico ¯"
         EndIf
         If cModoFact == '2'
            CargaCntFac()
         Else
            If(fFacrfl = 'R', CargaRifers(), CargaVacios())  ;  CalFactura()
         EndIf
         Mensaje()
         DisplFacCnt()  ;  ProTa1D()
      Else
         lContinuar := .F.
      EndIf
   Enddo

   Aclose( aFiles )  ;  Window()  ;  ShowTecla()
   (cFiletmp)->( DbCloseArea() )  ;  Ferase( cFiletmp+".DBF" )
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProTa1D()
    Priva nVentana:= 1, lSeguir := .T., cPad := " "

    If cModoFact == '2'
       SetKey(F7 ,{||  CtrFacCnt() } )
       SetKey(DEL,{||__Keyboard(Chr(K_CTRL_W)) } )
       aTecla := { {"Esc", "PgDn", "Del", "F7"},;
                   {"Salir ", "Pg_Abajo ", "Anular ", "Imprimir"},;
                   {"Esc", "PgUp", "Del", "F7"},;
                   {"Salir ", "Pg_Arriba ", "Anular ", "Imprimir"} }
    Else
       SetKey(F2, {||__Keyboard(Chr(K_CTRL_W)) } )
       aTecla := { {"Esc", "PgDn", "F2"},;
                   {"Salir ", "Pag_Abajo ", "Grabar"},;
                   {"Esc", "Enter", "PgUp", "F2"},;
                   {"Salir ", "Modificar ", "Pag_Arriba ", "Grabar"} }
    EndIf

    While lSeguir
       If nVentana == 1
          ShowTecla(aTecla[1], aTecla[2])
          @18, 53 Get fFactpd In Factpd ;
                  Valid fFactpd>=0 .And. fFactpd<=100 .And. ChkDescCnt()
          @18, 65 Get fFactdc In Factdc When Empty(fFactpd) ;
                  Valid (fFactdc>=0 .And. fFactdc<=fFactal) .And. ChkDescCnt()
          If cModoFact == '2'
             Clear Gets   ;   @00, 85 Get cPad
          EndIf
          SetCursor(ON)
          Read
          SetCursor(OFF)
          ShowTecla()
          nVentana := If(Chr(Lastkey()) $ Chr(PGUP)+Chr(PGDN), 2,1)
       ElseIf nVentana == 2
          Select( cFileTmp )
          DbGotop()  ;  Keyb Chr(65)
          ShowTecla(aTecla[3], aTecla[4])
          Dbedit(12,03,21,38, {cCadBrow}, "CtrTa1D",,"","","")
          ShowTecla()
       EndIf
       If Lastkey() == ESC
          If cModoFact == '2'
             lSeguir := .F.
          Else
             nAlt := MultiBox("¨ Salir de Factura ?", " Confirme ",;
                            { " Si ", " No "}, C_Tabla)

             If nAlt == 1
                lSeguir := .F.   ;  (M_FACTURAS)->( DbUnlock() )
             Else
                Clear Type
             EndIf
          EndIf
       ElseIf Lastkey() == K_CTRL_W .And. cModoFact != '2' .And. fFactot > 0
            nAlt := MultiBox("¨ Salvar los Datos Ingresados ?"," Confirme ",;
                            { " Si ", " No "}, C_Tabla)
            If nAlt == 1
               If(fFacrfl = 'R', SaveFRiffer(), SaveCntVacios() )
               PrnFacCnt()  ;  lSeguir := .F.
            EndIf
       ElseIf Lastkey() == K_CTRL_W .And. cModoFact== '2'
          If Empty(fFacfca)
             nAlt := MultiBox("", " Anulaci¢n de Factura ",;
                     {" Anular ", " Cancelar "}, C_Tabla, 2)

             If nAlt == 1
                If(fFacrfl='R', DelFRiffer(), DelFacCnt())  ;  lSeguir := .F.
             EndIf
          Else
             Error("La Factura no puede ser anulada se encuentra Cancelada")
          EndIf
       EndIf
    Enddo
    SetKey(F2, NIL)  ;  SetKey(DEL, NIL) ;  SetKey(F7, NIL)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa1D(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR

    If nModo == 1 .Or. nModo == 2 .Or. nModo == 3
       If nKey == PGUP .Or. nKey == PGDN
          nVentana := 1  ;  nResult:= DB_CANCELAR
       EndIf
    ElseIf nKey == K_CTRL_W
       nResult:= DB_CANCELAR
    ElseIf nKey == ESC
       nResult:= DB_CANCELAR
    EndIf
Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function InitView()
    Local lOkey:= .T., bBlock:= SetKey(F4, NIL), nRow := Row(), nCol:= Col()

    If !Empty(nCambio)
       If fFactip == "L"
          xAgelin := "Conlin"  ;  fAgelin := Space(3)
       ElseIf fFactip == "G"
          xAgelin := "Agecod"  ;  fAgelin := Space(3)
       Else
          Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
          lOkey := .F.
       EndIf
       @07, 15+Len(fAgelin) Say ' '
    Else
       Error("No ha ingresado el Tipo de Cambio del Dia")  ;  lOkey := .F.
    EndIf
    SetKey(F4, bBlock)  ;  Setpos(nRow, nCol)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkFacCnt( fFacnum )
   Local lOkey := .T.

   If !Empty( fFacnum )
      fFacnum := Padl(Val(fFacnum), 8,'0')
      DbSelect(M_FACTURAS, 2)
      If DbSeek( fFacnum ) .And. Factip $ 'LG' .And. Facsit == ACTIVO
         cModoFact := '2'              // Consulta de Factura
         fAgelin := If(Factip == 'L', Conlin, Agecod)
         fFactip := Factip  ;  fFacrfl := Facrfl
         fSernum := Sernum  ;  fClifac := Clifac
         Aeval(Getlist, { |x| x:Display()})
         @06, 17 Say DarItem(TAB_GENERAL, 1, '28'+fFactip,'Grlids')
         If fFactip == 'L'
            @07, 18 Say ' '+ DarItem(TAB_GENERAL,1,"02"+fAgelin, 'Left(Grlids,25)')
         Else
            @07, 20 Say DarItem(T_AGENCIAS , 1,fAgelin,'Left(Agedes,25)')
         EndIf
         @08, 17 Say DarItem(TAB_GENERAL, 1, '29'+fFacrfl,'Left(Grlids,20)')
         Clear Gets
      Else
         If Factip $ 'LG'
            Error("Numero de factura no existe")
         Else
            Error("Factura no pertenece a Contenedores Vacios")
         EndIf
         lOkey := .F.
      EndIf
   Else
      cModoFact := '1'                 // Registro de Factura
   EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
Function ChkDescCnt()

    If fFactal = 0
       fFactdc := fFactpd := 0
    EndIf
    If fFactpd > 0
       fFactdc := Round((fFactpd/100)* fFactal, 2)
    EndIf
    GetList[2]:Display()
    fFactig := Round(0.18 * (fTmptot-fFactdc), 2)
    fFactot := fFactde+fTmptot+fFactig-fFactdc
    @20, 63 Say Tran(fFactig, '9,999,999.99') Color C_Intenso
    @21, 63 Say Tran(fFactot, '9,999,999.99') Color C_Intenso

Return( .T. )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaVacios()
    Local nCnt := 0

    fFacfua  := If(fFacrfl == "A", fFacfua, Ctod(""))
    cKeyFill := 'P'+fAgelin
    If fFactip == "L"
       fConlin := fAgelin
       DbSelect(M_CNT_VACIOS, 3)  ;  cDato := "Cntcpl+Conlin"
    Else
       fTrfs_6 := DarItem(T_AGENCIAS, 1, fAgelin, 'Trfs_6')
       fTrfs_7 := (T_AGENCIAS)->Trfs_7
       fTrfs_8 := (T_AGENCIAS)->Trfs_8
       fTrfs_9 := (T_AGENCIAS)->Trfs_9
       fAgecod := fAgelin
       DbSelect(M_CNT_VACIOS, 4)  ;  cDato := "Cntcpa+Agecod"
    EndIf

    DbSeek( cKeyFill )
    While cKeyFill == &cDato .And. !Eof()
        lCntFac := .F.  ;  fCnttdf := 0   ;  xCntfua := Ctod("")
        nInd    := If(Cnttam == '20',1,2) ;  fOldfua := Ctod("")
        fCnttra := fCntfca := fCntman := fCntlvs := fCntlvq := fCntrtc := ""
        If fFactip == "L"
           If fFacrfl == "D" .And. fSernum == Sernum  .And. Cnttra == 'P'
              fCnttra := "X"  ;  lCntFac := .T.
              aTcntf[1,nInd] += 1
              aTcntf[2,nInd] += 1
           ElseIf fFacrfl == "A" .And. Cntfid<= fFacfua .And.;
              Cntfua< fFacfua .And. If(!Empty(Cntfsd),Cntfua< Cntfsd, .T.)

              xCntfia := If(Empty(Cntfua), Cntfid, Cntfua)
              xCntfua := If(Empty(Cntfsd), fFacfua, Cntfsd)
              fCnttdf := xCntfua - xCntfia + If(Empty(Cntfua),1,0)
              fCntfca := "X"  ;  fOldfua := Cntfua  ;  lCntFac := .T.
              aTcntf[3,nInd] += 1
           ElseIf fFacrfl == "S" .And. (Cntlvs = 'P' .Or. Cntlvq = 'P')
              fCntlvs := If(Cntlvs == 'P', 'X', '')
              fCntlvq := If(Cntlvq == 'P', 'X', '')
              lCntFac := .T.
              aTcntf[5,nInd] += If(Cntlvs == 'P',1,0)
              aTcntf[6,nInd] += If(Cntlvq == 'P',1,0)
           EndIf
        Else
           fCntman := If(Cntman == 'P', 'X', '')
           fCntrtc := If(Cntrtc == 'P', 'X', '')
           aTcntf[4,nInd] += If(Cntman == 'P',1,0)
           aTcntf[7,nInd] += If(Cntrtc == 'P',1,0)
           lCntFac := .T.
        EndIf

        If lCntFac
           fCntcrr := Padl(++nCnt,3)
           fCnttam := Cnttam  ;  fCnttpo := Cnttpo  ;  fCntnum := Cntnum
           xSernum := Sernum  ;  fConite := Conite  ;  fCntite := Cntite
           Select( cFiletmp )
           DbAppend()
           Repl Cntcrr With fCntcrr, Cnttam With fCnttam, Cnttpo With fCnttpo
           Repl Cntnum With fCntnum, Sernum With xSernum, Conite With fConite
           Repl Cntite With fCntite, Cnttra With fCnttra, Cntfca With fCntfca
           Repl Cntman With fCntman, Cntlvs With fCntlvs, Cntlvq With fCntlvq
           Repl Cnttdf With fCnttdf, Cntfua With xCntfua, Oldfua With fOldfua
           Repl Cntrtc With fCntrtc
           nC20 += If(fCnttam == '20', 1,0)
           nC40 += If(fCnttam == '40', 1,0)
        EndIf
        Select(M_CNT_VACIOS)
        DbSkip()
    Enddo

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaCntFac()

    Select(M_FACTURAS)
    fFacfca := Facfca  ;  fFacfua := Facffa  ;  fFacfre := Facfre
    fFactip := Factip  ;  fFactde := Factde  ;  fFacttr := Facttr
    fFactal := Factal  ;  fFactma := Factma  ;  fFactls := Factls
    fFactlq := Factlq  ;  fFactig := Factig  ;  fFactot := Factot
    fFactbf := Factbf  ;  fAgecod := Agecod  ;  fConlin := Conlin
    fFactrt := Factrt  ;  fClifac := Clifac  ;  fFactce := Factce
    Select( D_CNT_FACTURA )
    DbSeek( fFacnum )
    While fFacnum == Facnum .And. !Eof()
       fCnttra := If(Empty(Cnttra), '', 'X')
       fCntfca := If(Cnttdf>0 .And. fFacrfl != 'R', 'X','')
       fCntman := If(Empty(Cntman), '', 'X')
       fCntlvs := If(Empty(Cntlvs), '', 'X')
       fCntlvq := If(Empty(Cntlvq), '', 'X')
       fCntrtc := If(Empty(Cntrtc), '', 'X')
       xSernum := Sernum  ;  fConite := Merite  ;  fCntite := Tarite
       fCnttdf := Cnttdf  ;  fCntfua := Cntfua  ;  fCntcrr := Facite
       If fFacrfl = 'R'
          fCntnum := DarItem(M_CONTENEDOR,1, xSernum+fConite+'FCL'+fCntite, 'Cntnum')
          fCnttam := (M_CONTENEDOR)->Cnttam
          fCnttpo := (M_CONTENEDOR)->Cnttpo
       Else
          fCntnum := DarItem(M_CNT_VACIOS,1, xSernum+fConite+fCntite, 'Cntnum')
          fCnttam := (M_CNT_VACIOS)->Cnttam
          fCnttpo := (M_CNT_VACIOS)->Cnttpo
       EndIf
       nInd    := If(fCnttam == '20',1,2)
       aTcntf[1,nInd] += If(Empty(fCnttra), 0, 1)
       aTcntf[2,nInd] += If(Empty(fCnttra), 0, 1)
       aTcntf[3,nInd] += If(Empty(fCntfca), 0, 1)
       aTcntf[4,nInd] += If(Empty(fCntman), 0, 1)
       aTcntf[5,nInd] += If(Empty(fCntlvs), 0, 1)
       aTcntf[6,nInd] += If(Empty(fCntlvq), 0, 1)
       aTcntf[7,nInd] += If(Empty(fCntrtc), 0, 1)

       Select( cFiletmp )
       DbAppend()
       Repl Cntcrr With fCntcrr, Cnttam With fCnttam, Cnttpo With fCnttpo
       Repl Cnttra With fCnttra, Cntfca With fCntfca, Cntman With fCntman
       Repl Cntlvs With fCntlvs, Cntlvq With fCntlvq, Sernum With xSernum
       Repl Conite With fConite, Cntite With fCntite, Cnttdf With fCnttdf
       Repl Oldfua With fCntfua, Cntnum With fCntnum, Cntrtc With fCntrtc
       nC20 += If(fCnttam == '20', 1,0)
       nC40 += If(fCnttam == '40', 1,0)
       Select( D_CNT_FACTURA )
       DbSkip()
    Enddo

Return

*-------------------------------------------------------------------------*
Procedure DisplFacCnt()
    Local nFil:= 12

    @05, 15 Say fFacnum Color C_Intenso
    @05, 69 Say If(Empty(fFacfca), "", fFacfca) Color C_Intenso
    @08, 53 Say fFacfua Color "I"
    @08, 69 Say Tran(nCambio, '99.999') Color C_Intenso
    @09, 53 Say Tran(nC20, '999') Color C_Intenso
    @09, 70 Say Tran(nC40, '999') Color C_Intenso
    @11, 65 Say Tran(fFactde, '999,999.99')
    @12, 65 Say Tran(fFacttr, '999,999.99')
    @13, 65 Say Tran(fFactal, '999,999.99')
    @14, 65 Say Tran(fFactma, '999,999.99')
    @15, 65 Say Tran(fFactls, '999,999.99')
    @16, 65 Say Tran(fFactlq, '999,999.99')
    @17, 65 Say Tran(fFactrt+fFactce, '999,999.99')
    @20, 63 Say Tran(fFactig, '9,999,999.99') Color C_Intenso
    @21, 63 Say Tran(fFactot, '9,999,999.99') Color C_Intenso
    Select( cFileTmp )
    DbGotop()
    While nFil<=21 .And. !Eof()
       @nFil++, 3 Say &cCadBrow
       DbSkip()
    Enddo
Return

*-------------------------------------------------------------------------*
*-                   Calculo del Importe a Facturar                      -*
*-------------------------------------------------------------------------*
Procedure CalFactura()
    Local nArea := Select(), fMndtls, fMndtlq, fMndtma

    fFactde := fFacttr := fFactal := fFactma := 0
    fFactls := fFactlq := fFactrt := fFactce := 0
    Select( cFiletmp ) ;  fMndtls := fMndtlq := fMndtma := fMndtrt := " "
    DbGotop()
    While !Eof()
       If Cnttra == 'X'     // Tracci¢n
          nTrftra := DarItem(T_TARIFA_SERV,1,'5'+fAgelin+Left(Cnttam,1), 'Tseimp')
          nTrftde := DarItem(T_TARIFA_SERV,1,'9'+fAgelin+Left(Cnttam,1), 'Tseimp')
          fFacttr += nTrftra
          fFactde += nTrftde
       EndIf

       If Cntfca == 'X'     // Almacenaje
          nTrftal := DarItem(T_TARIFA_SERV,1,'4'+fAgelin+Left(Cnttam,1), 'Tseimp')
          fFactal += nTrftal * Cnttdf
       EndIf

       If Cntman == 'X'     // Manipuleo
          nTrfman := DarItem(T_TARIFA_SERV,1,'6'+fTrfs_6+Cnttam, 'Tseimp')
          fFactma += nTrfman     ;    fMndtma := (T_TARIFA_SERV)->Tsemnd
       EndIf

       If Cntlvs == 'X'     // Lavado Simple
          cKeyFac := fAgelin + Left(Cnttam,1)
          nTrflvs := DarItem(T_TARIFA_SERV,1,'7'+cKeyFac, 'Tseimp')
          fFactls += nTrflvs     ;    fMndtls := (T_TARIFA_SERV)->Tsemnd
       EndIf

       If Cntlvq == 'X'     // Lavado Quimico
          cKeyFac := fAgelin + Left(Cnttam,1)
          nTrflvq := DarItem(T_TARIFA_SERV,1,'8'+cKeyFac, 'Tseimp')
          fFactlq += nTrflvq     ;    fMndtlq := (T_TARIFA_SERV)->Tsemnd
       EndIf

       If Cntrtc == 'X'     // Retiro de Trincaje - Riffer Linea
          If fFacrfl = 'R'
             nTrfrtc := DarItem(T_TARIFA_SERV,1,'2'+'03', 'Tseimp')
             fFactce += nTrfrtc * Cnttdf
          Else
             nTrfrtc := DarItem(T_TARIFA_SERV,1,'2'+'04', 'Tseimp')
             fFactrt += nTrfrtc     ;    fMndtrt := (T_TARIFA_SERV)->Tsemnd
          EndIf
       EndIf

       Select( cFiletmp )  ;  DbSkip()
    Enddo
    fFactde := Round(fFactde * nCambio, 2)
    fFacttr := Round(fFacttr * nCambio, 2)
    fFactal := Round(fFactal * nCambio, 2)
    fFactce := Round(fFactce * nCambio, 2)
    fFactma := Round(fFactma * If(fMndtma='S', 1,nCambio), 2)
    fFactls := Round(fFactls * If(fMndtls='S', 1,nCambio), 2)
    fFactlq := Round(fFactlq * If(fMndtlq='S', 1,nCambio), 2)
    fFactrt := Round(fFactrt * If(fMndtrt='S', 1,nCambio), 2)
    fTmptot := fFacttr+fFactal + fFactma + fFactls + fFactlq+fFactrt+fFactce
    fFactig := Round(0.18 * fTmptot, 2)
    fFactot := fFactde + fTmptot + fFactig
    fFactbf := nC20 + nC40

    Select( nArea )
Return

*-------------------------------------------------------------------------*
Procedure SaveCntVacios()
    Local xSernum, fConite, fCntite

    DbSelect(M_CNT_VACIOS, 1)
    Select(M_FACTURAS)
    If (D_CNT_FACTURA)->( FileLock() ) .And.;
       (M_CNT_VACIOS )->( FileLock() ) .And. RecordAdd()

       fFacnum := GenCodigo("4", TRUE)
       Repl Facnum With fFacnum, Facfre With fFacfre, Factip With fFactip
       Repl Factde With fFactde, Facttr With fFacttr, Factal With fFactal
       Repl Factma With fFactma, Factls With fFactls, Factlq With fFactlq
       Repl Factig With fFactig, Factot With fFactot, Sernum With fSernum
       Repl Factbf With fFactbf, Agecod With fAgecod, Conlin With fConlin
       Repl Facrfl With fFacrfl, Facffa With fFacfua, Factrt With fFactrt
       Repl Clifac With fClifac, Facsit With ACTIVO , Facprn With Chr(0)
       Repl Imgflg With Flag(Imgflg)

       Select( cFiletmp )
       DbGotop()    ;   nSec := 1
       While !Eof()
          xSernum := Sernum  ;  fConite := Conite  ;  fCntite := Cntite
          fFacclb := "CTN"   ;  fCntfua := Cntfua  ;  fOldfua := Oldfua
          fCnttra := If(Empty(Cnttra), '', 'C')
          fCntman := If(Empty(Cntman), '', 'C')
          fCntlvs := If(Empty(Cntlvs), '', 'C')
          fCntlvq := If(Empty(Cntlvq), '', 'C')
          fCntrtc := If(Empty(Cntrtc), '', 'C')    ;  fFaccbf := 1
          fFacite := Padl(nSec++,3)                ;  fCnttdf := Cnttdf

          Select( D_CNT_FACTURA )
          DbAppend()
          Repl Facnum With fFacnum, Facite With fFacite
          Repl Faccbf With fFaccbf, Facclb With fFacclb
          Repl Sernum With xSernum, Merite With fConite
          Repl Tarite With fCntite, Cntfua With fOldfua
          Repl Cnttra With fCnttra, Cntman With fCntman
          Repl Cntlvs With fCntlvs, Cntlvq With fCntlvq
          Repl Cnttdf With fCnttdf, Cntrtc With fCntrtc
          Repl Imgflg With Flag(Imgflg)

          Select( M_CNT_VACIOS )
          If DbSeek(xSernum+fConite+fCntite)
             If fFactip == "G"
                Repl Cntman With If(Empty(fCntman), Cntman, fCntman)
                Repl Cntlvs With If(Empty(fCntlvs), Cntlvs, fCntlvs)
                Repl Cntlvq With If(Empty(fCntlvq), Cntlvq, fCntlvq)
                Repl Cntrtc With If(Empty(fCntrtc), Cntrtc, fCntrtc)
                Repl Cntcpa With If('P' $ Cntman+Cntlvs+Cntlvq, Cntcpa, 'C')
             Else
                Repl Cnttra With If(Empty(fCnttra), Cnttra, fCnttra)
                Repl Cntlvs With If(Empty(fCntlvs), Cntlvs, fCntlvs)
                Repl Cntlvq With If(Empty(fCntlvq), Cntlvq, fCntlvq)
                Repl Cntfua With If(Empty(fCntfua), Cntfua, fCntfua)
                Repl Cntcpl With If('P' $ Cnttra+Cntlvs+Cntlvq .Or.;
                            Cntfsd > Cntfua .Or. Empty(Cntfsd), Cntcpl, 'C')
             EndIf
          EndIf
          Select( cFiletmp )
          DbSkip()
       Enddo
    EndIf
    DbUnlockAll()  ;  DbCommitAll()

Return

*-------------------------------------------------------------------------*
Procedure DelFacCnt()

    DbSelect(M_CNT_VACIOS, 1)
    Select(M_FACTURAS)
    If RecordLock() .And. (D_CNT_FACTURA)->( FileLock() ) .And.;
                          (M_CNT_VACIOS)->( FileLock() )

       Repl Facsit With INACTIVO, Imgflg With Flag(Imgflg,.F.)

       Select( cFiletmp )
       DbGotop()
       While !Eof()
          xSernum := Sernum  ;  fConite := Conite  ;  fCntite := Cntite
          fCntfua := Oldfua  ;  fCnttdf := Cnttdf  ;  fFacite := Cntcrr
          fCnttra := If(Empty(Cnttra), '', 'P')
          fCntman := If(Empty(Cntman), '', 'P')
          fCntlvs := If(Empty(Cntlvs), '', 'P')
          fCntlvq := If(Empty(Cntlvq), '', 'P')
          fCntrtc := If(Empty(Cntrtc), '', 'P')
          Select( M_CNT_VACIOS )
          If DbSeek(xSernum+fConite+fCntite)
             If fFactip == "G"
                Repl Cntman With If(Empty(fCntman), Cntman, fCntman)
                Repl Cntlvs With If(Empty(fCntlvs), Cntlvs, fCntlvs)
                Repl Cntlvq With If(Empty(fCntlvq), Cntlvq, fCntlvq)
                Repl Cntrtc With If(Empty(fCntrtc), Cntrtc, fCntrtc)
                Repl Cntcpa With If('P' $ Cntman+Cntlvs+Cntlvq, 'P', Cntcpa)
             Else
                Repl Cnttra With If(Empty(fCnttra), Cnttra, fCnttra)
                Repl Cntlvs With If(Empty(fCntlvs), Cntlvs, fCntlvs)
                Repl Cntlvq With If(Empty(fCntlvq), Cntlvq, fCntlvq)
                Repl Cntfua With If(fCnttdf > 0, fCntfua, Cntfua)
                Repl Cntcpl With If('P' $ Cnttra+Cntlvs+Cntlvq .Or.;
                                    fFactip == 'A', 'P', Cntcpl)
             EndIf
          EndIf
          Select( cFiletmp )
          DbSkip()
       Enddo
       DbUnlockAll()  ;  DbCommitAll()
    EndIf

Return

*-------------------------------------------------------------------------*
Procedure CtrFacCnt()
    Local nAlt, bBlock := SetKey(F7, NIL)
    nAlt := MultiBox("Control de Impresi¢n", " Seleccionar ",;
                    {" Detalle CNTs ", "   Factura   "}, C_Tabla)
    If nAlt == 1
       PrnFacDet()
    ElseIf nAlt == 2
       PrnFacCnt()
    EndIf
    SetKey(F7, bBlock)
Return

*-------------------------------------------------------------------------*
Procedure PrnFacCnt()
    Local cFileTxt, nArea:=Select(), J:= 0, I, W, nAlt, aDet := Array(20)

    aRubros := { { "DESCARGA      ", fFactde, .T. },;   // 1
                 { "TRACCION      ", fFacttr, .F. },;   // 2
                 { "ALMACENAJE    ", fFactal, .F. },;   // 3
                 { "MANIPULEO     ", fFactma, .F. },;   // 4
                 { "LAVADO SIMPLE ", fFactls, .F. },;   // 5
                 { "LAVADO QUIMICO", fFactlq, .F. },;   // 6
                 If(fFacrfl = 'R',;
                 { "C. ELECTRICO  ", fFactce, .F. },;   // 7
                 { "TRINCAJE      ", fFactrt, .F.}),;   // 7
                 { "DESCUENTO     ", fFactdc, .F. } }   // 8

    nAlt := MultiBox("Imprimir Factura "+ fFacnum, " Confirme ",;
                    {" Si ", " No "}, C_Tabla)
    If nAlt != 1
       Return
    EndIf

    Select( M_FACTURAS )
    If RecordLock()
       Replace Facprn With Chr( Asc(Facprn)+1 )
       Replace Imgflg With Flag(Imgflg,.F.)
       DbCommit()  ;  DbUnlock()
    Endif

    If fFactip == 'G'
       If Empty(fClifac)
          fAuxdes := DarItem(T_AGENCIAS,1,fAgelin,'Agedes')
          fAuxruc := (T_AGENCIAS)->Ageruc
       Else
          fAuxdes := DarItem(M_CLIENTES,1,fClifac,'Left(Clides,30)')
          fAuxruc := (M_CLIENTES)->Cliruc
       EndIf
    Else
       fAuxdes := DarItem(TAB_GENERAL,1,"02"+fAgelin,'Grlids')
       fAuxruc := DarItem(T_LINEAS,1,fAgelin,"Linruc")
       DbSelect(M_SERVICIOS,1)
       DbSeek( fSernum )
       fSernav := Sernav  ;  fServje := Servje  ;  fSerflg := Serflg
       fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
    EndIf

    cFileTxt := FileTmp()
    Print_On(cFileTxt)
    SetPrc(00,00)
    ?? Chr(ESC) + Chr(67) + Chr(44)
  * ? Chr(27) + "+" + Chr(90)
    ? Chr(27) + "3" + Chr(54)
  * ? Chr(27) + "+" + Chr(60)
    ? Chr(27) + "3" + Chr(36)
    ? ; ? ; ?
    ? Space(4) + TypeLet(L_NEGRITA,.T.) +"006-" + fFacnum +TypeLet(L_NEGRITA,.F.)
    ? ; ? ; ?
    ? Space(4) + fAuxdes +Space(5)+ fAuxruc +Space(8) + Padl( Day(fFacfre), 2, "0" ) +'  '+;
      Mes(fFacfre) +Space(7)+ Trans(Year(fFacfre),"9,999")
    ?
    ? Space(4) + If(fFacrfl == 'T', Left(fNavdes,28) +Space(6)+ fServje +;
                                    Space(14)+ Dtoc(fSerflg), '')
    ?
    ? Space(8) + Tran(fFactbf, '9,999,999') +' CONTENEDOR'+;
      If(fFactbf>1,'ES','  ') + Space(31)+ Tran(nCambio, '999.999')
    ? ; ? ; ?
    ? Space(54)+ If(fFacrfl == 'T', 'SERVICIO : '+fSernum,'')
    ? ; ? ; ? ; ? ; ? ; ?

    cFracc := Right(Str(fFactot), 2)
    cTotal := Alltrim( NumToChar( Int(fFactot) ) )
    cTotal := Upper(cTotal) + " y " +cFracc+ "/100 " + "SOLES       "

    For I:=1 To 8
       If aRubros[I,2] > 0
          cDsCnt := If(aTcntf[I,1]>0, Str(aTcntf[I,1],3)+ "X20' ",'') +;
                    If(aTcntf[I,2]>0, Str(aTcntf[I,2],3)+ "X40' ",'')

          ? '  '+ aRubros[I,1] +Space(3)+ Padr(cDsCnt,20) +Space(22)+;
                  Tran(aRubros[I,2], '9,999,999.99')
          If aRubros[I,3]
             ?? " *"
          EndIf
          J++
       EndIf
    Next

    Afill(aDet, Space(24)) ; I:=0 ; W:=1
    If fFactip == 'G'
       Select( cFiletmp )
       DbGotop()
       While I<20 .And. !Eof()
          aDet[++I] := Tran(Cntnum, '@R XXXX999999-9') +' '+ Cnttam +'  '+;
                       If(Cntman='X', 'M',' ') +' '+;
                       If(Cntlvs='X', 'S',' ') +' '+;
                       If(Cntlvq='X', 'Q',' ') +' '+;
                       If(Cntrtc='X', 'R',' ')
         DbSkip()
       Enddo
    ElseIf fFactip == 'L' .And. fFacrfl = 'R'
       Select( cFiletmp )
       DbGotop()
       While I<20 .And. !Eof()
          aDet[++I] := Tran(Cntnum, '@R XXXX999999-9') +' '+ Cnttam +' '+;
                       Tran(Cnttdf,'99') +' SV-'+ Sernum
         DbSkip()
       Enddo
    EndIf

    For I:=1 To 10-J
       ? If(fFactip ='G' .Or. (fFactip='L' .And. fFacrfl = 'R'),;
         '  '+ aDet[W] +'   '+ aDet[W+1], '')  ;  W += 2
    Next
    ?
    ? '   '+ MemoLine(cTotal,40,1) +Space(12)+;
             If(fFactig>0, "S/. "+ Tran(fFactig, '999,999,999.99'), "")
  * ?? Chr(27) + "+" + Chr(105)
    ?? Chr(27) + "3" + Chr(63)
    ? '   '+ MemoLine(cTotal,40,2) +Space(12)+ "S/. " + Tran(fFactot, '999,999,999.99')
  * ?? Chr(27) + "+" + Chr(60)
    ?? Chr(27) + "3" + Chr(36)
    ? '   '+ MemoLine(cTotal,40,3)
    Eject
    ?? Chr(ESC) + "@"        ;   Print_Off()
    PrintFile(cFileTxt, 1)   ;   Ferase( cFileTxt )
    Select( nArea )
Return

*-------------------------------------------------------------------------*
Procedure PrnFacDet()
    Local cFileTxt := FileTmp(), nPag := 1, nLine := 0

    Print_On(cFileTxt)
    SetPrc(00,00)
    CabFacDet( nPag )
    Select( cFiletmp )
    DbGotop()
    While !Eof()
       ? '  '+ Cntcrr +'    '+ Tran(Cntnum, '@R XXXX-9999999') +'   '+;
         Cnttam +'    '+ Cnttpo +'     '+ Sernum +'    '+;
         Cnttra +'  '+ Cntfca +'   '+ If(Cnttdf>0,Str(Cnttdf,3),Space(3))+'  '+;
         Cntman +'  '+ Cntlvs +'  '+ Cntlvq +'  '+ Cntrtc

       nLine ++
       If nLine >49
          ? Repl('-',71) ;  Eject ; nLine := 0 ; CabFacDet( ++nPag )
       EndIf
       DbSkip()
    Enddo
    ? Repl('-',71)
    ? Padc("**** Fin del Reporte ****",71)
    Eject
    ?? Chr(ESC) + "@"        ;   Print_Off()
    PrintFile(cFileTxt, 1)   ;   Ferase( cFileTxt )

Return

*-------------------------------------------------------------------------*
Procedure CabFacDet(nPag)

   ? Upper(Padr(DS_EMPRESA,30)) +Space(29)+ 'PAGINA : '+ Str(nPag,3)
   ? Padc('DETALLE DE CONTENEDORES', 71)
   ?
   ? 'FACTURA : ' + fFacnum
   ? '+------+--------------+-----+-----+----------+------------------------+'
   ? '| Nro. |  CONTENEDOR  | TAM | TIP | SERVICIO | T  A  Dias  M  S  Q  R |'
   ? '|      |              |     |     |          |                        |'
   ? '+------+--------------+-----+-----+----------+------------------------+'
   *    999   !!!! 12345678   99    99     999999    X  X   999  X  X  X  X

Return

