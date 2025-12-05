*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA14                                                      *
* DESCRIPCION : Facturas                                                  *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 23/07/96 al 23/07/96                                      *
* MODIFICACION: Carlos Chamochumbi Tejada, Alberto Sandoval               *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define   K_CTRL_W  23
#define   K_ALT_P   281     // Alt-P
#define   K_CTRL_F12  -45   // Ctrl-F12
#define   K_ALT_R   275
#Define   AMERICAS  "1784"
#DEFINE   CRLF      Chr(13)+Chr(10)
#Define  RUB_GTOADM "32"
Procedure Ta14
   Set Decimals To 6
   CargaTa14(.T.)
   Set Decimals To 2
Return

Procedure CargaTa14(lCarga)
   Priva lContinuar :=.T., lPrimero :=.T., cCadBrow, lXVolante, lNoRUC, MasIGV, lDocTmp, nTotC20, nTotC40, nTotVEI, nTotCP20, nTotCP40
   Priva nTrfd20 , nTrfd40 , nCP20, nCP40, nC20, nC40, fTrfs_t, fClides, fTrfs_p, _qCnttpo, aNumTar, _qCntimo, _qCntclb
   Priva nTrfdp20, nTrfdp40, fCntnum_2, lPreLiq, nTotHC20, nTotHC40, nTotSTO, nTotFR20, nTotFR40, nC20FR, nC40FR, nTotOT20, nTotOT40

   Priva cFileTmp := "", cTitleBw, cScr14, cModoFact, nCambio, fCliruc, fClifca, fClidir , fAgedir
   Priva fVolnum, fVolite, fFacnum, fSernum, fConite, fContrt, fAuxfac, fConcbr, cColor_2, cColor_3
   Priva fClicod, fClifac, fFacpol, fFacref, fFacrgp, fFacfnp, ffacfcp, fNavdes, fSerfud, fSerori
   Priva fConhjo, fSernav, fServje, fSerflg, fSernma, fFactde, fFactbf, fFacref_2
   Priva fFactal, fFactpd, fFactdc, fFactse, fFactig, fFactot, fAgecod, fFacret, fFacvgn, ccCnts
   Priva fContbm, fContbr, fContbf, fFactpm, fFactvm, fFactdf, fContpm, fVeivlm
   Priva fContvm, fContpr, fConfcd, fFaccif, fFactce, fTracod, fFacfre, fFacfuc
   Priva fFacexp, fFacare, fFacdsp, fFactip, fFacfca, fFacadc, fPuedes, fAgedes, fAgeruc, fFactcc, fAgecor, fClicor
   Priva fOldtdf, fFactbr, fFacttr, fTracud, fMinDes, fMinAlm, fConcen, fClimnd, fFactpr2, fFactic, fFacpdi, fFactpg, fClindp, fFacfpc, fFacrig, oClicod_T
   Priva Min_DESCARGA, Min_ALMACENA, Tar_ELECTRIC, Min_ALM, fFactvr, fFacfco, fFacfc0
   Priva fTradls, nGAFact, fFactga, aPrinte, cI     , cRuctal:= "20182077705"
   Priva fTrfcod, fTrdcod, nPago, fOrdnum , nINFact, aIntCom, fFactin, fComcod
   Priva dSernum, dConite, dContrt, cCondi, aNum, lResumen, cTarifas, cRng, __Tracod, fVolfre
   Priva fFacfif, fFacfff, fFacprd, aSetKey, fSendto, fCgotpo, fCgonum, lNewCgo, fAuxcgo, cChr
   Priva fFactse_2, fFacnfa_2, lPG_GNP, lPG_ALM, lOrden_Trab, lTarja, sPernum
   Priva fCgousr, fCgofre, fCgohre, _Fecini, _Fecfin, lRegulFac, _nR
   Priva fCgousr_2, fCgofre_2, fCgohre_2, lDevCnt, _Merclm, fFacttr_2, ffFacmnd, eFactdf, fClicod_2, fSsdcod, ofCnttam

   Priva xCondi:= "!Existe(M_ORDEN_TRAB, 7,'0P'+fVolnum+allTrim(fVolite)) .And. "+;
                  "!SeFacturo(M_FACTURAS, 1,fVolnum+allTrim(fVolite))"

   Priva aFiles := { T_RETIENE   , T_RUBROS    , M_SERVICIOS , M_TRATOS      , M_CONOCIMIENTO, M_MERCADERIA ,;
                     M_CONTENEDOR, M_VEHICULOS , TAB_GENERAL   , M_VOLANTES    , T_TERMINALES ,;
                     M_FACTURAS  , D_FACTURAS  , M_ORDEN_TRAB  , T_DOCUMENTOS , D_ORDEN_TRAB ,;
                     M_CLIENTES  , M_TARJAS    , T_TARIFA_DESC , T_TARIFA_ALMA, M_RETIROS    ,;
                     T_PUERTOS   , T_AGENCIAS  , T_TARIFA_SERV , M_INGRESOS   , T2_COMISIONES,;
                     M_DESGLOSE  , M_CHEQUES   , M_PERIODOS    , T_CAMBIO     ,;
                     T2_TARIFAS  , T_TARIFAS   , M_ABONOSCTA   , M_CANCELACION, D_CANCELACION, T_DESPACHADOR}  // 11-08-2016

   Priva aStr := { {"Merite", "C", 3, 0}, {"Tarite", "C", 3, 0},;
                   {"Tardma", "C",15, 0}, {"Tarblt", "N", 6, 0},;
                   {"Tarbso", "N", 6, 0}, {"Tarclb", "C", 3, 0},;
                   {"Tarclm", "C", 3, 0}, {"Tarpes", "N",12, 3},;  && N10-N13
                   {"Tartpo", "C", 1, 0}, {"Cntnum", "C",11, 0},;
                   {"Cnttam", "C", 2, 0}, {"Cntclb", "C", 2, 0},;
                   {"Cntcne", "C", 1, 0}, {"Veichm", "C",18, 0},;
                   {"Veilla", "C", 5, 0}, {"Facite", "C", 1, 0},;
                   {"Tarfcd", "C", 1, 0}, {"Tarfca", "C", 1, 0},;
                   {"Tarfce", "C", 1, 0}, {"Cntdfl", "N", 8, 0},;
                   {"Cntnum_2", "C",11, 0},{"Cntfal", "D", 8, 0},;
                   {"Cntdfr", "N", 8, 0}, {"Actnum", "C",16, 0},;
                   {"Acttpo", "C", 2, 0}, {"Cntscn", "C", 1, 0},;
                   {"Cntimo", "C", 1, 0}}
 *-Priva cCondiXML:= "ffFactip == 'J'", cDetaErr:= "", nnSumTvr
   Priva cCondiXML:= "ffFactip $ 'J.X'", cDetaErr:= "", nnSumTvr
   Priva cCabeXML:= cDetaXML:= cRefeXML:= "", fSntcod, ffFactip, fAuxcor, fCccnum, fCccfrc, cRefeXML2:= "", aaDocnum:= {}, lGraboDoc
   Priva cFileHtm:= Left(Filetmp(),8)+".htm"
   Priva fCnttrt:= "FL FCL.LCL"

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf
 *-(M_ORDEN_TRAB)->(DbSetFilter({|| Ordsrv # 'D'},Ordsrv # 'D'))

   nCambio      := DarItem(T_CAMBIO, 1, Date(), "Tcavve") // 21/05/12
   TOPE_SUNAT   := Daritem(T_DOCUMENTOS , 1, 'H','Docnro')
   RETENCION    := (T_DOCUMENTOS)->Doclon/100
   Glosa_GAdm   := DarItem(T_TARIFA_SERV,1,"206","allTrim(Upper(Tsedes))")

   If lCarga
      VerFacNoPrn()
      VerProxCobAlm()
      VerFacNoEnv()    // 04-12-2025 - Verificar si hay CPE(s) no enviado(s)
   EndIf

   Window(04,01,23,78, " Registro de Facturas ",,FALSE)
   @12, 01 To 23,40 Color C_Intenso
   @12, 01 Say "Ã" + Padc(" Detalle ",38,"Ä") +"Â" + Padc(" Conceptos x Factura ",37,"Ä") +"´" Color C_Intenso
   @23, 40 Say "Á" Color C_Intenso
   @05, 03 Say "Volante     ¯" + Space(16) + Space(26) + "F.Emision¯"
   @06, 03 Say "Factura     ¯" + Space(36) + "Calc¯"+Spac(10)+"TC¯"
   @07, 03 Say "Comitente   ¯" + Space(42) + "RUC ¯"
   @08, 03 Say "Exp ¯" + Space(10) + "Area¯" + Space( 7) +"Desp¯" + Space(17) +"FP¯"+Spac(6 )+"Serv¯"
   @09, 03 Say "Reg ¯" + Space(10) + "DAM ¯" + Space(13) +"Ref.¯" + Space(16) +"R.Cli¯"
   @10, 03 Say "Nume¯" + Space(10) + "Canc¯" + Space(13) +"CIF ¯" + Space(16) +"Dias ¯"
   @10, 71 Say "Det¯"
   @11, 03 Say "Peso¯" + Space(28) + "Vol ¯" + Space(16) +"V,Rf ¯"
   @13, 42 Say "Descarga          ¯"
   @14, 42 Say "Almacenaje        ¯"
   @15, 42 Say "Dscto (%)         ¯"
   @16, 42 Say "Servicios         ¯"
   @17, 42 Say "Tracci¢n          ¯"
   @18, 42 Say "Consumo Electrico ¯"
   @19, 42 Say "Gastos Adm.       ¯"
   @20, 42 Say "Intereses         ¯"
   @21, 42 Say "I.G.V.            ¯" Color C_Intenso
   @22, 42 Say "Total             ¯" Color C_Intenso
   Showtecla({"Esc","Ctrl+F12"},{"Salir","List PreLiq"})
   cScr14 := SaveScreen(05,03,24,77)

   While lContinuar
      SetKey(K_CTRL_F12, {||  oLoadPRL(PATH_TA+"PRELIQ\") } )
      CleanVars()
      RestScreen(05,03,24,77, cScr14)
      If lCarga
         @05, 17 Get fVolnum In Volnum
      Else
         @05, 17 Get fVolnum In Volnum When .F.
      EndIf
      @05, 25 Say "-" Color "I"
      @05, 26 Get fVolite In Volite Valid ChkTa14Vol( 2 ) When !Empty(fVolnum)
      @06, 17 Get fFacnum In Facnum When !lXVolante Valid &("Chk"+If(lCarga,"","J")+"Factura( @fFacnum )")   // 06/04/17
      @06, 26 Get fFacvgn In Facvgn When cModoFact <> "2"   // 06/04/17
      @06, 58 Get fFacfco In Facfnp When cModoFact <> "2" Valid fFacfco >= Date()
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         fFacfco:= If(fFacfco == Date(),Ctod(""),fFacfco)    // 06/03/25
         If Empty(fFacfco)
            @06, 58 Say fFacfco Color "I"
         Else
            If !(Multibox("¨ Calcular el cobro hasta el "+Dtoc(fFacfco)+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1)
               Loop
            EndIf
         EndIf

         If lPrimero
            cFiletmp := Left(FileTmp("DBF"), 8)
            DbCreate(cFiletmp, aStr)
            If !NetUse(cFiletmp,, .F.)
               Return
            EndIf
            lPrimero := .F.
         EndIf

         ( cFiletmp )->( __DbZap() ); ccCnts:= ""; eFactdf:= 0

         Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
         lAlt := If(lXVolante, CargaXVolante(), CargaXFactura())
         Mensaje()

         cTitle:= If(lNoRuc,"Boletas ","Facturas")
         @03,60 Say "Fecha  ¯   "+Dtoc(Date()) Color C_TECLA
         @04,02 Say Padc(If(cModoFact=='2', " Consulta de "+cTitle+ResultCPE(fSntcod) ,;
                                          " Registro de "+cTitle),;
                                            76, 'Ä') Color C_Intenso
         @22,52 Say If(TRF_MND == "S","S/ ","US$") Color C_INTENSO  // 16/10/09

         If cModoFact != '2' .And. Empty( fConfcd )
            CalcDescar()
         ElseIf cModoFact == '1'
            CalcAlmace()
         EndIf
         DisplFactura()

         If !(fContrt $ "VEI.STO") .and. lCarga
            ViewLigado(.F.)
         EndIf
         c:= "ProTa1"+If(lCarga,"4","J")
         Do &c

       *-If lGraboDoc .and. lCarga .and. fContrt == "STO"          // 07/09/18
       *-If lGraboDoc .and. lCarga .and. fContrt == "STO" .and. !Existe(TAB_GENERAL,1,"SZ"+fTrfcod)  // 17/07/24
         If lGraboDoc .and. lCarga .and. fContrt == "STO" .and. !Existe(TAB_GENERAL,1,"SZ"+fTrfcod) .and. !lPreLiq // 09/10/24
            aaDocnum:= Split(LookForMore(),";"); aaTexto:= {}
            Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
            For nnI:= 1 To Len(aaDocnum)
                llXVolante:= lXVolante
                CleanVars(); lXVolante:= llXVolante
                ( cFiletmp )->( __DbZap() ); ccCnts:= ""; eFactdf:= 0
                If lXVolante
                   fVolnum:= aaDocnum[nnI]
                   ChkTa14Vol( 2 ); fTrfcod:= "ZZ"; fComcod:= "00"; fConcen:= ""
                 *-CargaXVolante(); sPernum:= "." ; cModoFact:= "1"  // 17/02/20 solicitado x rvallejos
                   CargaXVolante(); sPernum:= ""  ; cModoFact:= "1"  // 17/02/20 solicitado x rvallejos
                   CalcAlmace()
                   GrabaXVolante()
                Else
                   fFacnum:= aaDocnum[nnI]
                   ChkFactura( @fFacnum ); fTrfcod:= "ZZ"; fComcod:= "00"; fConcen:= ""
                 *-CargaXFactura(); sPernum:= "."  // 17/02/20 solicitado x rvallejos
                   CargaXFactura(); sPernum:= ""   // 17/02/20 solicitado x rvallejos
                   If cModoFact == '1'
                      CalcAlmace()
                   EndIf
                   GrabaXFactura()
                EndIf
                aadd(aaTexto,"Referencia: "+fFacnum+" de Volante: "+fVolnum)
            Next
            Mensaje(); aaDocnum:= {}
            If Len(aaTexto) > 0
               CreaTabla(aaTexto," Documentos generados ",1)
            EndIf
            Keyb Chr(ESC)+Chr(ENTER)
         EndIf                                                     // 07/09/18

      Else
         If Empty(fVolite)
            lContinuar:= .F.
         EndIf
      EndIf
      SetKey(K_CTRL_F12,NIL)
   Enddo

   Aclose( aFiles )  ;  Window()  ;  Showtecla()
   (cFiletmp)->( DbCloseArea() )  ;  Ferase( cFiletmp+".DBF" )
   Ferase(cFileHtm)

Return

*-------------------------------------------------------------------------*

Procedure ProTa14()
    Local bBlock:= SetKey(F8,NIL)
    Local _aKey
    Priva nVentana:= 1, lSeguir := .T., cPad := " "

    If Empty(fOrdnum)
       If cModoFact == '2'
          If !Empty(sPernum)
             SetKey(K_ALT_P, {||  PrnPermiso(sPernum) } )
          EndIf
          SetKey(F7 ,{||  PrnFactura(,&cCondiXML) } )
          SetKey(F9,{|| ViewDetalle()})
        *-SetKey(DEL,{||__Keyboard(Chr(K_CTRL_W)) } )
        *-aTecla := { {"Esc", "Del",If(!Empty(sPernum),"ALT-P",""),"F3","F5","F7","F9",If(lResumen,"F11","")},;
        *-            {"Salir","Anula",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Srv","Imp","Fac.Asoc",If(lResumen,"Per.Sali","")},;
        *-            {"Esc", "Del",If(!Empty(sPernum),"ALT-P",""),"F3","F5","F7","F9",If(lResumen,"F11","")},;
        *-            {"Salir","Anula",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Srv","Imp","Fac.Asoc",If(lResumen,"Per.Sali","")} }
          aTecla := { {"Esc", If(!Empty(sPernum),"ALT-P",""),"F3","F5","F7","F9",If(lResumen,"F11","")},;
                      {"Salir",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Srv","Imp","Fac.Asoc",If(lResumen,"Per.Sali","")},;
                      {"Esc", If(!Empty(sPernum),"ALT-P",""),"F3","F5","F7","F9",If(lResumen,"F11","")},;
                      {"Salir",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Srv","Imp","Fac.Asoc",If(lResumen,"Per.Sali","")} }
       Else
          SetKey(F10,{|| ViewLigado()  } )
          SetKey(F2, {||lPreLiq:= .F., __Keyboard(Chr(K_CTRL_W)) } )
          SetKey(F12,{||lPreLiq:= .T., __Keyboard(Chr(K_CTRL_W)) } )
          aTecla := { {"Esc", "F2","F3","F5","F10",If(lResumen,"F11",""),"F12","Ctrl+F12"},;
                      {"Salir","Graba","Alm/SGC","Srv","Ligado",If(lResumen,"Per.Sali",""),"PreLiq","List PreLiq"},;
                      {"Esc","Enter", "F2","F3","F5","F10",If(lResumen,"F11",""),"F12","Ctrl+F12"},;
                      {"Salir","Edita","Graba","Alm/SGC","Srv","Ligado",If(lResumen,"Per.Sali",""),"PreLiq","List PreLiq"} }
       EndIf
       SetKey(F5, {|| ViewOrdenes() } )
       SetKey(F3,{|| FactxVol(.F.)})

       If lResumen
          SetKey(F11, {|| ResumenPS() } )
       EndIf

    EndIf

    While lSeguir
       If nVentana == 1
          If Empty(fOrdnum)

             ShowTecla(aTecla[1], aTecla[2])
             @08, 09 Get fFacexp In Facexp When Empty(fFacpol)
             @08, 24 Get fFacare In Facare When Empty(fFacpol)
             @08, 36 Get fFacdsp In Facdsp Key "1"+fAgecod Ret Tracod Show 8 Valid ChkDesp(fFacdsp)
             @08, 56 Get fFactpg In Factpg Show 2 Valid Existe(TAB_GENERAL,1,"SQ"+fFactpg) .and. If(fFactpg == "1",ChkDayToPaid(fClicod,@fClindp,M_CLIENTES,1,"Clides"),.T.)
             @09, 09 Get fFacrgp In Facrgp Show 4 Valid ChkRegimen()
             @09, 24 Get fFacpol In Facpol When Empty(fFacexp) Valid If(!Empty(fFacpol) .and. !Empty(fFacfnp),Right(dtoc(fFacfnp),2) == Left(fFacpol,2),.T.)
             @09, 42 Get fFacref In FacRef When Empty(fFacexp)
             @09, 64 Get fFacref_2 In FacRef When Empty(fFacexp)
             @10, 09 Get fFacfnp In Facfnp When Empty(fFacexp) Valid If(!Empty(fFacfnp),Right(dtoc(fFacfnp),2) == Left(fFacpol,2) .and. fFacfnp <= Date(),.T.)
             @10, 24 Get ffacfcp In Facfcp When Empty(fFacexp) Valid If(!Empty(fFacfcp),fFacfcp >= fFacfnp .and. fFacfcp <= Date(),.T.)
             @10, 42 Get fFaccif In Faccif When Empty(fFacexp) Valid fFaccif >= 0
             @10, 75 Get fSsdcod In Ssdcod Key "SD" Ret Left(Grlicd,3) View Grlids+Grlicd When nRound(Max(fFactot,CmbValue(fFactvr,TRF_MND)),12,2) >= nRound(CmbValue(DET_IGV,TRF_MND),12,2);
                     Valid (Empty(fSsdcod) .Or. (Existe(TAB_GENERAL,1,"SD"+fSsdcod)) .and. !Getpdi(fSsdcod,@fFacpdi))
             @15, 53 Get fFactpd In Factpd ;
                     Valid fFactpd>=0 .And. fFactpd<=100 .And. ChkDescuento()
             @15, 65 Get fFactdc In Factdc When Empty(fFactpd) ;
                     Valid (fFactdc>=0 .And. fFactdc<=fFactal) .And. ChkDescuento()
             If cModoFact == '2'
                Clear Gets   ;   @00, 85 Get cPad
             EndIf
             SetCursor(ON); Read; SetCursor(OFF)
             ShowTecla()
             nVentana := If(Chr(Lastkey()) $ Chr(PGUP)+Chr(PGDN), 2,1)
          Else
             If cModoFact != "1"
                ChkRegimen()
             EndIf

             _aKey:= {F10,F2,F12,F5,F3,K_CTRL_F12}
             If lResumen
                aadd(_aKey,F11)
             EndIf

             ActiveKey(_aKey,.F.)
             Graba(.F.)
             ActiveKey(_aKey)
          EndIf
       ElseIf nVentana == 2
          Select( cFileTmp )
          DbGotop()  ;  Keyb Chr(65)
          ShowTecla(aTecla[3], aTecla[4])
          Dbedit(14,03,22,38, {cCadBrow}, "CtrTa14",,"","","")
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
       ElseIf Lastkey() == K_CTRL_W .And. cModoFact != '2'

          _Ruc:= allTrim(If(Rtrim(fClifac) == fAgecod, fAgeruc, fCliruc))
          If Empty(fOrdnum) .and. !lPreLiq .and. (Empty(fFacrgp) .Or. Empty(fFacfcp) .Or. Empty(fFacfnp) .Or. Empty(fFaccif))
             Error("Informaci¢n incompleta para la Generaci¢n de factura")
          ElseIf Empty(fOrdnum) .and. lPreLiq .and. Empty(fFacrgp)
             Error("Informaci¢n incompleta para Pre Liquidaciona")
          ElseIf Empty(fOrdnum) .and. Empty(_Ruc)
             Error("Receptor no tiene RUC, verifique")
          ElseIf &cCondiXML .and. Empty(fOrdnum) .and. Len(_Ruc) < 11
             Error("RUC "+_Ruc+" invalido, verifique")
          ElseIf !Val1date(ffFactip)
             // Error
          Else
            If Empty(fOrdnum)
               nAlt := MultiBox("¨ Salvar los Datos Ingresados "+If(lPreLiq,"para Pre-Liquidacion ","")+"?"," Confirme ",;
                                { " Si ", " No "}, C_Tabla)
            Else
               nAlt := 1
            EndIf
            If nAlt == 1
               _aKey:= {F10,F2,F12,F5,F3,K_CTRL_F12}
               If lResumen
                  aadd(_aKey,F11)
               EndIf

               ActiveKey(_aKey,.F.)
               Graba()
               ActiveKey(_aKey)

               If &cCondiXML
                  Print_On(Filetmp2("cp0",PATH_XML))
                  Print_Off()
               EndIf

               If !Empty(sPernum)
                  PrnPermiso(sPernum)
               EndIf
            EndIf
          EndIf
     *-ElseIf Lastkey() == K_CTRL_W .And. cModoFact== '2' .And. fFactip != 'Z'
     *-   _aKey:= {DEL,F7,F9,F3,F5,K_CTRL_F12,F12}
     *-   If !Empty(sPernum)
     *-      aadd(_aKey,K_ALT_P)
     *-   EndIf
     *-   If lResumen
     *-      aadd(_aKey,F11)
     *-   EndIf
     *-
     *-   ActiveKey(_aKey,.F.)
     *-   nAlt := 0
     *-   While nActo <= 0+If(fFactip == "A",1,0)
     *-      nAlt := MultiBox("¨ Anular Factura # "+fFacnum+" ?", " Confirme ",;
     *-              {" Anular ", " Transferir "," Cancelar "}, C_Tabla, 3)
     *-   End
     *-
     *-   If Str(nAlt,1) $ "1.2" .and. DelFacOtr(fFacnum,.F.)
     *-      If nAlt == 1
     *-         If fFactpr2 > 0
     *-            Error("Hay mercaderia retirada, verifique")
     *-         Else
     *-            nAlt := If( fFactip $ "FBT",DelXFactura(),DelXAdicional() )
     *-            lSeguir := .F.
     *-         EndIf
     *-      Else
     *-         Clonefac(fFacnum)
     *-         lSeguir := .F.
     *-      EndIf
     *-   EndIf
     *-   ActiveKey(_aKey)
       EndIf
    Enddo

    If Empty(fOrdnum)
     *-_aKey:= {F2,F12,F5,DEL,F7,F9,F10,F3,K_CTRL_F12}
       _aKey:= {F2,F12,F5,F7,F9,F10,F3,K_CTRL_F12}
       If !Empty(sPernum)
          aadd(_aKey,K_ALT_P)
       EndIf
       If lResumen
          aadd(_aKey,F11)
       EndIf
       ActiveKey(_aKey,.F.)
    EndIf
    SetKey(F8,bBlock)

Return
*-------------------------------------------------------------------------*
Function CtrTa14(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR

    If nKey == PGUP .Or. nKey == PGDN
       nVentana := 1  ;  nResult:= DB_CANCELAR
    ElseIf nKey == ENTER .And. !Empty(Merite) .And. Empty(cModoFact)
       ActTa14Brow()
    ElseIf nKey == K_CTRL_W
       nResult:= DB_CANCELAR
    ElseIf nKey == ESC
       nResult:= DB_CANCELAR
    EndIf
Return( nResult )
*-------------------------------------------------------------------------*
Procedure ActTa14Brow()
    Local lOk:= .T., fTarbso, nAuxbso

    If fContrt $ "FCL VEI"       // 21.10.24
  *-If fContrt $ fCnttrt+".VEI"  // 21.10.24
       nAuxbso := Tarbso
       fTarbso := If(Tarbso==1, 0, 1)
       Repl Tarbso With fTarbso
       fContbf += fTarbso - nAuxbso
       fFactbf += fTarbso - nAuxbso
    Else
       fTarbso := nAuxbso := Tarbso
       @Row(), 31 Get fTarbso In Tarbso Valid ChkBltSol( fTarbso )
       SetCursor(ON)
       Read
       SetCursor(OFF)
       If Lastkey() != ESC
          Repl Tarbso With fTarbso
          fContbf += fTarbso - nAuxbso
          fFactbf += fTarbso - nAuxbso
       EndIf
    EndIf
    If lOk
       CalcAlmace()  ;  DisplTotales()
    EndIf
Return
*-------------------------------------------------------------------------*
Function ChkBltSol( Tarbso1 )
    Local lOkey := .F.

    If Tarbso1 >=0 .And.  Tarbso1 <= Tarblt
       lOkey := .T.
    ElseIf Tarbso1 > Tarblt
       Error("Cantidad solicitada no puede exceder lo Disponible")
    ElseIf Tarbso1 < 0
       Error("Cantidad solicitada no puede ser menor a 'Cero'")
    EndIf
Return( lOkey )
*-------------------------------------------------------------------------*
Function ChkRegimen()
    Local lOkey:= .F., bSet := SetKey(F4, NIL), nRow:= Row(), nCol := Col()

    If Existe(TAB_GENERAL,1, '11'+fFacrgp)
       If Existe(T_TARIFA_ALMA, 1, fTracod )
          If CalcAlmace()
             If Empty(fOrdnum)
                DisplTotales()
             EndIf
             lOkey:= .T.
          EndIf
       Else
          Error("Tarifa de almacenaje no definida para Regimen")
       EndIf
       SetPos(nRow, nCol)
    Else
       Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
    EndIf
    SetKey(F4, bSet)

Return( lOkey )
*-------------------------------------------------------------------------*
Function ChkDescuento()

    If fFactpd > 0
       fFactdc := nRound((fFactpd/100)* fFactal, 11,2)
       GetList[11]:Display()
    EndIf
    fFactga := nRound(nGAFact * (fFactde+fFactal+fFactse+fFacttr+fFactce-fFactdc), 11,2)

    If ( nPos := Ascan(TOPE_GA, {|x| x[1] == fClicod}) ) > 0   // 29.05.12
       If fFactga > TOPE_GA[nPos,2]
          fFactga:= TOPE_GA[nPos,2]
       EndIf
    EndIf

    fFactin := nRound(((1+IMP_IGV) * (fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga-fFactdc))*nINFact, 11,2)
    fFactig := nRound(IMP_IGV * (fFactde+fFactal+fFactse+fFactce+fFacttr+fFactga+fFactin-fFactdc), 11,2)
    fFactot := fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga+fFactin+fFactig-fFactdc
    DisplTotales()
Return( .T. )
*-------------------------------------------------------------------------*
Procedure GrabaXVolante()
     Local nReg

     DbSelect(M_CONTENEDOR,2)
     Select(M_FACTURAS)
     If RecordAdd() .And. (D_FACTURAS)->( FileLock() ) .And.;
                          ( M_TRATOS )->( RecordLock() )
        If !Empty(fOrdnum)
           aadd(aNum,Str(Recno(),10))
        EndIf

        If !lPreLiq
           If Empty(fOrdnum)
             If lDocTmp
                nAlt := 0
                While ( (nAlt:=MultiBox("Factura Normal ?"," Confirme ",{ " Si ", " No "}, C_Tabla)) = 0)
                End
                lDocTmp:= If(nAlt == 1, .F., .T.)
             EndIf
           Else
             lDocTmp:= .T.
           EndIf
        EndIf
        lGraboDoc:= .T.    // 07/09/18

        If !lPreLiq
           fFacnum := If(fFactot>0, If(lDocTmp, 'T'+GenCodigo("T", TRUE), CreaCodigo()), 'Z'+GenCodigo("9", TRUE))
           oFactip := If(fFactot>0, If(lDocTmp,"T",If(lNoRUC,"B","F")), "Z")
        Else
           fFacnum := 'X'+GenCodigo("b", TRUE)
           oFactip := "X"; lDocTmp:= .F.
        EndIf

      *-fFacnum := If(fFactot>0, If(lDocTmp, 'T'+GenCodigo("T", TRUE), CreaCodigo()), 'Z'+GenCodigo("9", TRUE))
      *-Repl Facnum With fFacnum, Facfre With Date() , Factip With If(fFactot>0, If(lDocTmp,"T",If(lNoRUC,"B","F")), "Z")
      *-Repl Facnum With fFacnum, Facfre With Date() , Factip With oFactip // 06/03/25
        Repl Facnum With fFacnum, Facfre With fFacfre, Factip With oFactip // 06/03/25
        Repl Facsit With ACTIVO , Facprn With If(fFactot>0, Chr(0), Chr(1))
        Repl Factdf With fFactdf, Clifac With fClifac, Facref With fFacref
        Repl Facrgp With fFacrgp, Facpol With fFacpol, Facfnp With fFacfnp
        Repl Facfcp With fFacfcp, Factpm With fFactpm, Factvm With fFactvm
        Repl Factpd With fFactpd, Factdc With fFactdc, Factbf With fFactbf
        Repl Agecod With fAgecod, Clicod With fClicod, Sernum With fSernum
        Repl Conite With fConite, Contrt With fContrt, Volnum With fVolnum
        Repl Volite With fVolite, Faccif With fFaccif, Facexp With fFacexp
        Repl Facare With fFacare, Imgflg With Flag(Imgflg), FacDsp With fFacDsp
        Repl Facfco With fFacfco  // 06/03/25
        Repl Factpg With fFactpg                                            // 15/03/21 Pago al Cretido / Contado

      *-fFacfpc:= If(fFactpg == "1",Date()+fClindp,Ctod(""))      // Deshabiltado por CTB (galvarez) 14/12/21
      *-fFacfpc:= If(fFactpg == "1",(Date()+fClindp)-1,Ctod(""))  // Indicado por CTB (galvarez)     14/12/21
        fFacfpc:= If(fFactpg == "1",(fFacfre+fClindp)-1,Ctod("")) // 06/03/25

        Repl Facfpc With fFacfpc                                            // 15/03/21 Fecha de cuota unica

        Repl Facmnd With TRF_MND      // 16/10/09
        Repl Facref_2 With fFacref_2  // 23/06/11
      *-Repl Clicod_2 With If(Rtrim(fClifac) == fAgecod,fClicod_2,fClicod)  // 22/08/17
        Repl Clicod_2 With If(Rtrim(fClifac) == fAgecod,fClicod_2,If(!Empty(oClicod_T),oClicod_T,fClicod))  // 05/06/24
        Repl Factal With fFactal, Factse With fFactse, Facttr With fFacttr
        Repl Factce With fFactce, Factga With fFactga, Factig With fFactig
        Repl Factde With fFactde, Factot With fFactot, Facret With fFacret
        Repl Factin With fFactin, Factvr With fFactvr, Facnfa With fFacnfa_2
        Repl Tcavve With nCambio  // 16/10/09
        Repl Facvgn With fFacvgn  // 02/12/14
        Repl Facpdi With fFacpdi  // 10/10/16
        Repl Ssdcod With fSsdcod  // 11/02/18

        _Cl1cod_2:= DarIt3m(M_CLIENTES,1,Clicod_2,"Cliruc")
        fFacrig  := CalcRIGV(_Cl1cod_2,fFactot,TRF_MND,nCambio,fFacpdi)
        Repl Facrig With fFacrig
        *---------
        If fFactbf > 0 .and. Empty(sPernum) .and. !lPreLiq
           sPernum:= GenCodigo("3",.T.)
           Repl Pernum With sPernum
           Repl Perfre With Date(), Persit With "1"
           Repl Perhor With Left(Time(),2)+SubS(Time(),4,2)
        EndIf
        DbCommit()

        Select( cFiletmp )
        DbGotop()    ;   nSec := 1
        While !Eof()
            fMerite := Merite  ;  fTarite := Tarite  ;  fRiffer := Cntclb+Cntcne
            fTarclb := Tarclb  ;  fTarbso := Tarbso  ;  fCntnum := Cntnum
            If fTarbso > 0
               fFacite := Padl(nSec++, 2)
               Select( D_FACTURAS )
               If !DbSeek(fFacnum+fFacite)
                  DbAppend()
                  Repl Facnum With fFacnum, Facite With fFacite, Imgflg With Flag(Imgflg)
               EndIf
               Repl Faccbf With fTarbso, Facclb With fTarclb
               Repl Merite With fMerite, Tarite With fTarite
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit()
            EndIf

            If !lPreLiq
               Select( M_TARJAS )
               If DbSeek(fSernum+fConite+fContrt+fMerite+fTarite) .and. !(fFacttr > 0) .and. lTarja .and. ;
                  RecordLock()
                  Tarfca1 := If(Tarblt==Tarcfr+fTarbso, "S", Tarfca)
                  Repl Tarcfr With Tarcfr+fTarbso, Tarfcd With "S"
                  Repl Tarfca With Tarfca1
                  Repl Tarfcn With If(fRiffer+Tarfca1 == 'RFSS', 'P', Tarfcn)
                  Repl Tarfce With If(fRiffer+Tarfca1 == 'RFSS', 'S', Tarfce)
                  Repl Imgflg With Flag(Imgflg,.F.)
                  DbCommit(); DbUnlock()
                  If fContrt == "FCL"    // 21.10.24
                *-If fContrt $ fCnttrt   // 21.10.24
                     Select( M_CONTENEDOR )
                     DbSeek( fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4) )
                     While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
                         Conite1 := Conite  ;  Merite1 := Cntite  ;  Tarite1 := Padl(1,3)
                         Select( M_TARJAS )
                         If DbSeek(fSernum+Conite1+fContrt+Merite1+Tarite1) .And.;
                            RecordLock()
                            Repl Tarfcd With "S", Tarfca With Tarfca1
                            Repl Tarfcn With If(fRiffer+Tarfca1 == 'RFSS', 'P', Tarfcn)
                            Repl Tarfce With If(fRiffer+Tarfca1 == 'RFSS', 'S', Tarfce)
                            Repl Imgflg With Flag(Imgflg,.F.)
                            DbCommit(); DbUnlock()
                         EndIf
                         Select( M_CONTENEDOR )
                         DbSkip()
                     Enddo
                  EndIf
               Endif
            EndIf

            Select( cFiletmp )
            DbSkip()
        Enddo
        Select( D_FACTURAS )
        If DbSeek(fFacnum+Padl(nSec,2))
           While fFacnum == Facnum .And. !Eof()
              Repl Imgflg With Flag(Imgflg,.F.)
              DbCommit(); DbDelete(); DbSkip()
           Enddo
        EndIf

        If !lPreLiq
           If fTrfs_p > 0 .and. fContrt == "STO" .and. fFactal > 0
              GrabaPeriodo(fFacnum)
           EndIf

           aGoto:= {}
           DbSelect( M_ORDEN_TRAB, 7 )
           If DbSeek('0P'+fVolnum+fVolite)
              While '0P'+fVolnum+fVolite == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .And. !Eof()
                 If &lOrden_Trab
                    aadd(aGoto,Recno())
                 EndIf
                 DbSkip()
              End

              If Len(aGoto) > 0
                 For _f:= 1 To Len(aGoto)
                     DbGoto(aGoto[_f])
                     If RecordLock()
                        Repl Facnum With fFacnum, Ordsit With "F"
                        Repl Imgflg With Flag(Imgflg,.F.)
                        DbCommit(); DbUnlock()
                     EndIf
                 Next
              EndIf
           EndIf

           (M_TRATOS)->Confcd := "C"
           (M_TRATOS)->(DbCommit())
        EndIf

     EndIf
     DbSelect(M_CONTENEDOR,1)
     DbUnlockAll()  ;  DbCommitAll()

     getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return
*-------------------------------------------------------------------------*
Procedure GrabaXFactura()
     Local nReg, nSec

     If !lPreLiq
        If lDocTmp
          nAlt := 0
          While ( (nAlt:=MultiBox("Factura Normal ?"," Confirme ",{ " Si ", " No "}, C_Tabla)) = 0)
          End
          lDocTmp:= If(nAlt == 1, .F., .T.)
        Endif
     EndIf

     If !lPreLiq
        fAuxfac := If(fFactot>0, If(lDocTmp, 'T'+GenCodigo("T", TRUE) ,CreaCodigo()), 'Z'+GenCodigo("9", TRUE))
        oFactip := If(fFactot>0, If(lDocTmp,"T",If(lNoRUC,"B","A")), "Z")
     Else
        fAuxfac := "X"+GenCodigo("b", TRUE)
        oFactip := "X"; lDocTmp:= .F.
     EndIf
     fFacfre := Date()

     If !lPreLiq
        If !(fContrt $ "VEI.STO")
           Select(M_TARJAS)
           For su:= 1 To Len(aNumTar)
               DbGoto(aNumTar[su])
               If Recordlock()
                  Repl Tardfr With fFactdf + fOldtdf
                  Repl Imgflg With Flag(Imgflg,.F.)
                  DbCommit(); DbUnlock()
               EndIf
           Next
        EndIf
     EndIf

     Select(M_FACTURAS)
     If !lPreLiq .and. Recordlock()
        Repl Factbr With Factbr+fFactbf  // fFactbf
        Repl Imgflg With Flag(Imgflg,.F.)
        DbCommit(); DbUnlock()
     EndIf

     If RecordAdd() .And. (D_FACTURAS)->( FileLock() )
      *-Repl Facnum With fAuxfac, Facfre With fFacfre, Factip With If(fFactot>0, If(lDocTmp,"T",If(lNoRUC,"B","A")), "Z")
        Repl Facnum With fAuxfac, Facfre With fFacfre, Factip With oFactip
        Repl Facsit With ACTIVO , Facprn With If(fFactot>0, Chr(0), Chr(1))
        Repl Factdf With fFactdf + fOldtdf           , Facref With fFacref
        Repl Facrgp With fFacrgp, Facpol With fFacpol, Facfnp With fFacfnp
        Repl Facfcp With fFacfcp, Factpm With fFactpm, Factvm With fFactvm
        Repl Factde With fFactde, Factal With fFactal, Factse With fFactse
        Repl Factce With fFactce, Factpd With fFactpd, Factdc With fFactdc
        Repl Factig With fFactig, Factot With fFactot, Factbf With fFactbf  // fFactbf-fFactbr
        Repl Agecod With fAgecod, Clicod With fClicod, Sernum With fSernum
        Repl Conite With fConite, Contrt With fContrt, Volnum With fVolnum
        Repl Volite With fVolite, Faccif With fFaccif, Facadc With fFacnum
        Repl Facexp With fFacexp, Facare With fFacare, Facttr With fFacttr
        Repl FacDsp With fFacDsp, Factin With fFactin, Facnfa With fFacnfa_2
        Repl Clifac With fClifac, Imgflg With Flag(Imgflg), Factga With fFactga
        Repl Facfco With fFacfco  // 06/03/25

        If !(Left(fAuxfac,1) $ "T.Z")
           Repl Factpg With fFactpg                                            // 15/03/21

         *-fFacfpc:= If(fFactpg == "1",Date()+fClindp,Ctod(""))      // Deshabiltado por CTB (galvarez) 14/12/21
         *-fFacfpc:= If(fFactpg == "1",(Date()+fClindp)-1,Ctod(""))  // Indicado por CTB (galvarez)     14/12/21
           fFacfpc:= If(fFactpg == "1",(fFacfre+fClindp)-1,Ctod("")) // 06/03/25

           Repl Facfpc With fFacfpc                                            // 15/03/21
        EndIf

        Repl Facret With fFacret, Facmnd With TRF_MND   // 16/10/09
        Repl Tcavve With nCambio                        // 16/10/09
        Repl Facref_2 With fFacref_2                    // 23/06/11
        Repl Facvgn With fFacvgn                        // 02/12/14
        Repl Facpdi With fFacpdi
        Repl Ssdcod With fSsdcod                        // 11/02/18
      *-Repl Clicod_2 With If(Rtrim(fClifac) == fAgecod,fClicod_2,fClicod)  // 22/08/17
        Repl Clicod_2 With If(Rtrim(fClifac) == fAgecod,fClicod_2,If(!Empty(oClicod_T),oClicod_T,fClicod))
        DbCommit()

        _Cl1cod_2:= DarIt3m(M_CLIENTES,1,Clicod_2,"Cliruc")
        fFacrig  := CalcRIGV(_Cl1cod_2,fFactot,TRF_MND,nCambio,fFacpdi)
        Repl Facrig With fFacrig

        lGraboDoc:= .T.                            // 07/09/18
        sPernum:= IIf(Len(aaDocnum)>0,sPernum,"")  // 07/09/18
        If fFactbf > 0 .and. Empty(sPernum) .and. !lPreLiq
           sPernum:= GenCodigo("3",.T.)
           Repl Pernum With sPernum
           Repl Perfre With Date(), Persit With "1"
           Repl Perhor With Left(Time(),2)+SubS(Time(),4,2)
        EndIf
        DbCommit()

        Select( cFiletmp )
        DbGotop()    ;   nSec := 1
        While !Eof()
            fMerite := Merite  ;  fTarite := Tarite
            fTarclb := Tarclb  ;  fTarbso := Tarbso
            If fTarbso > 0
               fFacite := Padl(nSec++, 2)
               Select( D_FACTURAS )
               If !DbSeek(fAuxfac+fFacite)
                  DbAppend()
                  Repl Facnum With fAuxfac, Facite With fFacite, Imgflg With Flag(Imgflg)
               EndIf
               Repl Faccbf With fTarbso, Facclb With fTarclb
               Repl Merite With fMerite, Tarite With fTarite
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit()
            Endif
            Select( cFiletmp )
            DbSkip()
        Enddo
        Select( D_FACTURAS )
        If DbSeek(fAuxfac+Padl(nSec,2))
           While fAuxfac == Facnum .And. !Eof()
              Repl Imgflg With Flag(Imgflg,.F.)
              DbCommit(); DbDelete(); DbSkip()
           Enddo
        EndIf

        If !lPreLiq
           If fTrfs_p > 0 .and. fContrt == "STO" .and. fFactal > 0
              GrabaPeriodo(fAuxfac)
           EndIf

           aGoto:= {}
           DbSelect( M_ORDEN_TRAB, 7 )
           If DbSeek('0P'+fVolnum+fVolite)
              While '0P'+fVolnum+fVolite == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .And. !Eof()
                 If &lOrden_Trab
                    aadd(aGoto,Recno())
                 EndIf
                 DbSkip()
              End

              If Len(aGoto) > 0
                 For _f:= 1 To Len(aGoto)
                     DbGoto(aGoto[_f])
                     If RecordLock()
                        Repl Facnum With fAuxfac, Ordsit With "F"
                        Repl Imgflg With Flag(Imgflg,.F.)
                        DbCommit(); DbUnlock()
                     EndIf
                 Next
              EndIf
           EndIf
        EndIf
     EndIf
     fFacnum := fAuxfac
     DbUnlockAll()  ;  DbCommitAll()

     getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return
*-------------------------------------------------------------------------*
Procedure DisplTotales()

    @11, 09 Say Tran(fFactpm, '9,999,999.999')  Color C_Intenso
    @11, 42 Say Tran(fFactvm, '999,999.999')    Color C_Intenso
    @11, 64 Say Tran(fFactvr, '9,999,999.99')    Color C_Intenso

    @13, 65 Say Tran(fFactde, '999,999.99')
    @14, 65 Say Tran(fFactal, '999,999.99')
    @15, 53 Say Tran(fFactpd, '999.99')      Color "I"
    @15, 65 Say Tran(fFactdc, '999,999.99')  Color "I"
    @16, 65 Say Tran(fFactse, '999,999.99')
    @17, 65 Say Tran(fFacttr, '999,999.99')
    @18, 65 Say Tran(fFactce, '999,999.99')
    @19, 65 Say Tran(fFactga, '999,999.99')
    @20, 65 Say Tran(fFactin, '999,999.99')
    @21, 63 Say Tran(fFactig, '9,999,999.99') Color C_Intenso
    @22, 63 Say Tran(fFactot, '9,999,999.99') Color C_Intenso

Return
*-------------------------------------------------------------------------*
Procedure DefineBrowse()

    If fContrt == "FCL"    // 21.10.24
  *-If fContrt $ fCnttrt   // 21.10.24
       cCadBrow := "Tran(Cntnum, '@R !!!!-9999999') +'  '+ Cnttam +' '+" +;
                   "Cntclb +' '+ Tartpo +' '+ Cntcne+'  '+Cntscn " +;
                   "+ Space(8) + If(Tarbso==1, Chr(251), ' ')"
       cTitleBw := " Contenedor  Tam Cl T Ce Sc Solicit. "
    ElseIf fContrt == "VEI"
       cCadBrow := "Veichm +'  '+ Veilla + Space(9) + If(Tarbso==1, Chr(251), ' ')"
       cTitleBw := "       Chasis       Llave   Solicit. "
    Else
       cCadBrow := "Tran(Tarblt,'999,999') +' '+ Tarclb +' '+" +;
                   "If(!Empty(Cntnum_2),Left(Cntnum_2,6)+'-'+Left(Tardma,8),Tardma) +' '+ Tran(Tarbso,'999,999')"
       cTitleBw := "Bultos  Clb      Marcas     Solicit. "
    EndIf
Return
*-------------------------------------------------------------------------*
Procedure ViewOrdenes()
    Local cScr := SaveScreen(12,03,22,39), nArea := Select(), cKeyFill
    Local aView:= { "Ordsrv +' '+ " +;
                    "Left(Upper(Orddsv),14)+' '+"+;
                    "If(Empty(Ordfre),Space(8),Dtoc(Ordfre)) +' '+Ordmnd+' '+" +;
                    "If(Ordimp>0, Tran(Ordimp,'99,999.99'), Space(9))" }

                  *-"If(Ordsrv$'OXGH',Left(Upper(Orddsv),14),DarItem('TSI002',1,'12'+Ordsrv,'Left(Grlids,14)'))+' '+" +;
    Local _aKey
    Local bFuncti

    If cModofact == '1'
       _aKey:= {F3,F5,F10,F2,F12,K_CTRL_F12}
    Else
     *-_aKey:= {F3,F5,F7,F9,DEL,K_ALT_P,K_CTRL_F12}
       _aKey:= {F3,F5,F7,F9,K_ALT_P,K_CTRL_F12}
    EndIf

    If lResumen
       aadd(_aKey,F11)
    EndIf

    ActiveKey(_aKey,.F.)
    If lXVolante .Or. cModofact == '1'
       DbSelect( M_ORDEN_TRAB, 7)
       cKeyFill := '0P'+fVolnum+fVolite
       bFiltro := { || cKeyFill == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite }
    Else
       DbSelect( M_ORDEN_TRAB, 4)
       cKeyFill := fFacnum
       bFiltro := { || cKeyFill == Facnum }
    EndIf
    bFuncti:= {|x,y| CtrOTrab(x,y)}

    ShowTecla({"Esc","F3"}, {"Salir","Actualizar"})
    @12,3 Say Padc(' Servicios ', 37, 'Ä') Color C_Intenso
    @13,3 Say "Cd  Descripci¢n    Fecha  M  Importe " Color C_Intenso
    Browsing(14,03,22,39, aView,,bFuncti,"","", cKeyFill, bFiltro)
    SetLastKey(0)
    ShowTecla()
    ActiveKey(_aKey)
    RestScreen(12,03,22,39, cScr)
    Clear Type
    Select( nArea )
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CtrOTrab(nMod, oObj)
   Local nKey:= LastKey(), nReturn:= 1

   If nKey == F3 .and. (lXVolante .Or. cModofact == '1')
      nReturn:= If(Reb_OTrab(),2,nReturn)
      Keyb Chr(30)
   ElseIf nKey ==  ESC
      nReturn:= 0
   EndIf

Return(nReturn)

*-------------------------------------------------------------------------*
*-Procedure DelXFactura()
*-     Local cCondi:= "", lFaltaCTN:= .F., uMerite:= ""
*-
*-     DbSelect(M_CONTENEDOR,2)
*-     Select(M_FACTURAS)
*-     If RecordLock() .And. (D_FACTURAS)->( FileLock() ) .And.;
*-                           (M_TRATOS  )->( RecordLock() )
*-
*-        If Left(Facnum,1) <> "J"
*-           Repl Facsit With INACTIVO
*-           Repl Imgflg With Flag(Imgflg,.F.)
*-           DbCommit()
*-        EndIf
*-
*-        DelPeriodo()
*-
*-        If !Empty(Pernum)
*-           fTarfcd := If(fFactde>0, "", "S")
*-           lFaltaCTN:= fContrt == "FCL" .and. (M_TRATOS)->Contcr > (cFiletmp)->(RecC())   // 21.10.24
*-         *-lFaltaCTN:= fContrt $ fCnttrt .and. (M_TRATOS)->Contcr > (cFiletmp)->(RecC())  // 21.10.24
*-           Select( cFiletmp )
*-           DbGotop()
*-           While !Eof()
*-              fMerite := Merite  ;  fTarite := Tarite  ;  fFacite := Facite
*-              fTarbso := Tarbso  ;  fCntnum := Cntnum
*-
*-              If lFaltaCTN
*-                 If !Empty(uMerite)
*-                    uMerite+= ";"
*-                 EndIf
*-                 uMerite+= Merite
*-              EndIf
*-
*-              Select( M_TARJAS )
*-              If DbSeek(fSernum+fConite+fContrt+fMerite+fTarite) .And. RecordLock()
*-                 Repl Tarcfr With Tarcfr-fTarbso
*-                 Repl Tarfca With "", Tarfce With "", Tarfcn With ""
*-                 Repl Tarfcd With fTarfcd, Imgflg With Flag(Imgflg,.F.)
*-                 DbCommit(); DbUnlock()
*-                 If fContrt == "FCL"       // 21.10.24
*-               *-If fContrt $ fCnttrt      // 21.10.24
*-                    Select( M_CONTENEDOR )
*-                    DbSeek( fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4) )
*-                    While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
*-                       Conite1 := Conite  ;  Merite1 := Cntite  ;  Tarite1 := Padl(1,3)
*-                       Select( M_TARJAS )
*-                       If DbSeek(fSernum+Conite1+fContrt+Merite1+Tarite1) .And.;
*-                          RecordLock()
*-                          Repl Tarfca With "", Tarfce With "", Tarfcn With ""
*-                          Repl Tarfcd With fTarfcd, Imgflg With Flag(Imgflg,.F.)
*-                          DbCommit(); DbUnlock()
*-                       EndIf
*-                       Select( M_CONTENEDOR )
*-                       DbSkip()
*-                    Enddo
*-                 Endif
*-              EndIf
*-              Select( cFiletmp )
*-              DbSkip()
*-           Enddo
*-           (M_TRATOS)->Confcd := fTarfcd
*-        EndIf
*-
*-        If lFaltaCTN
*-           DbSelect(M_TARJAS,1)
*-           DbSeek(fSernum+fConite+fContrt)
*-           While fSernum+fConite+fContrt == Sernum+Conite+Contrt .and. !eof()
*-              If !(Merite $ uMerite) .and. RecordLock()
*-                 Repl Tarfcd With fTarfcd, Imgflg With Flag(Imgflg,.F.)
*-                 DbCommit(); DbUnlock()
*-              EndIf
*-              DbSkip()
*-           End
*-        EndIf
*-
*-        DbSelect( M_ORDEN_TRAB, 4 )
*-        DbSeek(fFacnum)
*-        While fFacnum == Facnum .And. !Eof()
*-           DbSkip()  ;  nReg := Recno()  ;  DbSkip(-1)
*-           If RecordLock()
*-              Repl Facnum With "", Ordsit With "P"
*-              Repl Imgflg With Flag(Imgflg,.F.)
*-              DbCommit(); DbUnlock()
*-           EndIf
*-           DbGoto( nReg )
*-        Enddo
*-
*-     EndIf
*-     DbSelect(M_CONTENEDOR,1)
*-     DbUnlockAll()  ;  DbCommitAll()
*-Return
*-------------------------------------------------------------------------*
*-Procedure DelXAdicional()
*-     Local nReg
*-
*-     Select(M_FACTURAS)
*-     If RecordLock()
*-        If Left(Facnum,1) <> "J"
*-           Repl Facsit With INACTIVO
*-           Repl Imgflg With Flag(Imgflg,.F.)
*-           DbCommit()
*-        EndIf
*-
*-        DelPeriodo()
*-
*-        cCondi:= If(fClifac $ Aux_PAGO .and. Dtos(fFacfre) >= FEC_CDC,"Empty(fFacnfa)","!(fFactvr > 0)")
*-        If &cCondi
*-           DbSeek( fFacadc )
*-           If RecordLock()
*-              Repl Factbr With Factbr-fFactbf, Facsit With ACTIVO
*-              Repl Imgflg With Flag(Imgflg,.F.)
*-              DbCommit()
*-           EndIf
*-        EndIf
*-
*-        DbSelect( M_ORDEN_TRAB, 4 )
*-        DbSeek(fFacnum)
*-        While fFacnum == Facnum .And. !Eof()
*-           DbSkip()  ;  nReg := Recno()  ;  DbSkip(-1)
*-           If RecordLock()
*-              Repl Facnum With "", Ordsit With "P"
*-              Repl Imgflg With Flag(Imgflg,.F.)
*-              DbCommit(); DbUnlock()
*-           EndIf
*-           DbGoto( nReg )
*-        Enddo
*-
*-     EndIf
*-     DbUnlockAll()  ;  DbCommitAll()
*-Return

*-------------------------------------------------------------------------*
Procedure PrnFactura(cOut,lCreaCp0)
    Local cFileTxt, I, J:=0, nArea:=Select(), nTSuma := 0, cDet
    Local nAlt := 0, lExesos := .F., cFilePDF
    Local D2 := If(fFactdf+fOldtdf>0,Str(fFactdf+fOldtdf,3) +" DIAS ",Spac( 9))
    Local D1 := "", D3 := ""
    Local aFactura, aOrdsrv, aOrddsv, X:= 0, jj:= If(&cCondiXML,100,10+If(!lNoRuc,2,0))
    Local aGlosa:= GetDiasL()
  *-Local _aKey:= {F7,F9,DEL,K_ALT_P,F5,F3,K_CTRL_F12,F12}
    Local _aKey:= {F7,F9,K_ALT_P,F5,F3,K_CTRL_F12,F12}
  *-Local nTrft20:= nTrft40:= nTrftp20:= nTrftp40:= 0
    Local nTrft20:= nTrft40:= 0, ffAuxret
    Priva cAuxClb

    ffFactip:= Left(fFacnum,1)
    If Rtrim(fClifac) == fAgecod
       ffcFile := T_AGENCIAS
       ffClifac:= fAgeruc; ffClides:= fAgedes; fAuxcor:= fAgecor
    Else
       ffcFile := M_CLIENTES
       ffClifac:= fCliruc; ffClides:= fClides; fAuxcor:= fClicor
    EndIf
    ffClitdc:= GetClitdc(ffcFile,1,Rtrim(fClifac),"Clitdc")

    cRefeXML2:= ""
    If &cCondiXML
       If !VerifyDocXML(fFacnum,@fSntcod,"A")
          Return
       ElseIf ffClitdc == "1"  // DNI
          Error("Boletas son emitidas por CTB a traves de SOL, verifique")
          Return
       EndIf
       If fClifac $ ShwAlmxFTmp .and. fContrt == "VEI"
          AlmxFTmp(@cRefeXML2)
       EndIf
    EndIf

    cOut    := If(cOut     == NIL,"",cOut)
    lCreaCp0:= If(lCreaCp0 == NIL,.F.,lCreaCp0)

    If lResumen
       aadd(_aKey,F11)
    EndIf

    _qCnttpo:= "N"; _qCntclb:= ""
    nTrft20 := CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'20','Tseimp',"Tsemnd")
    nTrft40 := CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'40','Tseimp',"Tsemnd")

    nTrfd20 := DarItem(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC20')
    nTrfd40 := DarItem(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC40')


    _qCntclb:= "FR"
    nTrft20FR:= CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'20','Tseimp',"Tsemnd")
    nTrft40FR:= CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'40','Tseimp',"Tsemnd")


    _qCnttpo:= "P"; _qCntclb:= ""
    nTrftp20:= CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'20','Tseimp',"Tsemnd")
    nTrftp40:= CmbImp(T_TARIFA_SERV,1,'T'+fTrfs_t+'40','Tseimp',"Tsemnd")

    nTrfdp20:= DarItem(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC20P')
    nTrfdp40:= DarItem(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC40P')

    ActiveKey(_aKey,.F.)
    fTradls:= aGlosa[2]
    If fTrfs_p > 0 .and. fContrt == "STO" .and. fFactal > 0   // Cobro x Rango
       D2:= VerPrdo(fVolnum+fFacnum)
    Else
       If !Empty(D2)
          D2+= '( '+Str(aGlosa[1],3)+'/'+Str(fTradls,3)+' Libres ) '
          D2+= If(!Empty(fFacfuc),'( '+Dtoc(fFacfuc)+' )',Spac(12))
       EndIf
    EndIf

    If fContrt == "FCL" .Or. (fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite))   // 21/10/24
  *-If fContrt $ fCnttrt .Or. (fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite))  // 21/10/24
       If fFactde > 0
          If nC20-nCP20 > 0
             D1 := Ltrim(Str(nC20-nCP20))+";CONT 20';"+Ltrim(Str(nTrfd20))+If(nC40-nCP40>0, ",", "")
          EndIf
          If nC40-nCP40 > 0
             D1 += Ltrim(Str(nC40-nCP40))+";CONT 40';"+Ltrim(Str(nTrfd40))
          EndIf

          If (nC20-nCP20)+(nC40-nCP40) > 0 .and. nCP20+nCP40 > 0
             D1 += ","
          EndIf

          If nCP20 > 0
             D1 += Ltrim(Str(nCP20))+";CONT-P 20';"+Ltrim(Str(nTrfdp20))+If(nCP40>0, ",", "")
          EndIf
          If nCP40 > 0
             D1 += Ltrim(Str(nCP40))+";CONT-P 40';"+Ltrim(Str(nTrfdp40))
          EndIf
       EndIf

       If fFacttr > 0
          If nC20-nCP20-nC20FR > 0
             D3 := Ltrim(Str(nC20-nCP20-nC20FR))+";CONT. 20';"+Ltrim(Str(nTrft20))+If(nC40-nCP40-nC40FR>0, ",", "")
          EndIf
          If nC40-nCP40-nC40FR > 0
             D3 += Ltrim(Str(nC40-nCP40-nC40FR))+";CONT. 40';"+Ltrim(Str(nTrft40))
          EndIf

          If (nC20-nCP20-nC20FR)+(nC40-nCP40-nC40FR) > 0 .and. nCP20+nCP40+nC20FR+nC40FR > 0
             D3 += ","
          EndIf

          If nCP20 > 0
             D3 += Ltrim(Str(nCP20))+";CONT-P 20';"+Ltrim(Str(nTrftp20))+If(nCP40>0, ",", "")
          EndIf
          If nCP40 > 0
             D3 += Ltrim(Str(nCP40))+";CONT-P 40';"+Ltrim(Str(nTrftp40))
          EndIf

          If nC20FR > 0
             D3 += Ltrim(Str(nC20FR))+";CONT-FR 20';"+Ltrim(Str(nTrft20FR))+If(nC40FR>0, ",", "")
          EndIf
          If nC40FR > 0
             D3 += Ltrim(Str(nC40FR))+";CONT-FR 40';"+Ltrim(Str(nTrft40FR))
          EndIf

       EndIf
    EndIf

    D3 := StrTran(D3,".00","")
    D1 := Padr(D1, 40)   ;   D3 := Padr(D3, 40)

    If Left(fTrfcod,1) == "F"
       _Rubro:= "SERV. BASICO"
    ElseIf _Merclm == "MSD"
       _Rubro:= "TRACCION-CMB"; D3:= Spac(40)
    Else
       _Rubro:= "TRACCION    "
    EndIf
    _Rubro_2:= If(lPG_ALM,"ALM ZKC2/ZKB2","ALMACENAJE   ")

    aRubros := { { "DESCARGA    ", fFactde, .T.,  4, D1,"01"},;
                 { _Rubro_2      , fFactal-fFactdc, .F.,  3+If(Empty(D2),31,0), D2,If(nCP20+nCP40 > 0,"41","00")},;
                 { _Rubro        , fFacttr, .F.,  4, D3,"26"},;
                 { "C. ELECTRICO", fFactce, .F., 44, "","29"},;
                 { "DESCUENTO   ",       0, .F., 44, "",""} }

    ShowTecla({"Esc"}, {"Salir"})
    If Left(fFacnum,1) != "Z"           // No se emite las Referenciales
       If &cCondiXML
          nAlt:= 1
       Else
          ccGlosa:= If(&cCondiXML,"Generar ","Imprimir ")
          ccGlosa+= DarItem(TAB_GENERAL,1,"55"+CKEY+If(ffFactip == "0","1",ffFactip),"allTrim(Grlids)")+" "+fFacnum
          nAlt := MultiBox(ccGlosa, " Confirme ",;
                          { " Si ", " No "}, C_Tabla)
       EndIf
    Else
       Error("La Referencia de factura no se imprime")
    EndIf
    ShowTecla()
    If nAlt != 1
       ActiveKey(_aKey); Return
    EndIf

    fRgpdes := DarItem(TAB_GENERAL,1, '11'+fFacrgp, 'Grlids')
    Select( M_FACTURAS )
    If RecordLock()
       Replace Facprn With Chr( Asc(Facprn)+1 )
       Replace Imgflg With Flag(Imgflg,.F.)
       DbCommit()  ;  DbUnlock()
    Endif

    Select(D_FACTURAS)
    DbSeek( fFacnum )   ;  cAuxClb := Facclb
    While fFacnum == Facnum .And. !Eof()
       If cAuxClb != Facclb
          cAuxClb := "BUL"   ;  Exit
       Endif
       DbSkip()
    Enddo

    * -------------------------------
    * -- Cambio

       Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)

       cCabeXML:= cDetaXML:= cRefeXML:= ""; cDetaErr:= ""; nnSumTvr:= 0
       cDocser:= ""; cIDFE:= ""

       ffDoccod:= If(ffFactip == "J","M",;
                  If(ffFactip == "0","4",;
                  If(ffFactip == "9","D",;
                  If(ffFactip == "X","b",ffFactip))))

       FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)

       cFileTxt := FileTmp()
       Print_On(cFileTxt)
       SetPrc(00,00)

       If &cCondiXML
          cCabeXML+= "1"+cSep+Dtos(fFacfre)+cSep+"01"+cSep+cIDFE+cDocser+"-"+SubS(fFacnum,2)+cSep
          cCabeXML+= ffClitdc+"-"+allTrim(ffClifac)+cSep+allTrim(ffClides)+cSep

          ConcatRefeXML(@cRefeXML,"Importador: "+DarIt3m(M_CLIENTES,1,fClicod,"allTrim(Clides)"))
          ConcatRefeXML(@cRefeXML,"Serv: "+fSernum+"-"+PadL(Val(fConite),3,'0')+" / "+DarIt3m(TAB_GENERAL,1,"70"+fSerori,"Left(Grlids,3)"))
          ConcatRefeXML(@cRefeXML,"Ref: "+fFacref)
          ConcatRefeXML(@cRefeXML,"Ref: "+fFacref_2)
       EndIf

       If lNoRuc
          cPago = If(fClifac $ FRM_PAGO[1],"A "+FRM_PAGO[2]+"("+Alltrim(NumToChar(Val(FRM_PAGO[2])))+") DIAS","CONTRA-ENTREGA")
       Else
          aaGlosa:= {}
          aadd(aaGlosa,"Nave : "+allTrim(fNavdes)+" Vje: "+fServje+" ETA: "+Dtoc(fSerflg))
          aadd(aaGlosa,"Mfto: "+allTrim(Tran(fSernma, '@R 9999-999999'))+" / "+allTrim(fConhjo)+" P.Emb: "+allTrim(fPuedes))

          If fFacttr > 0 .and.;
             fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite)
             oCtn:= 0
             (M_DESGLOSE)->(DbSeek(fSernum+fConite))
             (M_DESGLOSE)->(DbEval({|| oCtn+= 1},,{|| fSernum+fConite == Sernum+Conite },,,.T.))
             aadd(aaGlosa,"Merc.: "+allTrim(Tran(oCtn, '9,999,999'))+' '+DarItem(TAB_GENERAL,1, '07CTN', "Padr(Rtrim(Left(Grlids,15))+PrnChasis(cAuxClb),36,' ')"))
          Else
             aadd(aaGlosa,"Merc.: "+allTrim(Tran(fFactbf, '9,999,999'))+ ' '+DarItem(TAB_GENERAL,1, '07'+cAuxClb, "Padr(Rtrim(Left(Grlids,15))+PrnChasis(cAuxClb),36,' ')"))
          EndIf

          aadd(aaGlosa,"Volante: "+fVolnum +If(!Empty(fVolite), '-'+fVolite, Spac( 4))+" Vol: "+If(fFactvm>0, Tran(fFactvm, '9999.999'), Spac( 8))+" Exped: "+fFacexp+" / "+fFacare)
          aadd(aaGlosa,"D.A.M: "+Left(fFacpol,2)+"-"+fFacrgp+"-"+SubS(fFacpol,3)+" F.N: "+Dtoc(fFacfnp)+" F.C: "+Dtoc(fFacfcp))
          aadd(aaGlosa,"Peso : "+allTrim(Tran(fFactpm, '99,999,999.99'))+" Comit: "+'AG. '+fAgedes)
          cPago = If(fClifac $ FRM_PAGO[1],"A "+FRM_PAGO[2]+"("+Alltrim(NumToChar(Val(FRM_PAGO[2])))+") DIAS","CONTRA-ENTREGA")

          If &cCondiXML
             For nnN:= 1 To Len(aaGlosa)
                 ConcatRefeXML(@cRefeXML,aaGlosa[nnN])
             Next
          EndIf

          If !Empty(ccCnts)
             ConcatRefeXML(@cRefeXML,ccCnts)
          Else
             If fFactvr > 0
                ccGlosa:= "V.REF: S/  "+allTrim(Tran(fFactvr, '9,999,999.99'))+"  "
                ConcatRefeXML(@cRefeXML,ccGlosa,"||")
             EndIf
          EndIf
          cPago:= "Condicion de Pago"+If(fFactdc>0,' ',':')+' '+ cPago

       EndIf

       cFracc := Right(Str(fFactot), 2)
       cTotal := Alltrim( NumToChar( Int(fFactot) ) )
       cTotal := Upper(cTotal) + " y " +cFracc+ "/100 " + If(TRF_MND == "S","SOLES       ", "DOLARES AMERICANOS") // 16/10/09

       nTotIgv:= 0; ccGlosa:= ""
       For I:=1 To 5
          If aRubros[I,2] > 0
             ccGlosa:= '  '+ aRubros[I,1] +Space(3)+ aRubros[I,5] + Space(aRubros[I,4])

             If &cCondiXML
              *-If (fContrt == "FCL" .and. Str(I,1) $ "1.3")       // DESCARGA Y TRACCION      // 21/10/24  // 20.01.25
              *-If fContrt $ fCnttrt .and. Str(I,1) $ "1.3"        // DESCARGA Y TRACCION      // 21/10/24

                If (fContrt == "FCL" .Or. (fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite))) .and. Str(I,1) $ "1.3"     // DESCARGA Y TRACCION  //  20.01.25
                   aaRub:= RebuildRub(aRubros[I,1],aRubros[I,5],aRubros[I,2],aRubros[I,6])

                   For nH:= 1 To Len(aaRub)
                       ffFacxml:= Fmto1mp(aaRub[nH][2])+";"+Fmto1mp(aaRub[nH][3])+";"+aaRub[nH][4]
                       ffImprub:= aaRub[nH][5]

                       cDetaXML+= aaRub[nH][1]+cSep
                       cDetaXML+= allTrim(Str(ffImprub,12,2))+cSep
                       cDetaXML+= Calc1gv(fFactig,ffImprub,@nTotIgv,ffFacxml)+cSep
                       cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,aaRub[nH][6],"Unspsc"),allTrim(aaRub[nH][1]))+cSep
                       cDetaXML+= PutTvr(aaRub[nH][2],If(Str(I,1) == "3","26",""),@nnSumTvr)+CRLF
                   Next

                ElseIf fContrt == "VEI" .and. Str(I,1) == "1"        // DESCARGA
                 *-ffFacxml:= Fmto1mp(fFactvm)+";"+Fmto1mp(aRubros[I,2]/fFactvm)+";TNE" // Cambio solicitado por CTB (galvarez) 14/11/17
                   ffFacxml:= Fmto1mp(fFactvm)+";"+Fmto1mp(aRubros[I,2]/fFactvm)+";ZZ"  // Cambio solicitado por CTB (galvarez) 12/04/19
                   cDetaXML+= allTrim(ccGlosa)+cSep
                   cDetaXML+= allTrim(Str(aRubros[I,2],12,2))+cSep
                   cDetaXML+= Calc1gv(fFactig,aRubros[I,2],@nTotIgv,ffFacxml)+cSep
                   cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,aRubros[I,6],"Unspsc"),allTrim(ccGlosa))+cSep
                   cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
                Else
                   cDetaXML+= allTrim(ccGlosa)+cSep
                   cDetaXML+= allTrim(Str(aRubros[I,2],12,2))+cSep
                   cDetaXML+= Calc1gv(fFactig,aRubros[I,2],@nTotIgv)+cSep
                   cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,aRubros[I,6],"Unspsc"),allTrim(ccGlosa))+cSep

                   If fContrt == "STO" .and. Str(I,1) == "3"           // TRACCION
                      cDetaXML+= PutTvr(1,"26",@nnSumTvr)+CRLF
                    *-cDetaXML+= PutTvr(oCtn,"26",@nnSumTvr)+CRLF
                   Else
                      cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
                   EndIf
                EndIf
             EndIf

             J++
          EndIf
       Next

       *------------------------ Detalle de Servicios ------------------------*
       If fFactse > 0

        *-If !lPreLiq
           *-(M_ORDEN_TRAB)->( DbSetFilter( {|| fFacnum == Facnum .and. allTrim(Orddsv) <> "TRACCION" } ) )
        *-Else

          If lPreLiq
           *-(M_ORDEN_TRAB)->( DbSetFilter( {|| fVolnum == Volnum .and. Empty(Facnum) .and. allTrim(Orddsv) <> "TRACCION" } ) )
             oFacnum:= fFacnum
             fFacnum:= Spac(8)
          EndIf
          (M_ORDEN_TRAB)->( DbSetFilter( {|| Ordsit <> "A" .and. allTrim(Orddsv) <> "TRACCION" } ) )

          ccGlosa:= "  SERVICIOS "+If(lPG_GNP,"NO PLANEADOS","")+":"
          ? ccGlosa;  J++
          If &cCondiXML
             cDetaXML+= allTrim(ccGlosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
          EndIf


          DbSelect( M_ORDEN_TRAB, 8)
          DbSeek( fFacnum+fVolnum+fVolite )
          While fFacnum+fVolnum+fVolite == Facnum+Volnum+Volite .And. J<jj .And. !Eof()
             fOrdimp := fAuximp:= 0; nnCant:= 0; ccClb:= ExtValue(Ordxml,3); fOsfrub:= Osfrub
             fOrdsrv := Ordsrv  ;fOrddsv := Orddsv  ;  J++
             While fFacnum+fVolnum+fVolite == FacNum+Volnum+Volite .And. fOrddsv == Orddsv .And. !Eof()
                cFrm:= "Ordimp"                                  // 16/10/09
                If Ordmnd <> TRF_MND                             // 16/10/09
                   cFrm += If(Ordmnd == "D","*","/")+"nCambio"   // 16/10/09
                EndIf                                            // 16/10/09
                fOrdimp += nRound(&cFrm,11,2)                    // 16/10/09
                nnCant  += ExtValue(Ordxml)

                If ccClb <> ExtValue(Ordxml,3)
                   ccClb:= "ZZ"
                EndIf

                DbSkip()
             End
             If !(fFacnum == Facnum .And. J<jj )
                fOrdimp := fFactse - nTSuma
                lExesos := If( fFacnum == Facnum, .T., .F.)
             EndIf

             cDet:= Rtrim(If(fOrdsrv$'OXGH',Upper(fOrddsv),;
                    DarItem(TAB_GENERAL,1,'12'+fOrdsrv,'Grlids')))
             cDet+= If(lExesos,", OTROS","")

             If fOrdimp*MASIGV > 0                               // 02/02/11
                ? '  - ' + Padr(cDet, 35)+Tran(fOrdimp*MASIGV, '9,999,999.99')

                If &cCondiXML
                   ffOrdxml:= Fmto1mp(nnCant)+";"+Fmto1mp(fOrdimp/nnCant)+";"+allTrim(ccClb)
                   cDetaXML+= allTrim(Upper(fOrddsv))+cSep
                   cDetaXML+= allTrim(Str(fOrdimp,12,2))+cSep
                   cDetaXML+= Calc1gv(fFactig,fOrdimp,@nTotIgv,ffOrdxml)+cSep
                   cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,fOsfrub,"Unspsc"),allTrim(Upper(fOrddsv)))+cSep
                   cDetaXML+= PutTvr(nnCant,fOsfrub,@nnSumTvr)+CRLF
                EndIf
             Else
                J--
             EndIf

             nTSuma += fOrdimp
          Enddo
        *-?? Space( iif(Empty(nTSuma),48,10) ) + Tran(fFactse*MASIGV, '9,999,999.99')

          (M_ORDEN_TRAB)->( DbClearFilter())
          If lPreLiq
             fFacnum:= oFacnum
          EndIf
       EndIf

       *--------------------- Gastos Administrativo --------------------------*
       If !Empty(fFactga)
       *-ccGlosa:= "  GASTOS ADM. "
         ccGlosa:= Glosa_GAdm
       *-? ccGlosa+Space(47)+Tran(fFactga*MASIGV, '9,999,999.99');   J++

         If &cCondiXML
            cDetaXML+= allTrim(ccGlosa)+cSep
            cDetaXML+= allTrim(Str(fFactga,12,2))+cSep
            cDetaXML+= Calc1gv(fFactig,fFactga,@nTotIgv)+cSep
            cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,RUB_GTOADM,"Unspsc"),allTrim(ccGlosa))+cSep
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
       Endif

       *--------------------------- Intereses --------------------------------*
       If !Empty(fFactin)
         ccGlosa:= Upper(aIntCom[1])
       *-? "  "+PadR(ccGlosa,59)+Tran(fFactin*MASIGV, '9,999,999.99');   J++

         If &cCondiXML
            cDetaXML+= allTrim(ccGlosa)+cSep
            cDetaXML+= allTrim(Str(fFactin,12,2))+cSep
            cDetaXML+= Calc1gv(fFactig,fFactin,@nTotIgv)+cSep
            cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,"IC","Unspsc"),allTrim(ccGlosa))+cSep
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
       Endif

       *----------------------------------------------------------------------*

       If !(&cCondiXML)
          For I:=1 To (jj+1)-J
           *-?
          Next
       EndIf

     *-?? TypeLet(L_CONDENSADO)
       *----------------------------- SPOT -----------------------------------*
       If fFacpdi > 0
          _Glosa:= "SPOT: "+allTrim(Str(fFacpdi,6,2))+"%"
          If fFacret > 0
           *-_Glosa+= Spac(2)+If(TRF_MND == "S","S/ ","US$ ")+allTrim(Tran(fFacret,'@R 999,999.99'))
              If TRF_MND == "S"
                 _Glosa+= Spac(2)+"S/ "+allTrim(Str(nRound(fFacret,12,0),12,0))
              Else
                 _Glosa+= Spac(2)+"S/ "+allTrim(Str(nRound(fFacret*nCambio,12,0),12,0))
                 _Glosa+= Spac(2)+"T.C : "+Tran(nCambio,'@R 9.999')
              EndIf
          EndIf
        *-If TRF_MND <> "S"
           *-_Glosa+= " ("+allTrim(Str(nRound(fFacret*nCambio,12,2),12,2))+")"
           *-_Glosa+= Spac( 2)+"T.C : "+Tran(nCambio,'@R 9.999')+" / "
        *-   _Glosa+= " ( S/ "+allTrim(Str(nRound(fFacret*nCambio,12,0),12,0))+" )"
        *-   _Glosa+= Spac( 2)+"T.C : "+Tran(nCambio,'@R 9.999')
        *-EndIf
        *-?? Spac( 2)+_Glosa
          ConcatRefeXML(@cRefeXML,_Glosa,If(fFactvr > 0,,"||"))
          ConcatRefeXML(@cRefeXML,GLOSA_SPOT,"||")
          ConcatRefeXML(@cRefeXML,"CTA.BN: "+CTABN)
       EndIf

       If &cCondiXML
          cCabeXML+= allTrim(Str(fFactot-fFactig,12,2))+cSep
          cCabeXML+= allTrim(Str(fFactig,12,2))+cSep
          cCabeXML+= allTrim(Str(fFactot,12,2))+cSep
          cCabeXML+= If(TRF_MND == "D", "USD","PEN")+cSep
          cCabeXML+= allTrim(cTotal)+cSep
          If fFacpdi > 0
             cCabeXML+= allTrim(Str(fFacpdi, 6,2))+cSep
             ffAuxret:= fFacret
             If TRF_MND <> "S"
                ffAuxret:= nRound(fFacret*nCambio,12,2)
             EndIf
             cCabeXML+= allTrim(Str(ffAuxret,12,2))+cSep
          Else
             cCabeXML+= cSep+cSep
          EndIf
          cCabeXML+= If(fFactvr > 0,allTrim(Str(fFactvr,12,2)),"")+cSep
          cCabeXML+= cSep+cSep
          cCabeXML+= allTrim(fAuxcor)+cSep+allTrim(If(Rtrim(fClifac) == fAgecod,fAgedir,fClidir))+cSep
          cCabeXML+= If(fFacret > 0,If(fFactvr > 0,"1004","1001"),"0101")+cSep
          cCabeXML+= If(TRF_MND <> "S",Str(nCambio,5,3),"")+cSep
          cCabeXML+= allTrim(fSsdcod)+cSep
          cCabeXML+= DarItem(TAB_GENERAL,1,"SQ"+fFactpg,"allTrim(Grlids)")+cSep
          cCabeXML+= If(!Empty(fFacfpc),Dtos(fFacfpc),"")+cSep
          cCabeXML+= If(fFacrig > 0,allTrim(Str(fFacrig,12,2)),"")+cSep
          cCabeXML+= If(fFacrig > 0,allTrim(Str(PRET_IGV,7,2)),"")+cSep

          __ImpNET:= fFactot-(fFacret+fFacrig)
          cCabeXML+= If(!Empty(fFacfpc),allTrim(Str(__ImpNET,12,2)),"")+CRLF

          If !Empty(fFacfpc)
             ConcatRefeXML(@cRefeXML,"FORMA DE PAGO: CREDITO - VENCIMIENTO: "+Dtoc(fFacfpc)+" - CUOTA: "+If(TRF_MND == "S","S/ ","US$ ")+allTrim(Tran(__ImpNET,"@R 999,999.99")),If(fFacpdi > 0,"||",))
             ConcatRefeXML(@cRefeXML,GLOSA_TASAS)
          EndIf
       EndIf

       *----------------------------------------------------------------------*

     *-?? cPago+TypeLet(L_CONDENSADO,.F.) // 02/12/14
     *-?

       If !lNoRUC
        *-? '   '+ MemoLine(cTotal,40,1) +Space( 3)
        *-?? Str(IMP_IGV*100,2)+"%"+Spac(6)
        *-?? If(fFactig>0,If(TRF_MND == "S","S/  ","US$ ")+Tran(fFactig*If(lNoRUC,0,1), '999,999,999.99'), "")
       Else
        *-?? Chr(27) + "3" + Chr(18)
        *-? '   '+ MemoLine(cTotal,40,1) +Space(12)+;
                   If(fFactig>0,If(TRF_MND == "S","S/  ","US$ ")+Tran(fFactig*If(lNoRUC,0,1), '999,999,999.99'), "")
        *-?? Chr(27) + "3" + Chr(36)
       EndIf

     *-? '   '+ MemoLine(cTotal,40,2) +Space(12)+If(TRF_MND == "S","S/  ","US$ ")+Tran(fFactot, '999,999,999.99')
     *-?
     *-? '   '+ MemoLine(cTotal,40,3)
     *-Eject
     *-?? Chr(ESC) + "@"
       Print_Off()

       If lPreLiq
          ConcatRefeXML(@cRefeXML,"<br><b>CUENTAS BANCARIAS</b>:")
          lHazlo:= .T.; oW:= 0; oVar:= ""
          While lHazlo
             oW+= 1
             oVar:= "INF_CTA"+PadL(oW,2,"0")
             If Type(oVar) <> "U"
                ConcatRefeXML(@cRefeXML,"<br>"+&oVar)
             Else
                lHazlo:= .F.
             EndIf
          End
       EndIf

       Mensaje()

       If cOut == "PDF"
          cFilePDF:= Filetmp2('txt',PATH_XLS)
          FileCopy(cFileTxt,PATH_XLS+cFilePDF)
          uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
          FClose(uF)
       Else
          If !lDocTmp .and. &cCondiXML
             lSHW:= allTrim(fSntcod) == "0"
             If ChkTvr() .and. ChkDetaErr(cDetaErr) .and. ChkTextXML(cCabeXML,cDetaXML,cSep) .and. TienEmail(fAuxcor) .and.;
                If(!lSHW,Mult1box("Este CPE sera enviado a :"+allTrim(fAuxcor)," Confirme ",{" No "," Si "},C_TABLA) > 1,.T.)
                CreaTextCPE("D",ffFactip,cCabeXML,cDetaXML,cRefeXML,lSHW,cRefeXML2,lCreaCp0)
             EndIf
          ElseIf Upper(DIS_SAL) <> "TXT"
             PrintFile(cFileTxt, 1)   ;   Ferase( cFileTxt )
          EndIf
       EndIf

       If lPreLiq
          RemovePreL(fFacnum)
       EndIf

    * -------------------------------
    * -- Cambio



    Select( nArea )          ;   ActiveKey(_aKey)
Return


*/------ ------ ------ ------ ------ ------ ------ ------ ------ ------
*/
*/ Modulos Revisado
*/
*/------ ------ ------ ------ ------ ------ ------ ------ ------ ------

Function ChkTa14Vol( nValid )
    Local lOkey := .F.

    If !Empty(nCambio)
       DbSelect(M_VOLANTES,1)
       If nValid == 1
       Else
          fVolnum := Padl(Val(fVolnum), 8, '0')
          If DbSeek(fVolnum+fVolite)
             ** Cambio de Origen de TrfCod
             fVolfre := Volfre
             fSernum := DarItem(M_TRATOS, 3, fVolnum, "Sernum")
             fConite := (M_TRATOS)->Conite; fContrt:= (M_TRATOS)->Contrt
             fTrfcod := allTrim(Comatt)

              cTarifas:= If(fVolfre >= fNET,T2_TARIFAS,T_TARIFAS)
             __Tracod := "Tracod"+If(fSernum < CMB_TRACOD,"_2","")

           *-If fTrfcod <> "ZZ"       // 11.01.23
             If !(fTrfcod $ "YY.ZZ")  // 11.01.23
                fTrfcod:= DarItem(M_CONOCIMIENTO,1,fSernum+fConite,'TrfCod')
                fComcod:= (M_CONOCIMIENTO)->Comcod
                fConcen:= (M_CONOCIMIENTO)->Concen

                If Empty(fTrfcod)
                   Error("Mercaderia no tiene una tarifa asignada, verifique")
                   Return(lOkey)
                ElseIf Empty(fComcod) .and. fVolfre >= fNET
                   Error("Mercaderia no tiene comisionista asignado, verifique")
                   Return(lOkey)
                EndIf

             Else
                fComcod:= "00"
                fConcen:= "  "
             EndIf

             DbSelect(M_CONOCIMIENTO, 1)
             DbSeek( fSernum+fConite )
             Select(M_VOLANTES)
             If RecordLock()                            // 20/07/09
                fAgecod := Agecod  ;  fClicod := Clicod
                fFactcc := Factcc  ;  oClicod_T:= Clicod_T

              *-fClifac := If(fFactcc == "A",Agecod,Clicod)                              // 05/06/24
                fClifac := If(fFactcc == "T",Clicod_T,If(fFactcc == "A",Agecod,Clicod))  // 05/06/24

                If !GetClicod_2()
                   Return(.F.)
                EndIf

                lOkey := lXVolante := .T.   // 06/04/17
             EndIf

          Else
             Error("Numero de Volante no existe")
          EndIf
       Endif
    Else
       Error("No ha ingresado el Tipo de Cambio del Dia")
    EndIf
Return( lOkey )

*-------------------------------------------------------------------------*

Function ChkFactura( fFacnum )
    Local lOkey := .T.

    If !Empty(nCambio)
       fFacnum:= If(Left(fFacnum,1)=='Z', 'Z'+Padl(Val(Right(fFacnum,7)),7,'0'),;
                 If(Left(fFacnum,1)=='T', 'T'+Padl(Val(Right(fFacnum,7)),7,'0'),;
                 If(Left(fFacnum,1)=='J', 'J'+Padl(Val(Right(fFacnum,7)),7,'0'),;
                                              Padl(Val(fFacnum),8,'0'))))

       sPernum:= DarItem(M_FACTURAS,2,fFacnum,"Pernum")
       DbSelect(M_FACTURAS, 2)
       If DbSeek(fFacnum) .And. Facsit == ACTIVO
          oCampoF:= "Facf"+If(Empty(Facfco),"re","co")

        *-If Factbf > Factbr .And. Facfre < Date()    // 06/03/25
          If Factbf > Factbr .And. &oCampoF < Date()  // 06/03/25
             If !RecordLock()                       // Adicional de Factura
                Return( .F. )
             EndIf
             cModoFact:= "1"
          Else                                      // Consulta  de Factura
             cModoFact:= "2"; fFacvgn:= Facvgn
          EndIf
          fVolnum := Volnum ;  fVolite := Volite; ffFacmnd:= Facmnd
          fVolfre := DarItem(M_VOLANTES,1,fVolnum+allTrim(fVolite),'Volfre')
         ffFactip := Left(fFacnum,1)

          If Empty(fVolnum)
             cTarifas:= T2_TARIFAS
          Else
             cTarifas:= If(fVolfre >= fNET,T2_TARIFAS,T_TARIFAS)
          EndIf
          fAgecod := Agecod
          fClicod := Clicod
          oClicod_T:= (M_VOLANTES)->Clicod_T

          If cModoFact == "1"
             fFactcc := (M_VOLANTES)->Factcc                        // 27.01.15
           *-fClifac := If(fFactcc == "A",fAgecod,fClicod)          // 27.01.15          05/06/24
             fClifac := If(fFactcc == "T",oClicod_T,If(fFactcc == "A",fAgecod,fClicod)) // 05/06/24
          Else                                                      // 27.01.15
             fClifac := Clifac                                      // 27.01.15
           *-fFactcc := If(Existe(T_AGENCIAS,1,Rtrim(fClifac)),"A","C")    // 27.01.15
             fFactcc := If(Existe(T_AGENCIAS,1,Rtrim(fClifac)),"A",If(!Empty(oClicod_T),"T","C")) // 05/06/24
          EndIf                                                     // 27.01.15

          If !GetClicod_2()
             Return(.F.)
          EndIf

          fTrfcod := allTrim((M_VOLANTES)->Comatt)

        *-If fTrfcod <> "ZZ"       // 11.01.23
          If !(fTrfcod $ "YY.ZZ")  // 11.01.23
             fTrfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'TrfCod')
             fComcod:= (M_CONOCIMIENTO)->Comcod
             fConcen:= (M_CONOCIMIENTO)->Concen

             If Empty(fTrfcod)
                Error("Mercaderia no tiene una tarifa asignada, verifique"); lOkey:= .F.
                Return(lOkey)
             ElseIf Empty(fComcod)
                Error("Mercaderia no tiene comisionista asignado, verifique"); lOkey:= .F.
                Return(lOkey)
             EndIf

          Else
             fComcod:= "00"
             fConcen:= "  "
          EndIf
         __Tracod := "Tracod"+If(Sernum < CMB_TRACOD,"_2","")
          lXVolante := .F.
        *-Clear Gets  // 03/12/14
       Else
          Error("Numero de Factura no existe")  ;  lOkey := .F.
       EndIf
    Else
       Error("No ha ingresado el Tipo de Cambio del Dia"); lOkey := .F.
    EndIf
Return( lOkey )

*-------------------------------------------------------------------------*

Procedure CargaXVolante()
    Local cFiltro, fAuxblt, cKeyFill := '0P'+fVolnum+fVolite
    Local lC_OrdAsCnt:= .F., eTarsel:= ""
    Local nIIndi:= 1, fCConite, oVolnum, ofCntnum_2

    DbSelect(M_CLIENTES, 1)
    DbSeek( fClicod )
    fClides := Clides; fCliruc:= Cliruc; fClifca:= Clifca; fClidir:= Clidir; fClicor:= Clicor
    TRF_MND := Climnd

  *- 06/06/24
    If fFactcc == "T"
       DbSeek(oClicod_T)
       fClides := Clides; fCliruc:= Cliruc; fClifca:= Clifca; fClidir:= Clidir; fClicor:= Clicor
    EndIf
  *-

    Min_DESCARGA := CmbImp(T_TARIFA_SERV,1,'2'+'01',"Tseimp","Tsemnd")
    Min_ALMACENA := CmbImp(T_TARIFA_SERV,1,'2'+'02',"Tseimp","Tsemnd")
    Tar_ELECTRIC := CmbImp(T_TARIFA_SERV,1,'2'+'03',"Tseimp","Tsemnd")

    fTracud := Daritem(cTarifas,1,fTrfcod,'Tracud')
    fTracod := (cTarifas)->&__Tracod
    fTrfs_t := (cTarifas)->Trfs_t
    fTrfs_p := (cTarifas)->(Val(Trfs_p))
    fTrdcod := (cTarifas)->Trfs_d
    fMinDes := (cTarifas)->MinDes
    fMinAlm := (cTarifas)->MinAlm
    lNoRUC  := .F.
  *-lDocTmp := If(CliPaf == "S",.T.,.F.) // Solicitado x Rvallejos 19/05/22
    MasIGV  := If(lNoRUC, (1+IMP_IGV), 1)
    nGAFact := DarItem(T_TARIFA_SERV, 1, '205'+(cTarifas)->Clicga, 'Tseimp')
    aIntCom := Split(DarItem(TAB_GENERAL,1,"58"+fClifac,"Grlids"),";")
    nINFact := If(!(fTrfcod $ "YY.ZZ") .and. Len(aIntCom)>0 .and. Val(aIntCom[2])>0 .and. fAgecod == AMERICAS,Val(aIntCom[2]),0)  // 11.01.23
    fFactse_3:= 0

    DbSelect(M_FACTURAS, 1)
    EndSeek( fVolnum+fVolite )

    If Empty(fOrdnum)
       fFacpol := Facpol   ;  fFacrgp := Facrgp  ;  fFacfnp := Facfnp
       fFacfcp := facfcp   ;  fFaccif := Faccif  ;  fFacref := Facref
       fFacref_2:= Facref_2
    EndIf

    DbSelect(M_FACTURAS, 2)
    DbSeek( fFacnum )
    fFactde := Factde  ;  fFactal := Factal  ;  fFactpd := Factpd
    fFactdc := Factdc  ;  fFactse := Factse  ;  fFactig := Factig
    fFactot := Factot  ;  fFactdf := Factdf  ;  fFactbf := Factbf
    fFactce := Factce  ;  fFacexp := Facexp  ;  fFactvm := Factvm
    fFacare := Facare  ;  fFacfca := Facfca  ;  fFactpm := Factpm
    fFacdsp := Facdsp  ;  fFactin := Factin  ;  fFactvr := Factvr; fFactpg:= Factpg
    fFacttr := Facttr  ;  fFacfre := Date()  ;  fOldtdf := 0     ; fFacfpc:= Facfpc; fFacrig:= Facrig
    fFactga := Factga  ;  fFacret := Facret  ;  fFacfuc := Facfuc; fFacpdi:= Facpdi
    fFactse_2:= Factse ;  fFacnfa_2 := Facnfa;  fFactpr2:= Factpr; fFactic:= Factic
    fCccnum := Cccnum  ;  fCccfrc := Cccfrc  ;  fSntcod := Sntcod; fSsdcod:= Ssdcod

    Select(M_TRATOS)
    fSernum := Sernum  ;  fConite := Conite  ;    fContrt := Contrt
    fContpm := Contpm  ;  fContvm := Contvm  ;    fContpr := Contpr - Conttr
    fConfcd := If(fContrt == "VEI", " ", Confcd); fConcbr := Concbr
    If fContrt $ "FCL VEI"         // 21.10.24
  *-If fContrt $ fCnttrt+".VEI"    // 21.10.24
       fContbm := Contcn  ;  fContbr := Contcr  ;  fContbf := 0
    Else
       fContbm := Contbm  ;  fContbr := Contbr  ;  fContbf := 0
    EndIf
    fVeivlm:= 0; lDevCnt:= .F.

    lDocTmp:= If(fContrt == "VEI",.T.,.F.) // Solicitado x Rvallejos 19/05/22

    ofSerfud:= Ctod(""); ofCnttam:= ""; ofCnttpo:= ""
    If fContrt == "STO"
       eFactdf:= DarLastItem(M_FACTURAS,5,fSernum+fConite+"FCL","Factdf")
       eTarsel:= DarItem(M_DESGLOSE,1,fSernum+fConite,"Tarsel")
       lC_OrdAsCnt:= eFactdf > 0 .and. eTarsel == "1"  // Contenedor(es) facturado(s) antes de ser devuelto(s) y cambiar de trato

       If Existe(M_DESGLOSE,3,fSernum+fConite)                                                  // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          aCConite:= Split(DarItem(M_DESGLOSE,3,fSernum+fConite,"Conite+';'+Cntite"),";")       // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          ofCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+aCConite[1]+"FCL"+aCConite[2],"Cntnum_2") // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          ofCnttam  := (M_CONTENEDOR)->Cnttam                                                   // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          ofCnttpo  := allTrim((M_CONTENEDOR)->Cnttpo)
          If !Empty(ofCntnum_2)                                                                 // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
             fCConite:= aCConite[1]; nIIndi:= 3                                                 // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
             oSerfud := If(lC_OrdAsCnt,(M_CONTENEDOR)->Cntfal,Ctod(""))
           *-oSerfud := (M_CONTENEDOR)->Cntfal                                                   // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          EndIf                                                                                 // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este

          If fCConite == NIL .and. Existe(TAB_GENERAL,1,"SZ"+fTrfcod) .and. ofCnttpo <> "P"     // 17/07/24 - Dias de almacenaje desde separacion
             ofSerfud:= GetTarfta(fSernum+fConite+fContrt)                                      // cobrar como STO a pesar de provenir de un CNT
          EndIf

       EndIf
    EndIf

    CountCnt(nIIndi,fCConite)

    DbSelect(M_SERVICIOS,1)
    DbSeek( fSernum )
    fSernav := Sernav  ;  fServje := Servje
    fSerflg := Serflg  ;  fSernma := Sernma
    fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
    fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
    fSerfud := If(fVolfre < Serfud,fVolfre,Serfud)            // 11.12.07
    fSerori := Serori
    cColor_2:= C_NORMAL






    OrdTrabAut()
    CargaCnts()                 // 16/04/17

    DbSelect(M_CONOCIMIENTO,1)
    DbSeek( fSernum+fConite )
    fConhjo := Conhjo  ;  fConlin := Conlin
    fPuedes := DarItem(T_PUERTOS, 1,  Puecod, 'Puedes')
    fAgedes := DarItem(T_AGENCIAS,1, fAgecod, 'Agedes')
    fAgeruc := (T_AGENCIAS)->Ageruc; fAgedir:= (T_AGENCIAS)->Agedir
    fAgecor := (T_AGENCIAS)->Clicor
    fFacnum := CreaCodigo(.F.)                                      // 14/10/16
    ffFactip:= Left(fFacnum,1)                                      // 14/10/16

    If fCConite <> NIL                       // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
     *-eFactdf:= oSerfud-fSerfud+1           // 13/09/2021
     *-fFactdf:= (Date()-oSerfud+1)-If(lC_OrdAsCnt,1,0)  // 09.12.20 Se cobra el almacenaje de STO al dia siguiente de la devolucion del contenedor
     *-fFactdf:= (Date()-oSerfud)-If(lC_OrdAsCnt,1,0)    // Se vuleve al esquema anterior  - Mquispe

     *- Cambiar Date() por fFacfre 06/03/25
     *-fFactdf:= ((Date()-If(!Empty(oSerfud),oSerfud,fSerfud))+If(fTracud == 'S', 1, 0))-If(lC_OrdAsCnt,1,0)
       fFactdf:= ((If(Empty(fFacfco),fFacfre,fFacfco)-If(!Empty(oSerfud),oSerfud,fSerfud))+If(fTracud == 'S', 1, 0))-If(lC_OrdAsCnt,1,0)

    Else
     *-fFactdf:= (Date()-fSerfud + If(fTracud == 'S', 1, 0))                                 // 14-08-24
     *-fFactdf-= eFactdf                                                                     // 14-08-24

     *- Cambiar Date() por fFacfre 06/03/25
     *-fFactdf:= (Date()- If(!Empty(ofSerfud),ofSerfud,fSerfud) + If(fTracud == 'S', 1, 0))  // 14-08-24
       fFactdf:= (If(Empty(fFacfco),fFacfre,fFacfco)- If(!Empty(ofSerfud),ofSerfud,fSerfud) + If(fTracud == 'S', 1, 0))
       fFactdf-= If(!Empty(ofSerfud),0,eFactdf)                                              // 14-08-24
    EndIf

  *-fFactdf -= If(fCConite <> NIL,0,eFactdf)
    cFiltro := fSernum+fConite+fContrt

    If fContrt $ "STO.FCL"
       _Merclm:= DarItem(M_MERCADERIA,1,cFiltro+"  1","Merclm")                  // 22.11.24
    EndIf

    If fSerori == "1" // DPWorld
       cColor_2:= If(!Existe(M_FACTURAS,5,cFiltro),"RG+/B",C_INTENSO)
    EndIf

    Select(M_TARJAS)
    If fContrt == "VEI"
       DbSeek(cFiltro+Padl(Val(fVolite),3))
       If Tarblt-Tarcfr == 1
          fMerite := Merite  ;  fTarite := Tarite  ;  fTartpo := 'N'
          fTarbso := fContbf := fFactbf := fTarblt := 1
          fTarfcd := Tarfcd  ;  fTarfca := Tarfca
          Select(M_VEHICULOS)
          DbSeek( cFiltro+fMerite )
          fVeilla := Veilla  ;  fVeichr := Veichr  ;  fTarclb := Veiclb
          fTarpes := Veipre  ;  fVeichm := If(Empty(fVeichr), Veichm, fVeichr)
          fVeivlm := Veivlm
          Select( cFiletmp )
          DbAppend()
          Repl Merite With fMerite, Tarite With fTarite, Tartpo With fTartpo
          Repl Veichm With fVeichm, Veilla With fVeilla
          Repl Tarblt With fTarblt, Tarclb With fTarclb, Tartpo With fTartpo
          Repl Tarpes With fTarpes, Tarfcd With fTarfcd, Tarfca With fTarfca
          Repl Tarbso With fTarbso
          DbCommit()
       EndIf
    Else
       DbSeek( cFiltro )
       DbEval({|| fContbf+=Tarcfr},,{|| cFiltro==Sernum+Conite+Contrt },,,.T.)
       DbSeek( cFiltro )
       While cFiltro == Sernum+Conite+Contrt .And. !Eof()
         *-If Tarblt-Tarcfr > 0                          // 07/04/17

           lEvalCnt:= EvalCnt(cFiltro+Merite) $ ccCnts   // 07/04/17
           lTarblt := Tarblt-Tarcfr > 0                  // 07/04/17

           If lTarblt .Or. lEvalCnt                      // 07/04/17
              fMerite := Merite  ;  fTarite := Tarite  ;  fTarclb := Tarclb
              fTardma := Tardma  ;  fTarfcd := Tarfcd  ;  fTarfca := Tarfca
              fTarpes := Tarpes  ;  fAuxblt := Tarblt  ;  fTarfce := Tarfce
            *-fTarnum := Tarnum  ;  fTarblt := Tarblt-Tarcfr                 // 07/04/17
              fTarnum := Tarnum  ;  fTarblt := Tarblt-If(lTarblt,Tarcfr,0)   // 07/04/17
              fCntdfl := 0       ;  fIngfre := Ctod("");  fCntnum_2:= ""; fCntfal:= Ctod("")
              fCntnum := fCnttam := fCntclb := fTarclm := fCntcne := fCntscn:= fCntimo:= ""

              If lTarblt                                            // 07/04/17
                 If fContbm >= fContbr
                    If fContbf+fTarblt <= fContbr
                       fTarbso := fTarblt  ;  fContbf += fTarblt
                    Else
                       fTarblt := fContbr-fContbf
                       fTarbso := fTarblt  ;  fContbf += fTarblt
                    EndIf
                 Else
                    If fContbf+fTarblt <= fContbm
                       fTarbso := fTarblt  ;  fContbf += fTarblt
                    Else
                       fTarblt := fContbm-fContbf
                       fTarbso := fTarblt  ;  fContbf += fTarblt
                    EndIf
                 EndIf
                 fFactbf += fTarbso
              Else                                                  // 07/04/17
                 fTarbso := fTarblt                                 // 07/04/17
                 fFactbf += fTarbso                                 // 07/04/17
              EndIf                                                 // 07/04/17

              fTarpes := nRound(fTarpes*fTarblt/fAuxblt, 12,3)
              If fContrt == "FCL"      // 21/10/24
            *-If fContrt $ fCnttrt     // 21/10/24
                 Select(M_CONTENEDOR)
                 DbSeek(cFiltro+fMerite)
                 fCntnum := If(Empty(Cntnur), Cntnum, Cntnur)
                 fCnttam := Cnttam  ;  fCntclb := Cntclb  ;  fTarpes -= Cnttre
                 fTartpo := Cnttpo  ;  fCntcne := Cntcne  ;  fCntdfl := Cntdfl; fCntscn:= Cntscn; fCntimo:= Cntimo
                 fIngfre := DarItem(M_INGRESOS,4, fTarnum, 'Ingfre')
                 nC20 += If(fCnttam == "20", 1, 0)
                 nC40 += If(fCnttam == "40", 1, 0)
                 nCP20+= If(fCnttam+RTrim(fTartpo) == "20P", 1, 0)
                 nCP40+= If(fCnttam+RTrim(fTartpo) == "40P", 1, 0)
                 nC20FR+= If(fCnttam+RTrim(fCntclb) == "20FR", 1, 0)
                 nC40FR+= If(fCnttam+RTrim(fCntclb) == "40FR", 1, 0)
              Else
                 fTarclm:= DarItem(M_MERCADERIA,1, cFiltro+fMerite, 'Merclm')
                 fTartpo:= (M_MERCADERIA)->Mertpo  // 23/06/11
                 If fContrt == "STO"
                    fTardma:= (M_MERCADERIA)->Merdes  // 23/06/11
                 EndIf

                 ffCntite:= DarItem(M_DESGLOSE,nIIndi,fSernum+fConite+fMerite,"Cntite")   // 29/08/2018 Se cambia el indice de valor fijo por uno variable
               *-If fClicod $ C_DesAsCnt .and. !Empty(ffCntite) // 29.01.24

                 If !Empty(ffCntite)                            // 29.01.24
                  *-fCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+If(nIIndi>1,fCConite,fConite)+"FCL"+ffCntite,"Cntnum_2")  // 29/08/2018 Se condiciona el uso de la variable fConite o fCConite
                    aCntnum_2:= Split(DarItem(M_CONTENEDOR,1,fSernum+If(nIIndi>1,fCConite,fConite)+"FCL"+ffCntite,"Cntnum_2+';'+Cntnur"),";")
                    For oI:= 1 To 2
                        If !Empty(aCntnum_2[oI])
                           fCntnum_2:= aCntnum_2[oI]
                         *-If Str(oI,1) == "2"  // 28.10.24
                              oVolnum:= DarItem(M_TRATOS,1,fSernum+fConite+"FCL","Volnum")
                              ChgOrdTrab(oVolnum,fVolnum)
                         *-EndIf                // 28.10.24
                           Exit
                        EndIf
                    Next

                    If !Empty(fCntnum_2)                                           // 17-07-24
                       fCntfal:= (M_CONTENEDOR)->Cntfal
                       fCnttam:= (M_CONTENEDOR)->Cnttam

                       If Existe(TAB_GENERAL,1,"96"+allTrim(fCntnum_2))  // 29.01.24
                          fCnttam:= If(DarItem(TAB_GENERAL,1,"96"+allTrim(fCntnum_2),"Val(Grlids)") >= 3000,"40","20")
                       EndIf                                             // 29.01.24

                       fTartpo:= (M_CONTENEDOR)->Cnttpo; fCntcne:= (M_CONTENEDOR)->Cntcne; fCntclb:= (M_CONTENEDOR)->Cntclb
                       fCntdfl:= (M_CONTENEDOR)->Cntdfl; fCntscn:= (M_CONTENEDOR)->Cntscn; fCntimo:= (M_CONTENEDOR)->Cntimo
                       fIngfre:= DarItem(M_INGRESOS,4, fTarnum, 'Ingfre')
                       nC20 += If(fCnttam == "20", 1, 0)
                       nC40 += If(fCnttam == "40", 1, 0)
                       nCP20+= If(fCnttam+RTrim(fTartpo) == "20P", 1, 0)
                       nCP40+= If(fCnttam+RTrim(fTartpo) == "40P", 1, 0)
                       nC20FR+= If(fCnttam+RTrim(fCntclb) == "20FR", 1, 0)
                       nC40FR+= If(fCnttam+RTrim(fCntclb) == "40FR", 1, 0)
                    EndIf
                 EndIf

              EndIf
              Select( cFiletmp )
              DbAppend()
              Repl Merite With fMerite, Tarite With fTarite, Tarblt With fTarblt
              Repl Tarclb With fTarclb, Tarclm With fTarclm
              Repl Tarpes With fTarpes, Tardma With fTardma, Tartpo With fTartpo
              Repl Cntnum With fCntnum, Cnttam With fCnttam, Cntclb With fCntclb
              Repl Cntcne With fCntcne, Tarfcd With fTarfcd, Tarfca With fTarfca

            *- Reemplazar Date() con [fFacfre|fFacfco] 06/03/25
            *-Repl Cntdfl With fCntdfl, Cntdfr With If(!Empty(fIngfre),Date()-fIngfre+1,0)
              Repl Cntdfl With fCntdfl, Cntdfr With If(!Empty(fIngfre),If(Empty(fFacfco),fFacfre,fFacfco)-fIngfre+1,0)

              Repl Tarbso With fTarbso, Cntscn With fCntscn
              Repl Cntfal With fCntfal, Cntimo With fCntimo
              Repl Cntnum_2 With fCntnum_2
              DbCommit()
           EndIf
           Select(M_TARJAS)
           DbSkip()
       Enddo
    EndIf

    If !lC_OrdAsCnt .and. !SeFacturo(M_FACTURAS, 1,fVolnum+allTrim(fVolite)) .and. !(fTrfcod $ "YY.ZZ")  // 11.01.23
       OrdTrabCnt(lC_OrdAsCnt)
    EndIf
    CalcServ(cKeyFill,@fFacttr_2,@fFactse,@fFactse_2)

    If Empty(fOrdnum)
       DefineBrowse()
    EndIf

Return

*-------------------------------------------------------------------------*

Procedure CargaXFactura()
    Local cFiltro, fAuxblt, cKeyFill
    Local nIIndi:= 1, fCConite

    DbSelect(M_CLIENTES, 1)
    DbSeek( fClicod )
    fClides := Clides; fCliruc:= Cliruc; fClifca:= Clifca; fClidir:= Clidir; fClicor:= Clicor
    TRF_MND := If(cModoFact=='2',ffFacmnd,Climnd)

  *- 06/06/24
    If fFactcc == "T"
       DbSeek(oClicod_T)
       fClides := Clides; fCliruc:= Cliruc; fClifca:= Clifca; fClidir:= Clidir; fClicor:= Clicor
    EndIf
  *-

    fTracud := Daritem(cTarifas,1,fTrfcod,'Tracud')
  *-If (cTarifas)->(Empty(Trfs_m))            // 16.01.24
       fTracod := (cTarifas)->&__Tracod
  *-Else                                      // 16.01.24
  *-   fTracod := (cTarifas)->Trfs_m          // 16.01.24
  *-EndIf                                     // 16.01.24
    fTrfs_p := (cTarifas)->(Val(Trfs_p))
    fTrdcod := (cTarifas)->Trfs_d
    fMinDes := (cTarifas)->MinDes
    fMinAlm := (cTarifas)->MinAlm

    lNoRUC  := .F.
  *-lDocTmp := If(CliPaf == "S" .and. cModoFact <> "2",.T.,.F.)  // Solicitado x Rvallejos 19/05/22
    MasIGV  := If(lNoRUC, (1+IMP_IGV),1)
    nGAFact := DarItem(T_TARIFA_SERV, 1, '205'+(cTarifas)->Clicga, 'Tseimp')
    aIntCom := Split(DarItem(TAB_GENERAL,1,"58"+fClifac,"Grlids"),";")
    nINFact := If(!(fTrfcod $ "YY.ZZ") .and. Len(aIntCom)>0 .and. Val(aIntCom[2])>0 .and. fAgecod == AMERICAS,Val(aIntCom[2]),0) // 11.01.23
    fTrfs_t := (cTarifas)->Trfs_t

    Select(M_FACTURAS)
    fFacpol := Facpol  ;  fFacref := Facref  ;  fFacrgp := Facrgp ; fFacfnp := Facfnp
    fFacfcp := facfcp  ;  fFacfre := Facfre  ;  fSernum := Sernum ; fFacfc0 := Facfco
    fConite := Conite  ;  fContrt := Contrt  ;  fFactpm := Factpm
    fFactvm := Factvm  ;  fFaccif := Faccif  ;  fFacexp := Facexp
    fFacare := Facare  ;  fFacfca := Facfca  ;  fFactbr := Factbr   ; fFactpr2:= Factpr
    fFacdsp := Facdsp  ;  fFacfuc := Facfuc  ;  fFacref_2:= Facref_2; fFactpg := Factpg; fFacfpc:= Facfpc; fFacrig:= Facrig
    fContbf := fFactbf := fFacttr := fOldtdf := fFactvr := fFacpdi:= fFacret:= 0; fSsdcod:= Spac( 3)
    fConcbr := DarItem(M_TRATOS,1,fSernum+fConite+fContrt,"Concbr")
    fFacnfa_2:= ""     ; fFactse_2:= 0

    lDocTmp := If(fContrt == "VEI" .and. cModoFact <> "2",.T.,.F.)  // Solicitado x Rvallejos 19/05/22

    Min_ALMACENA := 0
    Tar_ELECTRIC := CmbImp(T_TARIFA_SERV,1,'2'+'03',"Tseimp","Tsemnd")

    ofSerfud:= Ctod(""); ofCnttam:= ""; ofCnttpo:= ""    // 20/11/24
    If fContrt $ "STO.FCL"       // 21/10/24
  *-If fContrt $ fCnttrt+".STO"  // 21/10/24
       _Merclm:= DarItem(M_MERCADERIA,1,fSernum+fConite+fContrt+"  1","Merclm")

       If fContrt == "STO" .and. Existe(M_DESGLOSE,3,fSernum+fConite)                           // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
          aCConite:= Split(DarItem(M_DESGLOSE,3,fSernum+fConite,"Conite+';'+Cntite"),";")       // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este

          ofCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+aCConite[1]+"FCL"+aCConite[2],"Cntnum_2")
          ofCnttam  := (M_CONTENEDOR)->Cnttam
          ofCnttpo  := allTrim((M_CONTENEDOR)->Cnttpo)
          If !Empty(ofCntnum_2)
        *-If !Empty(DarItem(M_CONTENEDOR,1,fSernum+aCConite[1]+"FCL"+aCConite[2],"Cntnum_2"))   // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este
             fCConite:= aCConite[1]; nIIndi:= 3
          EndIf                                                                                 // 29/08/2018 Separacion y cobrar alm como cnt mas alquiler de este

          If fCConite == NIL .and. Existe(TAB_GENERAL,1,"SZ"+fTrfcod) .and. ofCnttpo <> "P"
             ofSerfud:= GetTarfta(fSernum+fConite+fContrt)
          EndIf
       EndIf
    EndIf

    If Facadc == "DEPOSITO"
       lResumen:= .T.
    EndIf

    CargaCnts()  // 02/12/14

    If cModoFact == '2'
       fFactde := Factde  ;  fFactal := Factal  ;  fFactpd := Factpd
       fFactdc := Factdc  ;  fFactse := Factse  ;  fFactig := Factig
       fFactot := Factot  ;  fFactdf := Factdf  ;  fFactbf := Factbf
       fFactce := Factce  ;  fFactip := Factip  ;  fFacadc := Facadc
       fFacttr := Facttr  ;  fFactga := Factga  ;  fFacret := Facret
       fFactin := Factin  ;  fFactvr := Factvr  ;  fFacnfa_2:= Facnfa
       fFactic := Factic  ;  fFacpdi := Facpdi  ; ffFactip := Left(fFacnum,1)
       fCccnum := Cccnum  ;  fCccfrc := Cccfrc  ;  fSntcod := Sntcod
       fSsdcod := Ssdcod

       If (fClifac $ Aux_Pago .Or. (allTrim(Clifac) == "1784" .and. fClicod $ Aux_Pago)) .and. fFacnum > FACINIGNP
          lPG_GNP:= (Contrt == "STO" .and. !(fFactot-fFactig-GNPImp(fFacnum) > 0)) .Or.;
                    (Contrt <> "STO" .and. !(fFactot-fFactig-GNPImp(fFacnum)-fFactal > 0))
          lPG_ALM:= (Contrt == "STO" .and. !(fFactot-fFactig-fFactal > 0))
       EndIf

       nCambio := Tcavve  // 16/10/09
    Else
       fFactde := fFactal := fFactpd := fFactdc := fFactpr2:= 0
       fFactse := fFactce := fFactga := fFactig := fFactot := 0
       fFacret := fFactin := fFactic := fFacpdi := fFactvr := 0
       fCccnum := "";  fCccfrc := Ctod(""); fSntcod:= ""; fSsdcod:= Spac( 3)
       fFacfca := Ctod("")
       fFaccif := GetNuevoCif(Faccif,Pernum)
       cKeyFill:= '0P'+fVolnum+fVolite
       DbSelect( M_ORDEN_TRAB, 7)
       DbSeek( cKeyFill )
       While cKeyFill == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .and. !eof()   // 16/10/09
          cFrm:= "Ordimp"                                  // 16/10/09
          If Ordmnd <> TRF_MND                             // 16/10/09
             cFrm += If(Ordmnd == "D","*","/")+"nCambio"   // 16/10/09
          EndIf                                            // 16/10/09
          fFactse += nRound(&cFrm,11,2)                    // 16/10/09

          If Ordgnp == "S"
             fFactse_2+= nRound(&cFrm,11,2)
          EndIf

          DbSkip()                                         // 16/10/09
       End                                                 // 16/10/09
    EndIf

    DbSelect(M_SERVICIOS,1)
    DbSeek( fSernum )
    fSernav := Sernav  ;  fServje := Servje
    fSerflg := Serflg  ;  fSernma := Sernma  ;  fConfcd := 'C'
    fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
    fSerfud := If(fVolfre < Serfud,fVolfre,Serfud)            // 11.12.07
    fSerori := Serori
    cColor_2:= If(fSerori == "1", C_INTENSO,C_NORMAL)

    DbSelect(M_CONOCIMIENTO, 1)
    DbSeek( fSernum+fConite )
    fConhjo := Conhjo  ;  fConlin := Conlin
    fPuedes := DarItem(T_PUERTOS, 1, Puecod, 'Puedes')
    fAgedes := DarItem(T_AGENCIAS,1, fAgecod, 'Agedes')
    fAgeruc := (T_AGENCIAS)->Ageruc; fAgedir:= (T_AGENCIAS)->Agedir
    fAgecor := (T_AGENCIAS)->Clicor
    fContpr := DarItem(M_TRATOS, 1, fSernum+fConite+fContrt, 'Contpr-Conttr')
    fContvm := DarItem(M_TRATOS, 1, fSernum+fConite+fContrt, 'Contvm')
    cColor_3:= If("S" $ Conisa+Coninf+Connav+Condua,"RG+/R","RG+/B")

    If cModoFact == '1'
       fAuxfac := CreaCodigo(.F.)
      ffFactip := Left(fAuxfac,1)
     *-fOldtdf := If(Empty(fFacfuc),fFacfre,fFacfuc) - fSerfud + If(fTracud == 'S', 1, 0)

     *- Comparar fFacfco vs [fFacfre|fFacfc0] 06/03/25

     *-fOldtdf := If(Empty(fFacfuc),fFacfre,fFacfuc) - If(!Empty(ofSerfud),ofSerfud,fSerfud) + If(fTracud == 'S', 1, 0)
     *-fFactdf := Date()-If(Empty(fFacfuc),fFacfre,fFacfuc)

       fOldtdf := If(Empty(fFacfuc),If(Empty(fFacfc0),fFacfre,fFacfc0),fFacfuc) - If(!Empty(ofSerfud),ofSerfud,fSerfud) + If(fTracud == 'S', 1, 0)
       fFactdf := If(Empty(fFacfco),Date(),fFacfco)-If(Empty(fFacfuc),If(Empty(fFacfc0),fFacfre,fFacfc0),fFacfuc)
    EndIf
    cFiltro := fSernum+fConite+fContrt; aNumTar:= {}

    Select(D_FACTURAS)
    DbSeek( fFacnum )
    While fFacnum == Facnum .And. !Eof()
        If cModoFact == '1'
           If Faccbf-Faccbr > 0 .and. If(!Empty(ccCnts),EvalCnt(cFiltro+Merite) $ ccCnts,.T.)
              fTarblt := fTarbso := Faccbf - Faccbr
              fFactbf += fTarbso
           Else
              DbSkip() ; Loop
           EndIf
        Else
           fTarblt := fTarbso := Faccbf
        EndIf

        fMerite := Merite  ;  fTarite := Tarite
        fFacite := Facite  ;  fTarclb := Facclb


        fTardma := DarItem(M_TARJAS, 1, cFiltro+fMerite+fTarite, "Tardma")
        fTarpes := (M_TARJAS)->Tarpes ; fTarnum := (M_TARJAS)->Tarnum
        fAuxblt := (M_TARJAS)->Tarblt ; fTarfta := (M_TARJAS)->Tarfta

        fTardfr := (M_TARJAS)->Tardfr
        If !(fContrt $ "VEI.STO") .and. fTardfr < fOldtdf+fFactdf
           nnGoto:= (M_TARJAS)->(Recno())
           nnIndi:= (M_TARJAS)->(IndexOrd())
           DbSelect(M_TARJAS,3)
           DbSeek(Dtos(fTarfta)+fTarnum); nii:= 0
           DbEval({|| nii++, aadd(aNumTar,Recno())},,{|| Dtos(fTarfta)+fTarnum == Dtos(Tarfta)+Tarnum},,,.T.)
           DbSelect(M_TARJAS,nnIndi)
           DbGoto(nnGoto)
           If !(nii>1)
              aDel(aNumTar,Len(aNumtar))
              aSize(aNumTar,Len(aNumtar)-1)
           EndIf
        EndIf

        fIngfre := Ctod(""); fCntnum_2:= ""; fCntfal:= Ctod("")
        fCntnum := fCnttam := fVeilla := fVeichr := ""  ;  fCntdfl := 0
        fVeichm := fTarclm := fCntcne := fCntclb := fTartpo := fCntscn:= fCntimo:= ""
        fTarpes := nRound(fTarpes*fTarblt/fAuxblt, 12,3)
        If fContrt == "FCL"      // 21/10/24
      *-If fContrt $ fCnttrt     // 21/10/24
           Select(M_CONTENEDOR)
           DbSeek(cFiltro+fMerite)
           fCntnum := If(Empty(Cntnur), Cntnum, Cntnur)
           fCnttam := Cnttam  ;  fTartpo := Cnttpo   ;  fTarpes -= Cnttre
           fCntcne := Cntcne  ;  fCntclb := Cntclb   ;  fCntdfl := Cntdfl; fCntscn:= Cntscn; fCntimo:= fCntimo
           fIngfre := DarItem(M_INGRESOS,4, fTarnum, 'Ingfre')
           If cModoFact == '2'
              nC20 += If(fCnttam == "20", 1, 0)
              nC40 += If(fCnttam == "40", 1, 0)
              nCP20+= If(fCnttam+RTrim(fTartpo) == "20P", 1, 0)
              nCP40+= If(fCnttam+RTrim(fTartpo) == "40P", 1, 0)
              nC20FR+= If(fCnttam+RTrim(fCntclb) == "20FR", 1, 0)
              nC40FR+= If(fCnttam+RTrim(fCntclb) == "40FR", 1, 0)
           EndIf
        ElseIf fContrt == "VEI"
           Select(M_VEHICULOS)
           DbSeek(cFiltro+fMerite)
           fVeilla := Veilla  ;  fVeichm := If(Empty(Veichr), Veichm, Veichr)
           fTarpes := Veipre  ;  fTartpo := 'N'
        Else
           fTarclm:= DarItem(M_MERCADERIA, 1, cFiltro+fMerite, 'Merclm')
           fTartpo:= (M_MERCADERIA)->Mertpo
           fTardma:= (M_MERCADERIA)->Merdes

           ffCntite:= DarItem(M_DESGLOSE,nIIndi,fSernum+fConite+fMerite,"Cntite")   // 29/08/2018 Se cambia el indice de valor fijo por uno variable
         *-If fClicod $ C_DesAsCnt .and. !Empty(ffCntite)   // 29.01.24

           If !Empty(ffCntite)                              // 29.01.24
            *-fCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+If(nIIndi>1,fCConite,fConite)+"FCL"+ffCntite,"Cntnum_2")  // 29/08/2018 Se condiciona el uso de la variable fConite o fCConite
              aCntnum_2:= Split(DarItem(M_CONTENEDOR,1,fSernum+If(nIIndi>1,fCConite,fConite)+"FCL"+ffCntite,"Cntnum_2+';'+Cntnur"),";")
              For oI:= 1 To 2
                  If !Empty(aCntnum_2[oI])
                     fCntnum_2:= aCntnum_2[oI]; Exit
                  EndIf
              Next

              If !Empty(fCntnum_2)
               *-fCntfal:= If(Empty(fFacfuc),fFacfre,fFacfuc)+1                             // 06/03/25
                 fCntfal:= If(Empty(fFacfuc),If(Empty(fFacfc0),fFacfre,fFacfc0),fFacfuc)+1  // 06/03/25

                 fCnttam:= (M_CONTENEDOR)->Cnttam

                 If Existe(TAB_GENERAL,1,"96"+allTrim(fCntnum_2))  // 29.01.24
                    fCnttam:= If(DarItem(TAB_GENERAL,1,"96"+allTrim(fCntnum_2),"Val(Grlids)") >= 3000,"40","20")
                 EndIf                                             // 29.01.24

                 fTartpo:= (M_CONTENEDOR)->Cnttpo; fCntcne:= (M_CONTENEDOR)->Cntcne
                 fCntdfl:= (M_CONTENEDOR)->Cntdfl; fCntscn:= (M_CONTENEDOR)->Cntscn; fCntimo:= (M_CONTENEDOR)->Cntimo
                 fIngfre:= DarItem(M_INGRESOS,4, fTarnum, 'Ingfre')
                 If cModoFact == '2'
                    nC20 += If(fCnttam == "20", 1, 0)
                    nC40 += If(fCnttam == "40", 1, 0)
                    nCP20+= If(fCnttam+RTrim(fTartpo) == "20P", 1, 0)
                    nCP40+= If(fCnttam+RTrim(fTartpo) == "40P", 1, 0)
                    nC20FR+= If(fCnttam+RTrim(fCntclb) == "20FR", 1, 0)
                    nC40FR+= If(fCnttam+RTrim(fCntclb) == "40FR", 1, 0)
                 EndIf
              EndIf
           EndIf
        EndIf

      *-fCnttdf := If(Empty(fFacfuc),fFacfre,fFacfuc)-fIngfre+1                             // 06/03/25
        fCnttdf := If(Empty(fFacfuc),If(Empty(fFacfc0),fFacfre,fFacfc0),fFacfuc)-fIngfre+1  // 06/03/25

        Select( cFiletmp )
        DbAppend()
        Repl Merite With fMerite, Tarite With fTarite, Tarblt With fTarblt
        Repl Tarclb With fTarclb, Tarclm With fTarclm, Tarbso With fTarbso
        Repl Tarpes With fTarpes, Tartpo With fTartpo, Tardma With fTardma
        Repl Cntnum With fCntnum, Cnttam With fCnttam, Cntclb With fCntclb
        Repl Cntcne With fCntcne, Veichm With fVeichm, Veilla With fVeilla, Cntscn With fCntscn
        Repl Facite With fFacite, Cntdfl With Max(fCntdfl, fCnttdf)
      *-Repl Cntdfr With If(!Empty(fIngfre),Date()-fIngfre+1,0)                             // 06/03/25
        Repl Cntdfr With If(!Empty(fIngfre),If(Empty(fFacfco),Date(),fFacfco)-fIngfre+1,0)  // 06/03/25
        Repl Tarfca With If(Str(fTardfr,4) == Str(fOldtdf+fFactdf,4),"S","")
        Repl Cntnum_2 With fCntnum_2, Cntfal With fCntfal, Cntimo With Cntimo
        DbCommit()
        Select(D_FACTURAS)
        DbSkip()
    Enddo

    DefineBrowse()
Return

*-------------------------------------------------------------------------*
*-                   Calculo de la Descarga y Tracci¢n                   -*
*-------------------------------------------------------------------------*
Procedure CalcDescar()
    Local nArea := Select(), nItems, fTseabs
    Local nMaxPes:= fTrdimp:= 0, oTseclm

    fFactde := fFactvr := nItems := 0; fFacttr := fFacttr_2
    Select( cFiletmp )  ;  nReg := Recno()
    DbGotop()
    While !Eof()
      If Empty( Tarfcd )
        lCntnum_2:= !Empty(Cntnum_2)
        If fContrt == "FCL"  .Or. lCntnum_2             // 21/10/24
      *-If fContrt $ fCnttrt .Or. lCntnum_2             // 21/10/24
           fTrdclm := 'C'+Cnttam;    fCnttam := Cnttam
         *-fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod, 'TrdC'+Cnttam+If(Tartpo <> "P","",Tartpo),"Trdmnd")
           fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC'+Cnttam+If(Tartpo <> "P","",Tartpo),"Trdmnd")
           fFactde += fTrdimp

           _qCnttpo:= Tartpo; _qCntimo:= Cntimo; _qCntclb:= Cntclb
           fTseimp := CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+fCnttam, 'Tseimp',"Tsemnd")
           fFacttr += fTseimp
           fFactvr += DarItem(TAB_GENERAL,1,"64"+If(lCntnum_2,"FCL",fContrt),"Val(Grlids)")
           If lDevCnt
              fFactvr += DarItem(TAB_GENERAL,1,"64"+If(lCntnum_2,"FCL",fContrt)+"V","Val(Grlids)")
           EndIf
        Else
           fTrdclm := If(fContrt != "VEI" .And. Tarclm != "VEI","STO","VEI")
         *-fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod, 'Trd'+fTrdclm,"Trdmnd",If(fTrdclm == "STO",15,11),If(fTrdclm == "STO",10,2))
           fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'Trd'+fTrdclm,"Trdmnd",If(fTrdclm == "STO",15,11),If(fTrdclm == "STO",10,2))
           fFactde += nRound(fTrdimp*(Tarpes/1000), 11,2)
           nMaxPes += Tarpes
           If fContrt # "VEI" // Traccion
            *-fTseimp:= CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+'MS', 'Tseimp',"Tsemnd")

              oTseclm:= If(Tarclm == 'VEI','VE','MS')
              fTseimp:= CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+oTseclm, 'Tseimp',"Tsemnd")

              fTsefrm:= strTran(allTrim((T_TARIFA_SERV)->Tsefrm),CRLF,"")
              fTsefrm:= strTran(fTsefrm,Chr(10),"")
              fTsefrm:= strTran(fTsefrm,Chr(141),"")

              If Empty(fTsefrm)
                 If oTseclm == "VE"
                    fFacttr:= nRound((SumValue("Val('1')"))*fTseimp,11,2)
                 Else
                    fTseabs:= (T_TARIFA_SERV)->Tseabs
                    fFacttr+= nRound(fTseimp*If(fTseabs == "S",1,(Tarpes/1000)), 11,2)
                 EndIf
              Else
                 fFacttr+= &fTsefrm
              EndIf
           EndIf
        EndIf
        nItems ++
      EndIf
      Select( cFiletmp )  ;  DbSkip()
    Enddo

    If fContrt $ "STO.VEI" .and. !Existe(M_DESGLOSE,1,fSernum+fConite)
       If If(fContrt $ "STO",fContvm,fVeivlm) > nRound(nMaxPes/1000,12,3)
          fFactde:= nRound(fTrdimp*If(fContrt $ "STO",fContvm,fVeivlm),11,2)
       EndIf
    EndIf

    If !(fContrt $ "FCL.VEI") .and. !(fFactvr > 0)              // 21/10/24
  *-If !(fContrt $ fCnttrt+".VEI") .and. !(fFactvr > 0)         // 21/10/24
       nVrf:= DarItem(TAB_GENERAL,1,"64STO","Val(Grlids)")
       ImpTvr1:= nRound((nMaxPes/1000)*nVrf,11,2)
       ImpTvr2:= nRound((FTR_VRF*SumValue("Val('1')"))*nVrf,11,2)
       fFactvr:= Max(ImpTvr1,ImpTvr2)
    EndIf

    If !(fFacttr > 0)
       fFactvr:= 0
    Else
     *-If fClicod $ C_TtrAsCnt .and. fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite)  // 29.01.24

       If fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite)                             // 29.01.24
          TtrAsCnt(@fFacttr,@fFactvr)
       EndIf
    EndIf

    If fMinDes == 'S'
       fFactde := If(fFactde<MIN_DESCARGA .And. nItems>0, MIN_DESCARGA, fFactde)
    EndIf
    fFactde := nRound(fFactde, 11,2)
    fFacttr := nRound(fFacttr, 11,2)
    DbGoto( nReg )  ;  Select( nArea )
Return

*-------------------------------------------------------------------------*
*-                   Calculo del Almacenaje                              -*
*-------------------------------------------------------------------------*
Procedure CalcAlmace()
    Local fOrdnum:= "", nArea := Select(), fAuxtdf, nVolfac, fTradco, fAuxtdc
    Local nMaxVol := Max(fContvm, nRound(fContpr/1000,12,3)), lDias := .F.
    Local nMaxPes, lExiste, nNoLig:= 0, aCntalq:= {}
    Local oTarfta

    fFactal := fFactce := fFactga := fFactin:= fFactpm := fFactvm := nItems := 0
    Select( cFiletmp )  ;  nReg := Recno()
    DbGotop()
    lExiste:= (cFiletmp)->(RecC()) <= 0 .and. fFactse > 0
    While !Eof()
       lCntnum_2:= !Empty(Cntnum_2)          // 28-05-2019
       If Empty( Tarfca )
          If Tarbso > 0
             nNoLig++

             If fContrt == "FCL"  .Or. (lCntnum_2 .and. !Existe(TAB_GENERAL,1,"SZ"+fTrfcod)) // 17-07-24  // 21/10/24
                fTratpm := Tartpo  ;  fTratcn := Cnttam
                fTratpc := fTrdclm := 'CNT'   ;  fFactpm += Tarpes
                fTraccn := If(Cntclb == 'RF', 'R', ' ')

                If !Empty(Cntnum_2) .and. Existe(TAB_GENERAL,1,"96"+allTrim(Cntnum_2)) // 07/09/18
                   If (nQ:= aScan(aCntalq,{ |x| x[1]+x[2] == Cnttam+Dtoc(Cntfal)})) > 0
                      aCntalq[nQ][3]+= 1
                   Else
                      aadd(aCntalq,{Cnttam,Dtoc(Cntfal),1})
                   EndIf
                EndIf

             Else
                fTratpm := Tartpo  ;  fTratcn := '  '  ;  fTraccn := ' '
                fTarpes := Tarpes * Tarbso / Tarblt
                nVolfac := nMaxVol*fTarpes/fContpr
                fFactvm += nVolfac ;  fFactpm += fTarpes

                fTratpc := If(fContrt == "VEI" .Or. Tarclm == "VEI", "VEI", "MER")  // 28-08-24

             EndIf

             fAuxtdf := fFactdf  ;  fAuxtdc := fOldtdf+eFactdf
             Select( T_TARIFA_ALMA )
             lExiste:= DbSeek( fTracod+fTratpc+fTratpm+fTratcn+fTraccn )
             If lExiste
                oTratcb:= Tratcb
                uTradls:= Tradls; uTramnd:= Tramnd

                If Val(fConcbr) > 0
                   uTradls:= Val(fConcbr)
                ElseIf !(fComcod $ COM_EXO_DL) .and. (fContrt == "FCL"  .Or. !Empty(fTratcn)) .and. fTratpm <> "P" .and. ;   // 21/10/24
                        fSernum >= SERNUM_DL .and. Str(uTradls,2) <= Str(TRADLS_MAX,2)
                   uTradls:= DLtoCom(uTradls)
                EndIf

                fAuxtdf := If(cModoFact == '1'.And. fAuxtdf+fAuxtdc>uTradls, fAuxtdf,;
                           If(fAuxtdf>uTradls, fAuxtdf-Tradls, 0))
                fTradls := If( fTracod='00', 0, uTradls)

                If cModoFact == '1' .And. fAuxtdf+fAuxtdc > uTradls
                   If fAuxtdc>uTradls
                      fAuxtdc := fAuxtdc-uTradls
                   Else
                      fAuxtdf := fAuxtdf+fAuxtdc - uTradls   ;   fAuxtdc := 0
                   EndIf
                EndIf

                I:= 0  ;  lDias   := If(fAuxtdf > 0, .T., .F.)
                While I<4 .And. fAuxtdf > 0
                   cPad := Str(++I,1)

                   If fAuxtdc > Tradc&cPad
                      fTradco := 0   ;   fAuxtdc -= Tradc&cPad
                   Else
                      fTradco := Tradc&cPad-fAuxtdc  ; fAuxtdc := 0
                      fTradco := If(fAuxtdf>fTradco, fTradco, fAuxtdf)
                      fAuxtdf := If(fAuxtdf>fTradco, fAuxtdf-fTradco, 0)
                   EndIf

                   cFrm:= "Traic"+cPad
                   If uTramnd <> TRF_MND
                      cFrm += If(uTramnd == "D","*","/")+"nCambio"
                   EndIf
                   uTraicPad:= nRound(&cFrm,10,4)

                   If fContrt == "FCL"  .Or. !Empty(fTratcn)     // 21/10/24
                      fFactal+= nRound(uTraicPad * fTradco, 11,2)
                   Else
                      nMaxPes:= nRound(fTarpes/1000,12,3)
                      If fContrt == "STO"
                         nMaxPes:= Max(nVolFac,nMaxPes)
                      EndIf
                      If fTrfs_p > 0 .and. fContrt == "STO"       // Cobro x Rango
                         If Date() > DarLastItem(M_PERIODOS,1,fVolnum,"Facfff")
                            fFactal := NuevoPrdo(fVolnum,nMaxPes); I:= 5
                         EndIf
                      Else
                         fFactal += nRound(uTraicPad * fTradco * If(oTratcb == "D",1,nMaxPes), 11,2)  // 17/07/24 - no se toma en cuenta el peso o volumen
                      EndIf
                   EndIf
                Enddo
             Else
                Error("Tarifa de almacenaje no definida para este tipo de mercaderia")
                Select( nArea ); Return(lExiste)
             EndIf
          EndIf
       ElseIf fContrt == "FCL"  .Or. lCntnum_2    // 21/10/24
          fFactpm += Tarpes
       EndIf

       Select( cFiletmp )
       If Cntclb+Cntcne == 'RFS' .And. Empty(Tarfce) .And. Tarbso > 0
          fFactce += Tar_ELECTRIC * If(Cntdfr>Cntdfl, Cntdfr-Cntdfl, 0)
       EndIf

       DbSkip()
    Enddo

    ** Anular Minimos de almacenaje
    If fMinAlm == 'S'
      fFactal := If(fFactal<Min_ALMACENA .And. lDias, Min_ALMACENA, fFactal)

      If lXVolante .and. Existe(TAB_GENERAL,1,"SY"+fTrfcod) .and. fContrt == "STO"  // 19/06/24 - mdominguez
         oTrfMes:= DarItem(TAB_GENERAL,1,"SY"+fTrfcod,"Val(Grlids)")
         oTarfta:= GetTarfta(fSernum+fConite+fContrt)
       *-oFtr   := (Date()-oTarfta)+1                             // 06/03/25
         oFtr   := (If(Empty(fFacfco),Date(),fFacfco)-oTarfta)+1  // 06/03/25
         oFtr   := ceiling(oFtr/30)
         fFactal:= oTrfMes*oFtr
      EndIf

    EndIf

    If Len(aCntalq) > 0
       ffOrddsv:= DarItem(T_TARIFA_SERV,1,"W"+fTrfcod,"allTrim(Tsedes)")
       fFactse -= DelOTrab(ffOrddsv,"Left(Orddsv,Len(ffOrddsv))")

       For nQ:= 1 To Len(aCntalq)
           ffOrdmnd:= DarItem(T_TARIFA_SERV,1,'W'+fTrfcod+aCntalq[nQ][1],"Tsemnd")
           If ffOrdmnd <> TRF_MND
              ffOrdmnd:= TRF_MND
           EndIf
           ffOrddsv:= allTrim((T_TARIFA_SERV)->Tsedes)
           ffTseclb:= (T_TARIFA_SERV)->Tseclb
           ffOrdsrv:= (T_TARIFA_SERV)->Tsespo
           ffOsfrub:= (T_TARIFA_SERV)->Osfrub
           ffTseimp:= CmbImp(T_TARIFA_SERV,1,'W'+fTrfcod+aCntalq[nQ][1],'Tseimp',"Tsemnd")
         *-nnNumdia:= (Date()-Ctod(aCntalq[nQ][2]))+1                             // 06/03/25
           nnNumdia:= (If(Empty(fFacfco),Date(),fFacfco)-Ctod(aCntalq[nQ][2]))+1  // 06/03/25
           ffOrddsv+= " "+allTrim(Str(aCntalq[nQ][3]))+"X"+aCntalq[nQ][1]+"'"
           ffOrddsv+= " "+allTrim(Str(nnNumdia))+" DIA(S)"
           ffTseimp*= aCntalq[nQ][3]
           ffOrdimp:= nRound(ffTseimp*nnNumdia,11,2)
           ffOrdxml:= Fmto1mp(nnNumdia)+";"+Fmto1mp(ffTseimp)+";"+ffTseclb

           GenOTrab(@fOrdnum,ffOrddsv,ffOrdimp,99,ffOrdmnd,ffOrdxml,ffOrdsrv,ffOsfrub)
           fFactse+= ffOrdimp
       Next
    EndIf

    fFactal := nRound(fFactal, 11,2)
    fFactce := nRound(fFactce, 11,2)
    fFactga := nRound(nGAFact * (fFactde+fFactal+fFactse+fFacttr+fFactce-fFactdc), 11,2)

    If ( nPos := Ascan(TOPE_GA, {|x| x[1] == fClicod}) ) > 0    // 29.05.12
       If fFactga > TOPE_GA[nPos,2]
          fFactga:= TOPE_GA[nPos,2]
       EndIf
    EndIf

    fFactin := nRound(((1+IMP_IGV) * (fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga-fFactdc))*nINFact, 11,2)
    fFactig := nRound(IMP_IGV * (fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga+fFactin-fFactdc), 11,2)
    fFactot := fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga+fFactin+fFactig-fFactdc

    If !lExiste .and. !(nNoLig > 0) .and. fFactpm > 0
       lExiste:= .T.
    EndIf

    DbGoto( nReg )  ;  Select( nArea )
Return(lExiste)

*-------------------------------------------------------------------------*

Procedure DisplFactura()
    Local nFil:= 14, uNavdes := Rtrim(fNavdes)
    Local xNavdes := Padr(uNavdes, 15)
    Local cLabel  := " - "+If(lNoRUC,"Boleta de Venta","Factura        ")
    Local fTrfdes

    If fVolfre < fNET
       fTrfdes := Daritem(cTarifas,1,fTrfcod,'Trfdes')
    Else
       If fComcod > "00"
          fTrfdes:= DarItem(T2_COMISIONES,1,"1"+fComcod,'Left(Comdes,21)')+"-"+fTrfcod
       Else
          fTrfdes:= Daritem(cTarifas,1,fTrfcod,'Trfdes')
       EndIf
    EndIf

    @05, 17 Say fVolnum + If(Empty(fVolite), Space(4), '-'+fVolite)
    @05, 33 Say Left(fTrfdes,24) Color C_Intenso
  *-@05, 69 Say If(Empty(fFacfca), "", fFacfca) Color C_Intenso
    @05, 69 Say If(Empty(fFacfre), "", fFacfre) Color If(Empty(fFacfca),If(!(fFactpr2 > 0),C_INTENSO,"W+/BG"),If(!(fFactpr2 > 0),"RG+/B","RG+/BG"))
    If lXVolante
       @06, 17 Say fFacnum Color C_Intenso
       @06, 28 Say xNavdes + Dtoc(fSerflg)
    Else
       If cModoFact == "1"
          @06, 17 Say fFacnum
          @06, 28 Say "Adicional - " + fAuxfac Color C_Intenso
       Else
          @06, 17 Say fFacnum
          @06, 28 Say xNavdes + Dtoc(fSerflg)
       EndIf
    EndIf
    @06, 71 Say Tran(nCambio, '99.999') Color C_Intenso
    @07, 17 Say If(fFactcc == "A",fAgedes,Left(fClides,40))
    @07, 64 Say If(fFactcc == "A",fAgeruc,fCliruc)

    @08, 09 Say fFacexp
    @08, 24 Say fFacare
    @08, 36 Say fFacdsp
    @08, 43 Say DarItem(T_DESPACHADOR,1,"1"+fAgecod+Left(fFacdsp,4),"Left(Trades,8)")
    @08, 56 Say fFactpg
    @08, 58 Say DarItem(TAB_GENERAL,1,"SQ"+fFactpg,"Left(Grlids,2)")
    @08, 67 Say fSernum+"-"+fConite Color cColor_2

    @09, 09 Say fFacrgp
    @09, 24 Say fFacpol
    @09, 42 Say Left(fFacref,14)
    @09, 64 Say Left(fFacref_2,14)

    @10, 09 Say fFacfnp
    @10, 24 Say fFacfcp
    @10, 42 Say Tran(fFaccif, '99,999,999.999')
    @10, 64 Say Tran(fFactdf+fOldtdf, '99,999') Color C_Intenso
  *-@10, 76 Say Str(fFacpdi,2) Color C_INTENSO
    @10, 75 Say fSsdcod Color C_INTENSO

    @11, 09 Say Tran(fFactpm, '9,999,999.999')  Color C_Intenso
    @11, 24 Say If(!Empty(sPernum),"P-","")+sPernum Color cColor_3
    @11, 42 Say Tran(fFactvm, '999,999.999')    Color C_Intenso
    @11, 64 Say Tran(fFactvr, '9,999,999.99')    Color C_Intenso

    @13, 65 Say Tran(fFactde, '999,999.99')
    @14, 65 Say Tran(fFactal, '999,999.99')
    @15, 53 Say Tran(fFactpd, '999.99')      Color "I"
    @15, 65 Say Tran(fFactdc, '999,999.99')  Color "I"
    @16, 65 Say Tran(fFactse, '999,999.99')
    @17, 65 Say Tran(fFacttr, '999,999.99')
    @18, 65 Say Tran(fFactce, '999,999.99')
    @19, 65 Say Tran(fFactga, '999,999.99')
    @20, 65 Say Tran(fFactin, '999,999.99')
    @21, 63 Say Tran(fFactig, '9,999,999.99') Color C_Intenso
    @22, 63 Say Tran(fFactot, '9,999,999.99') Color C_Intenso
    @13, 03 Say cTitleBw Color C_Intenso
    Select( cFileTmp )
    DbGotop()
    While nFil<=22 .And. !Eof()
       @nFil++, 3 Say &cCadBrow
       DbSkip()
    Enddo
Return

*-------------------------------------------------------------------------*
*-                       Mostrar Importes x Boleta                       -*
*-------------------------------------------------------------------------*
*-Procedure ViewBoleta()
*-   Local _aKey:= {F10,F2,F12,F3,F5}
*-
*-   If lResumen
*-      aadd(_aKey,F11)
*-   EndIf
*-
*-   ActiveKey(_aKey,.F.)
*-   @12, 40 Say "Â" + Padc(" Conceptos x Boleta ",37,"Ä") +"´" Color C_Intenso
*-   @14, 65 Say Tran(fFactal*MASIGV, '999,999.99')
*-   @15, 65 Say Tran(fFactdc*MASIGV, '999,999.99')  Color "I"
*-   @16, 65 Say Tran(fFactse*MASIGV, '999,999.99')
*-   @17, 65 Say Tran(fFacttr*MASIGV, '999,999.99')
*-   @18, 65 Say Tran(fFactce*MASIGV, '999,999.99')
*-   @19, 65 Say Tran(fFactga*MASIGV, '999,999.99')
*-   @20, 65 Say Tran(fFactin*MASIGV, '999,999.99')
*-   @21, 63 Say Tran(fFactig*0, '9,999,999.99') Color C_Intenso
*-   @22, 63 Say Tran(fFactot,   '9,999,999.99') Color C_Intenso
*-   Inkey(0)
*-   @12, 01 Say "Ã" + Padc(" Detalle ",38,"Ä") +"Â" + Padc(" Conceptos x Factura ",37,"Ä") +"´" Color C_Intenso
*-   DisplTotales()
*-   ActiveKey(_aKey)
*-
*-Return

*-------------------------------------------------------------------------*
*-                      Mostrar Chasis del Vehiculo                      -*
*-------------------------------------------------------------------------*
Procedure PrnChasis(cAuxClb)
   Local nArea:= Sele(), fVeichm:= Spac(21)

   If cAuxClb == "VEI"
      Select(Left(cFiletmp,8)); DbGotop()
      fVeichm:= " - "+Veichm
   EndIf
   Sele(nArea)

Return(fVeichm)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ViewDetalle()
   Local Getlist:= {}, cCursor:= SetCursor()
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local n:= nLine:= nLon:= nGoto:= 0, cFiletxt, cBuscar
   Local iVolnum, iVolite, cBuscar2
   Local iFacnfa, iFactpm, iFactdf
   Local iFacmnd, iFacpol, iFacrgp, iFacref, iFacfre
 *-Local iTradls, iFacadc, nn, aaImp, _aKey:= {F7,F9,K_ALT_P,DEL,F5,F3,F12,K_CTRL_F12}
   Local iTradls, iFacadc, nn, aaImp, _aKey:= {F7,F9,K_ALT_P,F5,F3,F12,K_CTRL_F12}
   Local cDocser:= "", cIDFE:= "", ffDoccod:= ""
   Local aaGlo:= {"DESCARGA","ALMACENAJE","SERVICIOS","TRACCION","C.ELECTRIC",;
                  "GASTOS ADM","INT.COMPEN","MANIPULEO",;
                  "LAV SIMPLE","LAV QUIMIC","TRINCAJE"}

   ffDoccod:= If(ffFactip == "J","M",;
              If(ffFactip == "0","4",;
              If(ffFactip == "9","D",ffFactip)))

   FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)

   ShowTecla({"Esc"}, {"Salir"}); fSendto:= " "
   Window(11,16,15,64, " Detalle adjunto ")
   @13,18 Say "Enviar a ¯" Get fSendto In Sendto Show 20
   SetCursor(ON); Read; SetCursor(cCursor)
   If Lastkey() <> ESC
      cChr:= If(fSendto == "2"," ",";")

      If lResumen
         aadd(_aKey,F11)
      EndIf

      ActiveKey(_aKey,.F.)
      Mensaje("Generando Reporte", " Procesando ", C_ACCION)
      Print_On(cFiletxt:= Filetmp())
      If fSendto == "2"
         ?? TypeLet(L_CONDENSADO)
      EndIf
      nLon:= 211+If(fContrt == "VEI",37,If(fContrt == "STO",39,19))
      CabDetalle(++n,nLon,aaGlo,cDocser,cIDFE)

      DbSelect(M_FACTURAS,9)
      DbSeek(fFacnum)
      While fFacnum == Facnfa .and. !eof()
         If Facsit # "0"
            iFacnfa:= Facnum; iFacpol:= Facpol; iFacrgp:= Facrgp; iFacref:= Left(Facref,20)
            iFacmnd:= Facmnd; iFactdf:= Factdf; iVolnum:= Volnum; iVolite:= Volite
            iFactpm:= Factpm; iFacfre:= Facfre; iFacadc:= Facadc

            aaImp:= {}
            RubFactu(aaImp)

            cBuscar := fSernum+fConite+fContrt
            cBuscar2:= fTracod
            DbSelect(D_FACTURAS,1)
            DbSeek(iFacnfa); lPrimero:= .F.
            While iFacnfa == Facnum .and. !Eof()
               cBuscar+= Merite

               ? If(fSendto=="2"," ","")+Str(n++,3)+cChr
               If fContrt == "VEI"
                  DbSelect(M_VEHICULOS,1)
                  DbSeek(cBuscar)
                  ?? If(Empty(Veichr),Veichm,Veichr)+cChr+Tran(iFactpm,'@R 9,999,999.999')
                  cBuscar2+= fContrt+"N"
               ElseIf fContrt == "STO"
                  DbSelect(M_MERCADERIA,1)
                  DbSeek(cBuscar)
                  ?? Left(Merdes,20)+cChr+Tran(iFactpm,'@R 9,999,999.999')
                  cBuscar2+= "MER"+Mertpo
               Else
                  DbSelect(M_CONTENEDOR,1)
                  DbSeek(cBuscar)
                  ?? If(Empty(Cntnur),Cntnum,Cntnur)+cChr+Cnttam
                  cBuscar2+= "CNT"+allTrim(Cnttpo)+Cnttam+If(Cntclb == "RF","R","")
               EndIf

               If !lPrimero
                  lPrimero:= .T.
                  iTradls := DarItem(T_TARIFA_ALMA,1,cBuscar2,"Tradls")
                  If Val(fConcbr) > 0
                     iTradls:= Val(fConcbr)
                  EndIf
                  iFactdf-= iTradls

                  If !Empty(iFacadc)
                     nIndi2   := (M_FACTURAS)->(IndexOrd())
                     nGoto2   := (M_FACTURAS)->(Recno())
                     iFactdf_2:= DarItem(M_FACTURAS,2,iFacadc,"Factdf")-iTradls
                     iFactdf  -= iFactdf_2
                     iFecini  := (M_FACTURAS)->Facfre+iFactdf
                     (M_FACTURAS)->(DbSetOrder(nIndi2))
                     (M_FACTURAS)->(DbGoto(nGoto2))
                  Else
                     iFecini  := fSerfud
                  EndIf

                  ?? cChr+iFacpol+cChr+iFacrgp+cChr+iFacref
                  ?? cChr+iVolnum+If(!Empty(iVolite),"-"+iVolite,Spac( 4))+cChr+iFacnfa+cChr+Dtoc(iFecini)+cChr+Dtoc(iFacfre)+cChr+Tran(iFactdf,'@R 9,999')+cChr+Tran(iTradls,'@R 9,999')+cChr+iFacmnd
                  For nn:= 1 To Len(aaImp)
                      ?? cChr+aaImp[nn]
                  Next
               EndIf

               If fSendto == "2" .and. ++nLine > 48
                  ? PadC("***** Continua *****",nLon)
                  ? ;Eject; nLine:= 0; CabDetalle(++n,nLon,aaGlo,cDocser,cIDFE)
               EndIf

               Select(D_FACTURAS)
               DbSkip()
            End
         EndIf

         If fSendto == "2" .and. ++nLine > 48
            ? PadC("***** Continua *****",nLon)
            ? ;Eject; nLine:= 0; CabDetalle(++n,nLon,aaGlo,cDocser,cIDFE)
         EndIf

         Select(M_FACTURAS)
         DbSkip()
      End
      If fSendto == "2"
         ? Repl('-', nLon)
         ? PadC("***** Fin del Reporte ****", nLon)
         ?? TypeLet(L_CONDENSADO,.F.)
         Eject
         ?? Chr(ESC)+"@"
      EndIf
      Print_Off(); Mensaje()

      If fSendto == "1"
         CreaXls(PATH_XLS,cFileTxt,nLon+20)
      Else
         ViewFile(cFileTxt,nLon+20,05,01,22,78)
      EndIf

      Ferase(cFileTxt)
      ActiveKey(_aKey)
   EndIf
   Window(); Showtecla()

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ActiveKey(aKey,lOn)
   Local x:= 0

   lOn    := If(lOn == NIL,.T.,lOn)
   aSetKey:= If(lOn,aSetKey,Array(Len(aKey)))

   For x:= 1 To Len(aKey)
       If lOn
          SetKey(aKey[x],aSetKey[x])
       Else
          aSetKey[x]:= SetKey(aKey[x],NIL)
       EndIf
   Next

Return
*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CabDetalle(n,nLon,aaGlo,cDocser,cIDFE)
   Local nn, cLine1:= "", cLine2:= "", cLine3:= ""

   If fSendto == "2"
      ? PadR(Rtrim(DS_EMPRESA),33)+Spac(nLon-50)+"PAGINA : "+Str(n,8)
      ? Spac((nLon-17)/2)+"DETALLE ADJUNTO"+Spac(((nLon-17)/2)-15)+"FECHA  : "+Dtoc(Date())
      ? Spac(nLon-17)+"HORA   : "+Time()
      ? "FACTURA : "+TypeLet(L_NEGRITA)+cIDFE+cDocser+"-"+SubS(fFacnum,2)+TypeLet(L_NEGRITA,.F.)+" FUD / F.Vol: "+Dtoc(fSerfud)
      ? "SERVICIO: "+fSernum+"-"+fConite+" BL: "+alltrim(fConhjo)

      If fContrt == "VEI"
         cLine1:= "+---+------------------+-------------"
         cLine2:= "|Ite|      Chasis      |    Peso     "
         cLine3:= "+---+------------------+-------------"
      ElseIf fContrt == "STO"
         cLine1:= "+---+--------------------+-------------"
         cLine2:= "|Ite|     Mercaderia     |    Peso     "
         cLine3:= "+---+--------------------+-------------"
      Else
         cLine1:= "+---+-----------+--"
         cLine2:= "|Ite|Contenedor |Tm"
         cLine3:= "+---+-----------+--"
      EndIf

      cLine1+= "+----------+--+--------------------+------------+--------+--------+--------+-----+-----+-+"
      cLine2+= "|  D.A.M   |Rg|     Referencia     |  Volante   |Parcial |  FIA   |FFA/FEmi|Dia.C|Dia.L|M|"
      cLine3+= "+----------+--+--------------------+------------+--------+--------+--------+-----+-----+-+"

      For nn:= 1 To Len(aaGlo)
          cLine1+= "----------+"
          cLine2+=  PadC(aaGlo[nn],10)+"|"
          cLine3+= "----------+"
      Next

      ? cLine1
      ? cLine2
      ? cLine3
   Else
      ? DS_EMPRESA
      ? "DETALLE ADJUNTO"
      ? "FACTURA;"+cIDFE+cDocser+"-"+SubS(fFacnum,2)+";FUD / F.Vol;"+Dtoc(fSerfud)
      ? "SERVICIO;"+fSernum+"-"+fConite+";BL;"+alltrim(fConhjo)

      If fContrt == "VEI"
         cLine2:= "Ite;Chasis;Peso"
      ElseIf fContrt == "STO"
         cLine2:= "Ite;Mercaderia;Peso"
      Else
         cLine2:= "Ite;Contenedor;Tm"
      EndIf
      cLine2+= ";D.A.M;Rg;Referencia;Volante;Parcial;FIniAlm;FFinAlm/FEmi;Dias Cob;Dias Lib;M"

      For nn:= 1 To Len(aaGlo)
          cLine2+= ";"+aaGlo[nn]
      Next

      ? cLine2
   EndIf

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetDiasL()
   Local nSele:= Sele(), nGoto:= Recno(), nIndi:= IndexOrd()
   Local cBuscar := fSernum+fConite+fContrt
   Local cBuscar2:= fTracod
   Local _Factdf2:= 0, _Auxtdf:= _Factdf:= fFactdf+fOldtdf
   Local _Tradls := 0, _Facclb, _Facadc, _Goto
   Local _Tradc1 := 0, _Factal2:= 0
   Local fConcbr := DarItem(M_TRATOS,1,cBuscar,"Concbr")

   Select(M_FACTURAS)
   _Facadc:= Facadc
   If !Empty(_Facadc)
      _Goto:= Recno()
      _Factdf2:= DarItem(M_FACTURAS,2,_Facadc,"Factdf")
      _Factal2:= (M_FACTURAS)->Factal
      DbGoto(_Goto)
   EndIf

   DbSelect(D_FACTURAS,1)
   If DbSeek(fFacnum)
      cBuscar+= Merite; _Facclb:= Facclb
      If _Facclb == "CTN"
         DbSelect(M_CONTENEDOR,1)
         DbSeek(cBuscar)
         cBuscar2+= "CNT"+allTrim(Cnttpo)+Cnttam+If(Cntclb == "RF","R","")
      ElseIf _Facclb == "VEI"
         DbSelect(M_VEHICULOS,1)
         DbSeek(cBuscar)
         cBuscar2+= _Facclb+"N"
      Else
         DbSelect(M_MERCADERIA,1)
         DbSeek(cBuscar)
         cBuscar2+= "MER"+Mertpo
      EndIf
      _Tradls:= DarItem(T_TARIFA_ALMA,1,cBuscar2,"Tradls")
      _Tradc1:= (T_TARIFA_ALMA)->Tradc1

      If Val(fConcbr) > 0
         _Tradls:= Val(fConcbr)
      EndIf

      _Factdf-= _Factdf2
      If _Factdf2 < _Tradls
         _Factdf-= Abs(_Factdf2-_Tradls)
      EndIf
   EndIf

   If allTrim(Str(_Tradc1,3)) == "1"
      _Tradls:= 0
      If !(_Factal2 > 0)
         _Factdf:= _Auxtdf
      EndIf
   EndIf

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return({_Factdf,_Tradls})

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetFacT(_Facnfa)
   Local nSele:= Sele(), nIndi:= (M_FACTURAS)->(IndexOrd())
   Local nGoto:= (M_FACTURAS)->(Recno())
   Local aFactura:= {}

   DbSelect(M_FACTURAS,9)
   DbSeek(_Facnfa)
   While _Facnfa == Facnfa .and. !eof()
      aadd(aFactura,Facnum)
      DbSkip()
   End
   DbSelect(M_FACTURAS,nIndi)
   DbGoto(nGoto)

   Select(nSele)

Return(aFactura)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetNuevoCif(fFaccif,fPernum)
   Local nSele:= Select()

   DbSelect(M_RETIROS,3)
   DbSeek(fPernum)
   DbEval({|| fFaccif -= If(Retsit == "S",Retcif,0)},,;
          {|| fPernum == Pernum },,,.T.)
   Select(nSele)

Return(fFaccif)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
*-Procedure GenAutFac()
*-   Local lOkey:= .F.
*-
*-   If (lOkey:= ChkTa14Vol(2))
*-      If lPrimero
*-         cFiletmp := Left(FileTmp("DBF"), 8)
*-         DbCreate(cFiletmp, aStr)
*-         If !NetUse(cFiletmp,, .F.)
*-            Return
*-         EndIf
*-         lPrimero := .F.
*-      EndIf
*-      ( cFiletmp )->( __DbZap() )
*-
*-      CargaXVolante()
*-      If cModoFact != '2' .And. Empty( fConfcd )
*-         CalcDescar()
*-      ElseIf cModoFact == '1'
*-         CalcAlmace()
*-      EndIf
*-      ProTa14()
*-   EndIf
*-
*-Return(lOkey)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure BuscaVei(dVeichr)
   Local nSele:= Select(), lReturn:= .F.

   IndIng:= (M_INGRESOS )->(IndexOrd())
   IndVei:= (M_VEHICULOS)->(IndexOrd())
   IndTra:= (M_TRATOS   )->(IndexOrd())

   dSernum:= dConite:= dContrt:= ""
   DbSelect(M_INGRESOS,9)
   If DbSeek(dVeichr)
      dSernum:= Sernum
      DbSelect(M_VEHICULOS,3)
      If DbSeek(dSernum+dVeichr)
         dConite:= Conite; dContrt:= Contrt; fVolite:= PadL(Val(Veiite),3,"0")
         DbSelect(M_TRATOS,1)
         If DbSeek(dSernum+dConite+dContrt)
            fVolnum:= Volnum; lReturn:= .T.
         EndIf
      EndIf
   EndIf

   DbSelect(M_INGRESOS ,IndIng)
   DbSelect(M_VEHICULOS,IndVei)
   DbSelect(M_TRATOS   ,IndTra)

   Select(nSele)

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Graba(lPrn)
   Local gFacpdi:= fFacpdi; gSsdcod:= fSsdcod

   lPrn  := If(lPrn == NIL,.T.,lPrn)

   If fClicod $ Aux_PAGO

      uFactal:= If(!lPreLiq,fFactal,0)
      uFactdc:= If(!lPreLiq,fFactdc,0)
      uFacttr:= If(!lPreLiq,fFacttr,0)
      uFactvr:= If(!lPreLiq,fFactvr,0)

      fFactse_2:= If(!lPreLiq,fFactse_2,0)

      If (fFactde+fFactce+fFactin+(fFactse-fFactse_2)) > 0 .Or.;  // 09/08/12
         !(((fFactal-fFactdc)+fFacttr+fFactse_2) > 0)             // 09/08/12

         fClifac:= fAgecod                                          // 11-08-2016
         If !lPreLiq
            fFactal:= fFactdc:= fFacttr:= fFactvr:= 0
            fFactse:= fFactse-fFactse_2
         EndIf

         fFactga:= nRound(nGAFact * (fFactde+fFactal+fFactse+If(!lPreLiq,uFacttr,fFacttr)+fFactce-fFactdc), 11,2)           // 08/05/24
         fFactig:= nRound(IMP_IGV * (fFactde+fFactal+fFactse+If(!lPreLiq,0,fFacttr)+fFactce+fFactga+fFactin-fFactdc), 11,2) // 08/05/24
         fFactot:= fFactde+fFactal+fFactse+If(!lPreLiq,0,fFacttr)+fFactce+fFactga+fFactin+fFactig-fFactdc                   // 08/05/24

         ChkDetIgv(DET_IGV)

         lOrden_Trab:= If(!lPreLiq,"Ordgnp <> 'S'",".T.")
         lAlt    := If( lXVolante, GrabaXVolante(), GrabaXFactura() )
         If Left(fFacnum,1) == "X"
            MultiBox("Pre-Liquidacion Generada "+fFacnum,;
                     " Mensaje ", { " Ok "}, C_Tabla)
            If(lPrn,PrnFactura(),)
         ElseIf Left(fFacnum,1) <> "Z"
            If(lPrn,PrnFactura(),)
         Else
            MultiBox("Referencia de factura Generado "+fFacnum,;
                     " Mensaje ", { " Ok "}, C_Tabla)
         EndIf
         fFacnfa_2:= fFacnum
      EndIf

      If uFactal-uFactdc > 0 .Or. (fContrt <> "STO" .and. fFactse_2 > 0)
         ImpToCero()

         fClifac := If(fContrt == "STO",fClicod,fAgecod)
         fFactal:= uFactal; fFactdc:= uFactdc; fFacpdi:= gFacpdi
         fSsdcod:= gSsdcod
         fFactse:= If(fContrt == "STO",fFactse,fFactse_2)
         fFactga:= nRound(nGAFact * (fFactal+fFactse-fFactdc), 11,2)             // 09/08/12
         fFactig:= nRound(IMP_IGV * (fFactal+fFactse+fFactga-fFactdc), 11,2)
         fFactot:= fFactal+fFactse+fFactga+fFactig-fFactdc

         If fContrt <> "STO"  // Facturar al agente
            ChkDetIgv(DET_IGV)
         Else
            fFacpdi:= fFacret:= 0; fSsdcod:= Spac( 3)
         EndIf

         lOrden_Trab:= If(fContrt == "STO",".F.","Ordgnp == 'S'"); lTarja:= .F.
         lPG_ALM:= If(fContrt == "STO",.T.,lPG_ALM)
         lPG_GNP:= If(fContrt <> "STO" .and. fFactse > 0,.T.,lPG_GNP)

         If( lXVolante, GrabaXVolante(), GrabaXFactura() )
         If(lPrn,PrnFactura(),)
         fFacnfa_2:= If(Empty(fFacnfa_2),fFacnum,fFacnfa_2)
      EndIf

      If fContrt == "STO" .and. fFactse_2 > 0
         ImpToCero()
         fClifac:= fAgecod
         fFactse:= fFactse_2; fFacpdi:= gFacpdi; fSsdcod:= gSsdcod
         fFactga:= nRound(nGAFact * fFactse, 11,2) // 09/08/12
         fFactig:= nRound(IMP_IGV * (fFactga+fFactse), 11,2)
         fFactot:= fFactse+fFactga+fFactig

         ChkDetIgv(DET_IGV)

         lOrden_Trab:= "Ordgnp == 'S'"
         lPG_GNP:= .T.; lTarja:= .F.

         If( lXVolante, GrabaXVolante(), GrabaXFactura() )
         If(lPrn,PrnFactura(),)
         fFacnfa_2:= If(Empty(fFacnfa_2),fFacnum,fFacnfa_2)
      EndIf

      If uFacttr > 0
         fClifac:= fAgecod
         lTarja:= .F.

         FacXttr(".F.",lPrn)
      EndIf
   Else
      fFacret:= uFacttr:= uFactvr:= 0

      If !lPreLiq
         uFactse:= ExcOrdTrab(DarItem(T_TARIFA_SERV,1,'L09',"Tsedes"))
         uFactse+= ExcOrdTrab(DarItem(T_TARIFA_SERV,1,'L60',"Tsedes"))
      Else
         uFactse:= 0
      EndIf

      If fFacttr > 0 .Or. uFactse > 0
         If !lPreLiq
            uFacttr:= fFacttr; uFactvr:= fFactvr
            fFacttr:= fFactvr:= 0; fFactse-= uFactse
         EndIf

         fFactig:= nRound(IMP_IGV * (fFactde+fFactal+fFactse+If(!lPreLiq,0,fFacttr)+fFactce+fFactga+fFactin-fFactdc), 11,2)
         fFactot:= fFactde+fFactal+fFactse+If(!lPreLiq,0,fFacttr)+fFactce+fFactga+fFactin+fFactig-fFactdc
         lOrden_Trab:= ".T."
      EndIf

      ChkDetIgv(DET_IGV)

      lAlt := If( lXVolante, GrabaXVolante(), GrabaXFactura() )
      If Left(fFacnum,1) == "X"
         MultiBox("Pre-Liquidacion Generada "+fFacnum,;
                  " Mensaje ", { " Ok "}, C_Tabla)
         If(lPrn,PrnFactura(),)
      ElseIf Left(fFacnum,1) <> "Z"
         If(lPrn,PrnFactura(),)
      Else
         ffFactip:= Left(fFacnum,1)
         MultiBox("Referencia de factura Generado "+fFacnum,;
                  " Mensaje ", { " Ok "}, C_Tabla)
      EndIf

      If uFacttr+uFactse > 0
         FacXttr(".T.",lPrn)
      EndIf

   EndIf
   lSeguir := .F.

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
*-Procedure Limpia()
*-   fFacrgp:= fFacpol:= fFacref:= fFacref_2:= ""; fFacvgn:= " "
*-   fFacfnp:= ffacfcp:= Ctod(''); fFaccif:= 0
*-Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ImpErr(aVeikO)
   Local cColor:= SetColor()

   Window(10,05,20,75," Errores en "+fOrdnum+" ",C_INTENSO)
   ShowTecla({"Esc"},{"Salir"})
   SetColor(C_NORMAL)
   Achoice(11,06,19,74,aVeikO,,"CtrImpErr",1)
   Window(); ShowTecla()
   SetColor(cColor)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function CtrImpErr(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2

   If nModo == 1
      Keyb Chr(PGDN)
   ElseIf nModo == 2
      Keyb Chr(PGUP)
   Else
      If nKey == ESC
         nReturn:= 0
      EndIf
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ResumenPS()
   Local cFiletxt, lPrimero:= .F., nPag:= nIte:= nLin:= 0, nLon:= 78
   Local bSet:= SetKey(F11,NIL), nSele:= Select()

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   Print_On(cFiletxt:= Filetmp())
   DbSelect(M_FACTURAS,9)
   DbSeek(fFacnum)
   While fFacnum == Facnfa .and. !eof()
      If Facsit # "0"
         If !lPrimero
            CabResumenPS(++nPag,nLon); lPrimero:= .T.
         EndIf
         ? " "+Str(++nIte,3)+" "+Pernum+" "+Dtoc(Perfre)+;
           " "+DarItem(M_VEHICULOS,1,Sernum+Conite+Contrt+Str(Val(Volite),3),"Veichr")+;
           " "+Tran(DarItem(M_TARJAS,1,Sernum+Conite+Contrt+Str(Val(Volite),3),"Tarpes"),'@R 9,999,999.999')+;
           " "+Facnum+" "+Volnum+"-"+Volite
      EndIf

      If ++nLin > 48
         ? PadC("***** Continua *****",nLon)
         ? ;Eject; nLin:= 0; CabResumenPS(++nPag,nLon)
      EndIf

      DbSkip()
   End

   ? Repl('-', nLon)
   ?; ?; ?; ?; ?; ?; ?; ?
   ?? TypeLet(L_NEGRITA)
   ? Spac( 5)+Repl("-",26)+Spac(16)+Repl("-",26)
   ? Spac( 5)+PadC("Entrega conforme",26)+Spac(16)+PadC("Recibe conforme",26)
   ?; ?
   ? Spac(37)+"Nombre   : "
   ? Spac(37)+"Documento: "
   ?? typeLet(L_NEGRITA,.F.)
   Eject
   ?? Chr(ESC)+"@"
   Print_Off(); Mensaje()
   ViewFile(cFiletxt,nLon+20,05,01,22,78)
   Ferase(cFiletxt)
   SetKey(F11,bSet)
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CabResumenPS(nPag,nLon)
   Local dSernma, dSerflg, dSernav

   dSernma:= DarItem(M_SERVICIO,1,Sernum,"Sernma")
   dSerflg:= (M_SERVICIO)->(Dtoc(Serflg))
   dSernav:= (M_SERVICIO)->Sernav

   ?; ?; ?; ?
   ? PadR(DS_EMPRESA,35," ")+Spac(28)+"PAGINA:"+Str(nPag,8)
   ? Spac(63)+"FECHA :"+Dtoc(Date())
   ? TypeLet(L_NEGRITA)+Spac(24)+"RESUMEN DE PERMISOS DE SALIDA"+TypeLet(L_NEGRITA,.F.)+Spac(10)+"HORA  :"+Time()
   ? Spac(30)+TypeLet(L_NEGRITA)+"( DAM - "+Facpol+" )"+TypeLet(L_NEGRITA,.F.); ?
   ? "Agente  : "+Agecod+" - "+DarItem(T_AGENCIAS,1,Agecod,"Left(Agedes,25)")
   ?? Spac( 3)+"Factura: "+fFacnum
   ? "Manif.  : "+dSernma+" - "+dSerflg
   ?? Spac(14)+"Vapor  : "+DarItem(TAB_GENERAL,1, '03'+dSernav, 'Grlids')
   ? "Conocim.: "+DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conhjo")+Spac(10)+"Orden  : "+Facref
   ?"+---+--------+--------+------------------+-------------+--------+------------+"
   ?"|Ite|Permiso |Emision |      Chasis      |Peso Retirado| Refer. |  Volante   |"
   ?"+---+--------+--------+------------------+-------------+--------+------------+"

Return

*----------------------------------------------------------------------------*
*-                                                                           *
*-                                                                           *
*----------------------------------------------------------------------------*
Procedure VerProxCobAlm()
   Local cBuscar, uClides, uSerfud, uSernum, uVolnum
   Local uMertpo, uTracod, uTradls, nSele:= Sele(), u
   Priva aXCob:= {}

   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   DbSelect(M_PERIODOS,1)
   DbGotop()
   While !Eof()
      EndSeek(Volnum)
      cBuscar:= DarItem(M_TRATOS,3,Volnum,"Sernum+Conite+Contrt")
      uClides:= DarItem(M_CLIENTES,1,DarItem(M_VOLANTES,1,Volnum,"Clicod"),"Left(Clides,30)")
      If DarItem(M_TARJAS,1,cBuscar,"Tarblt-Tarcrf") > 0
         aadd(aXCob,Dtos(Facfff+1)+";"+cBuscar+";"+uClides+";"+Dtoc(Facfff+1)+";"+Volnum+";"+Facnum)
      EndIf
      DbSkip()
   End

   DbSelect(M_SERVICIO,4)
   DbGoBottom()
   While Serfud > Date()-60
      uSerfud:= Serfud; uSernum:= Sernum
      DbSelect(M_TRATOS,1)
      DbSeek(uSernum)
      While uSernum == Sernum .and. !eof()
         If Contrt == "STO"
            cBuscar:= Sernum+Conite
            uVolnum:= Volnum
            uClides:= DarItem(M_CLIENTES,1,DarItem(M_VOLANTES,1,Volnum,"Clicod"),"Left(Clides,30)")
            If DarItem(T2_TARIFAS,1,DarItem(M_CONOCIMIENTO,1,cBuscar,"Trfcod"),"Val(Trfs_p)") > 0 .and.;
               DarItem(M_TARJAS,1,cBuscar+Contrt,"Tarblt-Tarcrf") > 0 .and. !Existe(M_PERIODOS,1,uVolnum)
               uMertpo:= DarItem(M_MERCADERIA,1,cBuscar+Contrt,"Mertpo")
               uTracod:= (T2_TARIFAS)->Tracod
               uTradls:= DarItem(T_TARIFA_ALMA,1,uTracod+"MER"+uMertpo,"Tradls")
               aadd(aXCob,Dtos(uSerfud+uTradls)+";"+cBuscar+Contrt+";"+uClides+";"+Dtoc(uSerfud+uTradls)+";"+uVolnum)
            EndIf
         EndIf
         DbSkip()
      End
      Select(M_SERVICIO)
      DbSkip(-1)
   End
   Select(nSele)
   Mensaje()

   x:= Len(aXCob)
   If x > 0
      aTmp:= aXCob; aXCob:= {}
      aSort(aTmp)
      For u:= Len(aTmp) To 1 Step -1
          aadd(aXCob,SubS(aTmp[u],10))
      Next

      Window(07,03,21,75," Proximos Periodos a Facturar ")
      @08,04 Say "  Servicio               Cliente             Proxima  Volante  Factura" Color C_INTENSO
      Showtecla({"Esc"},{"Salir"})
      aChoice(09,04,20,74,aXCob,,"uNavigate",x)
      Window(); Showtecla()
   EndIf

Return
*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Function uNavigate(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2

   If nModo == 1                             //*------->  Top
      nPos:= Len(aXCob)
   ElseIf nModo == 2                         //*------->  Bottom
      nPos:= 1
   Else
      If nKey == ESC
         nReturn:= 0
      EndIf
   EndIf
Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GrabaPeriodo(fFacnum)
   Select(M_PERIODOS)
   If RecordAdd()
      Repl Volnum with fVolnum, Facnum with fFacnum
      Repl Facfif with fFacfif, Facfff with fFacfff
      Repl Facprd with fFacprd, Imgflg with Flag(Imgflg)
      DbCommit(); DbUnlock()
   EndIf
Return

*----------------------------------------------------------------------------*
*- Se reubico en tafu - 16-08-24                                            -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure DLtoCom(uTradls)
*-   Local fFecini:= fSerfud-RNG_DIAS_DL
*-   Local fFecfin:= fSerfud, nSele:= Sele(), nCnt:= 0
*-   Local nIndi  := (M_CONOCIMIENTO)->(IndexOrd()), nGoto  := (M_CONOCIMIENTO)->(Recno())
*-   Local nIndi2 := (M_INGRESOS)->(IndexOrd())    , nGoto2 := (M_INGRESOS)->(Recno())
*-   Local nIndi3 := (M_TRATOS)->(IndexOrd())      , nGoto3 := (M_TRATOS)->(Recno())
*-
*-   DbSelect(M_INGRESOS,3)
*-   DbSeek(Dtos(fFecini),.T.)
*-   While Dtos(Ingfre) <= Dtos(fFecfin) .and. !eof()
*-      If !Empty(Cntnur) .and. DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Comcod") == fComcod
*-         nCnt+= 1
*-      EndIf
*-      DbSkip()
*-   End
*-
*-   If nRound((nCnt/NUM_MES_DL),5,0) >= nRound(MIN_CTN_DL,5,0)
*-      uTradls+= ADD_DIAS_DL
*-      DbSelect(M_TRATOS,1)
*-      If DbSeek(fSernum+fConite+fContrt) .and. Recordlock()
*-         Repl Concbr with Str(uTradls,3)
*-         DbCommit(); DbUnlock()
*-      EndIf
*-   EndIf
*-
*-   DbSelect(M_CONOCIMIENTO,nIndi ); DbGoto(nGoto)
*-   DbSelect(M_INGRESOS    ,nIndi2); DbGoto(nGoto2)
*-   DbSelect(M_TRATOS      ,nIndi3); DbGoto(nGoto3)
*-   Select(nSele)
*-
*-Return(uTradls)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure DelPeriodo()
*-   Local nSele:= Sele()
*-
*-   DbSelect(M_PERIODOS,1)
*-   If DbSeek(fVolnum+fFacnum) .and. Recordlock()
*-      Repl Imgflg With Flag(Imgflg,.F.)
*-      DbCommit(); Dbdelete(); DbUnlock()
*-   EndIf
*-   Select(nSele)
*-
*-Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure VerFacNoPrn()
   Local cBuscar:= "1"+Chr(0)+"1"
   Local nSele:= Sele()
   Priva aXCob:= {}

   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   DbSelect(M_FACTURAS,11)
   DbSeek(cBuscar)
   While cBuscar == Facsit+Facprn+If(Factip $ "FA","1","0") .and. !eof()
      uClides:= DarItem(M_CLIENTES,1,Clicod,"Left(Clides,40)")
      aadd(aXCob,Facnum+";"+Dtoc(Facfre)+";"+Factip+";"+uClides+";"+Pernum)
      DbSkip()
   End
   Mensaje()

   x:= Len(aXCob)
   If x > 0
      Window(07,03,21,75," Facturas No Impresas ")
      @08,04 Say "Factura   Fecha   T                 Cliente                  Permiso"  Color C_INTENSO
      Showtecla({"Esc"},{"Salir"})
      aChoice(09,04,20,74,aXCob,,"uNavigate",x)
      Window(); Showtecla()
   EndIf
   Select(nSele)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure OrdTrabCnt(lC_OrdAsCnt)
   Local n:= 0, nSele:= Sele()
   Local fOrdnum:= "", aAux, f, cCondi , aCnts:= {}
   Local fOrddsv, fOrdmnd, aTar := {}, aTarX, nTar
   Local fTsefrm, fTseimp, fTsetip:= "L" // Loop
   Local fOsfrub, nSkip, fOsfzip, cCodi, cCnd, cZip, cDes
 *-Local oGoto:= (cFiletmp)->(Recno())

   DbSelect(T_TARIFA_SERV,1)
   DbSeek(fTsetip)
   While fTsetip == Tsetip .and. !eof()
      If If(Upper("fSerori") $ Upper(Rtrim(Tsecnd)),!lC_OrdAsCnt,.T.)
         nSkip:= 0; cCodi:= ""; cCnd:= ""; cZip:= ""; cDes:= ""
         fTseimp:= CmbImp(T_TARIFA_SERV,1,fTsetip+Tsecod,"Tseimp","Tsemnd",,,@nSkip,@cCodi,@cCnd,@cZip,@cDes)
         fOrdmnd:= Tsemnd

         If fTseimp > 0
            If fOrdmnd <> TRF_MND
               fOrdmnd:= TRF_MND
            EndIf
          *-cCad:= Tsecod+";"+Str(fTseimp,8,2)+";"+If(!Empty(cCnd),cCnd,Rtrim(Tsecnd))+";"+Upper(Rtrim(Tsedes)+";"+fOrdmnd)
            cCad:= Tsecod+";"+Str(fTseimp,8,2)+";"+If(!Empty(cCnd),cCnd,Rtrim(Tsecnd))+";"+Upper(Rtrim(if(nSkip>0,cDes,tseDes))+";"+fOrdmnd)
            If !lDevCnt
               lDevCnt:= Tsecod $ "09.60"
            EndIf
          *-aadd(aTar,cCad+";"+If(lDevCnt,"1","0"))
          *-aadd(aTar,cCad+";"+If(Tsecod $ "09.60","1","0")+";"+Osfrub)  // 12-08-24
          *-aadd(aTar,cCad+";"+If(Tsecod $ "09.60","1","0")+";"+Osfrub+";"+If(Tsezip=="S",Tsetip+Tsecod+Tsecnt,Spac(5)))  // 12-08-24
          *-aadd(aTar,cCad+";"+If(Tsecod $ "09.60","1","0")+";"+Osfrub+";"+If(Tsezip=="S",cCodi,Spac(5)))  // 03-09-24
            aadd(aTar,cCad+";"+If(Tsecod $ "09.60","1","0")+";"+Osfrub+";"+If(cZip == "S",cCodi,Spac(5)))  // 06-09-24
         EndIf
      EndIf
      DbSkip(If(nSkip>0,nSkip,1))
   End

   For n:= 1 To Len(aTar)
       aTarX  := Split(aTar[n],";")
       nTar   := Val(aTarX[2])
       cCondi := aTarX[3]; aCnts:= {}
       fOrddsv:= aTarX[4]
       fOrdmnd:= aTarX[5]
       fOsfrub:= aTarX[7]
       fOsfzip:= aTarX[8]

     *-DelOTrab(fOrddsv,"allTrim(Orddsv)")
       DelOTrab(fOrddsv+'O',"allTrim(Orddsv)+Ordsrv")

       DbSelect(M_CONTENEDOR,1)
       DbSeek(fSernum+fConite)
       While fSernum+fConite == Sernum+Conite .and. !eof()
          ffTarfcd:= DarItem(M_TARJAS,1,fSernum+fConite+Contrt+Cntite,"Tarfcd")
          If &cCondi .and.;
             (Empty(ffTarfcd) .Or. (aTarX[6] == "1".and. Existe(M_DESGLOSE,2,fSernum+fConite+Cntite)) .Or.;
             (fContrt == "STO" .and. !Empty(Cntnum_2)) .Or.;
             (Existe(M_DESGLOSE,2,fSernum+fConite+Cntite)))                             // 29.01.24
           *-(fClicod $ C_DesAsCnt .and. Existe(M_DESGLOSE,2,fSernum+fConite+Cntite)))  // 29.01.24
             aadd(aCnts,Cntnur+";"+Cnttam)
          EndIf
          DbSkip()
       End

       If Len(aCnts) > 0 .and. nTar > 0
        *-ffOrdxml:= Fmto1mp(Len(aCnts))+";"+Fmto1mp(nTar)+";NIU" // Cambio solicitado por CTB (galvarez) 14/11/17
          ffOrdxml:= Fmto1mp(Len(aCnts))+";"+Fmto1mp(nTar)+";ZZ"  // Cambio solicitado por CTB (galvarez) 12/04/19
          GenOTrab(@fOrdnum,fOrddsv,nTar*Len(aCnts),n,fOrdmnd,ffOrdxml,,fOsfrub,fOsfzip)

          Select(D_ORDEN_TRAB)
          For f:= 1 To Len(aCnts)
              aAux:= Split(aCnts[f],";")
              If Recordadd()
                 Repl Ordnum With fOrdnum, Ordite With Str(f,3)
                 Repl Cntnum With aAux[1], Cnttam With aAux[2]
                 Repl Imgflg With Flag(Imgflg,.T.)
                 DbCommit(); DbUnlock()
              EndIf
          Next
       EndIf
   Next
   Select(nSele)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ImpToCero()
   fFactse:= fFactde:= fFactpd:= fFactdc:= 0
   fFactce:= fFactga:= fFactin:= fFactig:= fFacret:= 0
   fFactal:= fFacttr:= fFactvr:= 0
Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure FacXttr(cCondi,lPrn)

   ImpToCero(); CmbOrdsit()
   fFacpdi:= DET_PDI; fSsdcod:= "027"
   fFacttr:= uFacttr; fFactvr:= uFactvr; fFactse:= uFactse
   fFactig:= nRound(IMP_IGV * (fFacttr+fFactse), 11,2)
   fFactot:= fFacttr+fFactse+fFactig

   ChkDetIgv(DET_MTC)

   lOrden_Trab:= cCondi
   GrabaXVolante()
   If(lPrn,PrnFactura(),)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GNPImp(fFacnum)
   Local nSele:= Sele(), fOrdimp:= 0

   DbSelect(M_ORDEN_TRAB,4)
   DbSeek(fFacnum)
   While fFacnum == Facnum .and. !eof()
      If Ordgnp == "S"
         cFrm:= "Ordimp"
         If Ordmnd <> TRF_MND
            cFrm += If(Ordmnd == "D","*","/")+"nCambio"
         EndIf
         fOrdimp += nRound(&cFrm,11,2)
      EndIf
      DbSkip()
   End
   Select(nSele)

Return(fOrdimp)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure TtrAsCnt(fFacttr,fFactvr)
   Local nSele:= Sele(), nGoto:= Recno(), nIndi:= IndexOrd()
   Local oCnttam, oContrt:= "FCL", oTseimp:= 0

 *-fFacttr:= fFactvr:= 0 // 13/02/18
   fFacttr:= 0
   DbSelect(M_DESGLOSE,1)
   DbSeek(fSernum+fConite)
   While fSernum+fConite == Sernum+Conite .and. !eof()
      oCnttam:= DarItem(M_CONTENEDOR,1,fSernum+fConite+oContrt+Cntite,"Cnttam")

      _qCnttpo:= (M_CONTENEDOR)->Cnttpo; _qCntimo:= (M_CONTENEDOR)->Cntimo
      _qCntclb:= (M_CONTENEDOR)->Cntclb
      oTseimp := CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+oCnttam, 'Tseimp',"Tsemnd")
      fFacttr += oTseimp

    *-fFactvr+= DarItem(TAB_GENERAL,1,"64"+oContrt,"Val(Grlids)")        // 13/02/18
    *-If lDevCnt                                                         // 13/02/18
    *-   fFactvr+= DarItem(TAB_GENERAL,1,"64"+oContrt+"V","Val(Grlids)") // 13/02/18
    *-EndIf                                                              // 13/02/18
      DbSkip()
   End

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ExcOrdtrab(fOrddsv)
   Local fOrdimp:= 0, nSele:= Sele(), aGoto:= {}
   Local i:= 0

   DbSelect( M_ORDEN_TRAB, 7 )
   If DbSeek('0P'+fVolnum+fVolite)
      While '0P'+fVolnum+fVolite == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .And. !Eof()
         If allTrim(fOrddsv) == allTrim(Orddsv)
            aadd(aGoto,Recno())
            fOrdimp+= Ordimp
         EndIf
         DbSkip()
      End

      For i:= 1 To Len(aGoto)
          DbGoto(aGoto[i])
          If Recordlock()
             Repl Ordsit With CD_USUARIO
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf
      Next
   EndIf
   Select(nSele)

Return(fOrdimp)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CmbOrdsit()
   Local nSele:= Sele()

   DbSelect( M_ORDEN_TRAB, 2 )
   While DbSeek(CD_USUARIO+fVolnum+fVolite) .and. Recordlock()
      Repl Ordsit With "P", Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()
   End
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function Bloqueo( Pernum1 )
   LOCAL lOkey := .T.
   Private _SerNum, _ConIte, _ConIsa, _ConInf, _ConNav, _ConDua
 *-_SerNum = DarItem(M_FACTURAS, 4, Pernum1, 'SerNum')        // 21-10-25
   _SerNum = DarLastItem(M_FACTURAS, 4, Pernum1, 'SerNum')    // 21-10-25
   _ConIte = (M_FACTURAS)->(ConIte)
   _ConIsa = DarItem(M_CONOCIMIENTO, 1, _SerNum+_ConIte, 'ConIsa')
   _ConInf = (M_CONOCIMIENTO)->(ConInf)
   _ConNav = (M_CONOCIMIENTO)->(ConNav)
   _ConDua = (M_CONOCIMIENTO)->(ConDua)
   If _Conisa == "S"
      Error("Mercaderia con Inspecci¢n Sanitaria") ;lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Coninf == "S"
      Error("Mercaderia con Bloqueo INFA")         ;lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Connav == "S"
      Error("Mercaderia con Bloqueo de la Naviera");lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Condua == "S"
      Error("Mercaderia con Bloqueo x DAM")        ;lOkey := .F.   // 03.Dic.10  CCHT
   EndIf
Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ImpPermiso( Pernum1 )
    Local nItems := 0, cFileTxt := FileTmp(), nArea := Select()
    Local nTbultos := 0, aMarca:= { "", "", "" }, I
    Local jn:= jx:= 0, cHtml:= "", cDHtml:= ""
    Local nIndi_2:= (M_FACTURAS)->(IndexOrd()), nGoto_2:= (M_FACTURAS)->(Recno())
  *-Local _aKey:= {F7,F9,DEL,K_ALT_P,F5,F3,F12,K_CTRL_F12}, cNbsp:= "&nbsp"
    Local _aKey:= {F7,F9,K_ALT_P,F5,F3,F12,K_CTRL_F12}, cNbsp:= "&nbsp"
    Local cDocser, cIDFE, ffDoccod, cFacnum
    Priva ffPerfre, ffPerhor

    If lResumen
       aadd(_aKey,F11)
    EndIf

    cHtml:= Memoread(PATH_PTL+"PermiImC.htm")

    ActiveKey(_aKey,.F.)
    DbSelect(M_FACTURAS,4)
  *-DbSeek( Pernum1 )  ;  ffFactpm := Factpm  ;  ffFacfre := Facfre    // 21-10-25
    EndSeek( Pernum1 )  ;  ffFactpm := Factpm  ;  ffFacfre := Facfre   // 21-10-25
    ffFacfca := Facfca  ;  ffFacpol := Facpol  ;  ffFacfnp := Facfnp
    ffFacfcp := facfcp  ;  ffSernum := Sernum  ;  ffConite := Conite
    ffContrt := Contrt  ;  ffVolnum := Volnum  ;  ffVolite := Volite
    ffAgecod := Agecod  ;  ffPernum := Pernum  ;  ffFacnum := Facnum
    ffVolfre := DarItem(M_VOLANTES, 1, ffVolnum+allTrim(ffVolite), 'Volfre')
    ffPerfre := Perfre  ;  ffPerhor := Perhor  ;  ffFacfco := If(Empty(Facfco),Perfre,Facfco)

    cDocser := ""; cIDFE:= ""; ffDoccod:= ""
    If Left(ffFacnum,1) <> "Z"
       ffDoccod:= If(ffFactip == "J","M",;
                  If(ffFactip == "0","4",;
                  If(ffFactip == "9","D",Factip)))

       FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)
    EndIf

    DbSelect(M_SERVICIOS,1)
    DbSeek( ffSernum )
    ffsernav := Sernav  ;  ffServje := Servje
    ffSerflg := Serflg  ;  ffSernma := Sernma
    ffNavdes := DarItem(TAB_GENERAL,1, '03'+ffsernav, 'Grlids')

    DbSelect(M_CONOCIMIENTO, 1)
    DbSeek( ffSernum+ffConite )
    ffConhjo := Conhjo  ;  ffConlin := Conlin  ;  ffPuecod := Puecod; ffContpo:= Contpo
    ffPuedes := DarItem(T_PUERTOS, 1, ffPuecod, 'Puedes')
    ffAgedes := DarItem(T_AGENCIAS,1, ffAgecod, 'Agedes')

  *-If Len(aPrinte) > 0
       cFacnum:= If(Empty(cIDFE),ffFacnum,cIDFE+cDocser+"-"+SubS(ffFacnum,2))

       cHtml:= StrTran(cHtml,"<#LOGO#>",PATH_PTL+LOGO)
       cHtml:= StrTran(cHtml,"<#PERNUM#>",ffPernum)
       cHtml:= StrTran(cHtml,"<#SERNUM#>",ffSernum+'-'+ffConite)
       cHtml:= StrTran(cHtml,"<#PERFRE#>",Dtoc(ffPerfre)+" - "+Left(ffPerhor,2)+":"+Right(ffPerhor,2))
       cHtml:= StrTran(cHtml,"<#FACFCO#>",Dtoc(ffFacfco))
       cHtml:= StrTran(cHtml,"<#CONTPO#>",If(ffContpo <> "00",DarItem(TAB_GENERAL,1,"62"+ffContpo,"allTrim(Grlids)"),cNbsp))
       cHtml:= StrTran(cHtml,"<#AGEDES#>",ffAgedes)
       cHtml:= StrTran(cHtml,"<#AGECOD#>",ffAgecod)
       cHtml:= StrTran(cHtml,"<#FACNUM#>",cFacnum)
       cHtml:= StrTran(cHtml,"<#VOLNUM#>",ffVolnum+If(!Empty(ffVolite), '-',cNbsp) + ffVolite)
       cHtml:= StrTran(cHtml,"<#FACFRE#>",Dtoc(ffFacfre))
       cHtml:= StrTran(cHtml,"<#LINCOD#>",ffConlin)
       cHtml:= StrTran(cHtml,"<#NAVDES#>",ffNavdes)
       cHtml:= StrTran(cHtml,"<#SERVJE#>",ffServje)
       cHtml:= StrTran(cHtml,"<#PUEDES#>",ffPuedes)
       cHtml:= StrTran(cHtml,"<#SERFLG#>",Dtoc(ffSerflg))
       cHtml:= StrTran(cHtml,"<#DAMNUM#>",ffFacpol)
       cHtml:= StrTran(cHtml,"<#DAMFNM#>",Dtoc(ffFacfnp))
       cHtml:= StrTran(cHtml,"<#DAMFCA#>",Dtoc(ffFacfcp))
       cHtml:= StrTran(cHtml,"<#SERNMA#>",Tran(ffSernma, '@R 9999-999999'))
       cHtml:= StrTran(cHtml,"<#CONHJO#>",ffConhjo)
       cHtml:= StrTran(cHtml,"<#FRMUSU#>",getFirmaUsu())

       Select(D_FACTURAS)
       DbSeek( ffFacnum )
       cClave := ffSernum+ffConite+ffContrt+Merite; nn1:= 22+If(fClicod $ C_DesAsCnt,0,8); nn2:= 0
       If !(ffContrt $ "FCL VEI")       // 21/10/24
     *-If !(ffContrt $ fCnttrt+".VEI")  // 21/10/24
          ffTardma := DarItem(M_TARJAS, 1, cClave, 'Tardma')
          ffMerdes := DarItem(M_MERCADERIA,1, cClave, 'Merdes')
          aMarca[1] := Subs(ffTardma,     1, nn1); nn2+= nn1+If(fClicod $ C_DesAsCnt,0,8)
          aMarca[2] := Subs(ffTardma, nn2+1, nn1); nn2+= nn1+If(fClicod $ C_DesAsCnt,0,8)
          aMarca[3] := PadR(Subs(ffTardma, nn2+1, nn1),nn1)
       EndIf

       While ffFacnum == Facnum .And. !Eof()
          cDHtml+= CRLF+Memoread(PATH_PTL+"PermiImD.htm")
          ffFaccbf := Faccbf  ;  ffFacclb := Facclb  ;  fMerite := Merite
          If ffContrt == "FCL"      // 21/10/24
        *-If ffContrt $ fCnttrt     // 21/10/24
             Select(M_CONTENEDOR)
             DbSeek(ffSernum+ffConite+ffContrt+fMerite)
             ffCntnum := If(Empty(Cntnur), Cntnum, Cntnur)

             cDHtml:= StrTran(cDHtml,"<#MARCA#>",ffCntnum)
             cDHtml:= StrTran(cDHtml,"<#MERBUL#>",Tran(ffFaccbf,'@R 999') +cNbsp+ ffFacclb)
             cDHtml:= StrTran(cDHtml,"<#MERDES#>",Tran(Cntpre-Cnttre, '@R 999,999'))
             cDHtml:= StrTran(cDHtml,"<#MERPES#>",If(!Empty(ffFactpm), Tran(ffFactpm, '@R 9,999,999'),cNbsp))

          ElseIf ffContrt == "VEI"
             Select(M_VEHICULOS)
             DbSeek(ffSernum+ffConite+ffContrt+fMerite)
             ffVeichm := If(Empty(Veichr), Veichm, Veichr)

             cDHtml:= StrTran(cDHtml,"<#MARCA#>",ffVeichm)
             cDHtml:= StrTran(cDHtml,"<#MERBUL#>",Tran(ffFaccbf,'@R 999') +cNbsp+ ffFacclb)
             cDHtml:= StrTran(cDHtml,"<#MERDES#>",cNbsp)
             cDHtml:= StrTran(cDHtml,"<#MERPES#>",If(!Empty(ffFactpm), Tran(ffFactpm, '@R 9,999,999'),cNbsp))

          Else
           *-If fClicod $ C_DesAsCnt   // 29.01.24

             ffCntite  := DarItem(M_DESGLOSE,1,ffSernum+ffConite+Merite,"Cntite")  // 29.01.24
             If !Empty(ffCntite)                                                   // 29.01.24
                ffCntnum_2:= ""

                aCntnum_2:= Split(DarItem(M_CONTENEDOR,1,ffSernum+ffConite+"FCL"+ffCntite,"Cntnum_2+';'+Cntnur"),";")
                For oI:= 1 To 2
                    If !Empty(aCntnum_2[oI])
                       ffCntnum_2:= aCntnum_2[oI]; Exit
                    EndIf
                Next

             EndIf

          *-cDHtml:= StrTran(cDHtml,"<#MARCA#>",If(nItems+1<4, aMarca[nItems+1],cNbsp)+If(fClicod $ C_DesAsCnt,cNbsp+ffCntnum_2,cNbsp))  // 29.01.24

            cDHtml:= StrTran(cDHtml,"<#MARCA#>",If(nItems+1<4, aMarca[nItems+1],cNbsp)+If(!Empty(ffCntite),cNbsp+ffCntnum_2,cNbsp))      // 29.01.24
            cDHtml:= StrTran(cDHtml,"<#MERBUL#>",Tran(ffFaccbf,'@R 999,999') +cNbsp+ ffFacclb)
            cDHtml:= StrTran(cDHtml,"<#MERDES#>",DarItem(M_MERCADERIA,1,ffSernum+ffConite+ffContrt+fMerite,'allTrim(Merdes)'))
            cDHtml:= StrTran(cDHtml,"<#MERPES#>",If(!Empty(ffFactpm), Tran(ffFactpm, '@R 9,999,999'),cNbsp))

          EndIf
          nTbultos += ffFaccbf  ;  nItems ++  ;  ffFactpm := ""
          Select(D_FACTURAS)   ;  DbSkip()

          If ffFacnum != Facnum
             For I:=nItems+1 To 8
                 cDHtml+= CRLF+Memoread(PATH_PTL+"PermiImD.htm")
                 cDHtml:= StrTran(cDHtml,"<#MARCA#>",If(I<4,aMarca[I],cNbsp))
                 cDHtml:= StrTran(cDHtml,"<#MERBUL#>",cNbsp)
                 cDHtml:= StrTran(cDHtml,"<#MERDES#>",cNbsp)
                 cDHtml:= StrTran(cDHtml,"<#MERPES#>",cNbsp)
             Next
          EndIf
       Enddo

       cHtml:= StrTran(cHtml,"<#MERTBL#>",Tran(nTbultos,'9,999,999'))
       cHtml:= StrTran(cHtml,"%DETALLE",cDHtml)
       GrabaHtm(cFileHtm,ffPernum,cHtml)

       CopyHtmToPdf(ffPernum,"P")
       nn:= LF_Fcreate(PATH_TMP+ffPernum+".pd0")
       Fclose(nn)
  *-Else
  *-   Error("No Seleccion¢ ninguna Impresora")
  *-EndIf
    ActiveKey(_aKey)

    DbSelect(M_FACTURAS,nIndi_2)
    DbGoto(nGoto_2)
    Select( nArea )

    getInfoTal(ffSernum+ffConite+ffContrt,"T","I")  // Generar JSON

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure PrnPermiso(Pernum1)
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
 *-Local _aKey:= {F3,F5,F7,F9,DEL,K_ALT_P,F12,K_CTRL_F12}
   Local _aKey:= {F3,F5,F7,F9,K_ALT_P,F12,K_CTRL_F12}
   Local lPrnPermiso
 *-Local cBuscar:= DarItem(M_FACTURAS,4,Pernum1,"Factip+Facnum")       // 21-10-25
   Local cBuscar:= DarLastItem(M_FACTURAS,4,Pernum1,"Factip+Facnum")   // 21-10-25
   Local oGoto, oIndi

   If lResumen
      aadd(_aKey,F11)
   EndIf

   ActiveKey(_aKey,.F.)
 *-lPrnPermiso:= fComcod $ ComXRegFac .Or. fAgecod == AMERICAS .Or. fFactip == 'Z'
 *-lPrnPermiso:= &ImpPerSinPago

   lPrnPermiso:= GetCondi(T_TARIFA_SERV,1,"001","strTran(allTrim(Tsefrm),Chr(13)+Chr(10),'')")
   If !lPrnPermiso
      oGoto:= (M_CLIENTES)->(Recno())
      oIndi:= (M_CLIENTES)->(IndexOrd())
      lPrnPermiso:= DarItem(M_CLIENTES,1,fClifac,"Clindp > 0")
      (M_CLIENTES)->(DbSetOrder(oIndi))
      (M_CLIENTES)->(DbGoto(oGoto))
   EndIf

   If !lPrnPermiso
      lPrnPermiso:= Existe(M_CANCELACION,2,cBuscar)
      If !lPrnPermiso
         Keyb Chr(ENTER)
       *-Ta1o(.F.,fClicod)                                  // 06/06/24
         Ta1o(.F.,If(!Empty(oClicod_T),oClicod_T,fClicod))  // 06/06/24

         lPrnPermiso:= Existe(M_CANCELACION,2,cBuscar)
         If !lPrnPermiso
            Error("Factura(s) aun no ha(n) sido cancelada(s), verifique")
         EndIf
      EndIf
   EndIf

   If lPrnPermiso
      If Bloqueo(Pernum1) .and.;
         Multibox("Permiso # "+Pernum1+" generado"," Confirme ",;
                      {" Ver PDF "," Cancelar "},C_TABLA) == 1
         ImpPermiso(Pernum1)
      EndIf
   EndIf
   ActiveKey(_aKey)

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(1)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Static Procedure CargaCnts()
   Local nSele:= Sele()
   Local gOrdnum, gOrdsit:= If(cModoFact == "2","0F","0P")

   DbSelect(M_ORDEN_TRAB,7)
   DbSeek(gOrdsit+fVolnum+fVolite)
   While If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite == gOrdsit+fVolnum+fVolite .and. !eof()
      If Ordsrv == fFacvgn
         gOrdnum:= Ordnum
         DbSelect(D_ORDEN_TRAB,1)
         DbSeek(gOrdnum)
         While gOrdnum == Ordnum .and. !eof()
            If !(Cntnum $ ccCnts)
               If !Empty(ccCnts)
                  ccCnts+= ";"
               EndIf
               ccCnts+= Cntnum
            EndIf
            DbSkip()
         End
         Select(M_ORDEN_TRAB)
      EndIf
      DbSkip()
   End
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure EvalCnt(cBuscar)
   Local nSele:= Sele(), cReturn:= ""
   Local nnGoto:= (M_CONTENEDOR)->(Recno()), nnIndi:= (M_CONTENEDOR)->(IndexOrd())

   DbSelect(M_CONTENEDOR,1)
   If DbSeek(cBuscar)
      cReturn:= Cntnur
   EndIf
   DbSelect(M_CONTENEDOR,nnIndi)
   DbGoto(nnGoto)
   Select(nSele)

Return(cReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
*-Procedure Clonefac(fFacnum)
*-   Local nSele:= Sele(), nGoto:= Recno(), nIndi:= IndexOrd()
*-   Local nGoto2:= (M_FACTURAS)->(Recno()), nIndi2:= (M_FACTURAS)->(IndexOrd())
*-   Local ii, ggFactip, llSigue:= .T.
*-
*-   ooFacnum:= CreaCodigo(.F.)
*-   ggFactip:= Left(ooFacnum,1)
*-
*-   If ggFactip $ "J.0"
*-      llSigue:= Val1date(ggFactip)
*-   EndIf
*-
*-   If llSigue
*-      DbSelect(M_FACTURAS,2)
*-      If DbSeek(fFacnum) .and. Recordlock()
*-         Priva aaCam[fCount()]
*-
*-         aFields(aaCam)
*-         for ii:=1 to fCount()
*-           &("oo"+aaCam[ii]):= &(aaCam[ii])
*-         next
*-         If Left(Facnum,1) <> "J"
*-            Repl FacSit With INACTIVO
*-         EndIf
*-         Repl PerNum With ""
*-         Repl Perfre With Ctod(''), Perhor With "", Persit With ""
*-         Repl ImgFlg With Flag(Imgflg,.F.)
*-         DbCommit(); DbUnlock()
*-
*-         * A¤adiendo Registro
*-         If Recordadd()
*-            ooFacNum:= CreaCodigo()
*-            ooFacFuc:= fFacFre
*-            ooFacFre:= Date()
*-            ooFacFca:= Ctod('')
*-            ooImgFlg:= "0"
*-            ooFacprn:= Chr(0)
*-            ooSntcod:= ""
*-            ooSntfec:= Ctod('')
*-            For ii:=1 to fCount()
*-                Repl &(aaCam[ii]) with &("oo"+aaCam[ii])
*-            Next
*-            DbCommit(); DbUnlock()
*-
*-            * Reemplazando Detalle de Factura
*-            DbSelect(D_FACTURAS,1)
*-            While DbSeek(fFacNum) .And. RecordLock()
*-               Repl FacNum With ooFacNum
*-               Repl ImgFlg With Flag(Imgflg,.F.)
*-               DbCommit(); DbUnlock()
*-            End
*-
*-            * Reemplazando Ordenes de Trabajo
*-            DbSelect(M_ORDEN_TRAB ,4)
*-            While DbSeek(fFacNum) .And. RecordLock()
*-               Repl FacNum With ooFacNum
*-               Repl ImgFlg With Flag(Imgflg,.F.)
*-               DbCommit(); DbUnlock()
*-            End
*-
*-            *- Reemplazando Periodos
*-            DbSelect(M_PERIODOS,1)
*-            If DbSeek(fFacNum) .and. Recordlock()
*-               Repl FacNum With ooFacNum
*-               Repl ImgFlg With Flag(Imgflg,.F.)
*-               DbCommit(); DbUnlock()
*-            EndIf
*-         EndIf
*-         Multibox("Factura generada: "+ooFacnum," Aviso ",,C_TABLA)
*-      EndIf
*-   EndIf
*-
*-   DbSelect(M_FACTURAS,nIndi2)
*-   DbGoto(nGoto2)
*-
*-   DbSelect(nSele,nIndi)
*-   DbGoto(nGoto)
*-
*-Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GenOTrab(fOrdnum,fOrddsv,fOrdimp,n,fOrdmnd,ffOrdxml,ffOrdsrv,ffOsfrub,ffOsfzip)
   Local nSele:= Sele()

   ffOrdsrv:= If(ffOrdsrv == NIL,"O",ffOrdsrv)
   ffOsfzip:= If(ffOsfzip == NIL,"" ,ffOsfzip)

   fOrdnum := GenCodigo("6", .T.)
   DbSelect(M_ORDEN_TRAB,1)
   If Recordadd()
      Repl Ordnum With fOrdnum , Volnum With fVolnum
      Repl Volite With allTrim(fVolite)
      Repl Ordfre With Date()  , Agecod With fAgecod
      Repl Ordsrv With ffOrdsrv, Orddsv With fOrddsv

      If n > 1                   // Recargo DPW
         Repl Ordgnp With "N"
      Else                       // SINI-SCANNER
         If fClicod $ Aux_PAGO
            Repl Ordgnp With "S"
         EndIf
      EndIf

      Repl Ordxml With ffOrdxml, Osfrub With ffOsfrub
      Repl Ordmnd With fOrdmnd , Ordimp With fOrdimp
      Repl Ordsit With "P"     , Imgflg With Flag(Imgflg)
      Repl Osfzip With ffOsfzip
      DbCommit(); DbUnlock()
   EndIf
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ChkDetIgv(nDetIgv)
   If !(nRound(Max(fFactot,CmbValue(fFactvr,TRF_MND)),12,2) >= nRound(CmbValue(nDetIgv,TRF_MND),12,2))
      fFacpdi:= 0; fSsdcod:= Spac( 3)
   EndIf
   fFacret:= Max(fFactot,CmbValue(fFactvr,TRF_MND))*(fFacpdi/100)           // 11-08-2016
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CreaCodigo(lCrea)
   Local fDoccod:= If(lNoRUC,"D",If(CKEY == "2","M","4"))
   Local nI:= If(fDoccod == "M",2,1)

   lCrea:= If(lCrea == NIL,.T.,lCrea)

Return(If(fDoccod == "M","J","")+SubS(GenCodigo(fDoccod,lCrea),nI))

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure RubFactu(aaImp)
   Local aImp:= {"Factde","Factal","Factse","Facttr","Factce",;
                 "Factga","Factin","Factma","Factls","Factlq","Factrt"}
   Local nn

   For nn:= 1 To Len(aImp)
       aadd(aaImp,Tran(&(aImp[nn]),"@R 999,999.99"))
   Next

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetClicod_2()
  Local lReturn:= .T.

  fClicod_2:= ""
  If Rtrim(fClifac) == fAgecod .Or. fClicod $ Aux_PAGO
     fClicod_2:= DarItem(T_AGENCIAS,1,fAgecod,"Left(Agetlf,6)")
     If Empty(fClicod_2)
        Error("Agente no cuenta con codigo de cliente, verifique")
        lReturn:= .F.
     EndIf
  EndIf

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AlmxFTmp(cRefeXML2)
   Local iFacnfa, iFacmnd, iFactpm, iFacpol, iFacrgp
   Local iTradls, iFacfre, iFactdf, iFacadc, iFactal
   Local nSele:= Sele(), lPrimero, cBuscar, cBuscar2
   Local nIndi:= (M_FACTURAS)->(IndexOrd())
   Local nGoto:= (M_FACTURAS)->(Recno())

   DbSelect(M_FACTURAS,9)
   DbSeek(fFacnum)
   While fFacnum == Facnfa .and. !eof()
      If Facsit # "0"
         iFacnfa:= Facnum; iFacpol:= Facpol; iFacrgp:= Facrgp
         iFacmnd:= Facmnd; iFactdf:= Factdf; iFactal:= Factal
         iFactpm:= Factpm; iFacfre:= Facfre; iFacadc:= Facadc

         cBuscar := fSernum+fConite+fContrt
         cBuscar2:= fTracod

         DbSelect(D_FACTURAS,1)
         DbSeek(iFacnfa); lPrimero:= .F.
         While iFacnfa == Facnum .and. !Eof()
            If !Empty(cRefeXML2)
               cRefeXML2+= CRLF
            EndIf
            cBuscar+= Merite

            DbSelect(M_VEHICULOS,1)
            DbSeek(cBuscar)
            cRefeXML2+= "VIN: "+Veichr+"Peso: "+Tran(iFactpm,'@R 9,999,999.999')
            cBuscar2 += fContrt+"N"

            If !lPrimero
               lPrimero:= .T.
               iTradls := DarItem(T_TARIFA_ALMA,1,cBuscar2,"Tradls")
               If Val(fConcbr) > 0
                  iTradls:= Val(fConcbr)
               EndIf
               iFactdf-= iTradls

               If !Empty(iFacadc)
                  nIndi2   := (M_FACTURAS)->(IndexOrd())
                  nGoto2   := (M_FACTURAS)->(Recno())
                  iFactdf_2:= DarItem(M_FACTURAS,2,iFacadc,"Factdf")-iTradls
                  iFactdf  -= iFactdf_2
                  fFecini  := (M_FACTURAS)->Facfre+iFactdf
                  (M_FACTURAS)->(DbSetOrder(nIndi2))
                  (M_FACTURAS)->(DbGoto(nGoto2))
               Else
                  iFecini  := fSerfud
               EndIf

               cRefeXML2+= " DAM: "+iFacpol+" Reg: "+iFacrgp
               cRefeXML2+= " Tmp: "+iFacnfa+" FIA: "+Dtoc(iFecini)+" FFA: "+Dtoc(iFacfre)+" D.Cob: "+Tran(iFactdf,'@R 9,999')+" D.Lib: "+Tran(iTradls,'@R 9,999')+" Mnd: "+iFacmnd
               cRefeXML2+= " Mto.Alm: "+Tran(iFactal,"@R 999,999.99")
            EndIf

            Select(D_FACTURAS)
            DbSkip()
         End
      EndIf
      Select(M_FACTURAS)
      DbSkip()
   End

   DbSelect(M_FACTURAS,nIndi)
   DbGoto(nGoto)
   Select(nSele)

Return(cRefeXML2)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure DelOTrab(cValue,cCampo)
   Local ffOrdnum, nSele:= Sele(), ffOrdimp:= 0
   Local nIndi:= IndexOrd(), nGoto:= Recno()
   Local cValor

   DbSelect(M_ORDEN_TRAB,7)
   DbSeek("0P"+fVolnum+fVolite)
   While "0P"+fVolnum+fVolite == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .and. !eof()
      cValor:= &cCampo
      If cValue == cValor
         ffOrdnum:= Ordnum; ffOrdimp+= Ordimp
         DbSelect(D_ORDEN_TRAB,1)
         DbSeek(ffOrdnum)
         While ffOrdnum == Ordnum .and. !eof()
            If Recordlock()
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbDelete(); DbUnlock()
            EndIf
            DbSkip()
         End
         Select(M_ORDEN_TRAB)
         If RecordLock()
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbDelete(); DbUnlock()
         EndIf
      EndIf
      DbSkip()
   End
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(ffOrdimp)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure RebuildRub(cGlosa,cValue,nImp,cOsfrub)
   Local aValUN, aMain, aGrupo, aItems, aRetu:= {}
   Local nSuma:= nValue:= 0

   aGrupo:= Split(cValue,",")
   aValUN:= AddImpOT(aGrupo,nImp)
   For nH:= 1 To Len(aGrupo)
       aItems:= Split(aGrupo[nH],";")
     *-aadd(aRetu,{cGlosa+" "+aItems[2],Val(aItems[1]),aValUN[nH],"NIU",0,cOsfrub}) // Cambio solicitado por CTB (galvarez) 14/11/17
       aadd(aRetu,{cGlosa+" "+aItems[2],Val(aItems[1]),aValUN[nH],"ZZ",0,cOsfrub})  // Cambio solicitado por CTB (galvarez) 12/04/19

       nValue:= nRound(aRetu[nH][2]*aRetu[nH][3],11,2)
       If nRound(nSuma+nValue,11,2) < nRound(nImp,11,2)
          aRetu[nH][5]:= nValue
       Else
          aRetu[nH][5]:= nImp-nSuma
       EndIf
       nSuma+= nValue
   Next

Return(aRetu)


Procedure AddImpOT(aGrupo,nImp)
   Local aItems, nMitad, aRetu:= {}, nSuma:= 0, nH, nCant:= 0

   For nH:= 1 To Len(aGrupo)
       aItems:= Split(aGrupo[nH],";")
       nSuma += nRound(Val(aItems[1])*Val(aItems[3]),11,2)
       nCant += Val(aItems[1])
   Next

   nDife := nImp-nSuma
   nMitad:= nRound(nDife/nCant,11,2)
   For nH:= 1 To Len(aGrupo)
       aItems:= Split(aGrupo[nH],";")
       If nDife > 0
          aadd(aRetu,Val(aItems[3])+nMitad)
       Else
          aadd(aRetu,Val(aItems[3]))
       EndIf
   Next

Return(aRetu)

Procedure CleanVars()

   fVolnum := Space(8)  ;  fVolite := Space(3)  ;  cModoFact := ' '; sPernum:= Spac( 8); ffFacmnd:= ""; fFacvgn:= " "; lXVolante:= .F.
   fFacnum := Space(8)  ;  fTrfcod := fTracod := fTrfs_t := fComcod:= "  "; lTrffound:= .T.; fFacfco:= Date()
   fTradls := fTrfs_p:= 0; fOrdnum := Spac( 6); fFacref:= fFacref_2:= Spac(32); lTarja:= .T.; _Merclm:= ""
   nCP20   := nCP40  := nC20 := nC40 := 0; lResumen:= .F.; cRng:= ""; lGraboDoc:= .F.; nC20FR:= nC40FR:= 0
   fFactse_2:= fFacttr_2:= 0; lPG_GNP:= .F.; lPG_ALM:= .F.; lOrden_Trab:= ".T."; lPreLiq:= .F.
   Priva aImp[Adir(PATH_IN+"EV*.*")]

Return

Procedure LookForMore()
   Local nnSele:= Sele(), ccCade:= ""
   Local ccBuscar:= fSernum+DarItem(M_DESGLOSE,3,fSernum+fConite,"Conite+'FCL'+Cntite")
   Local ffCntnum_2:= DarItem(M_CONTENEDOR,1,ccBuscar,"Cntnum_2"), ffVolnum

   If Empty(ffCntnum_2)
      Return(ccCade)
   EndIf

   DbSelect(M_DESGLOSE,3)
   If DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If fSernum+fConite <> Sernum+Conite_2
            ccBuscar:= fSernum+Conite+'FCL'+Cntite
            If DarItem(M_CONTENEDOR,1,ccBuscar,"Cntnum_2") == ffCntnum_2
               ffVolnum:= DarItem(M_TRATOS,1,fSernum+Conite_2+fContrt,"Volnum")
               If !Empty(ccCade)
                  ccCade+= ";"
               EndIf
               If lXVolante
                  ccCade+= ffVolnum
               Else
                  ccCade+= DarLastItem(M_FACTURAS,1,ffVolnum,"Facnum")
               EndIf
            EndIf
         EndIf
         DbSkip()
      End
   EndIf
   Select(nnSele)

Return(ccCade)

*-------------------------------------------------------------------------*
*-                       Mostrar volantes ligados a contenedores         -*
*-------------------------------------------------------------------------*
Procedure ViewLigado(lShow)
   Local _aKey:= {F10,F2,F12,F3,F5,K_CTRL_F12}, ccBuscar
   Local nnSele:= Sele(), aaLigado:= {}, nnSalio:= 0
   Local nnGoto:= (cFiletmp)->(Recno()), nnI
   Local aaFile:= {M_CONTENEDOR,M_TRATOS,M_TARJAS}
   Local aaIndi:= {(M_CONTENEDOR)->(IndexOrd()),(M_TRATOS)->(IndexOrd()),;
                   (M_TARJAS)->(IndexOrd())}
   Local aaGoto:= {(M_CONTENEDOR)->(Recno()),(M_TRATOS)->(Recno()),;
                   (M_TARJAS)->(Recno())}

   If lResumen
      aadd(_aKey,F11)
   EndIf
   ActiveKey(_aKey,.F.)

   lShow:= If(lShow == NIL,.T., lShow)
   Select(cFiletmp)
   DbGoTop()
   While !Eof()
      ccBuscar:= fSernum+Cntnum
      DbSelect(M_CONTENEDOR,5)
      If DbSeek(ccBuscar)
         While ccBuscar == Sernum+Cntnum .and. !eof()
            nnSalio:= DarItem(M_TARJAS,1,Sernum+Conite+Contrt+Cntite,"Tarcrf")
            If fConite <> Conite .and. !(nnSalio > 0)
               aadd(aaLigado,"Contenedor "+Cntnum+" ligado en volante "+DarItem(M_TRATOS,1,Sernum+Conite+Contrt,"Volnum"))
            EndIf
            DbSkip()
         End
      EndIf
      Select(cFiletmp)
      DbSkip()
   End
   DbGoto(nnGoto)                         // Restaura posicion de Temporal
   For nnI:= 1 To Len(aaIndi)
       DbSelect(aaFile[nnI],aaIndi[nnI])  // Restaura indice y posicion
       DbGoto(aaGoto[nnI])
   Next
   Select(nnSele)
   ActiveKey(_aKey)

   If Len(aaLigado) > 0
      CreaTabla(aaLigado," Contenedores ligados ",1)
   Else
      If lShow
         Error("No hay contenedores ligados, verifique")
      EndIf
   EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure SumValue(cCade)
   Local nSele:= Sele(), nIndi:= (M_INGRESOS)->(IndexOrd())
   Local nGoto:= (M_INGRESOS)->(Recno()), nnRetu:= 0
   Priva nnValu:= cCade

   DbSelect(M_INGRESOS,11)
   DbSeek(fSernum+fConite)
   DbEval({|| nnRetu += If(Ingsit == "S",&(nnValu),0)},,;
          {|| fSernum+fConite == Sernum+Conite },,,.T.)

   DbSelect(M_INGRESOS,nIndi)
   DbGoto(nGoto)

   Select(nSele)

Return(nnRetu)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PutTvr(nnCan,ffOsfrub,nnSumTvr)
   Local nSele := Sele()
 *-Local ccRetu:= "", ffTalcod, fAuxtrt:= If(Empty(fContrt),"FCL",fContrt)
   Local ccRetu:= "", ffTalcod, fAuxtrt:= If(Empty(fContrt) .Or. (fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite)),"FCL",fContrt)
   Local nnVrf := DarItem(TAB_GENERAL,1,"64"+fAuxtrt+If(ffOsfrub == "26","","V"),"Val(Grlids)")
   Local nnImpTvr1:= nnImpTvr2:= nnImpTvr:= 0
   Local aaTalcod

   If fFactvr > 0 .and. ffOsfrub $ "26.12"
      ffTalcod:= DarItem(TAB_GENERAL,1,"70"+fSerori,"Right(allTrim(Grlids),4)")
      aaTalcod := Split(If(Empty(fContrt),COD_TER+";"+ffTalcod,ffTalcod+";"+COD_TER),";")

      ccRetu  += DarItem(T_TERMINALES,1,aaTalcod[1],"Ubicod")+cSep
      ccRetu  += allTrim((T_TERMINALES)->Taldir)+cSep
      ccRetu  += DarItem(T_TERMINALES,1,aaTalcod[2],"Ubicod")+cSep
      ccRetu  += allTrim((T_TERMINALES)->Taldir)+cSep

      If fAuxtrt == "FCL"                                  // 21/10/24
    *-If fAuxtrt $ fCnttrt                                 // 21/10/24
         nnImpTvr:= nnImpTvr1:= nnImpTvr2:= nnCan*nnVrf
      Else
         nnImpTvr1:= nRound((fFactpm/1000)*nnVrf,11,2)                 // Por carga efectiva
         nnImpTvr2:= nRound((FTR_VRF*SumValue("Val('1')"))*nnVrf,11,2) // Por carga nominal T3S3 = 21 = 0.70
         nnImpTvr := Max(nnImpTvr1,nnImpTvr2)
      EndIf
      ccRetu  += allTrim(Str(nnImpTvr,12,2))+cSep+allTrim(Str(nnImpTvr1,12,2))+cSep+allTrim(Str(nnImpTvr2,12,2))
      nnSumTvr+= nnImpTvr
   Else
      ccRetu += cSep+cSep+cSep+cSep+cSep+cSep
   EndIf
   Select(nSele)

Return(ccRetu)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChgOrdTrab(oVolnum,fVolnum)
   Local nSele:= Sele(), cBuscar:= "0P"

   DbSelect(M_ORDEN_TRAB,7)
   While DbSeek(cBuscar+oVolnum) .and. Recordlock()
      Repl Volnum With fVolnum
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()
   End
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CalcServ(cKeyFill,fFacttr_2,fFactse,fFactse_2)
   Local nSele:= Sele()

   DbSelect( M_ORDEN_TRAB, 7)
   DbSeek(cKeyFill)
   While cKeyFill == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .and. !eof()   // 16/10/09
      cFrm:= allTrim(Str(Ordimp,10,2))                 // 19/05/16
      If Ordmnd <> TRF_MND                             // 16/10/09
         cFrm += If(Ordmnd == "D","*","/")+"nCambio"   // 16/10/09

         If Recordlock()                               // 19/05/16
            Repl Ordmnd With TRF_MND                   // 19/05/16
            Repl Ordimp With nRound(&cFrm,11,2)        // 19/05/16
            Repl Imgflg With Flag(Imgflg,.F.)          // 19/05/16
            DbCommit(); DbUnlock()                     // 19/05/16
         EndIf                                         // 19/05/16

      EndIf                                            // 16/10/09

      If AllTrim(Orddsv) == "TRACCION"                 // 16/04/13
         fFacttr_2 += nRound(&cFrm,11,2)               // 16/04/13
      Else                                             // 16/04/13
         fFactse += nRound(&cFrm,11,2)                 // 16/10/09
      EndIf                                            // 16/04/13

      If Ordgnp == "S"
         fFactse_2+= nRound(&cFrm,11,2)
      EndIf

      DbSkip()                                         // 16/10/09
   End

   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure RemovePreL(oFacnum)
   Local nSele:= Sele(), oI:= 0
   Local aFiles:= {M_FACTURAS,D_FACTURAS}, aIndi:= {2,1}
   Local aOrde := {(M_FACTURAS)->(IndexOrd()),(D_FACTURAS)->(IndexOrd())}
   Local aPosi := {(M_FACTURAS)->(Recno())   ,(D_FACTURAS)->(Recno())}

   For oI:= 1 To Len(aFiles)
       DbSelect(aFiles[oI],aIndi[oI])
       While DbSeek(oFacnum) .and. Recordlock()
          Repl Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbDelete(); DbUnlock()
       End
       DbSetOrder(aOrde[oI]); DbGoto(aPosi[oI])
   Next

   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetTarfta(cBuscar)
   Local nIndi:= (M_TARJAS)->(IndexOrd())
   Local nGoto:= (M_TARJAS)->(Recno())
   Local oTarfta

   oTarfta:= DarItem(M_TARJAS,1,cBuscar,"Tarfta")

   (M_TARJAS)->(DbSetOrder(nIndi))
   (M_TARJAS)->(DbGoto(nGoto))

Return(oTarfta)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Reb_OTrab()
   Local cKey:= '0P'+fVolnum+fVolite
   Local cFrm:= ""

   DbSeek(cKey); fFactse:= 0
   While cKey == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .and. !eof()
      cFrm:= "Ordimp"
      If TRF_MND <> Ordmnd
         cFrm+= If(Ordmnd == "D","*","/")+"nCambio"
      EndIf
      fFactse+= nRound(&cFrm,11,2)
      DbSkip()
   End
   ChkDescuento()

Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
procedure verFacNoEnv()
   Local nSele:= sele(), nIndi:= (M_FACTURAS)->(indexOrd()), nGoTo:= (M_FACTURAS)->(recno())
   Local cBuscar:= dToS(date()-4), aNoEnv:= {}
   Local cDOCSER, cIDFE
   Local fFacnum, fFacFre, fFacVto

   dbSelect(M_FACTURAS,7)
   dbSeek(cBuscar,.T.)
   mensaje("Espere un momento por favor","Procesando",C_ACCION)

   while dToS(facFre) <= dToS(date()) .and. !eof()
      fFacFre:= facFre; fFacNum:= facNum; fFacVto:= fFacFre+3

      if empty(sntCod) .and. dToS(fFacVto) <= dToS(date()) .and. left(fFacNum,1) == "J"
         cDOCSER:= ""; cIDFE:= ""
         FmtSerie(T_DOCUMENTOS,"M",@cDocser,@cIDFE)

         aadd(aNoEnv,"CPE " +cIDFE+cDocser+"-"+SubS(fFacnum,2) +" no enviado, vence el "+dToC(fFacVto))
      endIf

      dbSkip()
   end

   mensaje()
   dbSetOrder(nIndi); dbGoTo(nGoTo)
   select(nSele)

   if len(aNoEnv) > 0
      creaTabla(aNoEnv," CPE(s) no enviado(s) ",1)
   endIf

return
