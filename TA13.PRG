*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA13                                                      *
* DESCRIPCION : Control de Volantes                                       *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 06/08/96 al 06/08/96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "atlantis.ch"
#Define CRLF Chr(13)+Chr(10)
Procedure Ta13
   Set Decimals to 6

   Priva lContinuar :=.T., fConite, fAgecod, fContrt, fLindes, fPuedes, nTotC20, fVolfre, fVolhre, nTotHC20, nTotHC40, nTotFR20, nTotFR40, nTotCP20, nTotCP40
   Priva fVolnum, fSernum, fConlin, fPuecod, fConhjo, fConmdr, fConhjo, nTotC40, lRtf   , nTotVEI, fConcra_2, fConcra, nTotSTO, nTotOT20, nTotOT40
   Priva fSernav, fServje, fSerflg, fSernma, fCntnum, fNavdes, fContpm, fConcen, fContpi, fContbi, fSerori, fClicod_T
   Priva fContbm, fConclb, fContpr, fContbr, fConttm, fConttr, fContci, fTrfcod, fClimnd, fComcod, cVolname, nKey, _aaCmp
   Priva cDisplay, cKeyDispl, fVolite, xAuxtbm, lReimpVol, fSerfud, fClicod, cTarifas, cHtml, cDetalle, cFileHtm:= Left(Filetmp(),8)+".htm"
   Priva aCntView := { ;
         "DarItem(M_CONOCIMIENTO,1, Sernum+Conite,'Left(Condma,20)') +'  Blt : '+" +;
         "Tran(Cntblt, '999,999') +'  Peso : '+ Tran(Cntpbm, '999,999.99')" }
   Priva aTrtView := { "DarItem('TSI002',1,'04'+Contrt,'Left(Grlids,20)')" }

   Priva xCondi:= "!Existe(M_ORDEN_TRAB, 2,'P'+fVolnum+allTrim(fVolite)) .And. "+;
                  "!SeFacturo(M_FACTURAS, 1,fVolnum+allTrim(fVolite))"

   Priva aFiles :={ T_TARIFA_ALMA, D_FACTURAS , M_SERVICIOS , M_CONOCIMIENTO, M_TRATOS , M_MERCADERIA ,;
                    M_CONTENEDOR , M_VEHICULOS, M_TARJAS    , M_VOLANTES   ,;
                    T_AGENCIAS   , T_PUERTOS  , TAB_GENERAL , T_DOCUMENTOS , M_DESGLOSE,;
                    T_TARIFA_SERV, M_CLIENTES , M_ORDEN_TRAB, T2_COMISIONES, T2_TARIFAS,;
                    M_PERIODOS   , T_TARIFAS  , M_CHEQUES   , M_FACTURAS  }, fVolobs, fPuepto, fFactcc

   Priva nCambio:= DarItem2(T_CAMBIO, 1, Date(), "Tcavve") // 21/05/12

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   (M_CLIENTES)->( DbSetFilter( {|| Clisit == ACTIVO } ) )
   ShowTecla({"Esc"}, {"Salir"})
   Window(04,01,22,78, " Control de Volantes ",,FALSE)
   @05, 03 Say "Volante      ¯"
*  @05, 44 Say "Soc Negocio ¯"
   @06, 03 Say "Servicio     ¯"
   @07, 03 Say "Nave         ¯" + Space(27) + "Nro. Viaje  ¯"
   @08, 03 Say "Llegada      ¯" + Space(27) + "Manifiesto  ¯"
   @09, 03 Say "Linea        ¯" + Space(27) + "Puerto      ¯"
   @10, 03 Say "C.E.Madre    ¯" + Space(27) + "C.E.Hijo    ¯"
   @11, 03 Say "Trato        ¯" + Space(27) + "Contenedor  ¯"
   @12, 01 Say "Ã"+Padc(" Detalle ",76,"Ä")+"´" Color C_Intenso
   cScreen:= SaveScreen(04,01,22,78)
   While lContinuar
      fConmdr := fConhjo := Space(25) ; fVolnum := Space(08) ; fSerfud:= Ctod("")
      fSernum := fClicod := fPuecod := Space(06) ; fCntnum := Space(11) ; fAgecod:= Space(4); fClicod_T:= Spac( 6)
      fConite := fContrt := fVolite := Space(3)  ; fConlin := Spac( 3)  ; fTrfcod:= fConcen:= fComcod:= "  "
      fVolfre := Date(); fVolhre:= ""; fConcra_2:= fConcra := Spac( 5)  ; fSerori:= " "
      RestScreen(04,01,22,78,cScreen)
      @05, 18 Get fVolnum In Volnum Valid ChkVolante( @fVolnum )
      @06, 18 Get fSernum In Sernum View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg) ;
              Ret Sernum Valid ChkServ13( @fSernum )
      @09, 18 Get fConlin In Conlin Show 20 Valid LineasVol( fConlin )
      @09, 58 Get fPuecod In Puecod Show 12 ;
              When !Empty( fConlin ) .And. WheBl1Madre() ;
              Valid PuertosVol(fPuecod) .And. WheBl1Madre()
      @10, 18 Get fConmdr In Auxmdr When WheBl2Madre() ;
              View "&cDisplay" Key "&cKeyDispl" Ret Conmdr ;
              Valid ChkBlMadre( fConmdr )
      @11, 18 Get fContrt In Auxtrt When !Empty(fConmdr) ;
              View DarItem(TAB_GENERAL,1, '04'+Contrt, 'Left(Grlids,20)') ;
              Alias M_TRATOS Ret Contrt Key fSernum+fConite  ;
              Valid ChkTratos()
      @11, 58 Get fCntnum In Cntnum When Empty(fConmdr) ;
              Valid CntVolante( fCntnum )
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         Prota13()
         if fContrt == "VEI"
            getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON
            nH:= LF_Fcreate(PATH_JSN+"PDF\V"+fVolnum+".vei")
            fclose(nH)
         endIf
      Else
         lContinuar := .F.
      EndIf
   Enddo

   Aclose( aFiles )
   Window()  ;  ShowTecla(); Ferase(cFileHtm)
   Set Decimals to 2

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProTa13()
    Local fTrfdes
    Local cDisp1 := "' '+ Cntite +'    '+ Tran(Cntnum,'@R XXXX 999999-9') +" +;
                    "Space(6) + Cnttam +Space(17) +" +;
                    "Tran(Cntnur, '@R XXXX 999999-9') +'    '+" +;
                    "DarItem(M_TARJAS, 1, Sernum+Conite+Contrt+Cntite, 'Tarnum') + Space(5)"

    Local cDisp2 := "' '+ Veiite +'   '+ Veichm +'   '+ Veilla + Space(15)+" +;
                    "Veichr +'  '+" +;
                    "DarItem(M_TARJAS, 1, Sernum+Conite+Contrt+Veiite, 'Tarnum') "

    Local cDisp3 := "' '+ Merite +'  '+ Tran(Merblt,'999,999') +'    '+ Merclb +" +;
                    "Space(16) + DarItem(M_TARJAS, 1, Sernum+Conite+Contrt+Merite, 'Left(Tardma,30)') +" +;
                    "'  '+ DarItem(M_TARJAS, 1, Sernum+Conite+Contrt+Merite, 'Tarnum') "

    If fContrt == "FCL"
       cTitle:= "Item   Cnt.Manifestado   Tama¤o   Ubicaci¢n   Cnt.Descargado   Tarja      "
       aView := { cDisp1 }   ;   cAuxFile := M_CONTENEDOR
    ElseIf fContrt == "VEI"
       cTitle:= "Item   Chasis Manifestado   Llave   Ubicaci¢n   Chasis Descargado   Tarja "
       aView := { cDisp2 }   ;   cAuxFile := M_VEHICULOS
    Else
       cTitle:= "Item   Bultos   Clase   Ubicaci¢n          Marca Descargada         Tarja "
       aView := { cDisp3 }   ;   cAuxFile := M_MERCADERIA
    EndIf

    fTrfcod:= DarItem(M_CONOCIMIENTO,1, fSernum+fConite,'TrfCod')
    fComcod:= (M_CONOCIMIENTO)->Comcod
    fConcen:= (M_CONOCIMIENTO)->Concen

    If DarItem(M_VOLANTES,1,fVolnum,"Volfre") >= fNET
       cTarifas:= T2_TARIFAS
    Else
       cTarifas:= T_TARIFAS
    EndIf

    If fVolfre >= fNET
       If fComcod > "00"
          fTrfdes:= DarItem(T2_COMISIONES,1,"1"+fComcod,'Left(Comdes,17)')+"-"+fTrfcod
       Else
          fTrfdes:= Daritem(cTarifas,1,fTrfcod,'Left(Trfdes,20)')
       EndIf
    Else
       fTrfdes := Daritem(cTarifas,1,fTrfcod,'Trfdes')
    EndIf

    CountCnt()
    OrdTrabAut()

    @05, 28 Say DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,25)')
    @05, 58 Say fTrfdes Color C_Intenso

    DbSelect( cAuxFile, 1)
  *-ShowTecla({"Esc","Enter","F3","F7","F8",If(&lADMIN,"F9","")}, {"Salir","Marcar","Alm/SGC","Imprime","Genera PDF",If(&lADMIN,"A.Legal","")})
    ShowTecla({"Esc","Enter","F3","F8",If(&lADMIN,"F9","")}, {"Salir","Marcar","Alm/SGC","Genera PDF",If(&lADMIN,"A.Legal","")})
    @13, 3 Say cTitle Color C_Intenso
    bFunct  := { |x, y| CtrlTa13(x, y) }
    bFiltro := { || fSernum+fConite+fContrt == Sernum+Conite+Contrt }
    SetKey(F3,{|| FactxVol(.T.)})
    Browsing(14,03,21,76, aView,,bFunct,""," ", fSernum+fConite+fContrt,bFiltro)
    SetKey(F3,NIL)
    ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrlTa13(nModo, oObj)
    Local nResult := 1, lExiste, lNewVol, cPad := " "
    Local cBuscar

    nKey := Lastkey()
    If nModo == 0
       //

    ElseIf nKey == ENTER .And. Existe(M_VOLANTES, 1,fVolnum)
       EditaVol()
  *-ElseIf Chr(nKey) $ Chr(F7)+Chr(F8) .and. If(fContrt == "FCL" .and. Empty(fVolnum),HayInv(fSernum+fConite+fContrt),.T.)
    ElseIf Chr(nKey) $ Chr(F8) .and. If(fContrt == "FCL" .and. Empty(fVolnum),HayInv(fSernum+fConite+fContrt),.T.)

      If Contrt == "VEI" .And. !Existe(M_TARJAS,1,Sernum+Conite+Contrt+Veiite)
         Error("Vehiculo no tiene tarja")
         Return( nResult )
      ElseIf !Existe(M_TARJAS, 1, Sernum+Conite+Contrt)
         Error("Mercaderia no tiene tarja")
         Return( nResult )
      EndIf

      lReimpVol:= .T.; lNewVol:= .F.; lSigue:= .T.
      fVolite := If(fContrt=="VEI", Padl(Ltrim(Veiite),3,'0'), Space(3))
      If Empty(fVolnum)
         ShowTecla({"Esc"}, {"Salir"})
         Window(09,19,17,59, " Modificaci¢n ")
         @11,21 Say "Ag. de Aduana ¯" Get fAgecod In Agecod Show 15
         @12,21 Say "Cliente       ¯" Get fClicod In Clicod Show 15
         @13,21 Say "Facturar A    ¯" Get fFactcc In Factcc Show 15
         @14,21 Say "Tercero       ¯" Get fClicod_T In Clicod Show 15 When fFactcc == "T"
         @15,21 Say "Observaci¢n   ¯" Get fVolobs In Volobs Valid If(!Empty(fClicod_T) .and. fFactcc <> "T",.F.,.T.)
         Setcursor( ON )  ;  Read  ;  Setcursor( OFF)
         If Lastkey() # ESC
            lNewVol := .T.     ;  lReimpVol := .F.
            If Empty(fVolnum)
               fVolnum := GenCodigo("2", TRUE)
            EndIf
            If (M_TRATOS)->( RecordLock() )
               (M_TRATOS)->Volnum := fVolnum
               (M_TRATOS)->Imgflg := Flag((M_TRATOS)->Imgflg,.F.)
               (M_TRATOS)->( DbUnlock() )
            EndIf
         Else
            lSigue:= .F.
         EndIf
         Window(); ShowTecla()
      Else
         fAgecod := DarItem(M_VOLANTES, 1, fVolnum, "Agecod")
         fClicod := (M_VOLANTES)->Clicod
         fClicod_T:= (M_VOLANTES)->Clicod_T
         fVolobs := (M_VOLANTES)->Volobs
         fFactcc := (M_VOLANTES)->Factcc
         Select(M_VOLANTES)
         If fContrt == "VEI" .And. Empty((M_VEHICULOS)->Veivol)
            lNewVol := .T.  ;  lReimpVol := .F.
         EndIf
      EndIf

      If lSigue
         Select( cAuxFile )
         If fContrt == "VEI" .And. RecordLock()
            fContbm := xAuxtbm := 1  ;  fConttr := fConttm := 0
            fContbr := Veibre  ;  fContpm := Veipbm
            fConclb := Veiclb  ;  fContpr := Veipre
            fContpi := fContbi := 0
            Repl Veivol With If(Empty(Veivol), Chr(0), Chr(Asc(Veivol)+1) )
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf

         Select(M_VOLANTES)
         If If(lNewVol, RecordAdd(), RecordLock() )
            aRtf:= Split(Volrtf,";"); lRtf:= .F.
            If lNewVol
               Repl Volnum With fVolnum, Volite With fVolite
               Repl Agecod With fAgecod, Clicod With fClicod
               Repl Clicod_T With fClicod_T
               Repl Volobs With fVolobs, Volfre With Date()
               Repl Factcc With fFactcc, Volhre With StrTran(Left(Time(),5),":","")
               Repl Volrtf With Str(fContbr,4)+";"+Str(fContpr/1000,9,3)
            Else
               If Dtos(Volfre) >= FECVOLRTF
                  If Str(fContbr,4) <> aRtf[1] .Or. Str(fContpr/1000,9,3) <> aRtf[2]
                     If Asc(Volprn) < 100
                        Repl Volfre With Date()
                        Repl Volhre With StrTran(Left(Time(),5),":","")
                        Repl Volprn With Chr(99)
                     EndIf
                     lRtf:= .T.
                  EndIf
               EndIf
            EndIf
            Repl Volprn With If(Empty(Volprn), Chr(0), Chr(Asc(Volprn)+1) )
            Repl Imgflg With If(lNewVol, Flag(Imgflg), Flag(Imgflg,.F.))
            DbCommit(); DbUnlock()
         EndIf
         fVolfre:= Volfre; fVolhre:= Volhre

         Select( cAuxFile )
         If fContrt == "FCL"
            PrnV131()
         ElseIf fContrt == "VEI"
            PrnV133()
         Else
            PrnV132()
         EndIf
      EndIf

    ElseIf nKey == ESC
       ShowTecla({"Esc"}, {"Salir"})
       nAlt := MultiBox("¨ Salir de Volantes ?", " Confirme ",;
                       { " Si ", " No "}, C_Tabla )
       If nAlt == 1
          @13,03 Clear To 21,76  ;  nResult := 0
       Endif
       ShowTecla()
    ElseIf nKey == F9 .and. &lADMIN
       fVolite := If(fContrt=="VEI", Padl(Ltrim(Veiite),3,'0'), Space(3))
       If Existe(M_VOLANTES, 1,fVolnum+fVolite)
          If MultiBox("¨ Establecer mercaderia como abandono legal ?"," Confirme ",;
             { " No ", " Si "}, C_TABLA ) == 2 .and. (M_VOLANTES)->(Recordlock())
             (M_VOLANTES)->Comatt:= "ZZ"
             (M_VOLANTES)->Imgflg:= Flag((M_VOLANTES)->Imgflg,.F.)
             (M_VOLANTES)->(DbUnlock())
             @06, 44 Say DarItem(cTarifas,1,allTrim((M_VOLANTES)->Comatt),"allTrim(Trfdes)") Color C_INTENSO
          EndIf
       Else
          Error("Volante aun no generado, verifique")
       EndIf
       Keyb Chr(19)
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkVolante( fVolnum )
    Local lOkey:= .T.

    DbSelect(M_VOLANTES, 1)
    If Empty( fVolnum )
       //
    Else
       fVolnum := Padl(Val(fVolnum),8,'0')
       If DbSeek( fVolnum )
          fClicod := Clicod; fAgecod:= Agecod; fClicod_T := Clicod_T
          TRF_MND := DarItem(M_CLIENTES,1,fClicod,"Climnd")                                  // 06/06/24

          DbSelect(M_TRATOS, 3)
          DbSeek( fVolnum )
          fSernum := Sernum  ;  fConite := Conite  ;  fContrt := Contrt
        *-If fContrt $ "FCL"                              // 12.12.24  Solicitado por rchavez
        *-   fContbm := Contcn  ;  fContbr := Contcr      // 12.12.24
        *-Else                                            // 12.12.24
             fContbm := Contbm  ;  fContbr := Contbr
        *-EndIf                                           // 12.12.24
          fContpi := Contpi  ;  fContbi := Contbi
          fContpm := Contpm  ;  fConclb := Conclb  ;  fContpr := Contpr
          fConttm := Conttm  ;  fConttr := Conttr  ;  xAuxtbm := Contbm

          DbSelect(M_CONOCIMIENTO, 1)
          DbSeek( fSernum+fConite )
          fConlin := Conlin  ;  fPuecod := Puecod
          fConmdr := Conmdr  ;  fConhjo := Conhjo
          fConcra_2:= Concra_2; fConcra := Concra
          fLindes := DarItem(TAB_GENERAL,1, "02"+fConlin, 'Grlids')
          fPuedes := DarItem(T_PUERTOS,1, fPuecod, 'Puedes')
          fPuepto := (T_PUERTOS)->Puecod
**        fTrfcod := Trfcod

          DbSelect(M_SERVICIOS, 1)
          DbSeek( fSernum )
          fSernav := Sernav  ;  fServje := Servje  ;  fSerfud := Serfud
          fSerflg := Serflg  ;  fSernma := Sernma  ;  fSerori := Serori
          fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
**        @05, 58 Say fTrfdes Color C_Intenso
          @06, 18 Say fSernum
          If allTrim((M_VOLANTES)->Comatt) == "ZZ"
             @06, 44 Say DarItem(T2_TARIFAS,1,allTrim((M_VOLANTES)->Comatt),"allTrim(Trfdes)") Color C_INTENSO
          EndIf
          @07, 18 Say fSernav +' '+ Left(fNavdes,20)
          @07, 58 Say fServje
          @08, 18 Say fSerflg
          @08, 58 Say Tran(fSernma, '@R 9999-999999')
          @09, 18 Say fConlin +' '+ Left(fLindes, 20)
          @09, 58 Say fPuecod +' '+ Left(fPuedes, 12)
          @10, 18 Say fConmdr
          @10, 58 Say Left(fConhjo,20)
          @11, 18 Say fContrt

          Clear Gets
       Else
          Error("Numero de Volante no existe")
          fVolnum := Space(8)  ;  lOkey:= .F.
       EndIf
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkServ13( fSernum )
    Local lOkey:= .T.

    fSernum := Padl(Val(fSernum),6,'0')
    DbSelect(M_SERVICIOS, 1)
    If DbSeek( fSernum )
       fSernav := Sernav  ;  fServje := Servje  ;  fSerfud := Serfud
       fSerflg := Serflg  ;  fSernma := Sernma  ;  fSerori := Serori
       fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
       @07, 18 Say fSernav +' '+ Left(fNavdes,20)
       @07, 58 Say fServje
       @08, 18 Say fSerflg
       @08, 58 Say Tran(fSernma, '@R 9999-999999')
    Else
       Error("Numero de Servicio no existe")
       lOkey:= .F.  ;  fSernum := Space(6)
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function LineasVol( fConlin )
    Local lOkey := .T., bSet:= SetKey(F4,"")

    DbSelect(M_CONOCIMIENTO, 2)
    If Empty(fConlin) .Or. DbSeek(' '+fSernum+fConlin)
       fLindes := DarItem(TAB_GENERAL,1, "02"+fConlin, 'Grlids')
       If Empty(fConlin)
          cKeyDispl := ' '+ fSernum
          cDisplay  := "Conlin +' '+ Puecod +' '+ Left(Conmdr,12) +' '+" +;
                       "Conhjo +' '+ Left(Condma,10)"
       Else
          cKeyDispl := ' '+ fSernum+fConlin+fPuecod
          cDisplay  := "Left(Conmdr,15) +' '+ Conhjo +' '+ Left(Condma,10)"
       EndIf
    Else
       Error("Codigo de Linea no existe en buque")  ;  lOkey:= .F.
    EndIf
    SetKey(F4,bSet)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function PuertosVol( fPuecod )
    Local lOkey := .T., bSet:= SetKey(F4,"")

    DbSelect(M_CONOCIMIENTO, 2)
    If DbSeek(' '+fSernum+fConlin+fPuecod)
       fPuedes := DarItem(T_PUERTOS,1, fPuecod, 'Puedes')
       fPuepto := (T_PUERTOS)->Puecod
    Else
       Error("Codigo de Puerto no existe en buque")  ;  lOkey:= .F.
    EndIf
    SetKey(F4,bSet)

Return( lOkey )


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkBlMadre( fConmdr )
    Local lOkey:= .T., bSet := SetKey(F4, ""), cAuxDp, cAuxKp, lLee := .F.

    DbSelect(M_CONOCIMIENTO, 2)
    If Empty(fConmdr )
       //
    ElseIf fConmdr==Conmdr
       lLee := .T.
    ElseIf DbSeek( ' '+ fSernum+fConlin+fPuecod+fConmdr)
       DbSkip()  ;  lOkey:= .F.
       If fConmdr==Conmdr
          cAuxDp := "Conhjo +' '+ Left(Condma,20)"
          cAuxKp := ' '+ fSernum + Conlin + Puecod + Left(Conmdr,22)
          ViewWin(M_CONOCIMIENTO,2, cAuxKp, {cAuxDp}, "Conmdr"," Conocimientos ")
          If Lastkey() == ENTER .And. !Empty(Conite)
             lLee := .T.
          EndIf
       Else
          DbSkip(-1)  ;  lLee := .T.
       EndIf
    ElseIf Empty(fConlin)
       lOkey:= .F.
       cAuxDp := "Conlin +' '+ Puecod +' '+ Left(Conmdr,12) +' '+" +;
                 "Conhjo +' '+ Left(Condma,10)"
       cAuxKp := ' '+ fSernum
       ViewWin(M_CONOCIMIENTO,2, cAuxKp, {cAuxDp}, "Conmdr"," Conocimientos ")
       If Lastkey() == ENTER .And. !Empty(Conite)
          lLee := .T.
       EndIf
    Else
       Error("Numero de conocimiento no existe")  ;  lOkey := .F.
    EndIf

    If lLee
       fConite := Conite  ;  fConlin := Conlin  ;  fPuecod := Puecod
       fConhjo := Conhjo  ;  fContci := Contci
       fConcra_2:= Concra_2; fConcra := Concra
       fLindes := DarItem(TAB_GENERAL,1, "02"+fConlin, 'Grlids')
       fPuedes := DarItem(T_PUERTOS,1, fPuecod, 'Puedes')
       fPuepto := (T_PUERTOS)->Puecod

       DbSelect(M_TRATOS, 1)
       If DbSeek(fSernum+fConite)
          DbSkip()
          If fSernum+fConite != Sernum+Conite
             DbSkip(-1)
             fContrt := Contrt
           *-If fContrt $ "FCL VEI"  // 12.12.24 solicitado por rchavez
             If fContrt == "VEI"     // 12.12.24
                fContbm := Contcn  ;  fContbr := Contcr
             Else
                fContbm := Contbm  ;  fContbr := Contbr
             EndIf
             fConclb := Conclb  ;  fContpm := Contpm  ;  fContpr := Contpr
             fConttm := Conttm  ;  fConttr := Conttr  ;  fVolnum := Volnum
             xAuxtbm := Contbm  ;  fContpi := Contpi  ;  fContbi := Contbi
             Clear Gets
             @05, 18 Say fVolnum +' '+ fVolite
             @06, 18 Say fSernum
             @09, 18 Say fLindes +' '+ Left(fLindes, 20)
             @09, 58 Say fPuecod +' '+ Left(fPuedes, 12)
             @10, 18 Say fConmdr
             @11, 18 Say fContrt
          EndIf
       EndIf
       @10, 58 Say Left(fConhjo,20)
       lOkey:= .T.
    EndIf
    SetKey(F4, bSet)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkTratos()
    Local lOkey := .T., bSet := SetKey(F4, NIL)

    DbSelect(M_TRATOS, 1)
    If Lastkey() == ARROW_UPP
       //
    ElseIf DbSeek(fSernum+fConite+fContrt)
     *-If fContrt $ "FCL VEI"   // 12.12.24 solicitado por rchavez
       If fContrt == "VEI"      // 12.12.24
          fContbm := Contcn  ;  fContbr := Contcr
       Else
          fContbm := Contbm  ;  fContbr := Contbr
       EndIf
       fConclb := Conclb  ;  fContpm := Contpm  ;  fContpr := Contpr
       fConttm := Conttm  ;  fConttr := Conttr  ;  fVolnum := Volnum
       xAuxtbm := Contbm  ;  fContpi := Contpi  ;  fContbi := Contbi
       Clear Gets
       @05, 18 Say fVolnum +' '+ fVolite
       @06, 18 Say fSernum
       @09, 18 Say fLindes +' '+ Left(fLindes, 20)
       @09, 58 Say fPuecod +' '+ Left(fPuedes, 12)
       @10, 18 Say fConmdr
       @11, 18 Say fContrt
    Else
       Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
       lOkey := .F.
    EndIf
    SetKey(F4, bSet)

Return( lOkey )

Function WheBl1Madre()

   If Empty(fConlin)
      cKeyDispl := ' '+ fSernum
      cDisplay  := "Conlin +' '+ Puecod +' '+ Left(Conmdr,12) +' '+" +;
                   "Conhjo +' '+ Left(Condma,10)"
   Else
      cKeyDispl := ' '+ fSernum+fConlin+fPuecod
      cDisplay  := "Left(Conmdr,15) +' '+ Conhjo +' '+ Left(Condma,10)"
   EndIf

Return( .T. )

Function WheBl2Madre()

    SetKey(F4, {|| ViewWin(M_CONOCIMIENTO,2, cKeyDispl, { cDisplay },;
               "Conmdr", " Conocimientos ") } )
Return( .T. )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CntVolante( fCntnum )
    Local lOkey := .F., cKeyPad := fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4)

    DbSelect(M_CONTENEDOR, 2)
    If Empty(fCntnum)
       Error("Ingrese numero de contenedor")
    ElseIf DbSeek( cKeyPad )
       DbSkip()
       If cKeyPad == Sernum+Subs(Cntnum,5,7)+Subs(Cntnum,1,4)
          ViewWin(M_CONTENEDOR, 2, cKeyPad, aCntView, "Cntnum", " Contenedores ")
          If Lastkey() == ENTER .And. !Empty(Cntite)
             lOkey:= .T.  ;   fConite := Conite   ;   fContrt := Contrt
          Endif
       Else
          DbSkip(-1)      ;   fConite := Conite
          DbSelect(M_TRATOS, 1)
          DbSeek( fSernum+fConite )
          DbSkip()
          If fSernum+fConite == Sernum+Conite
             ViewWin(M_TRATOS, 1, fSernum+fConite, aTrtView, "Contrt", " Tratamientos ")
             If Lastkey() == ENTER .And. !Empty(Contrt)
                lOkey:=.T.;   fContrt := Contrt
             Endif
          Else
             DbSkip(-1)   ;   fContrt := Contrt   ;   lOkey:=.T.
          EndIf
       EndIf

       If lOkey
          DbSelect(M_CONOCIMIENTO, 1)
          DbSeek( fSernum+fConite )
          fConlin := Conlin  ;  fPuecod := Puecod  ;  fConmdr := Conmdr
          fConhjo := Conhjo  ;  fContci := Contci
          fConcra_2:= Concra_2; fConcra := Concra
          fLindes := DarItem(TAB_GENERAL,1, "02"+fConlin, 'Grlids')
          fPuedes := DarItem(T_PUERTOS,1, fPuecod, 'Puedes')
          fPuepto := (T_PUERTOS)->Puecod

          DbSelect(M_TRATOS, 1)
          DbSeek( fSernum+fConite+fContrt )
        *-If fContrt $ "FCL VEI"   // 12.12.24 solicitado por rchavez
          If fContrt == "VEI"      // 12.12.24
             fContbm := Contcn  ;  fContbr := Contcr
          Else
             fContbm := Contbm  ;  fContbr := Contbr
          EndIf
          fVolnum := Volnum  ;  fContpm := Contpm  ;  fConclb := Conclb
          fContpr := Contpr  ;  fConttm := Conttm  ;  fConttr := Conttr
          xAuxtbm := Contbm  ;  fContpi := Contpi  ;  fContbi := Contbi

          DbSelect(M_SERVICIOS, 1)
          DbSeek( fSernum )
          fSernav := Sernav  ;  fServje := Servje  ;  fSerfud := Serfud
          fSerflg := Serflg  ;  fSernma := Sernma  ;  fSerori := Serori
          fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
          @05, 18 Say fVolnum +' '+ fVolite
          @06, 18 Say fSernum
          @09, 18 Say fConlin +' '+ Left(fLindes, 20)
          @09, 58 Say fPuecod +' '+ Left(fPuedes, 12)
          @10, 18 Say fConmdr
          @10, 58 Say Left(fConhjo,20)
          @11, 18 Say fContrt

          Clear Gets
       EndIf
    Else
       Error("Numero de contenedor no existe")
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                            Contenedores                               -*
*-------------------------------------------------------------------------*
Procedure PrnV131()
    Local cFileTxt := FileTmp(), nCnt:= 0, lPrimero := .T.
    Local cDfPeso, nReg:= Recno()
    Local ii
    Priva lAdicional:= .F., lDifPeso

    Mensaje("Generando Reporte", " Procesando ", C_Accion)
    cHtml:= Memoread(PATH_PTL+"volante.htm")

    Print_On( cFileTxt )
    ?? Chr(ESC) + Chr(67) + Chr(33)
    ?? Typelet( L_CONDENSADO )
    CabV13()  ;  DetV13()
    cDfPeso := If(lDifPeso, 'C.E. CON DIFERENCIA DE PESO +/- 5%', Space(34))

    ? Padc('R E C I B I D O', 107)
    ? 'Item  Cnt.Manifest. Tm Cnt.Descargad  Peso Bruto Kg  Tara  Peso Neto Kg   Tarja #      Sello Manif            Sello Recib'

    cDetalle:= "<tr><td class='line'>Item</td><td class='line'>Cnt.Manifest.</td><td class='line'>Tm</td>"
    cDetalle+= "<td class='line'>Cnt.Descargad</td>"
    cDetalle+= "<td class='line'>Peso Bruto Kg</td>"
    cDetalle+= "<td class='line'>Tara</td>"
    cDetalle+= "<td class='line'>Peso Neto Kg</td>"
    cDetalle+= "<td class='line'>Tarja #</td>"
    cDetalle+= "<td class='line'>Sello Manif</td>"
    cDetalle+= "<td class='line'>Sello Recib</td></tr>"+CRLF

    DbSeek( fSernum+fConite+fContrt )
    While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
     *-fCntite := Cntite  ;  fCntnum := Cntnum  ;  fCntsll := Left(Cntsll,22)
       fCntite := Cntite  ;  fCntnum := Cntnum  ;  fCntsll := Cntsll
       fCnttam := Cnttam  ;  fCntnur := Cntnur  ;  fCnttre := Cnttre
     *-fCntsll_2:= Left(Cntsll_2,22)
       fCntsll_2:= Cntsll_2

       Select(M_TARJAS)
       DbSeek(fSernum+fConite+fContrt+fCntite)
       fTarnum := Tarnum  ;  fTarpes := Tarpes

       ? ' '+ fCntite +'  '+ Tran(fCntnum, '@R XXXX 999999-9') +' '
       ?? fCnttam +' '+If(Empty(fCntnur), Space(13), Tran(fCntnur, '@R XXXX 999999-9')) +' '
       ?? Tran2(fTarpes,'999,999,999.999') +' '
       ?? Tran(fCnttre,'9999') +' '
       ?? Tran2(fTarpes-fCnttre,'999,999,999.999') +' '
       ?? fTarnum +' '+ Left(fCntsll,22)+' '+Left(If(!Empty(fCntsll_2),fCntsll_2,fCntsll),22)


       aCntsll:= Split(fCntsll,"/")
       ffCntsll:= ""
       If Len(aCntsll) > 3
          For ii:= 1 To Len(aCntsll)
              If !Empty(ffCntsll)
                 ffCntsll+= "/"
              EndIf
              ffCntsll+= If(ii % 2 == 0,"<br>","")
              ffCntsll+= aCntsll[ii]
          Next
       Else
          ffCntsll:= fCntsll
       EndIf

       aCntsll:= Split(fCntsll_2,"/")
       ffCntsll_2:= ""
       If Len(aCntsll) > 3
          For ii:= 1 To Len(aCntsll)
              If !Empty(ffCntsll_2)
                 ffCntsll_2+= "/"
              EndIf
              ffCntsll_2+= If(ii % 2 == 0,"<br>","")
              ffCntsll_2+= aCntsll[ii]
          Next
       Else
          ffCntsll_2:= fCntsll_2
       EndIf

       cDetalle+= "<tr><td class='line'>"+fCntite+"</td>"
       cDetalle+= "<td nowrap class='line'>"+Tran(fCntnum, '@R XXXX 999999-9')+"</td>"
       cDetalle+= "<td class='line'>"+fCnttam+"</td>"
       cDetalle+= "<td nowrap class='line'>"+Tran(fCntnur, '@R XXXX 999999-9')+"</td>"
       cDetalle+= "<td nowrap class='line'>"+allTrim(Tran2(fTarpes,'999,999,999.999'))+"</td>"
       cDetalle+= "<td nowrap class='line'>"+allTrim(Tran(fCnttre,'9,999'))+"</td>"
       cDetalle+= "<td nowrap class='line'>"+allTrim(Tran2(fTarpes-fCnttre,'999,999,999.999'))+"</td>"
       cDetalle+= "<td nowrap class='line'>"+fTarnum+"</td>"
       cDetalle+= "<td class='line'>"+allTrim(ffCntsll)+"</td><td class='line'>"+allTrim(If(!Empty(ffCntsll_2),ffCntsll_2,ffCntsll))+"</td></tr>"+CRLF

       nCnt ++
       If lPrimero .And. nCnt == 4
          ?
          ? 'Observ.: ' + fVolobs
          ? 'Consig.: ' + DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,40)')
          ? ; ?
          ? cDfPeso + Space(25) + '-------------------------'
          ?           Space(59) + '      Firma - Sello      '
          Eject  ;  nCnt := 0  ;  lPrimero := .F.  ;  lAdicional := .T.
       ElseIf nCnt == 10
          ? ; ? ; ? ; ? ; ?
          ? Space(59) + '-------------------------'
          ? Space(59) + '      Firma - Sello      '
          Eject  ;  nCnt := 0
       EndIf

       DbSelect( cAuxFile )
       DbSkip()
       If fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. nCnt == 0
          CabV13()
          ? Padc('R E C I B I D O', 107)
        *-? 'Item Cnt.Manifestado  Tama¤o  Ubi.  Cnt.Descargado  Tara  Nro.Tarja       Peso        Sello'
        *-? 'Item  Cnt.Manifest. Tm Cnt.Descargad Tara Tarja #      Peso Kg             Sello Manif                    Sello Recib'
          ? 'Item  Cnt.Manifest. Tm Cnt.Descargad  Peso Bruto Kg  Tara  Peso Neto Kg   Tarja #      Sello Manif            Sello Recib'
       EndIf
    Enddo

    If lPrimero
       For I:=nCnt+1 To 4
          ?
       Next
       ?
       ? 'Observ.: ' + fVolobs
       ? 'Consig.: ' + DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,40)')
       ? ; ?
       ? cDfPeso + Space(25) + '-------------------------'
       ?           Space(59) + '      Firma - Sello      '
       ? ; Eject
    ElseIf nCnt != 0
       For I:=nCnt+1 To 10
          ?
       Next
       ? ; ? ; ? ; ? ; ?
       ? cDfPeso + Space(25) + '-------------------------'
       ?           Space(59) + '      Firma - Sello      '
       ? ; Eject
    EndIf

    cHtml:= StrTran(cHtml,"<#DETALLE#>",cDetalle)
    cHtml:= StrTran(cHtml,"<#VOLOBS#>",allTrim(fVolobs))
    cHtml:= StrTran(cHtml,"<#CLIDES#>",allTrim((M_CLIENTES)->Clides))
    cHtml:= StrTran(cHtml,"<#DIFPES#>",allTrim(cDfPeso))

    ?? Typelet( L_CONDENSADO, FALSE)
    ?? Chr(ESC) + "@"
    Print_Off()  ;  Mensaje()
  *-GrabaHtm()
    GrabaHtm(cFileHtm,cVolname,cHtml)

  *-If nKey == F7
  *-   ViewFile(cFileTxt, 150, 5,1,22,78,TRUE,TRUE)
  *-Else

       CopyHtmToPdf(cVolName,"V")
       nn:= LF_Fcreate(PATH_TMP+cVolname+".pd0")
       Fclose(nn)
  *-EndIf

    Ferase(cFileTxt)
    DbGoto( nReg )

    getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return

*-------------------------------------------------------------------------*
*-                          Mercaderia Suelta                            -*
*-------------------------------------------------------------------------*
Procedure PrnV132()
    Local cFileTxt := FileTmp(), nMer:= 0, lPrimero := .T.
    Local cDfPeso, nReg:= Recno()
    Priva lAdicional:= .F., lDifPeso

    Mensaje("Generando Reporte", " Procesando ", C_Accion)
    cHtml:= Memoread(PATH_PTL+"volante.htm")

    Print_On( cFileTxt )
    ?? Chr(ESC) + Chr(67) + Chr(33)
    ?? Typelet( L_CONDENSADO )
    CabV13()  ;  DetV13()
    cDfPeso := If(lDifPeso, 'C.E. CON DIFERENCIA DE PESO +/- 5%', Space(34))

    ? Padc('R E C I B I D O', 107)
    ? 'Item Bultos  Clase  Ubi.         Marca Descargada         Nro.Tarja       Peso       Observaciones'

    cDetalle:= "<tr><td class='line'>Item</td><td class='line'>Bultos</td><td class='line'>Clase</td><td class='line'>Ubi.</td>"
    cDetalle+= "<td class='line'>Mercaderia Descargado</td><td class='line'>Nro.Tarja</td><td class='line'>Peso Kg</td><td class='line'>Observaciones</td></tr>"+CRLF

    DbSeek( fSernum+fConite+fContrt )
    While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
       fMerite := Merite  ;  fMerbre := Merbre  ;  fMerpre := Merpre

       Select(M_TARJAS)
       DbSeek(fSernum+fConite+fContrt+fMerite)
     *-While fSernum+fConite+fContrt+fMerite == Sernum+Conite+Contrt+Merite .And. !Eof()

          ? ' '+ fMerite +' '+ Tran(Tarblt, '999999') +'   '+ Tarclb +'   '+;
            '    '+'  '+ Left(Tardma, 30) +'   '+ Tarntd +'   '+;
            Tran(Tarpes,'999,999,999.999') +' ' + Tarobs

          cDetalle+= "<tr><td class='line'>"+fMerite+"</td><td class='line'>"+allTrim(Tran(Tarblt, '999,999'))+"</td><td class='line'>"+Tarclb+"</td>"
          cDetalle+= "<td class='line'>&nbsp</td><td class='line'>"+allTrim(Tardma)+"</td><td class='line'>"+Tarntd+"</td><td class='line'>"+allTrim(Tran(Tarpes,'999,999,999.999'))+"</td>"
          cDetalle+= "<td class='line'>"+allTrim(Tarobs)+"</td></tr>"+CRLF

          nMer ++
          If lPrimero .And. nMer == 4
             ?
             ? 'Observ.: ' + fVolobs
             ? 'Consig.: ' + DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,40)')
             ? ; ?
             ? cDfPeso + Space(25) + '-------------------------'
             ?           Space(59) + '      Firma - Sello      '
             ?  ;  Eject  ;  nMer := 0  ;  lPrimero := .F.  ;  lAdicional := .T.
          ElseIf nMer == 10
             ? ; ? ; ? ; ? ; ?
             ? Space(59) + '-------------------------'
             ? Space(59) + '      Firma - Sello      '
             ?  ;  Eject  ;  nMer := 0
          EndIf
     *-   DbSkip()
     *-   If fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. nMer == 0
     *-      CabV13()
     *-      ? Padc('R E C I B I D O', 107)
     *-      ? 'Item Bultos  Clase  Ubi.         Marca Descargada         Nro.Tarja       Peso Kg    Observaciones'
     *-   EndIf
     *-Enddo

       DbSelect( cAuxFile )
       DbSkip()
       If fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. nMer == 0
          CabV13()
          ? Padc('R E C I B I D O', 107)
          ? 'Item Bultos  Clase  Ubi.         Marca Descargada         Nro.Tarja       Peso Kg    Observaciones'
       EndIf
    Enddo

    If lPrimero
       For I:=nMer+1 To 4
          ?
       Next
       ?
       ? 'Observ.: ' + fVolobs
       ? 'Consig.: ' + DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,40)')
       ? ; ?
       ? cDfPeso + Space(25) + '-------------------------'
       ?           Space(59) + '      Firma - Sello      '
       ? ; Eject
    ElseIf nMer != 0
       For I:=nMer+1 To 10
          ?
       Next
       ? ; ? ; ? ; ? ; ?
       ? cDfPeso + Space(25) + '-------------------------'
       ?           Space(59) + '      Firma - Sello      '
       ? ; Eject
    EndIf

    cHtml:= StrTran(cHtml,"<#DETALLE#>",cDetalle)
    cHtml:= StrTran(cHtml,"<#VOLOBS#>",allTrim(fVolobs))
    cHtml:= StrTran(cHtml,"<#CLIDES#>",allTrim((M_CLIENTES)->Clides))
    cHtml:= StrTran(cHtml,"<#DIFPES#>",allTrim(cDfPeso))

    ?? Typelet( L_CONDENSADO, FALSE)
    ?? Chr(ESC) + "@"
    Print_Off()  ;  Mensaje()
  *-GrabaHtm()
    GrabaHtm(cFileHtm,cVolname,cHtml)

  *-If nKey == F7
  *-   ViewFile(cFileTxt, 130, 5,1,22,78,TRUE,TRUE)
  *-Else

       CopyHtmToPdf(cVolName,"V")
       nn:= LF_Fcreate(PATH_TMP+cVolname+".pd0")
       Fclose(nn)
  *-EndIf

    Ferase(cFileTxt)
    DbGoto( nReg )

    getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return

*-------------------------------------------------------------------------*
*-                              Vehiculos                                -*
*-------------------------------------------------------------------------*
Procedure PrnV133()
    Local cFileTxt := FileTmp(), cDfPeso
    Priva lAdicional := .F., lDifPeso := .F.

    Mensaje("Generando Reporte", " Procesando ", C_Accion)
    cHtml:= Memoread(PATH_PTL+"volante.htm")

    Print_On( cFileTxt )
    ?? Chr(ESC) + Chr(67) + Chr(33)
    ?? Typelet( L_CONDENSADO )
    CabV13()  ;  DetV13()
    cDfPeso := If(lDifPeso, 'C.E. CON DIFERENCIA DE PESO +/- 5%', Space(34))

    ? Padc('R E C I B I D O', 107)
    ? 'Item   Cha.Manifestado    Llave   Cha.Descargado    Nro.Tarja       Peso Kg'

    cDetalle:= "<tr><td class='line'>Item</td><td class='line'>Chasis Manifestado</td><td class='line'>Llave</td>"
    cDetalle+= "<td class='line'>Chasis Descargado</td><td class='line'>Nro.Tarja</td><td class='line'>Peso Kg</td></tr>"+CRLF

    fVeiite := Veiite  ;  fVeichm := Veichm
    fVeichr := Veichr  ;  fVeipre := Veipre
    fVeilla := Veilla

    Select(M_TARJAS)
    DbSeek(fSernum+fConite+fContrt+fVeiite)
    fTarnum := Tarnum

    ? ' '+ fVeiite +'   '+ fVeichm +' '+ fVeilla +'   '+;
      fVeichr +' '+ fTarnum +'    '+ Tran(fVeipre,'999,999,999.999')

    cDetalle+= "<tr><td class='line'>"+fVeiite+"</td><td class='line'>"+fVeichm+"</td><td class='line'>"+If(!Empty(fVeilla),fVeilla,"&nbsp")+"</td>"
    cDetalle+= "<td class='line'>"+fVeichr+"</td><td class='line'>"+fTarnum+"</td><td class='line'>"+allTrim(Tran(fVeipre,'999,999,999.999'))+"</td></tr>"+CRLF

    ? ; ? ; ? ; ?
    ? 'Observ.: ' + fVolobs
    ? 'Consig.: ' + DarItem(M_CLIENTES, 1, fClicod, 'Left(Clides,40)')
    ? ; ?
    ?  cDfPeso + Space(25) + '-------------------------'
    ?            Space(59) + '      Firma - Sello      '

    cHtml:= StrTran(cHtml,"<#DETALLE#>",cDetalle)
    cHtml:= StrTran(cHtml,"<#VOLOBS#>",allTrim(fVolobs))
    cHtml:= StrTran(cHtml,"<#CLIDES#>",allTrim((M_CLIENTES)->Clides))
    cHtml:= StrTran(cHtml,"<#DIFPES#>",allTrim(cDfPeso))

    ? ; ?? Typelet( L_CONDENSADO, FALSE)
    Eject
    ?? Chr(ESC) + "@"
    Print_Off()  ;  Mensaje()
  *-GrabaHtm()
    GrabaHtm(cFileHtm,cVolname,cHtml)

  *-If nKey == F7
  *-   ViewFile(cFileTxt, 130, 5,1,22,78,TRUE,TRUE)
  *-Else

       CopyHtmToPdf(cVolName,"V")
       nn:= LF_Fcreate(PATH_TMP+cVolname+".pd0")
       Fclose(nn)
  *-EndIf

    Ferase(cFileTxt)
    DbSelect( cAuxFile )

  *-getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabV13()
    Local cAuxVol := fVolnum+If(Empty(fVolite),"", "-"+Padl(Ltrim(fVolite),3,'0'))
    Local _Talpor := DarItem(TAB_GENERAL,1,"70"+fSerori,"StrTran(allTrim(Grlids),';','-')")

    ? PadR(Upper(DS_EMPRESA),107)
    ? Space(91) + 'FECHA : ' + Dtoc(fVolfre)
    ? Padc('V O L A N T E  NRO. '+ cAuxVol+If(lRtf,"R",""), 107)
    ? If(lReimpVol, "R E I M P R E S I O N", Space(21)) + Space(22) +;
      If(lAdicional, '( A D I C I O N A L )', Space(21))
   ?? Space(27) + If(!Empty(fVolhre),'HORA  : ' + PosIns(fVolhre,3,":"),"")

    ? Repl('-', 107)
    ? 'Agencia de Aduana : ' + fAgecod +' '+;
      DarItem(T_AGENCIAS, 1, fAgecod,'Agedes') +' T.PORT: '+Left(_Talpor,12)+' Servicio       : '+ fSernum+fConite+fContrt
    ? 'Nave  : ' + fNavdes +'     Viaje : '+ fServje + Space(16) + 'Llegada        : '+ Dtoc(fSerflg)
    ? 'Linea : ' + fLindes +'     Puerto: '+ fPuepto +' '+ Left(fPuedes,16) + Space(3) +;
      'Nro.Manifiesto : '+ Tran(fSernma, '@R 9999-999999')
  *-? 'C.E.M : ' + fConmdr + Space(10) + 'C.E.H : ' + fConhjo +' F. de Descarga : '+ Dtoc(fSerfud)
    ? 'C.E.M : ' + fConmdr + ' - '+fConcra_2+' C.E.H : ' + fConhjo +' - '+fConcra+' F. Descarga : '+ Dtoc(fSerfud)

    ? Repl('-', 107)
    cVolname:= cAuxVol

    cHtml:= StrTran(cHtml,"<#REIMPRIME#>",If(lReimpVol,"R E I M P R E S I O N",""))
    cHtml:= StrTran(cHtml,"<#LOGO#>",PATH_PTL+LOGO)
    cHtml:= StrTran(cHtml,"<#DATE#>",Dtoc(fVolfre))
    cHtml:= StrTran(cHtml,"<#TIME#>",If(!Empty(fVolhre),PosIns(fVolhre,":",3),""))
    cHtml:= StrTran(cHtml,"<#VOLNUM#>",cAuxVol+If(lRtf,"R",""))
    cHtml:= StrTran(cHtml,"<#AGEDES#>",fAgecod+" "+allTrim((T_AGENCIAS)->Agedes))
    cHtml:= StrTran(cHtml,"<#SERORI#>",_Talpor)
    cHtml:= StrTran(cHtml,"<#SERNUM#>",fSernum+fConite+" "+fContrt)
    cHtml:= StrTran(cHtml,"<#NAVDES#>",allTrim(fNavdes))
    cHtml:= StrTran(cHtml,"<#SERVJE#>",allTrim(fServje))
    cHtml:= StrTran(cHtml,"<#SERFLG#>",Dtoc(fSerflg))
    cHtml:= StrTran(cHtml,"<#LINDES#>",allTrim(fLindes))
    cHtml:= StrTran(cHtml,"<#PUEDES#>",fPuepto+" "+allTrim(fPuedes))
    cHtml:= StrTran(cHtml,"<#SERNMA#>",Tran(fSernma, '@R 9999-999999'))
    cHtml:= StrTran(cHtml,"<#CONMDR#>",allTrim(fConmdr)+' - '+allTrim(fConcra_2))
    cHtml:= StrTran(cHtml,"<#CONHJO#>",allTrim(fConhjo)+' - '+allTrim(fConcra))
    cHtml:= StrTran(cHtml,"<#SERFUD#>",Dtoc(fSerfud))

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DetV13()
  *-Local fMerdes, fMerobs, nArea:= Select(), nPNeto
    Local fMerdes, nArea:= Select(), nPNeto

    Select( M_MERCADERIA )
    DbSeek(fSernum+fConite)
  *-fMerdes := Merdes  ;  fMerobs := Merobs  ;  nPNeto := fContpr-fConttr
    fMerdes := Merdes  ;  nPNeto := fContpr-fConttr
    lDifPeso:= If( (Abs(fContpm-nPNeto) * 100)/fContpm < 5, .F., .T.)

    ? '           Manifestado      Recibido        Tara           Netos         Malos       Faltos    Sobrantes   '
    ? 'Bultos :' + Tran(fContbm, '999,999,999') +'    '+;
      Tran(fContbr, '99,999,999') +Space(35) +'   '+ Tran(fContbi,'999,999') +Space(6)+;
      Tran(If(fContbm>fContbr, fContbm-fContbr, 0), '999,999') +Space(6)+;
      Tran(If(fContbm<fContbr, fContbr-fContbm, 0), '999,999')

    ? 'Peso Kg:' + Tran2(fContpm, '9,999,999.999') +'  '+;
      Tran2(fContpr, '9,999,999.999') +Space(4)+ Tran(fConttr, '9,999,999')+;
      Space(4) + Tran2(nPNeto, '9,999,999.999')+' '+;
      Tran(fContpi, '9,999,999.999') +' '+;
      Tran(If(fContpm>nPNeto, fContpm-nPNeto, 0), '9,999,999.999') +' '+;
      Tran(If(fContpm<nPNeto, nPNeto-fContpm, 0), '9,999,999.999')
    ?
    ? 'Carga Manifestada : ' + 'QDC ' + fMerdes
    ? 'Contenido         : ' + Tran(xAuxtbm, '9,999,999') +' '+;
      DarItem(TAB_GENERAL, 1, '07'+fConclb, 'Grlids')

    cHtml:= StrTran(cHtml,"<#CONTBM#>",allTrim(Tran(fContbm, '999,999,999')))
    cHtml:= StrTran(cHtml,"<#CONTBR#>",allTrim(Tran(fContbr, '999,999,999')))
    cHtml:= StrTran(cHtml,"<#CONTBF#>",allTrim(Tran(If(fContbm>fContbr, fContbm-fContbr, 0), '999,999')))
    cHtml:= StrTran(cHtml,"<#CONTBS#>",allTrim(Tran(If(fContbm<fContbr, fContbr-fContbm, 0), '999,999')))
    cHtml:= StrTran(cHtml,"<#CONTPM#>",allTrim(Tran(fContpm, '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#CONTPR#>",allTrim(Tran(fContpr, '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#CONTTR#>",allTrim(Tran(fConttr, '9,999,999')))
    cHtml:= StrTran(cHtml,"<#CONTPN#>",allTrim(Tran2(nPNeto, '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#CONTBI#>",allTrim(Tran(fContbi,'999,999')))
    cHtml:= StrTran(cHtml,"<#CONTPI#>",allTrim(Tran(fContpi, '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#CONTPF#>",allTrim(Tran(If(fContpm>nPNeto, fContpm-nPNeto, 0), '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#CONTPS#>",allTrim(Tran(If(fContpm<nPNeto, nPNeto-fContpm, 0), '9,999,999.999')))
    cHtml:= StrTran(cHtml,"<#MERDES#>",allTrim(fMerdes))
    cHtml:= StrTran(cHtml,"<#AUXTBM#>",allTrim(Tran(xAuxtbm, '9,999,999'))+" "+allTrim((TAB_GENERAL)->Grlids))

    Select( nArea )

Return

Function SeFacturo(cDbf, nNtx, cKey)
    Local lOkey := .F., nArea := Select()

    DbSelect(cDbf, nNtx)
    If DbSeek( cKey )
      While Volnum+allTrim(Volite) == cKey .And. !Eof()
      *-If Facsit != "0" .and. !ChkNCxAnula(M_FACTURAS,9,Facnum,"allTrim(Facnfa)","Facsit+Factip == '1C'") // 13-06-19
        If Factip <> "O" .and. Facsit != "0" .and. !ChkNCxAnula(M_FACTURAS,9,Facnum,"allTrim(Facnfa)","Facsit+Factip == '1C'") // 13-06-19
           lOkey := .T.;  Exit
        EndIf
        dbSkip()
      End
    EndIf

    Select( nArea )
Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Crea_OT(aBuscar)
   Local nArea:= Sele()  , fTseimp:= 0, i:= 0
   Local fOrdnum, fOrdfre, fOrdsrv, fOrddsv, fOrdmnd:= "", fOrdxml, nValcan
   Local fOsfrub, nValaux

   DbSelect(T_TARIFA_SERV,1)
   For i:= 1 To Len(aBuscar)
       If DbSeek(aBuscar[i])
          While aBuscar[i] == Tsetip+Tsecod .and. !eof()
             If Tseabs == "F"                    // Aplicaci¢n de F¢rmula
                cFrm:= strTran(alltrim(Tsefrm),CRLF,"")
                cFrm:= strTran(cFrm,Chr(10),"")
                cFrm:= strTran(cFrm,Chr(141),"")
             Else
                cFrm:= "Tseimp"
             EndIf

             fOrdmnd:= Tsemnd
             If fOrdmnd <> TRF_MND
                cFrm += If(fOrdmnd == "D","*","/")+"nCambio"
                fOrdmnd:= TRF_MND
             EndIf
             fTseimp:= nRound(&cFrm,11,2)

             If !Empty(Tsecnt)
                If Tsecnt $ "20.40"
                   nValcan:= &("nTotC"+Tsecnt)
                ElseIf Tsecnt == "MS"
                   nValcan:= fContpr/1000
                Else
                   nValcan:= nTotVEI
                EndIf
                nValaux:= If(!Empty(Tseaux),Val(Tseaux),nValcan)
                fOrdxml:= Fmto1mp(nValaux)+";"+Fmto1mp(fTseimp/nValcan)+";"+Tseclb
             Else
                fOrdxml:= If(!Empty(Tseaux),allTrim(Tseaux),"1")+";"+Fmto1mp(fTseimp)+";"+Tseclb
             EndIf

             fOrdfre:= Date()
             fOrdsrv:= Tsespo
             fOrddsv:= Rtrim(Tsedes)
             fOsfrub:= Osfrub

             ji:= At("[%N",fOrddsv)
             jf:= At("]",fOrddsv)
             If ji > 0 .and. jf > 0
                jjCad:= SubS(fOrddsv,ji,(jf-ji)+1)
                jjFrm:= StrTran(jjCad,"%N",allTrim(Str(nTotC20+nTotC40,7)))
                jjFrm:= StrTran(jjFrm,"[","")
                jjFrm:= StrTran(jjFrm,"]","")
                jjFrm:= &jjFrm
                fOrddsv:= StrTran(fOrddsv,jjCad,allTrim(Str(jjFrm,7)))
             EndIf

             DbSelect(M_ORDEN_TRAB,1)
             If fTseimp > 0 .and. Recordadd()
                fOrdnum:= GenCodigo("6", TRUE)
                Repl Ordnum With fOrdnum, Volnum With fVolnum
                Repl Volite With fVolite, Ordfre With fOrdfre
                Repl Agecod With fAgecod, Ordsrv With fOrdsrv
                Repl Orddsv With fOrddsv, Ordimp With fTseimp
                Repl Ordprn With Chr(0) , Ordsit With "P"
                Repl Imgflg With Flag(Imgflg)
                Repl Ordxml With fOrdxml, Osfrub With fOsfrub
                Repl Ordmnd With fOrdmnd
                DbCommit(); DbUnlock()
             EndIf
             Select(T_TARIFA_SERV)
             DbSkip()
          End
       EndIf
   Next
   Select(nArea)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure FactxVol(lVolante)
   Local fVolite2, x:= 1, nArea:= Sele(), bBlock:= SetKey(F3, NIL)
   Local aFacnum2:= {}, fFacnum, fTracod, fTrfcod2
   Local cBuscar:= "", nGoto, nIndi
   Priva aFacnum:= {}, fTradls, fTrfs_p

   fVolite2:= If(lVolante,If(fContrt == "VEI",PadL(Val((M_VEHICULOS)->Veiite),3,'0'),fVolite),fVolite)
   nGoto:= (M_FACTURAS)->(Recno()); nIndi:= (M_FACTURAS)->(IndexOrd())
   DbSelect(M_FACTURAS,1,)
   If DbSeek(fVolnum+fVolite2)
      While fVolnum+fVolite2 == Volnum+Volite .and. !eof()
         If Facsit # "0"
            aadd(aFacnum2,Str(Factdf,3)+" "+Facnum+" "+Dtoc(Facfre)+" "+Facmnd+" "+Str(Factot,10,2)+" "+Pernum+"   "+Str(Factal,10,2))
         EndIf
         DbSkip()
      End
      DbSelect(M_FACTURAS,nIndi); DbGoto(nGoto)


      DbSelect(M_ORDEN_TRAB,2)
      DbSeek("F"+fVolnum+fVolite2)
      While "F"+fVolnum+fVolite2 == Ordsit+Volnum+Volite .and. !eof()
         If !Empty(Sgcnum)
            aadd(aFacnum,"    "+PadR(Sgcnum,8)+" "+DarItem(M_CHEQUES,1,Sgcnum,"Dtoc(Sgcfre)")+" "+Ordsrv+" "+Str(Ordimp,10,2))
         EndIf
         DbSkip()
      End

      If Len(aFacnum2) > 0; asort(aFacnum2); EndIf

      If fContrt == "STO"
         fTrfs_p := DarItem(T2_TARIFAS,1,fTrfcod,"Val(Trfs_p)")
         fTracod := (T2_TARIFAS)->Tracod
         If fTrfs_p > 0
            For i:= 1 To Len(aFacnum2)
                fFacnum := SubS(aFacnum2[i],5,8)
                cBuscar := DarItem(M_FACTURAS,2,fFacnum,"Sernum+Conite+Contrt")
                cBuscar += DarItem(D_FACTURAS,1,fFacnum,"Merite")
                cBuscar := fTracod+"MER"+DarItem(M_MERCADERIA,1,cBuscar,"Mertpo")
                fTradls := DarItem(T_TARIFA_ALMA,1,cBuscar,"Tradls")
                fFactdf := Val(Left(aFacnum2[i],3))
                aFacnum2[i]+= " "+VerPrdo(fVolnum+fFacnum,.F.)
            Next
         EndIf
      EndIf
      x:= Len(aFacnum)
      aSize(aFacnum,x+Len(aFacnum2))
      aCopy(aFacnum2,aFacnum,,,x+1)

      If Len(aFacnum) > 0
         Window(07,01,21,79," Documentos ")
         @08,02 Say "Dia Fac/SGC  Emision  M   Total    Permiso    Almacenaje  Periodos Almacenaje" Color C_INTENSO
         Showtecla({"Esc"},{"Salir"})
         aChoice(09,02,20,78,aFacnum,,"Navigate",x)
         Window(); Showtecla()
      EndIf
   Else
      Error("Volante aun no ha sido Facturado")
   EndIf
   SetKey(F3, bBlock)
   Select(nArea)

Return
*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Function Navigate(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2, cChar
   If nModo == 1                             //*------->  Top
      nPos:= Len(aFacnum)
   ElseIf nModo == 2                         //*------->  Bottom
      nPos:= 1
   Else
      If Chr(nKey) $ Chr(ESC)
         nReturn:= 0
      EndIf
   EndIf
Return(nReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Crea_OT2()
   Local fOrdnum, fOrdfre, fOrdsrv, fOrddsv, fOrdmnd:= "", fConcom_2
   Local fTseimp:= 0, cFrm:= ""
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local nValuni, nValcan, cValclb, cValglo
   Local fOsfrub, lSigue:= .T.
   Local nIndi2:= (T2_COMISIONES)->(IndexOrd()), nGoto2:= (T2_COMISIONES)->(Recno())
   Local fComcod

   Select(T2_COMISIONES)
   While lSigue
      fComcod  := Comcod
      fOrdmnd  := Commnd
      fConcom_2:= Concom_2
      _aaCmp:= {{"STO","STO"},{"VEI","VEI"},{"FCL","C20"},{"FCL","C40"},{"FCL","HC20"},{"FCL","HC40"},{"FCL","FR20"},{"FCL","FR40"},{"FCL","OT20"},{"FCL","OT40"}}

      For nI:= 1 to Len(_aaCmp)
          If fContrt == _aaCmp[nI][1]

             If Str(nI,1) $ "5.6"
                nValuni:= &("Com"+_aaCmp[nI-2][2])
             ElseIf Str(nI,1) $ "7.8"
                nValuni:= &("Com"+_aaCmp[nI-4][2])
             ElseIf nI > 8
                nValuni:= &("Com"+_aaCmp[nI-6][2])
             Else
                nValuni:= &("Com"+_aaCmp[nI][2])
             EndIf

             If fContrt <> "FCL"                                                                              // 17/06/24
                nValcan:= If(&("Com"+fContrt+"_tc") == "P",nRound(fContpr/1000,11,2),&("nTot"+_aaCmp[nI][2])) // 17/06/24
             Else                                                                                             // 17/06/24
                nValcan:= &("nTot"+_aaCmp[nI][2])                                                             // 17/06/24
             EndIf                                                                                            // 17/06/24
           *-nValcan:= If(nI > 1,&("nTot"+aCmp[nI][2]),nRound(fContpr/1000,11,2))                             // 17/06/24

           *-cValclb:= If(nI > 1,"NIU","TNE") // Cambio solicitado por CTB
             cValclb:= "ZZ"
             cValglo:= If(nI > 2," "+_aaCmp[nI][2]+"'","")

             cFrm:= "("+allTrim(Str(nValcan,11,2))+"*"+allTrim(Str(nValuni,11,2))+")"
             If fOrdmnd <> TRF_MND
                cFrm += If(fOrdmnd == "D","*","/")+"nCambio"
                fOrdmnd:= TRF_MND
             EndIf
             fTseimp:= nRound(&cFrm,11,2)

             fOrdfre:= Date()
             fOrdsrv:= If(fConcom_2 == "S","U","X")
           *-fOrddsv:= "SERVICIO DE TARJA"+cValglo
             fOrddsv:= GetGlosaST()+cValglo
             fOsfrub:= "09"

             DbSelect(M_ORDEN_TRAB,1)
             If fTseimp > 0 .and. Recordadd()
                fOrdnum:= GenCodigo("6", TRUE)
              *-lCero:= Existe(T_TARIFA_SERV,1,"1ST"+fTrfcod)                                             // 26.11.24
                lCero:= Existe(T_TARIFA_SERV,1,"1ST"+fTrfcod) .Or. Existe(T_TARIFA_SERV,1,"#ST"+fComcod)  // 26.11.24

                Repl Ordnum With fOrdnum, Volnum With fVolnum
                Repl Volite With fVolite, Ordfre With fOrdfre
                Repl Agecod With fAgecod, Ordsrv With fOrdsrv
                Repl Orddsv With fOrddsv, Ordimp With fTseimp
                Repl Ordprn With Chr(0) , Ordsit With "P"
                Repl Imgflg With Flag(Imgflg)
                Repl Ordmnd With fOrdmnd
                Repl Ordxml With Fmto1mp(If(lCero,0,nValcan))+";"+Fmto1mp(fTseimp/nValcan)+";"+cValclb
                Repl Osfrub With fOsfrub
                Repl Comcod With fComcod
                DbCommit(); DbUnlock()
             EndIf
             Select(T2_COMISIONES)
          EndIf
      Next

      lSigue:= !Empty(Comcod_2)
      If lSigue
         DbSeek("1"+Comcod_2)
      EndIf
   End
   DbSetOrder(nIndi2)
   DbGoto(nGoto2)

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure EditaVol()
   Local Getlist:= {}

   fVolite := If(fContrt=="VEI", Padl(Ltrim(Veiite),3,'0'), Space(3))
   fAgecod := DarItem(M_VOLANTES, 1, fVolnum+fVolite, "Agecod")
   fClicod := (M_VOLANTES)->Clicod
   fClicod_T:= (M_VOLANTES)->Clicod_T
   fVolobs := (M_VOLANTES)->Volobs
   fFactcc := (M_VOLANTES)->Factcc

   ShowTecla({"Esc"}, {"Salir"})
   Window(09,19,17,59, If(&lADMIN, " Editar ", " Consulta "))
   @11,21 Say "Ag. de Aduana ¯" Get fAgecod In Agecod Show 15 When &lADMIN
   @12,21 Say "Cliente       ¯" Get fClicod In Clicod Show 15 When &lADMIN
   @13,21 Say "Facturar A    ¯" Get fFactcc In Factcc Show 15 When &lADMIN
   @14,21 Say "Tercero       ¯" Get fClicod_T In Clicod Show 15 When fFactcc == "T"
   @15,21 Say "Observaci¢n   ¯" Get fVolobs In Volobs Valid If(!Empty(fClicod_T) .and. fFactcc <> "T",.F.,.T.)
   Setcursor( ON )  ;  Read  ;  Setcursor( OFF)
   If Lastkey() != ESC .And. (M_VOLANTES)->( RecordLock())
      Select(M_VOLANTES)
      Repl Agecod with fAgecod, Factcc with fFactcc, Volobs with fVolobs
      Repl Clicod with fClicod, Clicod_T with fClicod_T
      Repl Imgflg with Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()
      Select(cAuxFile)
   EndIf
   Window()  ;  ShowTecla()

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure xComxCli(_Comcod,_Contrt)
   Local _Comc20:= _Comc40:= _Comsto:= _Comvei:= 0, lReturn

   _Comc20:= DarItem(T2_COMISIONES,1,"1"+_Comcod,'Comc20')
   _Comc40:= (T2_COMISIONES)->Comc40
   _Comsto:= (T2_COMISIONES)->Comsto
   _Comvei:= (T2_COMISIONES)->Comvei

   lReturn:= _Contrt == "VEI" .and. _Comvei > 0
   lReturn:= If(!lReturn,_Contrt $ "STO.LCL" .and. _Comsto > 0,lReturn)
   lReturn:= If(!lReturn,_Contrt == "FCL" .and. (_Comc20+_Comc40) > 0,lReturn)

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GrabaHtm(cFileHtm,cVolname,cHtml)
   Print_On( cFileHtm )
   ?? cHtml
   Print_Off()
   LF_Ferase(PATH_TMP+cVolname+".htm")
   LF_Frename(cFileHtm,PATH_TMP+cVolname+".htm")
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CountCnt(nIIndi,fCConite)
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()

   nIIndi  := If(nIIndi == NIL,1,nIIndi)            // 29/08/2018
   fCConite:= If(fCConite == NIL,fConite,fCConite)  // 29/08/2018

   nTotC20:= nTotC40:= 0; nTotVEI:= 0; nTotHC20:= 0; nTotHC40:= nTotSTO:= 0
   nTotFR20:= 0; nTotFR40:= 0; nTotCP20:= nTotCP40:= 0; nTotOT20:= nTotOT40:= 0
 *-If fContrt == "STO" .and. Existe(M_DESGLOSE,1,fSernum+fConite)         // 29/08/2018
   If fContrt == "STO" .and. Existe(M_DESGLOSE,nIIndi,fSernum+fConite)    // 29/08/2018
    *-DbSelect(M_DESGLOSE,1)                                              // 29/08/2018
      DbSelect(M_DESGLOSE,nIIndi)                                         // 29/08/2018
      DbSeek(fSernum+fConite)                                             // 29/08/2018
    *-DbEval({|| If(!Empty(DarItem(M_CONTENEDOR,1,fSernum+fConite+"FCL"+Cntite,"Cntnur")),If((M_CONTENEDOR)->Cnttam == "20",nTotC20+=1,nTotC40+=1),)},,{|| fSernum+fConite == Sernum+Conite },,,.T.)                          // 29/08/2018

    *-DbEval({|| If(!Empty(DarItem(M_CONTENEDOR,1,fSernum+fCConite+"FCL"+Cntite,"Cntnur")),If((M_CONTENEDOR)->Cnttam == "20",nTotC20+=1,nTotC40+=1),)},,{|| fSernum+fConite == Sernum+If(nIIndi>1,Conite_2,Conite) },,,.T.)   // 07/09/2024
      While fSernum+fConite == Sernum+If(nIIndi>1,Conite_2,Conite) .and. !eof()                                                                                                                                               // 07/09/2024
         DbSelect(M_CONTENEDOR,1)                                                                                                                                                                                             // 07/09/2024
         If DbSeek(fSernum+fCConite+"FCL"+(M_DESGLOSE)->Cntite) .and. !Empty(Cntnur)                                                                                                                                          // 07/09/2024
            SumaCntclb(fTrfcod)                                                                                                                                                                                               // 07/09/2024
         EndIf                                                                                                                                                                                                                // 07/09/2024
         Select(M_DESGLOSE)                                                                                                                                                                                                   // 07/09/2024
         DbSkip()                                                                                                                                                                                                             // 07/09/2024
      End                                                                                                                                                                                                                     // 07/09/2024

   ElseIf fContrt == "VEI"
      DbSelect(M_VEHICULOS,1)
      DbSeek(fSernum+fConite+fContrt)
      DbEval({|| If(!Empty(Veichr),nTotVEI+=1,)},,{|| fSernum+fConite+fContrt == Sernum+Conite+Contrt },,,.T.)
   Else
      DbSelect(M_CONTENEDOR,1)
      DbSeek(fSernum+fConite+fContrt)
    *-DbEval({|| If(!Empty(Cntnur) .and. SePuedeSumar(fTrfcod),If(Cnttam == "20",nTotC20 +=1,nTotC40 +=1),),;
    *-           If(!Empty(Cntnur) .and.!SePuedeSumar(fTrfcod),If(Cnttam == "20",nTotHC20+=1,nTotHC40+=1),)},,{|| fSernum+fConite+fContrt == Sernum+Conite+Contrt },,,.T.)
      DbEval({|| If(!Empty(Cntnur),SumaCntclb(fTrfcod),)},,{|| fSernum+fConite+fContrt == Sernum+Conite+Contrt },,,.T.)
   EndIf

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure HayInv(cBuscar)
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local lReturn:= .T.

   DbSelect(M_CONTENEDOR,1)
   DbSeek(cBuscar)
   While cBuscar == Sernum+Conite+Contrt .and. !eof()
    *-If !Empty(Cntubi) .and. Empty(Ppisit)
    *-If !Empty(Cntubi) .and. allTrim(Cntubi) <> "8" .and. Empty(Ppisit)
      If !Empty(Cntubi) .and. allTrim(Cntubi) <> "8"
         Error("Contenedor "+Cntnur+" inventariado, verifique"); lReturn:= .F.
      EndIf
      DbSkip()
   End
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetGlosaST()
   Local nIndi := (T_TARIFA_SERV)->(IndexOrd()), nGoto:= (T_TARIFA_SERV)->(Recno())
 *-Local cGlosa:= "SERVICIO DE TARJA", aBuscar:= {"0ST"+fComcod,"1ST"+fTrfcod}                // 26.11.24
   Local cGlosa:= "SERVICIO DE TARJA", aBuscar:= {"0ST"+fComcod,"1ST"+fTrfcod,"#ST"+fComcod}  // 26.11.24
   Local nSele := Sele(), cBuscar
   Local nI

   DbSelect(T_TARIFA_SERV,1)
   For nI:= 1 To Len(aBuscar)
       cBuscar:= aBuscar[nI]
       If DbSeek(cBuscar)
          cFrm  := strTran(alltrim(Tsefrm),CRLF,"")
          cFrm:= strTran(cFrm,Chr(10),"")
          cFrm:= strTran(cFrm,Chr(141),"")
          cGlosa:= allTrim(Tsedes)+If(Tseabs == "F",&cFrm,""); Exit
        *-cGlosa:= allTrim(Tsedes)+If(Tseabs == "F",&(alltrim(Tsefrm)),""); Exit
       EndIf
   Next
   DbSetOrder(nIndi)
   DbGoto(nGoto)
   Select(nSele)

Return(cGlosa)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
*-Procedure SePuedeSumar(fTrfcod)
*-   Local nSele:= Sele(), lReturn:= .F.
*-   Local nIndi := (T_TARIFA_SERV)->(IndexOrd()), nGoto:= (T_TARIFA_SERV)->(Recno())
*-   Priva _oCntclb:= Cntclb
*-
*-   DbSelect(T_TARIFA_SERV,1)
*-   lFound:= DbSeek("1ST"+fTrfcod)
*-   If lFound .and. !Empty(Tsecnd)
*-      lReturn:= &(Rtrim(Tsecnd))
*-   EndIf
*-   DbSetOrder(nIndi)
*-   DbGoto(nGoto)
*-   Select(nSele)
*-
*-Return(!lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure SumaCntClb(fTrfcod)
   Local cAuxi, fCntclb:= allTrim(Cntclb)

   If Existe(TAB_GENERAL,1,"T1"+fTrfcod+fCntclb)
      cAuxi:= "nTot"+fCntclb+Cnttam
   Else
      cAuxi:= "nTotC"+Cnttam
   EndIf
   &(cAuxi)+= 1

   If Rtrim(Cnttpo) == "P"
      If(Cnttam == "20", nTotCP20+= 1, nTotCP40+= 1)
   EndIf

Return
