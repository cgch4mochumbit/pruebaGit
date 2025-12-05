*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1U                                                      *
* DESCRIPCION : Registro de Manifiesto Exportacion                        *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    :                                                           *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#DEFINE IADD '0'
#DEFINE ICHG '1'
#DEFINE CRLF Chr(13)+Chr(10)

#Include "Atlantis.ch"
Procedure Ta1v
   Local lContinuar:= .T.
   Local aFiles:= { M_EXP_SERVICIO, M_DAMS_EXP    , M_DAMS_ING_EXP, T_AGENTES   ,;
                    M_PERMISOS_EXP, D_PERMISOS_EXP, M_CTN_EXP     , M_TIKEXP_SAL  , T_NUMERA_EXP  ,;
                    T_PUERTOS     , T_TERMINALES  , T_DOCUMENTOS  , M_TIKEXP_ING  , M_TIKEXP_REG  , TAB_GENERAL }
   Priva fSernum, fSerbkg, fSernma, fServje, fSernav, fSeragm, fServia, fSeradu_2, fSerori, fSeretd, fPuecod
   Priva ffPernum, ffRetnum, ffOrdnum, ffCnttre, ffMerclb, ffCntnum, nMertpn, nMertbl, ffOrdpol, nnSele, l4020, ffRCEnum, ffRCEfnm
   Priva lConsulta:= (CD_USUARIO $ CD_CONSULTA), lRoleo, cGet:= " ", ffConite

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf
   (M_TIKEXP_SAL)->( DbSetFilter( {|| Retsit <> "A" } ) )
 *-(T_NUMERA_EXP)->( DbSetFilter( {|| Empty(Confcs) } ) )

   SetKey(F3, {|| _LookValue(5,14,50,"1","Sernum")})
   ShowTecla({"Esc","F3"}, {"Salir","Buscar x"})
   Window(04,01,22,79," Mercaderia por Embarcar ",,.F.)
   Window(07,01,17,12,"",,.F.)

   @05,03 Say "Servicio ¯"   ; @05,21 Say "Booking  ¯"
   @05,53 Say "Manif ¯"      ; @06,03 Say "Viaje    ¯"
   @06,25 Say "Nave ¯"       ; @06,53 Say "Ag.Ma ¯"
   @07,01 Say "Ã"+Repl("Ä",77)+"´" Color C_INTENSO
   @07,12 Say "Â" Color C_INTENSO
   @17,01 Say "Ã"+Padc(" Detalle ",77,"Ä")+"´" Color C_INTENSO
   @17,12 Say "Á" Color C_INTENSO
   @08,14 Say "Permiso ¯"; @08,41 Say "Trato ¯"
   @09,14 Say "Contenedor:" Color "6+/B"
   @09,41 Say "Retiro¯"
   @08,63 Say "Ord ¯"
   @09,63 Say "RCE ¯"
   @10,14 Say "Numero ¯" ; @10,36 Say "Tam ¯"   ; @10,49 Say "Condi ¯"
   @10,67 Say "Tipo ¯"   ; @11,14 Say "Tara   ¯"; @11,29 Say "Modo Ingre ¯"
   @12,14 Say "Peso N.¯" ; @12,38 Say "Bultos ¯"
   @13,14 Say "Precintos                        Condic Entidad      Cambio"
   @18,10 Say "DAM          Bultos   Peso Neto  Tara           Mercaderia" Color C_INTENSO
   cScreen1:= SaveScreen(05,02,21,78)
   cScreen2:= SaveScreen(08,13,16,78); cScreen3:= SaveScreen(18,02,21,78)

   While lContinuar
      RestScreen(05,02,21,78,cScreen1)
      fSernum:= Spac( 6)

      @05,14 Get fSernum In S3rnum View Sernum+ ' '+;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,12)')+;
             ' B: '+ SubS(Serbkg,5) +' '+ Dtoc(Seretd)+' '+Right(Sernma,10)+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,7)');
             Ret Sernum Alias M_EXP_SERVICIOS Valid _ChkS3rvicio( @fSernum )
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         @05,14 Say fSernum Color If(lRoleo,"6+/B",C_INTENSO)
         ProcTa1v()
      Else
         lContinuar:= .F.
      EndIf
   End

   aClose(aFiles); Window(); Window(); Showtecla()
   SetKey(F3,NIL)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _ChkS3rvicio(fSernum)
   Local lOkey:= .T.

   fSernum := Padl(Val(fSernum),6,'0')
   DbSelect(M_EXP_SERVICIO, 1)
   If DbSeek( fSernum )
      fSernav:= Sernav; fServje:= Servje; fSerbkg:= Serbkg
      fSeragm:= Seragm; fSerori:= Serori; fSeretd:= Seretd; fPuecod:= Puecod
      fServia:= SubS(Sernma,1,1); fSeradu_2:= SubS(Sernma,2,3)
      fSernma:= SubS(Sernma,5)  ; lRoleo:= Serrna == "S"
   Else
      Error("Numero de Servicio no existe")  ;  lOkey:= .F.
   EndIf

Return(lOkey)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa1v()
   Local bFunct, bFiltro, aView
   Local nSele:= Sele()

   @05,32 Say fSerbkg Color "I"
   @05,61 Say Tran(fServia+fSeradu_2+fSernma,'@R 9-999-9999-999999') Color "I"
   @06,14 Say fServje Color "I"
   @06,32 Say fSernav Color "I"
   @06,36 Say DarItem(TAB_GENERAL,1,'03'+fSernav, 'Left(Grlids,16)')
   @06,61 Say fSeragm Color "I"
   @06,66 Say DarItem(T_AGENTES,1,If(fSernav=="VTE","3","2")+fSeragm, 'Left(Agedes,12)')
   Showtecla({"Esc","Ins","Enter","Del","Tab","F7","F10","F11"},{"Salir","A¤ade","Edita","Borra","Detalle","Imp","RCE","Cmb Ord"})

   DbSelect(M_PERMISOS_EXP,1)
   bFunct  := { |x, y| CtrPermiso(x, y) }
   bFiltro := { || fSernum == Sernum }
   aView   := {"' '+Pernum+' '"}; Keyb Chr(19)
   bSet  := SetKey(F3,"")
   Browsing(08,02,16,11, aView,, bFunct,"","", fSernum, bFiltro)
   SetKey(F3,bSet)
   Showtecla()
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrPermiso(nModo, oObj)
   Local nKey:= Lastkey(), nResult:= 1, nI

   If Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(19)
      ffPernum:= Pernum; ffMerclb:= Merclb; ffCntnum:= Cntnum
      ffRetnum:= ffOrdnum:= ffCntmdi:= ffOrdpol:= ""; l4020:= .F.
      ffAuxmdi:= If(Empty(Mertpn),"0","1")

      If !Empty(ffPernum)
         ffRetnum:= _GetNumRet()
         ffOrdpol:= DarLastItem(T_NUMERA_EXP,1,fSernum+"84021"+ffPernum,"Ordpol")
         If Empty(ffOrdpol)
            ffOrdpol:= DarLastItem(T_NUMERA_EXP,1,fSernum+"84020"+ffPernum,"Ordpol")
            l4020   := .T.
         EndIf
         ffOrdnum:= (T_NUMERA_EXP)->Ordnum
      EndIf

      @08,24 Say ffPernum Color C_INTENSO
      @08,49 Say ffMerclb Color "I"
      @08,53 Say DarItem(TAB_GENERAL,1,"SK"+ffMerclb,"Left(Grlids, 9)")
      @08,69 Say ffOrdnum Color C_INTENSO
      @09,69 Say ffOrdpol Color "6+/B"
      @09,49 Say ffRetnum Color "6+/B"
      @10,23 Say Tran(ffCntnum,'@R !!!!-XXXXXXX') Color C_INTENSO

      @10,42 Say DarItem(M_CTN_EXP,1,fSernum+ffAuxmdi+ffCntnum,"Cnttam") Color C_INTENSO
      ffCnttre:= (M_CTN_EXP)->Cnttre
      ffCntmdi:= (M_CTN_EXP)->Cntmdi

      @10,44 Say "-" Color C_INTENSO
      @10,45 Say (M_CTN_EXP)->Cnttam_2 Color C_INTENSO
      @10,57 Say (M_CTN_EXP)->Cntcnd Color "I"
      @10,59 Say DarItem(TAB_GENERAL,1,"SI"+(M_CTN_EXP)->Cntcnd,"Left(Grlids,7)")
      @10,74 Say (M_CTN_EXP)->Cntclb Color C_INTENSO
      @11,23 Say Tran(ffCnttre,'@R 9,999') Color C_INTENSO
      @12,23 Say Tran(Mertpn,'@R 9,999,999.999') Color C_INTENSO
      @12,47 Say Tran(Mertbl,'@R 999,999') Color C_INTENSO

      @11,42 Say ffCntmdi Color "I"
      @11,44 Say DarItem(TAB_GENERAL,1,"SL"+ffCntmdi,"Left(Grlids,20)")
      @14,14 Say SubS((M_CTN_EXP)->Cntsll,  1,32) Color C_INTENSO
      @15,14 Say SubS((M_CTN_EXP)->Cntsll, 33,32) Color C_INTENSO
      @16,14 Say SubS((M_CTN_EXP)->Cntsll, 65) Color C_INTENSO
      @14,47 Say (M_CTN_EXP)->Cntslr Color C_INTENSO
      @14,54 Say (M_CTN_EXP)->Entsll Color C_INTENSO
      @14,67 Say (M_CTN_EXP)->Cntcmb Color C_INTENSO

      Scroll(19,03,21,78)
      DbSelect(D_PERMISOS_EXP,1)
      If DbSeek(ffPernum); nI:= 0
         While ffPernum == Pernum .and. ++nI <= 3
            @18+nI,03 Say Tran(DarItem(M_DAMS_EXP,1,fSernum+Conite,'Damnum'),'@R 999-9999-99-999999')+' '+;
                          Tran(Merbul,'@R 999,999')+' '+Tran(Merpes,'@R 999,999.999')+' '+;
                          Tran(Mertar,'@R 9,999')+' '+Left(Merdes,30)
            DbSkip()
         End
      EndIf
      Select(M_PERMISOS_EXP)

   ElseIf nKey == INSERT .and. !lConsulta .and. !lRoleo
      RestScreen(08,13,16,78,cScreen2); RestScreen(18,02,21,78,cScreen3)
      If MttoPermiso()
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Else
         Keyb Chr(19)
      Endif
   ElseIf nKey == ENTER .and. !Empty(ffPernum) .and. !lConsulta .and. Empty(ffRetnum)
      nResult:= If(MttoPermiso(.F.),2,nResult)
      Keyb Chr(19)

   ElseIf nKey == F10 .and. !Empty(ffOrdnum) .and. Empty(ffOrdpol) .and. l4020
      ffRCEnum:= Spac(10); ffRCEfnm:= Ctod("")
      Window(10,28,15,59, " Asignar RCE a Permiso ")
      ShowTecla({"Esc"}, {"Salir"})
      @12,30 Say "RCE    ¯" Get ffRCEnum Pict "@R 9999-999999" Valid !Empty(ffRCEnum)
      @13,30 Say "F.Nume ¯" Get ffRCEfnm Pict "@D" Valid !Empty(ffRCEfnm)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC .and. Multibox("¨ Asignar RCE "+Tran(ffRCEnum,'@R 9999-999999')+;
                                         " y Fecha de Numeracion "+Dtoc(ffRCEfnm)+" a Permiso "+ffPernum+" ?","Confirme",{" No "," Si "},C_TABLA) > 1
         nnSele:= Sele()
         DbSelect(T_NUMERA_EXP,2)
         While DbSeek(ffOrdnum) .and. Empty(Ordpol) .and. Recordlock()
            Repl Ordpol With ffRCEnum
            Repl Ordfnm With ffRCEfnm
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         End
         Select(nnSele)
         Multibox("Se asigno RCE "+ffRCEnum+" a Permiso "+ffPernum+" con Fecha de numeracion "+Dtoc(ffRCEfnm)," Aviso ",,C_TABLA)
      EndIf
      Window(); ShowTecla()
      Keyb Chr(19)

   ElseIf nKey == F11 .and. !Empty(ffOrdnum) .and. Empty(ffOrdpol) .and. l4020
      _Opc:= 0
      While !(_Opc > 0)
         _Opc:= Multibox("¨ Cambiar Orden "+Tran(ffOrdnum,'@R 9999-999999')+" ?","Confirme",{" No "," Si "},C_TABLA)
      End
      If _Opc > 1
         nnSele:= Sele()
         ffOrdnew:= GenCodigo("W",.T.)
         DbSelect(T_NUMERA_EXP,2)
         While DbSeek(ffOrdnum) .and. Recordlock()
            Repl Ordnum_2 With Ordnum
            Repl Ordnum With Str(Year(Date()),4)+ffOrdnew
            Repl Ordtik With ""
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         End
         Select(nnSele)
         Multibox("El nuevo numero de orden es "+Tran(Str(Year(Date()),4)+ffOrdnew,'@R 9999-999999')," Aviso ",,C_TABLA)
      EndIf
      Keyb Chr(19)

   ElseIf nKey  == TAB .and. !Empty(ffPernum)
      nResult := If(DamsAsoc(),2,nResult)
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(ffPernum) .and. !lConsulta .and.;
                             Empty(ffRetnum) .and. (Empty(ffOrdpol) .Or. Existe(T_NUMERA_EXP,1,fSernum+"84022"+ffPernum)) .and. !lRoleo
      nResult:= If(DelPermiso(),2,nResult)
      If fSernum <> Sernum
         oObj:Refreshall(); oObj:Gotop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F7 .and. !Empty(ffPernum) .and. !lConsulta
      nResult:= If(PrnPerExp(),2,nResult)
      Keyb Chr(19)
   ElseIf nKey == ESC
      nAlt := MultiBox("¨ Salir de Permisos de Embarque ?", " Confirme ",;
                        {" Si ", " No "}, C_TABLA)
      If nAlt == 1
         nResult := 0
      EndIf
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure MttoPermiso(lNuevo)
   Local nSele:= Sele(), lReturn:= .F.

   lNuevo := If(lNuevo == NIL,.T.,lNuevo)
   fPernum:= If(lNuevo,GenCodigo("a", .F.),Pernum)
   fMerclb:= If(lNuevo,Spac( 3),Merclb)
   fCntnum:= If(lNuevo,Spac(11),Cntnum)

   fCntsll1:= fCntsll2:= fCntsll3:= Spac(32)
   fCntslr1:= fCntslr2:= fCntslr3:= fCntslr4:= fCntslr5:= fCntslr6:= " "
   fCntcmb1:= fCntcmb2:= fCntcmb3:= fCntcmb4:= fCntcmb5:= fCntcmb6:= "  "
   fEntsll1:= fEntsll2:= fEntsll3:= fEntsll4:= fEntsll5:= fEntsll6:= "  "

   If lNuevo
      fCnttam_2:= fCntcnd:= " "; fCntclb:= fCnttam := "  "; fCnttre:= 0; fCntmdi:= " "
   Else
      DbSelect(M_CTN_EXP,1)
      DbSeek(fSernum+"1"+fCntnum)
      fCnttam_2:= Cnttam_2; fCntcnd:= Cntcnd; fCntclb:= Cntclb; fCnttam:= Cnttam; fCnttre:= Cnttre
      fCntslr  := Cntslr  ; fCntsll:= Cntsll; fCntcmb:= Cntcmb; fEntsll:= Entsll; qq:= 1; qqq:= 1
      fCntmdi  := Cntmdi

      For q:= 1 To 6
          &("fCntslr"+Str(q,1)):= SubS(fCntslr,q ,1)
          &("fEntsll"+Str(q,1)):= SubS(fEntsll,qq,2)
          &("fCntcmb"+Str(q,1)):= SubS(fCntcmb,qq,2) ; qq+= 2
          &("fCntsll"+Str(q,1)):= SubS(fCntsll,qqq,32); qqq+= 32
      Next
      Select(nSele)
   EndIf

   @08,24 Say fPernum Color C_INTENSO
   @08,49 Get fMerclb In M3rclb Show 15 When lNuevo
**-@08,49 Get fMerclb In M3rclb When lNuevo
   @10,23 Get fCntnum In Cntexp Key "C1" Ret Left(Mercod,11) When lNuevo .and. fMerclb == "CTN" Valid ChkCntExp(fCntnum)
   @10,45 Get fCnttam_2 In Cntt4m Key "SG"+fCnttam Ret SubS(Grlicd,3,1) When fMerclb == "CTN";
              Valid Existe(TAB_GENERAL,1,"SG"+fCnttam) .Or. Empty(fCnttam_2)
   @10,57 Get fCntcnd In Cntcnd Show 7 When fMerclb == "CTN" .and. !Empty(fCnttam_2)
   @10,74 Get fCntclb In Cntclb  When fMerclb == "CTN" .and. !Empty(fCnttam_2)
   @11,42 Get fCntmdi In Cntmdi Show 20 When fMerclb == "CTN" .and. !Empty(fCnttam_2)
   @14,14 Get fCntsll1 Pict "@!" When fMerclb == "CTN" .and. !Empty(fCnttam_2) Valid !Empty(fCntsll1) .Or. Lastkey() == ARROW_UPP
   @15,14 Get fCntsll2 Pict "@!" When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @16,14 Get fCntsll3 Pict "@!" When !Empty(fCntsll2) .and. !Empty(fCnttam_2)

   *- Condicion de Precintos
   @14,47 Get fCntslr1 In Auxslr Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @14,48 Get fCntslr2 In Auxslr Ret Grlicd When !Empty(fCntslr1);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr2) .Or. Empty(fCntslr2)
   @14,49 Get fCntslr3 In Auxslr Ret Grlicd When !Empty(fCntslr2);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr3) .Or. Empty(fCntslr3)
   @14,50 Get fCntslr4 In Auxslr Ret Grlicd When !Empty(fCntslr3);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr4) .Or. Empty(fCntslr4)
   @14,51 Get fCntslr5 In Auxslr Ret Grlicd When !Empty(fCntslr4);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr5) .Or. Empty(fCntslr5)
   @14,52 Get fCntslr6 In Auxslr Ret Grlicd When !Empty(fCntslr5);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr6) .Or. Empty(fCntslr6)

   *- Entidad que coloca Precinto
   @14,54 Get fEntsll1 In Auxent Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @14,56 Get fEntsll2 In Auxent Ret Grlicd When !Empty(fEntsll1);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll2) .Or. Empty(fEntsll2)
   @14,58 Get fEntsll3 In Auxent Ret Grlicd When !Empty(fEntsll2);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll3) .Or. Empty(fEntsll3)
   @14,60 Get fEntsll4 In Auxent Ret Grlicd When !Empty(fEntsll3);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll4) .Or. Empty(fEntsll4)
   @14,62 Get fEntsll5 In Auxent Ret Grlicd When !Empty(fEntsll4);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll5) .Or. Empty(fEntsll5)
   @14,64 Get fEntsll6 In Auxent Ret Grlicd When !Empty(fEntsll5);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll6) .Or. Empty(fEntsll6)

   *- Motivos de cambio de Precinto
   @14,67 Get fCntcmb1 In Auxslc Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @14,69 Get fCntcmb2 In Auxslc Ret Grlicd When !Empty(fCntcmb1);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb2) .Or. Empty(fCntcmb2)
   @14,71 Get fCntcmb3 In Auxslc Ret Grlicd When !Empty(fCntcmb2);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb3) .Or. Empty(fCntcmb3)
   @14,73 Get fCntcmb4 In Auxslc Ret Grlicd When !Empty(fCntcmb3);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb4) .Or. Empty(fCntcmb4)
   @14,75 Get fCntcmb5 In Auxslc Ret Grlicd When !Empty(fCntcmb4);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb5) .Or. Empty(fCntcmb5)
   @14,77 Get fCntcmb6 In Auxslc Ret Grlicd When !Empty(fCntcmb5);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb6) .Or. Empty(fCntcmb6)
   If !lRoleo
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         If If(lNuevo,Multibox("Generar Permiso para embarque"," Confirme ",{" No "," Si "},C_TABLA) > 1,.T.)
            lReturn:= .T.
            If If(lNuevo,Recordadd(),Recordlock())
               If lNuevo
                  Repl Sernum With fSernum, Pernum With GenCodigo("a", .T.)
                  Repl Perfre With Date() , Merclb With fMerclb
                  Repl Cntnum With fCntnum, Perchr With Chr(0)
               EndIf
               Repl Imgflg With Flag(Imgflg,lNuevo), Audpak With Packet()
               DbCommit(); DbUnlock()
            EndIf

            If fMerclb == "CTN"
               Select(M_CTN_EXP)
               If If(lNuevo,Recordadd(),Recordlock())
                  If lNuevo
                     Repl Sernum With fSernum, Cntnum With fCntnum
                     Repl Cnttam With fCnttam, Cnttre With fCnttre
                  EndIf
                  Repl Cntcnd With fCntcnd, Cnttam_2 With fCnttam_2, Cntclb With fCntclb
                  Repl Cntsll With fCntsll1+fCntsll2+fCntsll3, Cntmdi With fCntmdi
                  Repl Cntslr With fCntslr1+fCntslr2+fCntslr3+fCntslr4+fCntslr5+fCntslr6
                  Repl Cntcmb With fCntcmb1+fCntcmb2+fCntcmb3+fCntcmb4+fCntcmb5+fCntcmb6
                  Repl Entsll With fEntsll1+fEntsll2+fEntsll3+fEntsll4+fEntsll5+fEntsll6
                  Repl Imgflg With Flag(Imgflg,lNuevo)
                  DbCommit(); DbUnlock()
               EndIf
            EndIf
         EndIf
      EndIf
   Else
      Clear Gets
      @0,85 Get cGet
      Read
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChkCntExp(fCntnum)
   Local nSele:= Sele(), lReturn:= .T.
   Local nIndi:= IndexOrd(), nGoto:= Recno()

   If Existe(M_PERMISOS_EXP,2,fSernum+fCntnum)
      Error("Contenedor "+fCntnum+" ya fue ingresado, verifique"); lReturn:= .F.
   Else
      DbSelect(M_TIKEXP_REG,4)
      If DbSeek("C1"+fCntnum)
         DbSelect(M_CTN_EXP,1)
         If DbSeek(fSernum+"0"+fCntnum)
            fCnttam := Cnttam; fCnttre:= Cnttre
            fCntcnd := Cntcnd; fCntclb:= Cntclb; fCnttam_2:= Cnttam_2
            fCntmdi := Cntmdi; qq:= 1; qqq:= 1

            fCntsll1:= SubS(Cntsll, 1,32)
            fCntsll2:= SubS(Cntsll,33,32)
            fCntsll3:= SubS(Cntsll,65)

            For q:= 1 To 6
                &("fCntslr"+Str(q,1)):= SubS(Cntslr,q ,1)
                &("fEntsll"+Str(q,1)):= SubS(Entsll,qq,2)
                &("fCntcmb"+Str(q,1)):= SubS(Cntcmb,qq,2) ; qq+= 2
                &("fCntsll"+Str(q,1)):= SubS(Cntsll,qqq,32); qqq+= 32
            Next
         Else
            fCnttam:= DarItem(M_TIKEXP_ING,1,(M_TIKEXP_REG)->Mertki,"Cnttam")
            fCnttre:= (M_TIKEXP_ING)->Cnttre
         EndIf
         @10,42 Say fCnttam Color C_INTENSO
         @10,44 Say "-"
         @11,23 Say Tran(fCnttre,'@R 9,999') Color C_INTENSO
         Aeval(Getlist, { |x| x:Display()})
      Else
         Error("Contenedor "+fCntnum+" no habilitado para embarque, verifique"); lReturn:= .F.
      EndIf
   EndIf
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelPermiso()
   Local nSele:= Sele(), lReturn:= .F.

   MultiBox("! Al eliminar el Permiso "+ffPernum+" todo su detalle se perdera !",;
            " Advertencia ", {" Ok "}, C_ERROR)

   nAlt:= MultiBox("¨ Eliminar Permiso "+ffPernum+" ?",;
                   " Confirme ", {" No ", " Si "}, C_TABLA)

   If Str(nAlt,1) == "2" .And. RecordLock() .and.;
                   (D_PERMISOS_EXP)->( FileLock() ) .and.;
                   (M_CTN_EXP     )->( FileLock() )

      Repl Imgflg With Flag(Imgflg,.F.), Audpak With Packet()
      DbCommit(); DbDelete(); DbSkip()

      DbSelect(D_PERMISOS_EXP,1,)
      While DbSeek(ffPernum)
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbDelete()
      End

      If ffMerclb == "CTN"
         DbSelect(M_CTN_EXP,1)
         If DbSeek(fSernum+"1"+ffCntnum)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbDelete()
         EndIf
      EndIf
      DbUnlockAll(); lReturn:= .T.

   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DamsAsoc()
   Local bFunct, bFiltro, aView
   Local nSele:= Sele()

   Showtecla({"Esc","Ins","Enter","Del"},{"Salir","A¤ade","Edita","Borra"})

   nMertpn:= Mertpn
   nMertbl:= Mertbl
   DbSelect(D_PERMISOS_EXP,1)
   bFunct  := { |x, y| CtrDPermiso(x, y) }
   bFiltro := { || ffPernum == Pernum }
   aView   := {"' '+Tran(DarItem(M_DAMS_EXP,1,fSernum+Conite,'Damnum'),'@R 999-9999-99-999999')+' '+Tran(Merbul,'@R 999,999')+' '+"+;
               "Tran(Merpes,'@R 999,999.999')+' '+Tran(Mertar,'@R 9,999')+' '+Left(Merdes,30)+' '"}
   SetLastKey(0)
   Browsing(19,02,21,78, aView,, bFunct,"","", ffPernum, bFiltro)
   Showtecla()
   Select(nSele)

Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrDPermiso(nModo, oObj)
   Local nKey:= Lastkey(), nResult:= 1

   If nKey == INSERT .and. !lConsulta .and. Empty(ffRetnum)
      If MttoDamAsoc()
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Else
         Keyb Chr(19)
      Endif
   ElseIf nKey == ENTER .and. !Empty(Pernum) .and. !lConsulta
      nResult:= If(MttoDamAsoc(.F.),2,nResult)
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(Pernum) .and. !lConsulta .and. Empty(ffRetnum)
      nResult:= If(DelDamAsoc(),2,nResult)
      If fSernum+ffPernum <> Sernum+Pernum
         oObj:Refreshall(); oObj:Gotop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC .Or. nKey  == TAB
      nResult := 0
      Keyb Chr(19)
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure MttoDamAsoc(lNuevo)
   Local nSele:= Sele(), lReturn:= .F.

   lNuevo := If(lNuevo == NIL,.T.,lNuevo)
   fDamnum:= If(lNuevo,Spac(15),DarItem(M_DAMS_EXP,1,fSernum+Conite,'Damnum'))
   fPerite:= If(lNuevo,AddIt3m(D_PERMISOS_EXP,1,ffPernum,"Pernum")+1,Perite)
   fConite:= If(lNuevo,Spac( 3),Conite)
   fMerbul:= If(lNuevo,0,Merbul)
   fMerpes:= If(lNuevo,0.000,Merpes)
   fMertar:= If(lNuevo,0,Mertar)
   fMerde1:= If(lNuevo,Spac(52),SubS(Merdes,  1,52))
   fMerde2:= If(lNuevo,Spac(52),SubS(Merdes, 53,52))
   fMerde3:= If(lNuevo,Spac(52),SubS(Merdes,105,52))
   fMerde4:= If(lNuevo,Spac(52),SubS(Merdes,157,52))
   fMerde5:= If(lNuevo,Spac(52),SubS(Merdes,209))

   *-------- Total de Peso y Bultos --------*
   nMertpn-= fMerpes; fAuxpes:= 0
   nMertbl-= fMerbul; fAuxbul:= 0

   Window(12,12,21,67,If(lNuevo," A¤adir "," Editar ")+" DAM ")
   Showtecla({"Esc"},{"Salir"})

   @13,14 Say "DAM Numero  ¯" Get fDamnum In F4cp02 Key fSernum Ret Damnum When lNuevo Valid ChkDamAsoc()
   @14,14 Say "Cant Bulto  ¯" Get fMerbul In Merblt When lNuevo Valid If(SubS(fDamnum,8,2) <> "01",fMerbul > 0,fMerbul >= 0) .and. fMerbul <= fAuxbul
 *-@14,41 Say "Peso Neto ¯" Get fMerpes In Ingtpb When lNuevo Valid fMerpes > 0 .and. fMerpes <= fAuxpes
   @14,41 Say "Peso Neto ¯" Get fMerpes In Ingtpb When lNuevo Valid If(SubS(fDamnum,8,2) <> "01",fMerpes > 0,fMerpes >= 0)
   @15,14 Say "Mercaderia:" Color "6+/B"
   @15,46 Say "Tara ¯" Get fMertar In Cnttre When .F.
   @16,14 Get fMerde1 Pict "@!" Valid !Empty(fMerde1)
   @17,14 Get fMerde2 Pict "@!" When !Empty(fMerde1)
   @18,14 Get fMerde3 Pict "@!" When !Empty(fMerde2)
   @19,14 Get fMerde4 Pict "@!" When !Empty(fMerde3)
   @20,14 Get fMerde5 Pict "@!" When !Empty(fMerde4)
   If !lRoleo .and. Empty(ffRetnum)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         If If(lNuevo,Recordadd(),Recordlock())
            If lNuevo
               Repl Sernum With fSernum, Pernum With ffPernum
               Repl Perite With Str(fPerite,3)
            EndIf
            Repl Conite With fConite, Merpes With fMerpes
            Repl Merbul With fMerbul
            Repl Merdes With fMerde1+fMerde2+fMerde3+fMerde4+fMerde5

            *-------- Grabar Total de Peso y Bultos -------*
            Select(M_PERMISOS_EXP)
            If Recordlock()
               Repl Mertpn With nMertpn+fMerpes
               Repl Mertbl With nMertbl+fMerbul
               Repl Imgflg With Flag(Imgflg,lNuevo)
               DbCommit(); DbUnlock()
            EndIf
            *----------------------------------------------*

            Select(D_PERMISOS_EXP)
            Repl Imgflg With Flag(Imgflg,lNuevo)
            DbCommit(); DbUnlock(); lReturn:= .T.

            *-------- Prorrateo de Tara para DAMs ---------*
            CalcTara()
            *----------------------------------------------*
         EndIf
      EndIf
   Else
      Clear Gets
      @0,85 Get cGet
      Read
   EndIf
   nMertpn+= fMerpes
   nMertbl+= fMerbul

   Window(); Showtecla()
   ShowTotales()

   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChkDamAsoc()
   Local nSele:= Sele(), lReturn:= .T.
   Local jMerclb, jMerdes, bSetF4:= SetKey(F4,NIL)
   Local jIngnum, jMerpes, jMerbul

   fConite:= DarItem(M_DAMS_EXP,2,fSernum+fDamnum,"Conite")
   jMerclb:= (M_DAMS_EXP)->Merclb
   If SubS(fDamnum,8,2) == "40" .and. Empty((M_DAMS_EXP)->Damcnl)
      Error("DAM "+Tran(fDamnum,"@R 999-9999-99-999999")+" no tiene canal, verifique")
      lReturn:= .F.
   Else
      fMerpes:= (M_DAMS_EXP)->Mertpn
      fMerbul:= (M_DAMS_EXP)->Mertbl; lReturn:= VerifyDam()

      If lReturn
         fAuxpes:= fMerpes; fAuxbul:= fMerbul
         If jMerclb == "VEI"
            DbSelect(M_DAMS_ING_EXP,1)
            DbSeek(fSernum+fConite)
            While fSernum+fConite == Sernum+Conite .and. !eof()
               jIngnum:= Ingnum; jMerpes:= Merpes
               fMerdes:= Merdes; jMerbul:= Merbul
               DbSelect(D_PERMISOS_EXP,2)
               If !DbSeek(fSernum+fConite+jIngnum) .and. Recordadd()
                  Repl Perite With Str(AddIt3m(D_PERMISOS_EXP,1,ffPernum,"Pernum")+1,3)
                  Repl Pernum With ffPernum
                  Repl Sernum With fSernum, Conite With fConite
                  Repl Ingnum With jIngnum, Merpes With jMerpes
                  Repl Merbul With jMerbul, Merdes With fMerdes
                  Repl Imgflg With Flag(Imgflg,.F.)
                  DbCommit(); DbUnlock()
                  Select(M_PERMISOS_EXP)
                  If Recordlock()
                     Repl Mertpn With Mertpn+jMerpes, Mertbl With Mertbl+jMerbul
                     Repl Imgflg With Flag(Imgflg,.F.)
                     DbCommit(); DbUnlock()
                  EndIf
               EndIf
               Select(M_DAMS_ING_EXP)
               DbSkip()
            End
            Keyb Chr(ESC)
         Else
            fMerdes:= DarItem(M_DAMS_ING_EXP,1,fSernum+fConite,"Merdes")
            fMerde1:= SubS(fMerdes,  1,52)
            fMerde2:= SubS(fMerdes, 53,52)
            fMerde3:= SubS(fMerdes,105,52)
            fMerde4:= SubS(fMerdes,157,52)
            fMerde5:= SubS(fMerdes,209)
         EndIf
      Else
         Error("DAM "+Tran(fDamnum,"@R 999-9999-99-999999")+" no tiene bultos para embarcar, verifique")
         lReturn:= .F.
      EndIf
      Aeval(Getlist, { |x| x:Display()})
   EndIf
   Select(nSele); SetKey(F4,bSetF4)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure VerifyDam()
   Local nSele:= Sele()
   Local nIndi:= (D_PERMISOS_EXP)->(IndexOrd()), nGoto:= (D_PERMISOS_EXP)->(Recno())

   DbSelect(D_PERMISOS_EXP,2)
   DbSeek(fSernum+fConite)
   DbEval({|| fMerpes-= Merpes, fMerbul-= Merbul},,{|| fSernum+fConite == Sernum+Conite },,,.T.)
   DbSetOrder(nIndi)
   DbGoto(nGoto)
   Select(nSele)

*-Return(fMerbul>0)
Return(If(SubS(fDamnum,8,2) <> "01",fMerbul > 0,fMerbul >= 0))

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure AddIt3m(cFile,nIndi,cBusca,cCondi)
   Local nSele:= Sele(), nItems:= 0
   Local nIndi_2:= (cFile)->(IndexOrd()), nGoto:= (cFile)->(Recno())

   DbSelect(cFile,nIndi)
   DbSeek(cBusca)
   DbEval({|| nItems+= 1},,{|| cBusca == &(cCondi) },,,.T.)
   DbSetOrder(nIndi_2)
   DbGoto(nGoto)
   Select(nSele)

Return(nItems)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CalcTara()
   Local fMertpn:= (M_PERMISOS_EXP)->Mertpn
   Local nIndi:= IndexOrd(), nGoto:= Recno()
   Local nSumaTara:= 0, nTarPar:= 0

   DbSelect(D_PERMISOS_EXP,1)
   DbSeek(ffPernum)
   While ffPernum == Pernum .and. !eof()
      nTarPar:= nRound((Merpes*ffCnttre)/fMertpn,7,0)
      If nRound(nSumaTara+nTarPar,7,0) > nRound(ffCnttre,7,0)
         nTarPar:= ffCnttre-nSumaTara
      Else
         nSumaTara+= nTarPar
      EndIf
      If Recordlock()
         Repl Mertar With nTarPar
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      DbSkip()
   End
   DbSetOrder(nIndi)
   DbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelDamAsoc()
   Local fDamnum:= DarItem(M_DAMS_EXP,1,fSernum+Conite,'Damnum')
   Local fMerpes, fMerbul, nGoto, lReturn:= .F.

   If MultiBox("¨ Retiram DAM "+Tran(fDamnum,'@R 999-9999-99-999999')+;
               " de Permiso "+Pernum+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1

      Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
      nMertpn-= Merpes
      nMertbl-= Merbul
      DbSkip(); nGoto:= Recno(); DbSkip(-1)

      If Recordlock()
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbDelete(); DbUnlock()
      EndIf

      DbGoto(nGoto)
      While ffPernum == Pernum .and. !eof()
         If Recordlock()
            Repl Perite With Str(Val(Perite)-1,3)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         DbSkip()
      End

      Select(M_PERMISOS_EXP)
      If Recordlock()
         Repl Mertpn With nMertpn
         Repl Mertbl With nMertbl
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      Select(D_PERMISOS_EXP)

      *-------- Prorrateo de Tara para DAMs ---------*
      CalcTara()
      *----------------------------------------------*
      Mensaje(); lReturn:= .T.
      ShowTotales()
   EndIf

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ShowTotales()
   @12,23 Say Tran(nMertpn,'@R 9,999,999.999') Color C_INTENSO
   @12,47 Say Tran(nMertbl,'@R 999,999') Color C_INTENSO
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _GetNumRet()
Return(DarItem(M_TIKEXP_SAL,4,ffPernum,"Retnum"))

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnPerExp()
  Local cHtmlC, cHtmlD
  Local nSele:= Sele(), cFileHtm:= Left(Filetmp(),8)+".htm"
  Local aAux, fTaldes, fAgedes, fPuedes, fSern4v, fNumc0p, jMerclb, jMerdes, jIngnum
  Local fCnttr3, fCntt4m, fCnddes, fMdides, cDetalle:= "", fD4mnum, fD4mcnl, cBusc4r, f0rdpol

  If !ChkRCE()
     Return(.F.)
  EndIf

  If !(MultiBox("¨ Imprimir Permiso "+ffPernum+" ?", " Confirme ",;
             {" No ", " Si "}, C_TABLA) > 1)
     Return(.F.)
  EndIf

  cHtmlC:= Memoread(PATH_PTL+"permiexC.htm")
  If !Empty(cHtmlC)

     Select(M_PERMISOS_EXP)
     If Recordlock()
        Repl Perchr With Chr(Asc(Perchr)+1)
        Repl Audpak With Packet(), Imgflg With Flag(Imgflg,.F.)
        DbCommit(); DbUnlock()
     EndIf
     fNumc0p:= Asc(Perchr); jMerclb:= Merclb

     aAux:= Split(DarItem(TAB_GENERAL,1,'70'+fSerori,'allTrim(Grlids)'),";")
     fTaldes:= DarItem(T_TERMINALES,1,aAux[2],"Taldes")
     fAgedes:= DarItem(T_AGENTES,1,If(fSernav=="VTE","3","2")+fSeragm,'Agedes')
     fPuedes:= DarItem(T_PUERTOS,1,fPuecod,"Puedes")
     fSern4v:= DarItem(TAB_GENERAL,1,'03'+fSernav, 'Grlids')

     If jMerclb == "CTN"
        fCntt4m:= DarItem(M_CTN_EXP,1,fSernum+"1"+ffCntnum,"Cnttam")
        fCnttr3:= (M_CTN_EXP)->Cnttre
        fCnddes:= DarItem(TAB_GENERAL,1,"SI"+(M_CTN_EXP)->Cntcnd,"Grlids")

        aAux:= Split(DarItem(TAB_GENERAL,1,"SL"+(M_CTN_EXP)->Cntmdi,"Grlids"),";")
        fMdides:= aAux[2]
     EndIf

     cHtmlC:= StrTran(cHtmlC,"<#LOGO#>",PATH_PTL+LOGO)
     cHtmlC:= StrTran(cHtmlC,"<#PERNUM#>",ffPernum)
     cHtmlC:= StrTran(cHtmlC,"<#SERNUM#>",fSernum)
     cHtmlC:= StrTran(cHtmlC,"<#SERBKG#>",allTrim(fSerbkg))
     cHtmlC:= StrTran(cHtmlC,"<#SERNMA#>",allTrim(Tran(fServia+fSeradu_2+fSernma,'@R 9-999-9999-999999')))
     cHtmlC:= StrTran(cHtmlC,"<#SERORI#>",allTrim(fTaldes))
     cHtmlC:= StrTran(cHtmlC,"<#SERAGM#>",allTrim(fAgedes))
     cHtmlC:= StrTran(cHtmlC,"<#PUEDES#>",allTrim(fPuedes))
     cHtmlC:= StrTran(cHtmlC,"<#SERNAV#>",allTrim(fSern4v))
     cHtmlC:= StrTran(cHtmlC,"<#SERVJE#>",allTrim(fServje))
     cHtmlC:= StrTran(cHtmlC,"<#SERETD#>",Dtoc(fSeretd))

     If jMerclb == "CTN"
        cHtmlC:= StrTran(cHtmlC,"<#CNTNUM#>",Tran(ffCntnum,'@R !!!!-9999999'))
        cHtmlC:= StrTran(cHtmlC,"<#CNTTAM#>",fCntt4m)
        cHtmlC:= StrTran(cHtmlC,"<#CNTCND#>",allTrim(fCnddes))
        cHtmlC:= StrTran(cHtmlC,"<#CNTCLB#>",(M_CTN_EXP)->Cntclb)
        cHtmlC:= StrTran(cHtmlC,"<#CNTTRE#>",Tran(fCnttr3,'@R 9,999'))
        cHtmlC:= StrTran(cHtmlC,"<#CNTMDI#>",fMdides)
        cHtmlC:= StrTran(cHtmlC,"<#CNTSLL#>",allTrim((M_CTN_EXP)->Cntsll))
        cHtmlC:= StrTran(cHtmlC,"<#MERTPB#>",allTrim(Tran(Mertpn+fCnttr3,'@ 9,999,999.999')))
     Else
        cHtmlC:= StrTran(cHtmlC,"<#CNTNUM#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTTAM#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTCND#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTCLB#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTTRE#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTMDI#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#CNTSLL#>","&nbsp")
        cHtmlC:= StrTran(cHtmlC,"<#MERTPB#>",allTrim(Tran(Mertpn,'@ 9,999,999.999')))
     EndIf

     cHtmlC:= StrTran(cHtmlC,"<#MERTBL#>",allTrim(Tran(Mertbl,'@ 999,999')))

     DbSelect(D_PERMISOS_EXP,1)
     DbSeek(ffPernum)
     While ffPernum == Pernum .and. !eof()

        cHtmlD:= Memoread(PATH_PTL+"permiexD.htm")
        fD4mnum:= DarItem(M_DAMS_EXP,1,fSernum+Conite,'Damnum')
        fD4mcnl:= DarItem(TAB_GENERAL,1,'75'+(M_DAMS_EXP)->Damcnl,'Grlids')

      *-cBusc4r:= fSernum+"@"+Pernum
        cBusc4r:= fSernum+Pernum
        If jMerclb == "CTN"
           cBusc4r+= ffCntnum
        Else
           cBusc4r+= fD4mnum
        EndIf

        cCond1:= "Conenv $ '4020.4021' .and. !Empty(Ordpol) .and. Empty(Confcs)"
        f0rdpol:= ""
        DbSelect(T_NUMERA_EXP,5)
        Set Filter TO &cCond1
        If EndSeek(allTrim(cBusc4r))
           f0rdpol:= Ordpol
        EndIf
        Set Filter TO
        Select(D_PERMISOS_EXP)

        cHtmlD:= StrTran(cHtmlD,"<#ORDPOL#>",allTrim(Tran(f0rdpol,'@R 9999-999999')))
        cHtmlD:= StrTran(cHtmlD,"<#DAMNUM#>",allTrim(Tran(fD4mnum,'@R 999-9999-99-999999')))
        cHtmlD:= StrTran(cHtmlD,"<#DAMCNL#>",allTrim(fD4mcnl))
        cHtmlD:= StrTran(cHtmlD,"<#MERBUL#>",allTrim(Tran(Merbul,'@R 999,999')))
        cHtmlD:= StrTran(cHtmlD,"<#MERPES#>",allTrim(Tran(Merpes,'@R 9,999,999.999')))
        jMerdes:= Merdes; jIngnum:= Ingnum
        If jMerclb == "VEI"
           jMerdes:= DarItem(M_DAMS_ING_EXP,1,fSernum+Conite+jIngnum,"Veinum")
        EndIf
        cHtmlD:= StrTran(cHtmlD,"<#MERDES#>",allTrim(jMerdes))
        cDetalle+= cHtmlD+CRLF

        DbSkip()
     End
     Select(M_PERMISOS_EXP)

     cHtmlC:= StrTran(cHtmlC,"%DETALLE",cDetalle)
     cHtmlC:= StrTran(cHtmlC,"<#ROLNAV#>",If(lRoleo," - ROLEO DE NAVE","&nbsp"))
     cHtmlC:= StrTran(cHtmlC,"<#NUMCOP#>",If(fNumc0p > 1," REIMP: "+allTrim(Str(fNumc0p,3)),"&nbsp"))

     Print_On(PATH_XLS+cFileHtm)
     ?? cHtmlC
     Print_Off()
     LF_Ferase(PATH_XLS+ffPernum+".htm")
     LF_Frename(PATH_XLS+cFileHtm,PATH_XLS+ffPernum+".htm")
     nn:= LF_Fcreate(PATH_XLS+ffPernum+".pd0")
     Fclose(nn)
     Ferase(PATH_XLS+cFileHtm)
  EndIf
  Select(nSele)

Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*












