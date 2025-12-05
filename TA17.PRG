*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Servicios                                                    *
* PROGRAMA    ¯ TA17                                                         *
* DESCRIPCION ¯ Salida de Mercaderia                                         *
* AUTOR(ES)   ¯ Alfredo Cordova Arandia                                      *
* DURACION    ¯ Del 14.11.96 al 14.11.96                                     *
* MODIFICADO  ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 03.01.07 al 03.01.07                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define ALT_P  281
Procedure Ta17
   Priva lSeguir:=.T., lPrimero:=.T., lIngreso, cFileTmp:="", cScr,lChange:=.F.
   Priva fFacnum, fRetnum, fSernum, fConite, fContrt, fRettbr, fFactbr, fConlin, fConmdr
   Priva fTaraCnt, cCadBrow, cTitleBw, cModoTrt, fFaccif, fFactbf, fAgefsb
   Priva fRetpla, fRetbre, fRetcho, fRettar, fRettpb, fRettpn, fPernum, fBlqdoc
   Priva fAgecod, fServje, fAgedes, fRethin, fRethsa, fRetfre, fNavdes, fAuxbre, fRetfre_2
   Priva fPbkcod, fPbkmax, fClicod, fRetdni, fRetruc, fSerlyd
   Priva H_INI, H_FIN
   Priva cFileHtm:= Left(Filetmp(),8)+".htm"
   Priva fCnttrt:= "FL FCL.LCL"

   Priva aFiles := { T_DIMENSIONES, M_SERVICIOS , M_RETIROS  , D_RETIROS   , T_DOCUMENTOS ,;
                     M_CONTENEDOR , M_MERCADERIA, M_VEHICULOS, M_TARJAS    , T_PESO_MANUAL,;
                     M_FACTURAS   , D_FACTURAS  , T_AGENCIAS , TAB_GENERAL , M_DESGLOSE     ,;
                     T_BLOQUEO_DOC, H_CONTENEDOR, T_BREVETES , M_ORDEN_TRAB, M_CONOCIMIENTO , M_INGRESOS}

   Priva aStr := { {"Merite", "C", 3, 0}, {"Tarite", "C", 3, 0},;
                   {"Facblt", "N", 6, 0}, {"Facbso", "N", 6, 0},;
                   {"Facclb", "C", 3, 0}, {"Cntnum", "C",11, 0},;
                   {"Cntnum_2","C",11, 0},;
                   {"Cnttre_2","N", 4, 0},;
                   {"Cntiso", "C", 4, 0},;
                   {"Cnttam", "C", 2, 0}, {"Cntclb", "C", 2, 0},;
                   {"Cnttre", "N", 4, 0}, {"Veichm", "C",18, 0},;
                   {"Veides", "C",30, 0}, {"Veipre", "N",10, 3},;
                   {"Merdes", "C",30, 0}, {"Facite", "C", 2, 0} }

   If !Aopen(aFiles)
      AClose(aFiles) ; Return
   EndIf

   (T_DIMENSIONES)->(DbSetFilter({|| Pbksit == ACTIVO }))

   H_INI := DarItem(TAB_GENERAL, 1, "SEINI", "AllTrim(Grlids)")
   H_FIN := DarItem(TAB_GENERAL, 1, "SEFIN", "AllTrim(Grlids)")
   SetKey(F8 , {|| AsigPeso() } )
 *-SetKey(F3 , {|| RnvPermiso() } )
 *-ShowTecla({"Esc","F3","F8"}, {"Salir","Renovar Permiso","Balanza"})
   ShowTecla({"Esc","F8"}, {"Salir","Balanza"})
   Window(5,3,22,76, " Retiro de Mercaderia ")
   @14,3 Say "Ã" + Padc(" Detalle ",72,"Ä") +"´" Color C_Intenso
   @06,05 Say Spac(32)+"Ticket      ¯"
   @07,05 Say "Placa  ¯             RUC               Ejes ¯"
   @08,05 Say "Brevete¯             Doc             Chofer ¯"
   @09,05 Say "Nro. Permiso  ¯" +Space(17)+ "Neto        ¯"
   @10,05 Say "Tara Cami¢n   ¯" +Space(17)+ "Peso Bruto  ¯"
   @11,05 Say "Servicio      ¯" +Space(17)+ "Nave        ¯"
   @12,05 Say "Viaje         ¯" +Space(17)+ "Agencia     ¯"
   @13,05 Say "Saldos : " +Space(23)+ "Solicit.:" + Space(12) +"Cif:"
   cScr := SaveScreen(07,03,13,76)
   While lSeguir
      If lChange
         lChange:= .F.
      EndIf
      fRetbre := Space(10)  ;  fRetcho := Space(35); fRetdni:= fRetruc:= Spac(11)
      fRetpla := fPernum := fRetnum  := Space(8);  fPbkcod := "  "
      fRettar := fRettpb := fTaraCnt := fRettbr := fFaccif := 0
      fFactbf := fFactbr := nCifPar  := fPbkmax := 0; fBlqdoc:= ""
      cModoTrt:= fAgefsb := " "; fPlacia:= "X"
      fRethin := fRethsa := Space(4)            ;  fRetfre := fRetfre_2:= Date()
      RestScreen(07,03,13,76, cScr)
      @7,14 Get fRetpla In Placod Key "1" View Placod Ret Left(Placod,8) Valid ChkRetiro( @fRetpla )
      @6,51 Get fRetnum In Retnum Valid ChkTicket( @fRetnum )
      SetCursor( ON )
      Read
      SetCursor( OFF )
      If Lastkey() != ESC
         If Empty(fRetpla+fRetnum)
            Loop
         EndIf

         If lPrimero
            cFiletmp := Left(FileTmp("DBF"), 8)
            DbCreate(cFiletmp, aStr)
            If !NetUse(cFiletmp,, .F.)
               Return
            EndIf
            lPrimero := .F.
         EndIf

         bSetF3:= SetKey(F3,NIL)
         Proced17()
         SetKey(F3,bSetF3)

      Else
         lSeguir := FALSE
      EndIf
   Enddo
   Window()  ;  ShowTecla()
   SetKey(F8 , NIL)
   SetKey(F3 , NIL); Ferase(cFileHtm)
   Aclose(aFiles)
   (cFiletmp)->( DbCloseArea() )  ;  Ferase( cFiletmp+".DBF" )

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Proced17

    @07,14 Say fRetpla
    @06,51 Say fRetnum +' - '+ If(cModoTrt == "1", "CONSULTA",;
          If(lIngreso, "INGRESO","SALIDA ")) Color C_Intenso
    @07,30 Get fRetruc Pict "@K 99999999999" When lIngreso .and. !Existe(T_BREVETES,1,"1"+fRetpla);
           Valid Len(allTrim(fRetruc)) >= 11
    @07,51 Get fPbkcod In Pbkcod Show 22 View Cfgvei+':'+Tran(Pbkmax,'@R 999,999')+" KGS "+Left(Pbkdes,30);
           When lIngreso .and. alltrim(fRetpla) # "VEI";
           Valid GetPesoMax(fPbkcod,@fPbkmax)
    @08,14 Get fRetbre In Emplic Key "2" View Placod+' '+Empdes Ret Placod When lIngreso .Or. Alltrim(fRetpla) == "VEI" ;
           Valid ChkLic(@fRetcho,@fRetdni,fRetbre)
    @08,30 Get fRetdni Pict "@!" When (lIngreso .Or. Alltrim(fRetpla) == "VEI") .and. !Existe(T_BREVETES,1,"2"+fRetbre) ;
           Valid Empty(fRetdni) .Or. Len(allTrim(fRetdni)) >= 8
    @08,51 Get fRetcho In Brenom When (lIngreso .Or. Alltrim(fRetpla) == "VEI") .and. !Existe(T_BREVETES,1,"2"+fRetbre) ;
           Valid ChkNom(fRetbre) .and. Len(allTrim(fRetcho)) > 4
  *-@09,21 Get fPernum In Pernum When !lIngreso.Or. Alltrim(fRetpla) == "VEI" ;
  *-       Valid ChkPermiso( @fPernum )
    @09,21 Get fPernum In Pernum Valid ChkPermiso( @fPernum )
    @10,21 Get fRettar When lChange .And. lIngreso ;
           Pict "999,999" Color C_Error
    @10,51 Get fRettpb When lChange .And. (!lIngreso.Or. Alltrim(fRetpla) == "VEI") ;
           Pict "9,999,999.99" Color C_Error ;
           Valid fRettpb>0 .And. If(NoExcedePeso(fPbkcod,fRetpla,fRettpb,fPbkmax),CalPneto(),.F.)
    SetCursor( ON )
    If cModoTrt == "1"
       Clear Gets
    Endif
    Read
    SetCursor( OFF )
    If Lastkey() != ESC
       If cModoTrt == " "
          If lIngreso .And. !Empty(fRettar)
             SaveRetiro()
          ElseIf !Empty(fPernum)
             CargaRetiro()   ;   RetiroBrowse()  ;  CalPneto()
             Select( cFileTmp )
             DbGotop()  ;  Keyb Chr(65)
             ShowTecla({"Esc", "Enter", "F2"}, {"Salir ", "Modificar ", "Grabar"})
             @15,5 Say cTitleBw Color C_Intenso
             Dbedit(16,05,21,74, { cCadBrow }, "CtrTa17A",,"","","")
             @15,05 Clear To 21,74
             ShowTecla()
          EndIf
       Else
          CargaTicket()   ;   RetiroBrowse()
          Select( cFileTmp )
          DbGotop()  ;  Keyb Chr(65)
        *-ShowTecla({"Esc","Del","F7","F9"}, {"Salir", "Anula", "Imprime","PDF"})
          ShowTecla({"Esc","Del","F9"}, {"Salir","Anula","PDF"})
          @15,5 Say cTitleBw Color C_Intenso
          Dbedit(16,05,21,74, { cCadBrow }, "CtrTa17B",,"","","")
          @15,05 Clear To 21,74
          ShowTecla()
       EndIf
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa17A(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR, nAlt

    If nKey == ENTER .And. !Empty(Merite)
       ActTa17Brow()
    ElseIf nKey == F2 .And. !Empty(Merite)
       If SaveRetiro()
        *-PrnTicket()
          PrnTicket(.F.)
          nResult:= DB_CANCELAR
       EndIf
    ElseIf nKey == ESC
       nAlt := MultiBox("¨ Salir de Retiro ?", " Confirme ",;
                        { " Si ", " No "}, C_Tabla)
       If nAlt == 1
          nResult:= DB_CANCELAR
       EndIf
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa17B(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR

    If nKey == DEL
       If DelTicket()
          nResult:= DB_CANCELAR
       Endif
  *-ElseIf Chr(nKey) $ Chr(F7)+Chr(F9)
    ElseIf nKey == F9
       PrnTicket(.F.)
    ElseIf nKey == ESC
       nResult:= DB_CANCELAR
    EndIf

Return( nResult )


*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ActTa17Brow()
   Local fFacbso, nAuxbso, llContinue

    If fContrt $ "FCL VEI"                // 17.10.24
  *-If fContrt $ fCnttrt+".VEI"           // 17.10.24
       If fRettbr < 2 .Or. Facbso == 1

          llContinue:= .T.
          If fConlin+fContrt == "MEDFCL" .and. Facbso <> 1                // 17.10.24
        *-If fConlin == "MED" .and. fContrt $ fCnttrt .and. Facbso <> 1   // 17.10.24
             llContinue:= ConfirmSLL()
          EndIf

          If llContinue
             nAuxbso := Facbso
             fFacbso := If(Facbso==1, 0, 1)

             Repl Facbso With fFacbso
             DbCommit()

             fRettbr  += fFacbso - nAuxbso
             fTaraCnt += If(Facbso==1, Cnttre, -Cnttre)
          EndIf

       Else
          Error("No puede retirar mas de 2 Contenedores x Ticket")
       EndIf
    Else
       fFacbso := nAuxbso := Facbso
       @Row(), 53 Get fFacbso In Facbso Valid ChkBltRet( fFacbso )
       SetCursor(ON)
       Read
       SetCursor(OFF)
       If Lastkey() != ESC
          Repl Facbso With fFacbso
          DbCommit()

          fRettbr += fFacbso - nAuxbso
          If Str(fFacbso,6) <> Str(nAuxbso,6)
             fTaraCnt+= If(Facbso>0, Cnttre_2, -Cnttre_2)
          EndIf
       EndIf
    EndIf
    CalPneto()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkBltRet( Facbso1 )
    Local lOkey := .F.

    If !Empty(Cntnum_2)
       If Facbso1 < 0
          Error("Cantidad solicitada no puede ser menor a 'Cero'")
       ElseIf Facbso1 > 0 .and. Str(Facbso1,6) <> Str(Facblt,6)
          Error("Bultos deben ser Cero o el total para CNT alquilado")
       Else
          lOkey := .T.
       EndIf
    Else
       If Facbso1 >=0 .And. Facbso1 <= Facblt
          lOkey := .T.
       ElseIf Facbso1 > Facblt
          Error("Cantidad solicitada no puede exceder lo Disponible")
       ElseIf Facbso1 < 0
          Error("Cantidad solicitada no puede ser menor a 'Cero'")
       EndIf
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkRetiro( fRetpla )
    Local lOkey:= .T.

    If !ChkPlaca(@fRetpla)
       Return(.F.)
    EndIf
    fAuxbre:= ""

    DbSelect(M_RETIROS,2)
    If !Empty(fRetpla)
       If Alltrim(fRetpla) == "VEI" .Or. DbSeek("I"+ fRetpla)
          lIngreso := .F.
          If Alltrim(fRetpla) == "VEI"
             fRetnum := GenCodigo("8", FALSE)
          Else
             fRetnum := Retnum  ;  fRettar := Rettar  ;  fRetfre := Retfre
             fRetfre_2:= Retfre_2
             fRetbre := Retbre  ;  fRetcho := Retcho  ;  fRethin := Rethin
             fPbkcod := Pbkcod  ;  fPbkmax := Daritem(T_DIMENSIONES,1,Pbkcod,'Pbkmax')

             fRetdni := DarItem(T_BREVETES,1,"2"+fRetbre,"Emplic")
             fRetruc := DarItem(T_BREVETES,1,"1"+fRetpla,"Emplic")
          EndIf
       Else
          fRetpla:= PadR(Charrem('-',fRetpla),8)
          If !(PosAlpha(Rtrim(fRetpla)) > 0) .Or. !(PosAlpha(Rtrim(fRetpla),.T.) > 0)
             Error("Numero de Placa "+Rtrim(fRetpla)+" no es valida, verifique")
             lOkey:= .F.
          EndIf
          If lOkey
             lIngreso:= .T.   ;   fRetnum := GenCodigo("8", FALSE)
             fRetruc := DarItem(T_BREVETES,1,"1"+fRetpla,"Emplic")
          EndIf
       EndIf
       If lOkey
          Clear Gets
          Aeval(Getlist, { |x| x:Display()})
       EndIf
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkTicket( fRetnum )
    Local lOkey := .T.

    fRetnum := Padl(Val(fRetnum),8,'0')
    DbSelect(M_RETIROS,1)
    If DbSeek( fRetnum ) .And. Retsit != "A"
       fRetfre := Retfre  ;  fPernum := Pernum  ;  fRetpla := Retpla
       fRettar := Rettar  ;  fRetcho := Retcho  ;  fRetbre := Retbre
       fRettpb := Rettpb  ;  fRettpn := Rettpn  ;  fRetcif := Retcif
       fRettbr := Rettbr  ;  fRethin := Rethin  ;  fRethsa := Rethsa
       fPbkcod := Pbkcod  ;  fPbkmax := Daritem(T_DIMENSIONES,1,Pbkcod,'Pbkmax')
       fRetfre_2:= Retfre_2

       fRetdni := DarItem(T_BREVETES,1,"2"+fRetbre,"Emplic")
       fRetruc := DarItem(T_BREVETES,1,"1"+fRetpla,"Emplic")

       DbSelect(M_FACTURAS, 4)
     *-DbSeek( fPernum )        // 21-10-25
       EndSeek( fPernum )       // 21-10-25
       fAgedes := DarItem(T_AGENCIAS, 1, Agecod, "Agedes")
       fServje := DarItem(M_SERVICIOS,1, Sernum, "Servje")
       fSernav := (M_SERVICIOS)->Sernav
       fSerlyd := (M_SERVICIOS)->Serlyd
       fNavdes := DarItem(TAB_GENERAL, 1, "03"+fSernav, "Grlids")
       fSernum := Sernum  ;  fConite := Conite  ;  fContrt := Contrt
       fFacnum := Facnum  ;  fAgecod := Agecod  ;  fFactbf := Factbf
       fFactbr := Factbr  ;  fClicod := Clicod
       fBlqdoc := (M_SERVICIOS)->Seradu+Str(Year(Facfnp),4)+Facrgp+Rtrim(SubS(Facpol,3))
       fConlin := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, "Conlin")
       fConmdr := (M_CONOCIMIENTO)->Conmdr
       @09,51 Say Tran(fRettpn, '9,999,999.99') Color C_Intenso
       @11,21 Say fSernum
       @11,51 Say Left(fNavdes,23)
       @12,21 Say fServje
       @12,51 Say Left(fAgedes,23)
       @13,13 Say Tran(fFactbf-fFactbr, '9,999,999') Color C_Intenso
       @13,46 Say Tran(fRettbr, '9,999,999')    Color C_Intenso
       @13,62 Say Tran(fRetcif, '9,999,999.999') Color C_Intenso
       cModoTrt := "1"   ;  lIngreso := .F.  // Consulta
    Else
       Error("Numero de Ticket no Existe")  ;  lOkey := .F.
    EndIf

Return( lOkey )


*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkPermiso( fPernum )
    Local lOkey:= .F.

    fPernum := Padl(Val(fPernum),8,'0')
    DbSelect(M_FACTURAS, 4)
  *-If DbSeek( fPernum )     // 21-10-25
    If EndSeek( fPernum )    // 21-10-25

       oCondiF:= If(Empty(Facfco),"Facfre == Date()","Facfco >= Date()")
       If Persit <> ACTIVO
          Error("Permiso de salida se encuentra anulado, verifique")
       Else
          If &oCondiF
             If Bloqueo(fPernum) .and. NoTieneOrdPPago(fPernum,Volnum+Volite)
                If Factbr < Factbf
                   fAgedes := DarItem(T_AGENCIAS, 1, Agecod, "Agedes")
                   fAgefsb := (T_AGENCIAS)->Agefsb
                   fServje := DarItem(M_SERVICIOS,1, Sernum, "Servje")
                   fSernav := (M_SERVICIOS)->Sernav
                   fSerlyd := (M_SERVICIOS)->Serlyd
                 *-lChange := (M_SERVICIOS)->Serloc == "N"
                   fNavdes := DarItem(TAB_GENERAL, 1, "03"+fSernav, "Grlids")
                   fSernum := Sernum  ;  fConite := Conite  ;  fClicod := Clicod
                   fContrt := Contrt  ;  fFacnum := Facnum  ;  fAgecod := Agecod
                   fFactbf := Factbf  ;  fFactbr := Factbr  ;  fFaccif := Faccif
                   fConlin := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, "Conlin")
                   fConmdr := (M_CONOCIMIENTO)->Conmdr
                   fBlqdoc := (M_SERVICIOS)->Seradu+Str(Year(Facfnp),4)+Facrgp+Rtrim(SubS(Facpol,3))
                   @11,21 Say fSernum+"-"+fConite
                   @11,51 Say Left(fNavdes,23)
                   @12,21 Say fServje
                   @12,51 Say Left(fAgedes,23)
                   CalPneto()   ;  lOkey:= .T.

                   PesoManual(fSernum+fConite+'S',Dtos(Date())+Left(Time(),5))
                   If lIngreso
                      lOkey:= !(!lChange .and. Empty(fRettar))
                   Else
                      lOkey:= !(!lChange .and. Empty(fRettpb))
                   EndIf

                Else
                   Error("Permiso de salida no tiene mercaderia por retirar, verifique")
                EndIf
             EndIf
          Else
             Error("Permiso de salida expirado, verifique")
          EndIf
       EndIf
    Else
       Error("Permiso de salida no existe, verifique")
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CalPneto()

    nCifPar := Round((fFaccif * fRettbr)/fFactbf, 3)
    fRettpn := fRettpb - fRettar - fTaraCnt
    @09,51 Say Tran(fRettpn, '9,999,999.99') Color C_Intenso
    @13,13 Say Tran(fFactbf-fFactbr-fRettbr, '9,999,999') Color C_Intenso
    @13,46 Say Tran(fRettbr, '9,999,999')    Color C_Intenso
    @13,62 Say Tran(nCifPar, '9,999,999.999') Color C_Intenso

Return( .T. )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function SaveRetiro()
    Local xCntnum

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("¨ Grabar Informaci¢n ?", " Confirme ",;
                     { " Si ", " No "}, C_Tabla)
    If nAlt == 1
       cHoraAc := Left(Time(),2) + Subs(Time(),4,2)
       Select( M_RETIROS )
       If lIngreso
          If RecordAdd()
             fRethin := cHoraAc
             fRetfre := Date()
             fRetnum := GenCodigo("8", TRUE)
             Repl Retnum With fRetnum, Retfre With fRetfre, Retpla With fRetpla
             Repl Retcho With fRetcho, Rethin With fRethin, Retbre With fRetbre
             Repl Rettar With fRettar, Retsit With "I", Imgflg With Flag(Imgflg)
             Repl Retmnl With If(lChange,"S","")
             Repl Pbkcod With fPbkcod
          EndIf
       Else
          If If(Alltrim(fRetpla) == "VEI", RecordAdd(), RecordLock()) .And.;
                                          (D_RETIROS)->( FileLock() )
             fRethsa := cHoraAc
             fRetfre := fRetfre_2:= Date()
             nCifPar := Round((fFaccif * fRettbr)/fFactbf, 3)
             If Alltrim(fRetpla) == "VEI"
                fRetnum := GenCodigo("8", TRUE)
                Repl Retnum With fRetnum, Retfre With fRetfre
                Repl Retpla With fRetpla, Retcho With fRetcho
                Repl Retbre With fRetbre, Rethin With fRethin
             EndIf
             Repl Rettpb With fRettpb, Pernum With fPernum, Rettpn With fRettpn
             Repl Rettbr With fRettbr, Retcif With nCifPar, Rethsa With fRethsa
             Repl Retsit With "S"    , Pbkcod With fPbkcod, Retfre_2 With fRetfre_2
             Repl Retmnl With If(Empty(Retmnl),If(lChange,"S",""),Retmnl)
             If fAgefsb == "S"
                Repl Retfhr With If(cHoraAc < H_INI .Or. cHoraAc > H_FIN, 'P','')
             EndIf
             Repl Imgflg With If(AllTrim(fRetpla) == "VEI", Flag(Imgflg), Flag(Imgflg,.F.))

             DbSelect(M_FACTURAS, 2)
             If DbSeek( fFacnum ) .And. RecordLock()
                Repl Factbr With Factbr+fRettbr, Factpr With Factpr+fRettpn
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit()  ;  DbUnlock()
             EndIf

             Select( cFiletmp )  ;  DbGotop()   ;  nItem := 0
             While !Eof()
                fMerite := Merite  ;  fTarite := Tarite  ;  fFacite := Facite
                fFacbso := Facbso  ;  fFacclb := Facclb  ;  fCntnum := Cntnum
                If fFacbso > 0
                   Select( D_RETIROS )
                   DbAppend()      ;  nItem ++
                   Repl Retnum With fRetnum, Retite With Padl(nItem,2)
                   Repl Rettbr With fFacbso, Retclb With fFacclb
                   Repl Facite With fFacite, Imgflg With Flag(Imgflg)

                   Select( D_FACTURAS )
                   If DbSeek( fFacnum+fFacite ) .And. RecordLock()
                      Repl Faccbr With Faccbr+fFacbso
                      Repl Imgflg With Flag(Imgflg,.F.)
                      DbCommit()  ;  DbUnlock()
                   EndIf

                   Select( M_TARJAS )
                   If DbSeek( fSernum+fConite+fContrt+fMerite+fTarite ) .And. RecordLock()
                      Repl Tarcrf With Tarcrf+fFacbso; DbCommit()
                      Repl Tarfst With If(Str(Tarblt,6) == Str(Tarcrf,6), "C", "P")
                      Repl Imgflg With Flag(Imgflg,.F.)
                      DbCommit(); DbUnlock()

                      // A¤adido 07-01-04
                    *-If Contrt $ fCnttrt    // 17.10.24
                      If Contrt == "FCL"     // 17.10.24
                         DbSeek(fSernum)
                         While fSernum == Sernum .and. !eof()
                           If Contrt == "FCL" .And. Tarfst == "P"   // 17.10.24
                         *-If Tarfst == "P"                         // 17.10.24
                              xCntnum = DarItem(M_CONTENEDORES, 1,Sernum+ConIte+ConTrt+MerIte, "If(Empty(Cntnur),Cntnum,Cntnur)")
                              If xCntnum == fCntnum .and. RecordLock()
                                 Repl Tarfst With "C"
                                 Repl Imgflg With Flag(Imgflg,.F.)
                                 DbCommit(); DbUnlock()
                              EndIf
                           EndIf
                           DbSkip()
                         End
                      Endif

                   EndIf

                   If !Empty(fCntnum)
                      DbSelect( H_CONTENEDOR, 3)
                      If DbSeek( fSernum+fCntnum ) .And. RecordLock()
                         Repl Impage With fAgecod, Impfst With Date()
                         Repl Cntsit With INACTIVO
                         Repl Imgflg With Flag(Imgflg,.F.)
                         DbCommit()  ;  DbUnlock()
                      EndIf
                   EndIf
                EndIf

                Select( cFiletmp )  ;  DbSkip()
             Enddo
          EndIf
       EndIf

       If !Existe(T_BREVETES,1,"1"+fRetpla)
          fPlacia:= "X"; GrabaLic(fRetpla,"",fRetruc)
       EndIf
       If !Existe(T_BREVETES,1,"2"+fRetbre)
          fPlacia:= "Y"; GrabaLic(fRetbre,fRetcho,fRetdni)
       EndIf

       DbUnlockAll()  ;  DbCommitAll()

    EndIf
    ShowTecla()

Return( nAlt == 1 )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function DelTicket()
    Local fCntsll_3, fEntsll_3, aCntsll_3, aEDI
    Local fCntnum:= "", xCntnum
    Local fCntiso

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("¨ Anular Ticket ?", " Confirme ",;
                     { " Si ", " No "}, C_Tabla, 2)
    If nAlt == 1
       Select( M_RETIROS )
       If RecordLock()
          Repl Retsit With "A" , Imgflg With Flag(Imgflg,.F.)

          DbSelect(M_FACTURAS, 2)
          If DbSeek( fFacnum ) .And. RecordLock()
             Repl Factbr With Factbr-fRettbr, Factpr With Factpr-fRettpn
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit()  ;  DbUnlock()
          EndIf

          Select( cFiletmp )  ;  DbGotop()   ;  nItem := 0
          While !Eof()
             fMerite := Merite  ;  fTarite := Tarite
             fFacite := Facite  ;  fFacbso := Facbso
             fCntnum := Daritem(M_CONTENEDORES, 1,fSernum+fConite+fContrt+fMerite, "If(Empty(Cntnur),Cntnum,Cntnur)")
             fCntiso := (M_CONTENEDORES)->Cntiso

             Select( D_FACTURAS )
             If DbSeek( fFacnum+fFacite ) .And. RecordLock()
                Repl Faccbr With Faccbr-fFacbso
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit()  ;  DbUnlock()
             EndIf

             Select( M_TARJAS )
             If DbSeek( fSernum+fConite+fContrt+fMerite+fTarite ) .And. RecordLock()
                Repl Tarcrf With Tarcrf-fFacbso
                Repl Tarfst With "P"
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit()  ;  DbUnlock()

                // A¤adido 25-05-12
              *-If Contrt $ fCnttrt      // 17.10.24
                If Contrt == "FCL"       // 17.10.24
                   DbSeek(fSernum)
                   While Sernum == fSernum .and. !Eof()
                     If Contrt+Tarfst == "FCLC"   // 17.10.24
                   *-If Tarfst == "C"             // 17.10.24
                        xCntnum:= DarItem(M_CONTENEDORES, 1,Sernum+ConIte+ConTrt+MerIte, "If(Empty(Cntnur),Cntnum,Cntnur)")
                        If xCntnum == fCntnum .and. RecordLock()
                           Repl Tarfst With "P"
                           Repl Imgflg With Flag(Imgflg,.F.)
                           DbCommit(); DbUnlock()
                        EndIf
                     EndIf
                     DbSkip()
                   End
                Endif
             EndIf

             If !Empty(fCntnum)
                DbSelect(H_CONTENEDOR,3)
                If DbSeek(fSernum+fCntnum) .and. RecordLock()
                   Repl Impfst With Ctod('')
                   Repl Cntsit With ACTIVO
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbUnlock()
                EndIf

                If fConlin == "MED" .and. !Empty(DarItem(M_RETIROS,1,fRetnum,"Retlin"))
                   GenSll(M_CONTENEDOR,5,fSernum+Rtrim(fCntnum),@fCntsll_3,@aCntsll_3,@fEntsll_3,"Cntsll_3")
                   aEDI:= {"36",fRetnum,"1",fServje,fSerlyd,fNavdes,;
                           fCntnum,fCntiso,"5",fConmdr,fRetnum,Dtos(fRetfre_2),fRethsa,;
                           fRettpb,aCntsll_3,fEntsll_3,;
                           fRetpla,fRetruc,fRetcho,fRetbre,13,"","",,"ICO"}
                   GenFileEDI(aEDI)
                EndIf
             EndIf

             Select( cFiletmp )  ;  DbSkip()
          Enddo

          DbUnlockAll()  ;  DbCommitAll()
       EndIf
    EndIf
    ShowTecla()

Return( nAlt == 1 )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CargaRetiro()
    Local cFiltro := fSernum+fConite+fContrt

    ( cFiletmp )->( __DbZap() )

    Select(D_FACTURAS)  ;  fRettbr := 0
    DbSeek( fFacnum )
    While fFacnum == Facnum .And. !Eof()
       aAct:= Split(DarItem(M_TARJAS,1,cFiltro+Merite+Tarite,"Actnum+';'+Bulaps"),";")

     *-If Faccbf-Faccbr > 0 .and. If(!Empty(aAct[1]),If(aAct[2] == "S",.T.,.F.),.T.) .and. !Existe(T_BLOQUEO_DOC,2,"1"+Rtrim(fBlqdoc))
       If !Empty(aAct[1]) .and. aAct[2] <> "S"
          Error("Verificar Acta # "+aAct[1]+" asociada")
       ElseIf Existe(T_BLOQUEO_DOC,2,"1"+Rtrim(fBlqdoc))
          Error("Verificar DAM # "+Rtrim(fBlqdoc)+" asociada")
       ElseIf Faccbf-Faccbr > 0
          fFacbso := fFacblt := Faccbf - Faccbr
          fRettbr += fFacbso
          fMerite := Merite  ;  fTarite := Tarite
          fFacite := Facite  ;  fFacclb := Facclb

          fVeichm := fVeides := fMerdes := fCntnum := fCntclb := fCnttam := fCntiso:= ""
          fCnttre := fVeipre := 0; fCntnum_2:= ""; fCnttre_2:= 0
          If fContrt == "FCL"         // 17.10.24
        *-If fContrt $ fCnttrt        // 17.10.24
             Select(M_CONTENEDOR)
             DbSeek(cFiltro+fMerite)
             fCntnum := If(Empty(Cntnur), Cntnum, Cntnur)
             fCnttam := Cnttam  ;  fCnttre := Cnttre   ;  fCntiso := Cntiso
             fCntclb := Cntclb  ;  fRettbr -= fFacbso  ;  fFacbso := 0
          ElseIf fContrt == "VEI"
             Select(M_VEHICULOS)
             DbSeek(cFiltro+fMerite)
             fVeichm := If(Empty(Veichr), Veichm, Veichr)
             fVeipre := Veipre  ;  fVeides := Veides
          Else
             fMerdes := DarItem(M_MERCADERIA, 1, cFiltro+fMerite, "Merdes")

             ffCntite:= DarItem(M_DESGLOSE,1,fSernum+fConite+fMerite,"Cntite")
           *-If fClicod $ FacDesAsCnt .and. !Empty(ffCntite)
           *-If fClicod $ C_DesAsCnt .and. !Empty(ffCntite)
             If !Empty(ffCntite)
                fCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+fConite+"FCL"+ffCntite,"Cntnum_2")
                If !Empty(fCntnum_2)
                   fCnttre_2:= DarItem(TAB_GENERAL,1,"96"+allTrim(fCntnum_2),"Val(Grlids)")
                EndIf
                fRettbr -= fFacbso  ;  fFacbso := 0
             EndIf
          EndIf

          Select( cFiletmp )
          DbAppend()
          Repl Merite With fMerite, Tarite With fTarite, Facblt With fFacblt
          Repl Facclb With fFacclb, Facbso With fFacbso, Cntnum With fCntnum
          Repl Cnttam With fCnttam, Cntclb With fCntclb, Cnttre With fCnttre
          Repl Veichm With fVeichm, Veipre With fVeipre, Veides With fVeides
          Repl Merdes With fMerdes, Facite With fFacite, Cntnum_2 With fCntnum_2
          Repl Cnttre_2 With fCnttre_2, Cntiso With fCntiso
          DbCommit()
       EndIf

       Select(D_FACTURAS)
       DbSkip()
    Enddo

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CargaTicket()
    Local cFiltro := fSernum+fConite+fContrt, fRettbr

    ( cFiletmp )->( __DbZap() )

    Select(D_RETIROS)
    DbSeek( fRetnum )
    While fRetnum == Retnum .And. !Eof()
       fRettbr := Rettbr  ;  fRetclb := Retclb  ;  fFacite := Facite
       Select(D_FACTURAS)
       DbSeek(fFacnum+fFacite)
       fMerite := Merite  ;  fTarite := Tarite  ;  fCnttre := fVeipre := fCnttre_2:= 0
       fVeichm := fVeides := fMerdes := fCntnum := fCntclb := fCnttam := fCntnum_2:= fCntiso:= ""

       If fContrt == "FCL"        // 17.10.24
     *-If fContrt $ fCnttrt       // 17.10.24
          Select(M_CONTENEDOR)
          DbSeek(cFiltro+fMerite)
          fCntnum := If(Empty(Cntnur), Cntnum, Cntnur)
          fCnttam := Cnttam  ;  fCnttre := Cnttre; fCntiso:= Cntiso
          fCntclb := Cntclb  ;  fTaraCnt += Cnttre
       ElseIf fContrt == "VEI"
          Select(M_VEHICULOS)
          DbSeek(cFiltro+fMerite)
          fVeichm := If(Empty(Veichr), Veichm, Veichr)
          fVeipre := Veipre  ;  fVeides := Veides
       Else
          fMerdes := DarItem(M_MERCADERIA, 1, cFiltro+fMerite, "Merdes")

          ffCntite:= DarItem(M_DESGLOSE,1,fSernum+fConite+fMerite,"Cntite")
        *-If fClicod $ FacDesAsCnt .and. !Empty(ffCntite)
        *-If fClicod $ C_DesAsCnt .and. !Empty(ffCntite)
          If !Empty(ffCntite)
             fCntnum_2:= DarItem(M_CONTENEDOR,1,fSernum+fConite+"FCL"+ffCntite,"Cntnum_2")
             If !Empty(fCntnum_2)
                fCnttre_2:= DarItem(TAB_GENERAL,1,"96"+allTrim(fCntnum_2),"Val(Grlids)")
             EndIf
             fTaraCnt += fCnttre_2
          EndIf
       EndIf

       Select( cFiletmp )
       DbAppend()
       Repl Merite With fMerite, Tarite With fTarite, Facclb With fRetclb
       Repl Facbso With fRettbr, Cntnum With fCntnum, Cnttam With fCnttam
       Repl Cntclb With fCntclb, Cnttre With fCnttre, Veichm With fVeichm
       Repl Veipre With fVeipre, Veides With fVeides, Merdes With fMerdes, Cntiso With fCntiso
       Repl Facite With fFacite, Cntnum_2 With fCntnum_2, Cnttre_2 With fCnttre_2
       DbCommit()
       Select(D_RETIROS)
       DbSkip()
    Enddo

Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure RetiroBrowse()

    If fContrt == "FCL"       // 17.10.24
  *-If fContrt $ fCnttrt      // 17.10.24
       cCadBrow := "Tran(Cntnum, '@R !!!!-9999999') +'   '+ Cnttam +'   '+" +;
                   "Cntclb +Space(6)+ Tran(Cnttre, '99,999') +Space(9)+" +;
                   "If(Facbso==1, Chr(251), ' ') + Space(26)"
       cTitleBw := " Contenedor   Tam. Tipo      Tara     Solicitado "
    ElseIf fContrt == "VEI"
       cCadBrow := "Veichm +'  '+ Tran(Veipre, '99,999') +'   '+" +;
                   "Veides +'    '+ If(Facbso==1, Chr(251), ' ') + Space(13)"
       cTitleBw := "       Chasis        Peso          Descripci¢n           Solicitado "
    Else
       cCadBrow := "Tran(Facblt,'999,999') +'  '+ Facclb +'  '+" +;
                   "If(!Empty(Cntnum_2),Left(Cntnum_2,6)+'-'+Left(Merdes,23),Merdes) +'    '+ Tran(Facbso,'999,999') +Space(15)"
       cTitleBw := "Bultos   Clb            Descripci¢n          Solicitado "
    EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrnTicket(lNoPDF)
    Local nSele:= Sele(), nReg := Recno(), nIndi:= indexOrd()
    Local n:= 0, aRuc:= Split(VAL_CDC,";")
    Local aCnt := { {"","",""}, {"","",""} }, I:= 0
    Local cFilePDF, c_Aux1, c_Aux2
    Local fCntsll_3, fEntsll_3, aCntsll_3, aEDI

    lNoPDF:= If(lNoPDF == NIL,.T.,lNoPDF)

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("Imprimir Ticket "+ fRetnum+If(!lNoPDF," a PDF",""), " Confirme ",;
                   { " Si ", " No "}, C_Tabla)
    ShowTecla()
    If nAlt != 1
       Return
    EndIf
    cRuc:= aRuc[2]

    Select( cFiletmp )
    DbGotop()   ;   fFacclb := Facclb
    fMerdes := If(Empty(Veides), Merdes, Veides); fCntnum_2:= Cntnum_2
    While !Eof()
       If Facbso > 0 .And. fContrt == "FCL"      // 17.10.24
     *-If Facbso > 0 .and. fContrt $ fCnttrt     // 17.10.24
          aCnt[++I,1] := Cntnum  ;  aCnt[I,2] := Cnttam ; aCnt[I,3]:= Cntiso
       ElseIf Facbso > 0 .And. fContrt == "VEI"
          aCnt[  1,1] := Veichm
       EndIf
       fFacclb := If(fFacclb != Facclb, "BUL", Facclb)
       DbSkip()
    Enddo

    fDesclb := DarItem(TAB_GENERAL, 1,'07'+fFacclb,;
               If(fRettbr>1, 'Left(Grlids,15)', 'Padr(Left(Grlids,10),15)'))

    cHtml:= Memoread(PATH_PTL+"tiksal_t.htm")

    cHtml:= StrTran(cHtml,"<#LOGO#>",PATH_PTL+"logoalm.jpg")
    cHtml:= StrTran(cHtml,"<#DS_EMPRESA#>",DS_EMPRESA)
    cHtml:= StrTran(cHtml,"<#INGNUM#>",fRetnum)
    cHtml:= StrTran(cHtml,"<#CD_RUC#>",cRuc)
    cHtml:= StrTran(cHtml,"<#INGFRE#>",Dtoc(fRetfre))
    cHtml:= StrTran(cHtml,"<#INGHIN#>",Tran(fRethin, '@R 99:99'))
    cHtml:= StrTran(cHtml,"<#INGTAR#>",Tran(fRettar,'@R 999,999'))
    cHtml:= StrTran(cHtml,"<#CNTTRE#>",Tran(fTaraCnt,'@R 999,999'))
    cHtml:= StrTran(cHtml,"<#INGFRE2#>",Dtoc(fRetfre_2))
    cHtml:= StrTran(cHtml,"<#INGHSA#>",Tran(fRethsa, '@R 99:99'))
    cHtml:= StrTran(cHtml,"<#INGTPB#>",Tran(fRettpb,'@R 999,999.999'))
    cHtml:= StrTran(cHtml,"<#INGTPN#>",Tran(fRettpn,'@R 999,999.999'))

    cHtml:= StrTran(cHtml,"<#SERNUM#>",fSernum +'-'+fConite+"&nbsp&nbsp&nbsp&nbsp"+If(!Empty(fCntnum_2),fCntnum_2,"&nbsp"))
    cHtml:= StrTran(cHtml,"<#INGPLA#>",fRetpla)
    cHtml:= StrTran(cHtml,"<#NAVDES#>",fNavdes)
    cHtml:= StrTran(cHtml,"<#SERVJE#>",fServje)
    cHtml:= StrTran(cHtml,"<#INGCHO#>",GetAscToChr(allTrim(fRetcho)))
    cHtml:= StrTran(cHtml,"<#INGBRE#>",fRetbre)

    If fContrt == "VEI"
       c_Aux1:= "CHASIS:&nbsp"
       c_Aux2:= aCnt[1,1]
    Else
       If Empty(aCnt[1,1])
          c_Aux1:= "&nbsp"
          c_Aux2:= "&nbsp"
       Else
          c_Aux1:= "CONTENEDOR:&nbsp"
          c_AUX2:= allTrim(aCnt[1,1])+"&nbsp&nbspTAM:&nbsp"+allTrim(aCnt[1,2])
       EndIf
    EndIf

    cHtml:= StrTran(cHtml,"<#C_VEICNT#>",c_Aux1)
    cHtml:= StrTran(cHtml,"<#VEICNT#>",c_Aux2)
    cHtml:= StrTran(cHtml,"<#TARNUM#>",fPernum)
    cHtml:= StrTran(cHtml,"<#INGEMB#>","&nbsp")
    cHtml:= StrTran(cHtml,"<#AGECOD#>",fAgecod)
    cHtml:= StrTran(cHtml,"<#AGEDES#>",allTrim(fAgedes))
    cHtml:= StrTran(cHtml,"<#MERBLT#>",Tran(fRettbr,'@R 999,999')+"&nbsp"+fDesclb)
    cHtml:= StrTran(cHtml,"<#MERDES#>",fMerdes)
    cHtml:= StrTran(cHtml,"<#EJES#>",DarItem(T_DIMENSIONES,1,fPbkcod,"Left(Pbkdes,30)+'-'+Cfgvei"))

    oExctpb:= 0
    If fContrt <> "VEI"
       oExctpb:= fRettpb-(T_DIMENSIONES)->Pbkmax
       If !(oExctpb > 0)
          oExctpb:= 0
       EndIf
    EndIf

    cHtml:= StrTran(cHtml,"<#PESEXC#>",Tran(oExctpb,'@R 999,999'))

    If fConlin+fContrt == "MEDFCL" .and. Empty(DarItem(M_RETIROS,1,fRetnum,"Retlin"))      // 17.10.24
  *-If fConlin == "MED" .and. Empty(DarItem(M_RETIROS,1,fRetnum,"Retlin"))                 // 17.10.24
       GenSll(M_CONTENEDOR,5,fSernum+Rtrim(aCnt[1,1]),@fCntsll_3,@aCntsll_3,@fEntsll_3,"Cntsll_3")
       aEDI:= {"36",fRetnum,"9",fServje,fSerlyd,fNavdes,;
               aCnt[1,1],aCnt[1,3],"5",fConmdr,fRetnum,Dtos(fRetfre_2),fRethsa,;
               fRettpb,aCntsll_3,fEntsll_3,;
               fRetpla,fRetruc,fRetcho,fRetbre,13,M_RETIROS,"Retlin",fConlin,"ICO"}
       GenFileEDI(aEDI)
    EndIf

    cFilePDF:= "st"+fRetnum
    xGrabaHtm(cFileHtm,cFilePDF,cHtml)

    nn:= LF_Fcreate(PATH_XLS+cFilePDF+".pd0")
    Fclose(nn)

    aClose(aFiles)
    getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON
    if !aOpen(aFiles)
       aClose(aFiles) ; Return
    endIf

    DbSelect(nSele,nIndi)
    DbGoto( nReg )

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure AsigPeso()
    Local bSet:= SetKey(F8 , NIL)

    If Len(GetList) > 2 .And. cModotrt != "1"
       If lIngreso
          fRettar := LeeBalanza()
          GetList[5]:Display()
       Else
          fRettpb := LeeBalanza()
          GetList[6]:Display()
       EndIf
    EndIf
    r := CalPneto()
    SetKey(F8 , bSet)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GetPesoMax(fPbkcod,fPbkmax)
   Local lReturn:= .T., bSet := SetKey(F4,"")

   If !Existe(T_DIMENSIONES,1,fPbkcod)
      Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
      lReturn:= .F.
   EndIf
   SetKey(F4,bSet)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure NoExcedePeso(fPbkcod,fRetpla,fRettpb,fPbkmax)
   Local lReturn:= .T., cCad:= DarItem(T_DIMENSIONES,1,fPbkcod,"Cfgvei+':'+Tran(Pbkmax,'999,999')+' KGS'")
   Local oRow:= Row(), oCol:= Col(), cColor:= C_NORMAL

   If alltrim(fRetpla) # "VEI" .and. fRettpb-fPbkmax > 0
      cColor:= "6+/B"
   EndIf
   @07,54 Say cCad Color cColor
   Setpos(oRow,oCol)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
*-Procedure RnvPermiso()
*-   Local Getlist:= {}
*-   Local _fPernum:= Spac( 8), _fFacnum:= Spac( 8)
*-   Local bSetF8:= Setkey(F8,NIL), bSetF3:= SetKey(F3,NIL)
*-   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
*-
*-   ShowTecla({"Esc"}, {"Salir"})
*-   Window(12,24,16,55, " Renovar Permiso ")
*-   @14, 26 Say "Nro. Permiso ¯" Get _fPernum In Pernum ;
*-           Valid ValRnvPer( @_fPernum,@_fFacnum )
*-   Read
*-   If Lastkey() <> ESC
*-      aClose(aFiles)
*-      Ta1n(_fFacnum)
*-      aOpen(aFiles)
*-      DbSelect(nSele,nIndi)
*-      DbGoto(nGoto)
*-      lSeguir:= .T.
*-   EndIf
*-   Window(); Showtecla()
*-   SetKey(F3,bSetF3); SetKey(F8,bSetF8)
*-
*-Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
*-Procedure ValRnvPer(_fPernum,_fFacnum)
*-   Local nSele:= Sele(), lReturn:= .T.
*-
*-   _fPernum:= PadL(Val(_fPernum),8,"0")
*-   DbSelect(M_FACTURAS,4)
*-   If DbSeek(_fPernum)
*-      _fRnvper:= DarItem2(M_CLIENTES,1,Clicod,"Left(Clicod_,1)")
*-      _fFacnum:= Facnum
*-      _fPernu2:= DarLastItem(M_FACTURAS,1,Volnum,"Pernum")
*-    *-If !(Facfca < N_Date())
*-      If !(Facfre < N_Date())
*-         Error("Permiso "+_fPernum+" aun no expira, verifique")
*-         lReturn:= .F.
*-      ElseIf !(Factbf > Factbr)
*-         If Factpr > 0
*-            Error("Mercaderia asociada a permiso "+_fPernum+" ya fue retirada, verifique")
*-         Else
*-            Error("Permiso "+_fPernum+" no es el ultimo, debe ser el "+_fPernu2)
*-         EndIf
*-         lReturn:= .F.
*-      ElseIf _fRnvper <> "S"
*-         Error("Permiso "+_fPernum+", no se puede renovar, verifique")
*-         lReturn:= .F.
*-      EndIf
*-   Else
*-      Error("Permiso "+_fPernum+", no existe, verifique"); lReturn:= .F.
*-   EndIf
*-   Select(nSele)
*-
*-Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ConfirmSLL()
   Local nSele:= Sele(), q, qq:= 1
   Local aCntsll_3, lReturn:= .F.
   Local fCntnum:= Cntnum, fCntite:= Merite
   Local fCntsll_3, fEntsll_3

   DbSelect(M_CONTENEDOR,1)
   If DbSeek(fSernum+fConite+fContrt+fCntite)
      fCntsll_3:= If(!Empty(Cntsll_3),Cntsll_3,If(!Empty(Cntsll_2),Cntsll_2,Cntsll))
      fEntsll_3:= If(!Empty(Entsll_3),Entsll_3,Entsll)

      For q:= 1 To 6
          &("fEntsl"+Str(q,1)):= SubS(fEntsll_3,qq,2); qq+= 2
      Next

      Window(11,9,16,69," Confirmar Precintos ")
      Showtecla({"Esc"},{"Salir"})
      @12,11 Say "Linea      ¯"
      @12,24 Say fConlin Color "I"
      @13,11 Say "Contenedor ¯"
      @13,24 Say fCntnum Color "I"
      @13,11 Say "Precinto(s)¯" Get fCntsll_3 Pict "@!S44" Valid !Empty(fCntsll_3) .and. GetSll(fCntsll_3,@aCntsll_3)
      @14,11 Say "Entidad(es)¯"

      *- Entidad que coloca Precinto
      @14, 24 Get fEntsl1 In Auxent Ret Grlicd When !Empty(fCntsll_3) .and. Len(aCntsll_3) > 0
      @14, 26 Get fEntsl2 In Auxent Ret Grlicd When !Empty(fEntsl1) .and. Len(aCntsll_3) > 1;
              Valid Existe(TAB_GENERAL,1,"88"+fEntsl2)
      @14, 28 Get fEntsl3 In Auxent Ret Grlicd When !Empty(fEntsl2) .and. Len(aCntsll_3) > 2;
              Valid Existe(TAB_GENERAL,1,"88"+fEntsl3)
      @14, 30 Get fEntsl4 In Auxent Ret Grlicd When !Empty(fEntsl3) .and. Len(aCntsll_3) > 3;
              Valid Existe(TAB_GENERAL,1,"88"+fEntsl4)
      @14, 32 Get fEntsl5 In Auxent Ret Grlicd When !Empty(fEntsl4) .and. Len(aCntsll_3) > 4;
              Valid Existe(TAB_GENERAL,1,"88"+fEntsl5)
      @14, 34 Get fEntsl6 In Auxent Ret Grlicd When !Empty(fEntsl5) .and. Len(aCntsll_3) > 5;
              Valid Existe(TAB_GENERAL,1,"88"+fEntsl6)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         fEntsll_3:= ""
         For q:= 1 To 6
             fEntsll_3+= &("fEntsl"+Str(q,1))
         Next

         If ChkSll(aCntsll_3, fEntsll_3) .and.;
            Multibox("¨ Asociar "+allTrim(Str(Len(aCntsll_3)))+" precinto(s) a "+fCntnum+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1 .and. Recordlock()
            Repl Cntsll_3 With fCntsll_3
            Repl Entsll_3 With fEntsll_3
            DbCommit(); DbUnlock(); lReturn:= .T.
         EndIf
      EndIf
      Window(); Showtecla()
   Else
      Error("No se puede verificar precintos para "+fCntnum+", verifique")
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetSll(fCntsll_3,aCntsll_3)
   aCntsll_3:= Split(allTrim(fCntsll_3),"/")
   If !(Len(aCntsll_3) > 0)
      aadd(aCntsll_3,allTrim(fCntsll_3))
   EndIf
Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChkSll(aCntsll_3, fEntsll_3)
   Local nTE:= Len(aCntsll_3)*2
   Local nLE:= Len(allTrim(fEntsll_3))
   Local lReturn:= Str(nLE,2) == Str(nTE,2)

   If !lReturn
      Error("EL # de entidades no es igual al # de precintos, verifique")
   EndIf
   SetLastKey(0)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure NoTieneOrdPPago(fPernum,cBuscar)
   Local nSele:= Sele(), lOkey:= .T.
   Local cValue:= allTrim(Tran(cBuscar,"@R 99999999-999"))

   If Existe(M_ORDEN_TRAB,2,"P"+allTrim(cBuscar))
      Error("Volante "+cValue+" asociado a permiso "+fPernum+" tiene ordenes pendientes de pago, verifique")
      lOkey:= .F.
   EndIf

   Select(nSele)

Return(lOkey)
