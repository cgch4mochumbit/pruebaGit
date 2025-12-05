*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA12                                                      *
* DESCRIPCION : Registro de Tarjas                                        *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 23/07/96 al 23/07/96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta12
   Priva lContinuar :=.T., fSernum, fTporel, lPrimero:= .T., lTipo
   Priva fConite, fMerite, fContrt, fCondma, fConlin, cFtmp1, cFtmp2
   Priva fCntnum, fCntsll, fCntnur, fCntslr, xConite, cFiltmp1, cFiltmp2, aCntLig, nTbrLig
   Priva lDesglose, bSetF3
   Priva aFiles := { M_MERCADERIA, M_SERVICIOS , M_TRATOS, M_CONOCIMIENTO, M_MERCADERIA, ;
                     M_CONTENEDOR, M_VEHICULOS, M_TARJAS, TAB_GENERAL,;
                     T_BLOQUEO_DOC,M_DESGLOSE, H_CONTENEDOR, M_CNT_VACIOS }

   Priva aStr1  := { {"Conite", "C", 3,0}, {"Merite", "C", 3,0},;
                     {"Condma", "C",30,0}, {"Merblt", "N", 6,0},;
                     {"Merclb", "C", 3,0}, {"Merpes", "N",12,3},;
                     {"Merbre", "N", 6,0}, {"Merpre", "N",12,3},;
                     {"Merbri", "N", 6,0}, {"Merpri", "N",12,3},;
                     {"Merchm", "C",18,0}, {"Merchr", "C",18,0},;
                     {"Tarnum", "C", 7,0}, {"Tarfta", "D", 8,0},;
                     {"Tarlla", "C", 5,0}, {"Mercse", "N", 3,0},;
                     {"Mertma", "N", 4,0}, {"Mertre", "N", 4,0},;
                     {"Tarbli", "N", 6,0}, {"Tarpei", "N",12,3},;
                     {"Tarnai", "C",10,0}, {"Actnum", "C",16,0},;
                     {"Acttpo", "C", 2,0}, {"Bulaps", "C", 1,0},;
                     {"Merobs", "C",88,0}, {"Tarfai", "D", 8,0},;
                     {"Tarhai", "C", 4,0}, {"Tarmai", "C",90,0},;
                     {"Tarfds", "D", 8,0}, {"Tarhds", "C", 4,0},;
                     {"Merobs_2", "C",30,0},;
                     {"Merbri_2", "N", 6,0}, {"Merpri_2", "N",12,3},;
                     {"Tarbli_2", "N", 6,0}, {"Tarpei_2", "N",12,3},;
                     {"Tarinc", "C", 1,0}  , {"Acttpo_2", "C", 2,0},;
                     {"Actnum_2","C",20,0} , {"Actfem_2", "D", 8,0}}

   Priva aStr2  := { {"Conite", "C", 3,0}, {"Merite", "C", 3,0},;
                     {"Tarite", "C", 3,0}, {"Tardma", "C",90,0},;
                     {"Tarnum", "C", 7,0}, {"Tarfta", "D", 8,3},;
                     {"Tarntd", "C", 7,0}, {"Tarftd", "D", 8,3},;
                     {"Tarblt", "N", 6,0}, {"Tarclb", "C", 3,0},;
                     {"Tarpes", "N",12,3}, {"Tarobs", "C",30,0},;
                     {"Tarbli", "N", 6,0}, {"Tarpei", "N",12,3},;
                     {"Tarnai", "C",10,0}, {"Actnum", "C",16,0},;
                     {"Acttpo", "C", 2,0}, {"Bulaps", "C", 1,0},;
                     {"Merobs", "C",88,0}, {"Tarfai", "D", 8,0},;
                     {"Tarhai", "C", 4,0}, {"Tarmai", "C",90,0},;
                     {"Tarfds", "D", 8,0}, {"Tarhds", "C", 4,0},;
                     {"Merobs_2", "C",30,0},;
                     {"Tarbli_2", "N", 6,0}, {"Tarpei_2", "N",12,3},;
                     {"Tarinc", "C", 1,0}  , {"Acttpo_2", "C", 2,0},;
                     {"Actnum_2","C",20,0} , {"Actfem_2", "D", 8,0}}

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   If &lADMIN
      SetKey(F3, {|| BlqBrowse()})
   EndIf

   (T_BLOQUEO_DOC )->(DbSetFilter({|| Blqtpo <> "D" }))

   ShowTecla({"Esc",If(&lADMIN,"F3","")}, {"Salir",If(&lADMIN,"Bloqueo x DAM","")})
   Window(04,01,22,78, " Registro de Tarjas ",,FALSE)
   @05, 03 Say "Servicio    ¯"
   @06, 03 Say "Nave        ¯" + Space(30) + "Nro. Viaje  ¯"
   @07, 03 Say "Llegada     ¯" + Space(30) + "Manifiesto  ¯"
   @08, 03 Say "Tipo        ¯"
   @09, 03 Say "Contenedor  ¯" + Space(30) + "Sello       ¯"
   @10, 03 Say "Recibido    ¯" + Space(30) + "Recibido    ¯"
   @11, 03 Say "Ubicaci¢n   ¯" + Space(30) + "Trato       ¯"
   @12, 01 Say "Ã"+Padc(" Detalle ",76,"Ä")+"´" Color C_Intenso
   While lContinuar
      fSernum := Space(6)   ;   lTipo := .T.
      @06,17 Clear To 11,43
      @06,60 Clear To 11,77
      @05, 17 Get fSernum In Sernum View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg) ;
              Ret Sernum Valid ChkTarjas( @fSernum )

      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         If &lADMIN
            bSetF3:= SetKey(F3,"")
         EndIf
         While lTipo
            fCntnum := Space(11); aCntLig:= {}; nTbrLig:= 0
            @09,17 Clear To 11,43
            @09,60 Clear To 11,77
            @13,03 Clear To 21,77
            @08,17 Get fTporel In Tporel Show 17 Valid ChkTipo( fTporel )
            @09,17 Get fCntnum In Cntnum When fTporel == "C" ;
                   Valid ChkContainer( fCntnum ) Key fSernum
            SetCursor( ON )
            Read
            SetCursor( OFF)
            If Lastkey() <> ESC
               @11, 60 Say fContrt Color C_Intenso
               Mensaje("Espere un momento por favor", " Procesando ", C_Accion)
               If lPrimero
                  cFtmp1 := FileTmp("DBF")   ;   cFiltmp1 := Left(cFtmp1, 8)
                  cFtmp2 := FileTmp("DBF")   ;   cFiltmp2 := Left(cFtmp2, 8)
                  DbCreate(cFiltmp1, aStr1)
                  DbCreate(cFiltmp2, aStr2)
                  If !NetUse(cFiltmp1,, FALSE) .Or. !NetUse(cFiltmp2,,FALSE)
                     Mensaje()  ;  Loop
                  EndIf

                  (cFiltmp2)->( DbCreateIndex(cFiltmp2, "Conite+Merite",;
                                {|| Conite+Merite } ))
                  lPrimero := .F.
               EndIf

               CargaTarjas()   ;  Mensaje()
               If (cFiltmp1)->( Lastrec()) > 0
                  ProTa12()
               Else
                  Error("No existe informaci¢n para dicho tipo de Mercaderia")
               EndIf
            Else
               lTipo := .F.
            EndIf
         Enddo
         If &lADMIN
            SetKey(F3,bSetF3)
         EndIf
      Else
         lContinuar := .F.
      EndIf
   Enddo

   If &lADMIN
      SetKey(F3,NIL)
   EndIf
   If !lPrimero
      (cFiltmp1)->( DbCloseArea() )  ;  Ferase( cFtmp1 )
      (cFiltmp2)->( DbCloseArea() )  ;  Ferase( cFtmp2 )  ;  Ferase( cFiltmp2+'.NTX')
   EndIf
   Aclose( aFiles )  ;   Window()  ;  ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProTa12()
    Local cDisp1 := "Condma +' '+ Tran(Merblt,'999,999') +' '+" +;
                    "Tran(Merpes,'9999,999') +' '+ Tran(Merpre,'9999,999') +'  '+" +;
                    "Tarnum +' '+ Dtoc(Tarfta)"

    Local cDisp2 := "Condma +'  '+ Tran(Merblt,'999,999') +'  '+ Merclb +' '+" +;
                    "Tran(Merpes,'9999,999') +'    '+ Tran(Merbre,'999,999') +' '+" +;
                    "Tran(Merpre,'9999,999') "

    Local cDisp3 := "Left(Condma, 16) +'  '+ Merchm +'  '+ "+;
                    "Tran(Merpes,'999,999') +'  '+ Merchr +'  '+" +;
                    "Tran(Merpre,'999,999') "

    Local aOpc   := {"Esc"  ,If(fContrt=="FCL".and.Len(aCntLig)>0 .and. !(nTbrLig>0),"Tab","")   ,If(fContrt=="FCL".and.Len(aCntLig)>0 .and. !(nTbrLig>0),"Del",""),"Enter", "F2"}
    Local aDes   := {"Salir",If(fContrt=="FCL".and.Len(aCntLig)>0 .and. !(nTbrLig>0),"Ligado",""),If(fContrt=="FCL".and.Len(aCntLig)>0 .and. !(nTbrLig>0),"Desligar CNT",""), "Seleccionar", "Grabar"}
    Priva dConite, dMerite

    If fContrt == "FCL"
       cTitle:= "            Marcas              Blt M.  Peso M.  Peso R.   Tarja   Fecha  "
       aView := { cDisp1 }   ;   cControl := "CtrTa121A"
    *- Aadd(aOpc, "F6")      ;   Aadd(aDes, "Cabecera")
    ElseIf fContrt $ "LCL FL  STO"
       cTitle:= "            Marcas              Blt. M.  Uni  Peso M.    Blt.R.  Peso R.  "
       aView := { cDisp2 }   ;   cControl := "CtrTa121B"
    Else
       cTitle:= "     Marcas       Chasis Manifestado  Peso M.  Chasis Recibido     Peso R."
       aView := { cDisp3 }   ;   cControl := "CtrTa121C"
    EndIf

    Select( cFiltmp1 )
    DbGotop()  ;  Keyb Chr(65)
    ShowTecla(aOpc, aDes); lDesglose:= .F.
    @13, 3 Say cTitle Color C_Intenso
    Dbedit(14,03,21,76, aView, cControl ,,"","","")
    ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa121A(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR
    Local fTarpes, fTarnum, fTarfta, fMertre, fTarnai, fTarpei, fTarbli, fMerobs_2
    Local fActnum, fActtpo, fBulaps, Merobs1, Merobs2, Merobs3, Merobs4, fTarfai, fTarmai, fTarhai
    Local fTarpei_2, fTarbli_2, fTarinc, fActnum_2, fActtpo_2, fActfem_2

    If nKey == ENTER
       fTarpes := Merpre; fMertre := Mertre; fTarfai:= Tarfai
       fTarnum := Tarnum; fTarfta := Tarfta; fTarnai:= Tarnai
       fTarpei := Tarpei; fTarbli := Tarbli; fTarmai:= Tarmai; fTarhai:= Tarhai
       fActnum := Actnum; fActtpo := Acttpo; fBulaps:= Bulaps
       fTarpei_2 := Tarpei_2; fTarbli_2 := Tarbli_2; fTarinc:= Tarinc
       fActnum_2 := Actnum_2; fActtpo_2 := Acttpo_2; fActfem_2:= Actfem_2

       Merobs1 := SubS(Merobs, 1,22); fMerobs_2:= Merobs_2
       Merobs2 := SubS(Merobs,23,22); Merobs3 := SubS(Merobs,45,22)
       Merobs4 := SubS(Merobs,67,22)
       ShowTecla({"Esc"}, {"Salir"})
       Window(03,20,20,60, " Tarja ")
       @04,22 Say "Recibido     :" Color C_INTENSO
       @05,22 Say "Peso   ¯" Get fTarpes In Tarpes
       @05,44 Say "Tara ¯" Get fMertre In Mertre
       @06,22 Say "Tarja  ¯" Get fTarnum In Tarnum ;
              Valid PadNumero(@fTarnum, 7) .And. Val(fTarnum) > 0
       @06,44 Say "Fecha¯" Get fTarfta In Tarfta
       @07,22 Say "Acta I ¯" Get fTarnai In Tarnai
       @07,43 Say "¯" Get fTarfai In Tarfta When !Empty(fTarnai)
       @07,54 Get fTarhai In Tarhai When !Empty(fTarnai) Valid !Empty(fTarhai)
       @08,22 Say "B.Buen ¯" Get fTarbli In Tarblt When !Empty(fTarnai) .and. !(Len(aCntLig) > 0) Valid fTarbli >= 0
       @08,39 Say "PBue¯" Get fTarpei In Tarpes When If(!Empty(fTarnai) .and. fTarbli > 0,.T.,ResetCampo(@fTarpei,"Val(Str(0,12,3))")) Valid fTarpei > 0
       @09,22 Say "B.Malo ¯" Get fTarbli_2 In Tarblt When !Empty(fTarnai) .and. !(Len(aCntLig) > 0) Valid fTarbli_2 >= 0
       @09,39 Say "PMal¯" Get fTarpei_2 In Tarpes When If(!Empty(fTarnai) .and. fTarbli_2 > 0,.T.,ResetCampo(@fTarpei_2,"Val(Str(0,12,3))")) Valid fTarpei_2 > 0
       @10,22 Say "Inc ¯" Get fTarinc In Ageapc When !Empty(fTarnai)
       @10,31 Get fTarmai Pict "@!S28" When If(!Empty(fTarnai) .and. fTarinc == "S",.T.,ResetCampo(@fTarmai,"Spac(90)")) Valid !Empty(fTarmai)
       @11,22 Say "Acta Num.¯" Get fActnum In Actnum
       @12,22 Say "Tipo     ¯" Get fActtpo In Acttpo Show 5 When !Empty(fActnum)
       @12,42 Say "Aut.Salida¯" Get fBulaps In Ageapc Show  2 When !Empty(fActnum)
       @13,22 Say "Obs Merc ¯" Get Merobs1 Pict "@!"
       @14,33 Get Merobs2 Pict "@!"
       @15,33 Get Merobs3 Pict "@!"
       @16,33 Get Merobs4 Pict "@!"
       @17,22 Say "Anexo 16 ¯" Get fMerobs_2 Pict "@!S22"
       @18,22 Say "RFDV ¯" Get fActtpo_2 In Acttp2 Show 5 Valid Empty(fActtpo_2) .Or. Existe(TAB_GENERAL,1,"ST"+fActtpo_2)
       @18,38 Say "¯" Get fActnum_2 In Actnu2  When !Empty(fActtpo_2)
       @19,22 Say "Emision  ¯" Get fActfem_2 In Facfca When !Empty(fActtpo_2) Valid !Empty(fActfem_2)

       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          Repl Merpre With fTarpes, Mertre With fMertre
          Repl Tarnum With fTarnum, Tarfta With fTarfta
          Repl Tarbli With fTarbli, Tarpei With fTarpei
          Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
          Repl Tarnai With fTarnai, Tarhai With fTarhai
          Repl Actnum With fActnum, Acttpo With fActtpo
          Repl Bulaps With fBulaps, Merobs With Merobs1+Merobs2+Merobs3+Merobs4
          Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarinc With fTarinc
          Repl Merobs_2 With fMerobs_2
          Repl Acttpo_2 With fActtpo_2, Actnum_2 With fActnum_2
          Repl Actfem_2 With fActfem_2
          DbCommit()
       EndIf
       Window()  ;  ShowTecla()
    ElseIf nKey == TAB .and. fContrt == "FCL" .and. Len(aCntLig) > 0 .and. !(nTbrLig>0)
       xCntLig(fTarnai)
       Keyb Chr(19)
    ElseIf nKey == DEL .and. fContrt == "FCL" .and. Len(aCntLig) > 0 .and. !(nTbrLig>0)
       If DelCntLig()
          nResult:= 0
       Else
          Keyb Chr(19)
       EndIf
    ElseIf nKey == F2
       lOki:= .T.
       If fContrt == "FCL" .and. Len(aCntLig) > 0 .and. !(nTbrLig>0)
          nnOpe:= Multibox("¨ Generar prorrateo automatico de pesos y borrar reajuste manual ?"," Confirme ",;
                  {" No "," Si "},C_TABLA)
          If nnOpe > 0
             lOki:= nnOpe > 1
          Else
             Return(DB_CONTINUAR)
          EndIf
       EndIf
       If Savetarjas()
          nResult := DB_CANCELAR
       EndIf
  *-ElseIf nKey == F6
  *-   CntRecibido()
    ElseIf nKey == ESC
       ShowTecla({"Esc"}, {"Salir"})
       nAlt:= MultiBox("¨ Salir de Tarjas ?"," Confirme ", {" Si ", " No "}, C_Tabla)
       ShowTecla()
       If nAlt == 1
          nResult := DB_CANCELAR
       EndIf
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa121B(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR
    Local fTarpes, fTarnum, fTarfta

    If nKey == ENTER
       Ta121BDet()
    ElseIf nKey == F2
       If Savetarjas()
          nResult := DB_CANCELAR
       EndIf
    ElseIf nKey == ESC
       If !lDesglose
          ShowTecla({"Esc"}, {"Salir"})
          nAlt := MultiBox("¨ Salir de Tarjas ?", " Confirme ",;
                          {" Si ", " No "}, C_Tabla)
          ShowTecla()
          If nAlt == 1
             nResult := DB_CANCELAR
          EndIf
       Else
          nResult:= 0
       EndIf
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa121C(nModo, nPos)
    Local nKey:= Lastkey(), nResult:= DB_CONTINUAR
    Local fMerchr, fMerpre, fTarlla, fTarnum, fTarfta
    Local fActnum, fActtpo, fBulaps, Merobs1, Merobs2, Merobs3, Merobs4, fMerobs_2
    Local fActnum_2, fActtpo_2, fActfem_2

    If nKey == ENTER
       fMerchr := Merchr  ;  fMerpre := Merpre  ;  fTarlla := Tarlla
       fTarnum := Tarnum  ;  fTarfta := Tarfta
       fActnum := Actnum  ;  fActtpo := Acttpo  ;  fBulaps := Bulaps
       fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2

       Merobs1 := SubS(Merobs, 1,22); fMerobs_2:= Merobs_2
       Merobs2 := SubS(Merobs,23,22); Merobs3 := SubS(Merobs,45,22)
       Merobs4 := SubS(Merobs,67,22)
       ShowTecla({"Esc"}, {"Salir"})
       Window(5,22,22,63, " Vehiculo ")
       @06,24 Say "Chasis Man. ¯"
       @06,38 Say Merchm Color C_Intenso
       @07,24 Say "Chasis Rec. ¯" Get fMerchr In Tarcha
       @08,24 Say "Peso Rec.   ¯" Get fMerpre In Tarpes
       @09,24 Say "Nro. Llave  ¯" Get fTarlla In Tarlla
       @10,24 Say "Nro. Tarja  ¯" Get fTarnum In Tarnum ;
              Valid PadNumero(@fTarnum, 7) .And. Val(fTarnum) > 0
       @11,24 Say "Fecha Tarja ¯" Get fTarfta In Tarfta
       @12,24 Say "Acta Inmov.-Incautac.-Comiso:" Color C_INTENSO
       @13,24 Say "Numero   ¯" Get fActnum In Actnum
       @14,24 Say "Tipo     ¯" Get fActtpo In Acttpo Show 5 When !Empty(fActnum)
       @14,44 Say "Aut.Sal¯" Get fBulaps In Ageapc Show  2 When !Empty(fActnum)
       @15,24 Say "Obs Merc ¯" Get Merobs1 Pict "@!"
       @16,35 Get Merobs2 Pict "@!"
       @17,35 Get Merobs3 Pict "@!"
       @18,35 Get Merobs4 Pict "@!"
       @19,24 Say "Anexo 16 ¯" Get fMerobs_2 Pict "@!S22"
       @20,24 Say "RFDV ¯" Get fActtpo_2 In Acttp2 Show 5 Valid Empty(fActtpo_2) .Or. Existe(TAB_GENERAL,1,"ST"+fActtpo_2)
       @20,40 Say "¯" Get fActnum_2 In Actnu2  When !Empty(fActtpo_2)
       @21,24 Say "Emision  ¯" Get fActfem_2 In Facfca When !Empty(fActtpo_2) Valid !Empty(fActfem_2)

       SetCursor(ON)
       Read
       SetCursor(OFF)
       If Lastkey() != ESC
          Repl Merchr With fMerchr, Merpre With fMerpre
          Repl Tarlla With fTarlla, Tarnum With fTarnum
          Repl Tarfta With fTarfta
          Repl Actnum With fActnum, Acttpo With fActtpo
          Repl Bulaps With fBulaps, Merobs With Merobs1+Merobs2+Merobs3+Merobs4
          Repl Merobs_2 With fMerobs_2
          Repl Acttpo_2 With fActtpo_2, Actnum_2 With fActnum_2
          Repl Actfem_2 With fActfem_2
          DbCommit()
       EndIf
       Window()  ;  ShowTecla()
    ElseIf nKey == F2
       If Savetarjas()
          nResult := DB_CANCELAR
       EndIf
    ElseIf nKey == ESC
       ShowTecla({"Esc"}, {"Salir"})
       nAlt := MultiBox("¨ Salir de Tarjas ?", " Confirme ",;
                       {" Si ", " No "}, C_Tabla)
       ShowTecla()
       If nAlt == 1
          nResult := DB_CANCELAR
       EndIf
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta121BDet()
    Local nArea := Select(), bFunct, bFiltro
    Local aItem := { "Tarite +'  '+ Left(Tardma,20) +'  '+" +;
                     "Tran(Tarblt, '999,999') +'  '+ Tarclb +'  '+" +;
                     "Tran(Tarpes, '9999999.99')+' '" }
    Priva fConite, fMerite, nItems
    Priva nBultos:= Merbre, nPesoR:= Merpre
    Priva nBultoi:= Merbri, nPesoI:= Merpri
    Priva nBultoi_2:= Merbri_2, nPesoI_2:= Merpri_2

    ShowTecla({"Esc", "Enter", "Ins", "Del"},;
              {"Salir ", "Modificar ", "Ingresar ", "Eliminar"})
    Window(8,12,19,67, " Detalle de Mercaderia ")
    @10, 14 Say "Bultos ¯"
    @10, 23 Say Tran(nBultos, '999,999') Color C_Intenso
    @11, 12 Say "Ã" + Repl("Ä",54) +"´" Color C_Intenso
    @12, 14 Say "Item        Marcas         Bultos  Clase    Peso   " Color C_Intenso

    fConite := Conite  ;  fMerite := Merite  ;  nItems  := Mercse
    Select( cFiltmp2 ) ;  lDesglose:= .F.
    bFunct  := { |x, y| Fun121Det(x, y) }
    bFiltro := { || fConite+fMerite == Conite+Merite }
    Browsing(13,14,18,66, aItem,, bFunct,"","   ", fConite+fMerite, bFiltro)
    Window()  ;  ShowTecla()
    Select( nArea )

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function Fun121Det(nModo, oObj)
    Local nKey:= Lastkey(), nResult:= 1, nAuxBlt, nAuxPes, nAuxBli, nAuxPei, nAuxBli_2, nAuxPei_2
    Local Tardma1, Tardma2, Tardma3, fTarblt, fTarobs, fTarbli, fTarpei
    Local fTarclb, fTarpes, fTarnum, fTarfta, fTarntd, fTarftd, fTarnai, fMerobs_2
    Local fActnum, fActtpo, fBulaps, Merobs1, Merobs2, Merobs3, Merobs4, fTarfai, fTarmai, fTarhai, fTarfds, fTarhds
    Local fTarbli_2, fTarpei_2, fTarinc
    Local fActtpo_2, fActnum_2, fActfem_2

    If nModo == 0
       If lDesglose
          Keyb Chr(ESC)
       EndIf
    ElseIf nKey == INSERT .and. !Existe(M_DESGLOSE,1,fSernum+fConite+fMerite);
                          .and. !Existe(M_DESGLOSE,3,fSernum+fConite+fMerite)
       fTarmai := Spac(90)
       Tardma1 := Tardma2:= Tardma3:= Space(30)
       Merobs1 := Merobs2:= Merobs3 := Merobs4:= Spac(22); fMerobs_2:= Spac(30)
       ShowTecla({"Esc"}, {"Salir"})
       Window(01,20,24,60, " Mercaderia "+ Ltrim(Padl(nItems+1,3)) +' ')
       @02, 22 Say "¯" Get Tardma1 Pict "@!"
       @03, 22 Say "¯" Get Tardma2 Pict "@!"
       @04, 22 Say "¯" Get Tardma3 Pict "@!"
       @05, 22 Say "Recibido :" Color C_Intenso
       @06, 22 Say "Bul ¯" Get fTarblt In Tarblt Valid fTarblt >= 0
       @06, 36 Get fTarclb In Tarclb Show 11
       @06, 40 Say "Peso ¯" Get fTarpes In Tarpes
       @07, 22 Say "Tarja G. ¯" Get fTarnum In Tarnum ;
               Valid PadNumero(@fTarnum, 7) .And. Val(fTarnum) > 0
       @07, 42 Say "Fecha ¯" Get fTarfta In Tarfta
       @08, 22 Say "Tarja D. ¯" Get fTarntd In Tarnum ;
               Valid PadNumero(@fTarntd, 7) .And. Val(fTarntd) > 0
       @08, 42 Say "Fecha ¯" Get fTarftd In Tarfta
       @09, 22 Say "Obs Tarja¯" Get fTarobs In Tarobs
       @10, 22 Say "Desglose ¯" Color "6+/B"
       @10, 33 Get fTarfds In Tarfta
       @10, 42 Get fTarhds In Tarhai When !Empty(fTarfds)
       @11, 22 Say "Acta I ¯" Get fTarnai In Tarnai
       @11, 43 Say "¯" Get fTarfai In Tarfta When !Empty(fTarnai)
       @11 ,54 Get fTarhai In Tarhai When !Empty(fTarnai) Valid !Empty(fTarhai)
       @12, 22 Say "B.Buen ¯" Get fTarbli In Tarblt When !Empty(fTarnai) Valid fTarbli > 0
       @12, 39 Say "PBue¯" Get fTarpei In Tarpes When If(!Empty(fTarnai) .and. fTarbli > 0,.T.,ResetCampo(@fTarpei,"Val(Str(0,12,3))")) Valid fTarpei > 0
       @13, 22 Say "B.Malo ¯" Get fTarbli_2 In Tarblt When !Empty(fTarnai) Valid fTarbli_2 > 0
       @13, 39 Say "PMal¯" Get fTarpei_2 In Tarpes When If(!Empty(fTarnai) .and. fTarbli_2 > 0,.T.,ResetCampo(@fTarpei_2,"Val(Str(0,12,3))")) Valid fTarpei_2 > 0
       @14, 22 Say "Inc ¯" Get fTarinc In Ageapc When !Empty(fTarnai)
       @14, 31 Get fTarmai Pict "@!S28" When If(!Empty(fTarnai) .and. fTarinc == "S",.T.,ResetCampo(@fTarmai,"Spac(90)")) Valid !Empty(fTarmai)
       @15, 22 Say "Acta Num.¯" Get fActnum In Actnum
       @16, 22 Say "Tipo     ¯" Get fActtpo In Acttpo Show 5 When !Empty(fActnum)
       @16, 42 Say "Aut.Salida¯" Get fBulaps In Ageapc Show 2 When !Empty(fActnum)
       @17, 22 Say "Obs Merc ¯" Get Merobs1 Pict "@!"
       @18, 33 Get Merobs2 Pict "@!"
       @19, 33 Get Merobs3 Pict "@!"
       @20, 33 Get Merobs4 Pict "@!"
       @21, 22 Say "Anexo 16 ¯" Get fMerobs_2 Pict "@!S22"
       @22,22 Say "RFDV ¯" Get fActtpo_2 In Acttp2 Show 5 Valid Empty(fActtpo_2) .Or. Existe(TAB_GENERAL,1,"ST"+fActtpo_2)
       @22,38 Say "¯" Get fActnum_2 In Actnu2  When !Empty(fActtpo_2)
       @23,22 Say "Emision  ¯" Get fActfem_2 In Facfca When !Empty(fActtpo_2) Valid !Empty(fActfem_2)
       SetCursor( ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          DbAppend()
          Repl Conite With fConite, Merite With fMerite, Tarite With Padl(++nItems,3)
          Repl Tarnum With fTarnum, Tarfta With fTarfta, Tardma With Tardma1+Tardma2+Tardma3
          Repl Tarblt With fTarblt, Tarclb With fTarclb, Tarpes With fTarpes
          Repl Tarbli With fTarbli, Tarpei With fTarpei, Tarnai With fTarnai
          Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
          Repl Tarntd With fTarntd, Tarftd With fTarftd, Tarobs With fTarobs
          Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
          Repl Merobs With Merobs1+Merobs2+Merobs3+Merobs4
          Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai, Tarinc With fTarinc
          Repl Tarfds With fTarfds, Tarhds With fTarhds, Merobs_2 With fMerobs_2
          Repl Acttpo_2 With fActtpo_2, Actnum_2 With fActnum_2, Actfem_2 With fActfem_2
          DbCommit()

          nBultos += fTarblt     ;  nPesoR += fTarpes
          nBultoi += fTarbli     ;  nPesoI += fTarpei
          nBultoi_2 += fTarbli_2 ;  nPesoI_2 += fTarpei_2
          Keyb Chr( CTRL_PGDN )  ;  nResult:= 2
       EndIf
       Window()  ;  ShowTecla()
       @10, 23 Say Tran(nBultos, '999,999') Color C_Intenso
    ElseIf nKey == ENTER .And. !Empty(Tarite)
       Tardma1 := Subs(Tardma, 1,30)
       Tardma2 := Subs(Tardma,31,30)
       Tardma3 := Subs(Tardma,61,30)
       fTarblt := Tarblt  ;  fTarclb := Tarclb  ;  fTarpes := Tarpes
       fTarnum := Tarnum  ;  fTarfta := Tarfta  ;  nAuxBlt := Tarblt
       fTarntd := Tarntd  ;  fTarftd := Tarftd  ;  fTarobs := Tarobs
       nAuxPes := Tarpes  ;  nAuxBli := Tarbli  ;  nAuxPei := Tarpei
       nAuxBli_2 := Tarbli_2  ;  nAuxPei_2 := Tarpei_2
       fTarpei := Tarpei  ;  fTarbli := Tarbli  ;  fTarnai := Tarnai
       fActnum := Actnum  ;  fActtpo := Acttpo  ;  fBulaps := Bulaps
       fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2
       Merobs1 := SubS(Merobs, 1,22); fMerobs_2:= Merobs_2
       Merobs2 := SubS(Merobs,23,22); Merobs3 := SubS(Merobs,45,22)
       Merobs4 := SubS(Merobs,67,22)
       fTarfai := Tarfai  ;  fTarmai := Tarmai  ;  fTarhai := Tarhai
       fTarfds := Tarfds  ;  fTarhds := Tarhds  ;  fTarinc := Tarinc
       ShowTecla({"Esc"}, {"Salir"})
       Window(01,20,24,60, " Mercaderia "+ Ltrim(Padl(nItems+1,3)) +' ')
       @02, 22 Say "¯" Get Tardma1 Pict "@!"
       @03, 22 Say "¯" Get Tardma2 Pict "@!"
       @04, 22 Say "¯" Get Tardma3 Pict "@!"
       @05, 22 Say "Recibido :" Color C_Intenso
       @06, 22 Say "Bul ¯" Get fTarblt In Tarblt Valid fTarblt >= 0
       @06, 36 Get fTarclb In Tarclb Show 11
       @06, 40 Say "Peso ¯" Get fTarpes In Tarpes
       @07, 22 Say "Tarja G. ¯" Get fTarnum In Tarnum ;
               Valid PadNumero(@fTarnum, 7) .And. Val(fTarnum) > 0
       @07, 42 Say "Fecha ¯" Get fTarfta In Tarfta
       @08, 22 Say "Tarja D. ¯" Get fTarntd In Tarnum ;
               Valid PadNumero(@fTarntd, 7) .And. Val(fTarntd) > 0
       @08, 42 Say "Fecha ¯" Get fTarftd In Tarfta
       @09, 22 Say "Obs Tarja¯" Get fTarobs In Tarobs
       @10, 22 Say "Desglose ¯" Color "6+/B"
       @10, 33 Get fTarfds In Tarfta
       @10, 42 Get fTarhds In Tarhai When !Empty(fTarfds)
       @11, 22 Say "Acta I ¯" Get fTarnai In Tarnai
       @11, 43 Say "¯" Get fTarfai In Tarfta When !Empty(fTarnai)
       @11 ,54 Get fTarhai In Tarhai When !Empty(fTarnai) Valid !Empty(fTarhai)
       @12, 22 Say "B.Buen ¯" Get fTarbli In Tarblt When !Empty(fTarnai) Valid fTarbli >= 0
       @12, 39 Say "PBue¯" Get fTarpei In Tarpes When If(!Empty(fTarnai) .and. fTarbli > 0,.T.,ResetCampo(@fTarpei,"Val(Str(0,12,3))")) Valid fTarpei > 0
       @13, 22 Say "B.Malo ¯" Get fTarbli_2 In Tarblt When !Empty(fTarnai) Valid fTarbli_2 >= 0
       @13, 39 Say "PMal¯" Get fTarpei_2 In Tarpes When If(!Empty(fTarnai) .and. fTarbli_2 > 0,.T.,ResetCampo(@fTarpei_2,"Val(Str(0,12,3))")) Valid fTarpei_2 > 0
       @14, 22 Say "Inc ¯" Get fTarinc In Ageapc When !Empty(fTarnai)
       @14, 31 Get fTarmai Pict "@!S28" When If(!Empty(fTarnai) .and. fTarinc == "S",.T.,ResetCampo(@fTarmai,"Spac(90)")) Valid !Empty(fTarmai)
       @15, 22 Say "Acta Num.¯" Get fActnum In Actnum
       @16, 22 Say "Tipo     ¯" Get fActtpo In Acttpo Show 5 When !Empty(fActnum)
       @16, 42 Say "Aut.Salida¯" Get fBulaps In Ageapc Show 2 When !Empty(fActnum)
       @17, 22 Say "Obs Merc ¯" Get Merobs1 Pict "@!"
       @18, 33 Get Merobs2 Pict "@!"
       @19, 33 Get Merobs3 Pict "@!"
       @20, 33 Get Merobs4 Pict "@!"
       @21, 22 Say "Anexo 16 ¯" Get fMerobs_2 Pict "@!S22"
       @22,22 Say "RFDV ¯" Get fActtpo_2 In Acttp2 Show 5 Valid Empty(fActtpo_2) .Or. Existe(TAB_GENERAL,1,"ST"+fActtpo_2)
       @22,38 Say "¯" Get fActnum_2 In Actnu2  When !Empty(fActtpo_2)
       @23,22 Say "Emision  ¯" Get fActfem_2 In Facfca When !Empty(fActtpo_2) Valid !Empty(fActfem_2)
       SetCursor( ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          Repl Tarnum With fTarnum, Tarfta With fTarfta, Tarobs With fTarobs
          Repl Tarblt With fTarblt, Tarclb With fTarclb, Tarpes With fTarpes
          Repl Tarntd With fTarntd, Tarftd With fTarftd, Tardma With Tardma1+Tardma2+Tardma3
          Repl Tarbli With fTarbli, Tarpei With fTarpei, Tarnai With fTarnai
          Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
          Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
          Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2
          Repl Actfem_2 With fActfem_2
          Repl Merobs With Merobs1+Merobs2+Merobs3+Merobs4
          Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai, Tarinc With fTarinc
          Repl Tarfds With fTarfds, Tarhds With fTarhds, Merobs_2 With fMerobs_2
          DbCommit()

          nBultos += ( fTarblt - nAuxBlt ) ; nBultoi += ( fTarbli - nAuxBli )
          nPesoR  += ( fTarpes - nAuxPes ) ; nPesoI  += ( fTarpei - nAuxPei )
          nBultoi_2 += ( fTarbli_2 - nAuxBli_2 ) ; nPesoI_2  += ( fTarpei_2 - nAuxPei_2 )
       EndIf
       Window()  ;  ShowTecla()
       @10, 23 Say Tran(nBultos, '999,999') Color C_Intenso
    ElseIf nKey == DEL .And. !Empty(Tarite)
       If Existe(M_DESGLOSE,1,fSernum+fConite+fMerite) .Or.;
          Existe(M_DESGLOSE,3,fSernum+fConite+fMerite)
          If Multibox("Item "+Ltrim(Tarite)+ " tiene CNT(s) asociados,"+;
                      "usados para generar este item, ¨ Eliminar Item ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
             Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
             DelTarea1()
             lDesglose:= .T.; nResult:= 2
             Mensaje()
          Else
             Keyb Chr(19)
          EndIf
       Else
          nAlt := MultiBox("¨ Eliminar Item " +Ltrim(Tarite)+ " ?"," Confirme ",;
                          { " Si ", " No "}, C_Tabla)
          If nAlt == 1
             nBultos -= Tarblt  ;  nPesoR -= Tarpes
             nBultoi -= Tarbli  ;  nPesoI -= Tarpei
             nBultoi_2 -= Tarbli_2  ;  nPesoI_2 -= Tarpei_2

             DbDelete()  ;  DbSkip()  ;  nReg := Recno()
             While fConite+fMerite == Conite+Merite .And. !Eof()
                Repl Tarite With Padl(Val(Tarite)-1, 3)
                DbSkip()
             Enddo
             DbGoto( nReg )
             If fConite+fMerite != Conite+Merite
                DbSkip(-1)
                If fConite+fMerite != Conite+Merite
                   DbSeek( fConite+fMerite )
                Endif
             EndIf
             nResult := 2   ;   nItems --
          Endif
          @10, 23 Say Tran(nBultos, '999,999') Color C_Intenso
       EndIf
    ElseIf nKey == ESC
       (cFiltmp1)->Mercse := nItems
       (cFiltmp1)->Merbre := nBultos
       (cFiltmp1)->Merpre := nPesoR
       (cFiltmp1)->Merbri := nBultoi
       (cFiltmp1)->Merpri := nPesoI
       (cFiltmp1)->Merbri_2 := nBultoi_2
       (cFiltmp1)->Merpri_2 := nPesoI_2
       nResult := 0
       If lDesglose
          Keyb Chr(ESC)
       EndIf
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkTarjas( fSernum )
    Local lOkey:= .T.

    fSernum := Padl(Val(fSernum),6,'0')
    DbSelect(M_SERVICIOS, 1)
    If DbSeek( fSernum )
       @05, 17 Say fSernum Color C_Intenso
       @06, 17 Say Sernav  Color C_Intenso
       @06, 60 Say Servje  Color C_Intenso
       @07, 17 Say Serflg  Color C_Intenso
       @07, 60 Say Tran(Sernma, '@R 9999-999999') Color C_Intenso
    Else
       Error("Numero de Servicio no existe")
       lOkey:= .F.  ;  fSernum := Space(6)
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkTipo( fTporel )
    Local lOkey:= .F., bSet:= SetKey(F4,"")

    If Existe(TAB_GENERAL, 1, '10'+fTporel)
       fContrt := If( fTporel=='M', 'STO', If(fTporel=='V', 'VEI', ''))
       lOkey := .T.
    Else
       Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
    EndIf
    SetKey(F4,bSet)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkContainer( fCntnum )
    Local lOkey:= .T., bSet:= SetKey(F4,""), lFound:= .F.
    Local cBuscar:= fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4)

    DbSelect(M_CONTENEDOR, 2)
    If DbSeek(cBuscar)
       While cBuscar == Sernum+Subs(Cntnum,5,7)+Subs(Cntnum,1,4) .and. !eof()
          If Contrt == "FL "
             DbSkip()
          Else
             fConite := Conite  ;  fMerite := Cntite  ;  fContrt := Contrt
             fCntsll := allTrim(If(!Empty(Cntsll_2),Cntsll_2,Cntsll))
             fCntslr := Cntslr  ;  fCntnur := Cntnur
           *-fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, "Condma")
             fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, "Conhjo")
             fConlin := (M_CONOCIMIENTO)->Conlin      ;  xConite := Conite
             @09, 60 Say fCntsll Color C_Intenso
             @10, 17 Say Tran(fCntnur, '@R XXXX-9999999') Color C_Intenso
             @10, 60 Say fCntslr Color C_Intenso
             lFound:= .T.; Exit
          EndIf
       End
       If !lFound
          Error("Numero de Contenedor no existe")  ;  lOkey := FALSE
       EndIf
    Else
       Error("Numero de Contenedor no existe")  ;  lOkey := FALSE
    EndIf
    SetKey(F4,bSet)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CntRecibido()
    Local Cntnur1 := fCntnur, Cntslr1 := fCntslr

    ShowTecla({"Esc"}, {"Salir"})
    @10,17 Get Cntnur1 In Cntnur
    @10,60 Get Cntslr1 In Cntslr
    SetCursor(ON)
    Read
    SetCursor(OFF)
    If Lastkey() != ESC
       fCntnur := Cntnur1  ;  fCntslr := Cntslr1
    EndIf
    ShowTecla()
    @10,17 Say Tran(fCntnur, '@R XXXX-9999999') Color C_Intenso
    @10,60 Say fCntslr Color C_Intenso

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaTarjas()
    Local fMerblt, fMerpes, fMerbre, fMerpre, fMerchm, fMerchr, nPesRec
    Local fTarnum, fTarfta, fTarite, fTarpes, fTarclb, fTarlla, fTarntd
    Local nBltMan, nBltRec, nPesMan, nTarjas, nTaraRec,fTarobs, fTarftd
    Local fMerbri, fMerpri, fTarbli, fTarpei, fTarnai
    Local fActnum, fActtpo, fBulaps, fMerobs, fMerobs_2
    Local fTarfai, fTarmai, fTarhai, fTarfds, fTarhds
    Local cBuscar:= fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4)
    Local fTarpei_2, fTarbli_2, fTarinc
    Local fActnum_2, fActtpo_2, fActfem_2

    (cFiltmp1)->( __DbZap() )
    (cFiltmp2)->( __DbZap() )

    If fContrt == "FCL"
       nBltMan := nBltRec := nPesMan := nPesRec := nTaraRec := 0
       Select( M_TARJAS )
       DbSeek( fSernum+fConite+fContrt+fMerite )
       fTarnum := Tarnum  ;  fTarfta := Tarfta; fTarnai:= Tarnai
       fTarbli := Tarbli  ;  fTarpei := Tarpei; fMerobs:= Merobs
       fActnum := Actnum  ;  fActtpo := Acttpo; fBulaps:= Bulaps; fTarinc  := Tarinc
       fTarfai := Tarfai  ;  fTarmai := Tarmai; fTarhai:= Tarhai; fMerobs_2:= Merobs_2
       fTarbli_2 := Tarbli_2  ;  fTarpei_2 := Tarpei_2
       fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2

       Select( M_CONTENEDOR )
       DbSeek(cBuscar)
       While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
          nTbrLig  += If(Empty(Cntnur),Cntblt,0)
          nBltMan  += Cntblt  ;  nPesMan  += Cntpbm
          nPesRec  += Cntpre  ;  nTaraRec += Cnttre
          aadd(aCntLig,Cntnum+";"+Str(Cntpre-Cnttre,12,3)+";"+Str(Cnttre,4)+";"+Str(Cntpre,12,3)+";"+DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Conhjo')+";"+Sernum+Conite+Contrt+Cntite+";"+Str(Cntpre,12,3)+";"+Str(Cnttre,4))
          DbSkip()
       Enddo

       If !(Len(aCntLig) > 1)
          aCntLig:= {}
       EndIf

       Select( cFiltmp1 )  ;  DbAppend()
       Repl Conite With fConite, Merite With fMerite, Condma With fCondma
       Repl Merblt With nBltMan, Merpes With nPesMan, Merpre With nPesRec
       Repl Tarnum With fTarnum, Tarfta With fTarfta, Mertre With nTaraRec
       Repl Tarbli With fTarbli, Tarpei With fTarpei
       Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
       Repl Tarnai With fTarnai, Merobs With fMerobs, Merobs_2 With fMerobs_2
       Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
       Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai, Tarinc With fTarinc
       Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
       DbCommit()

    ElseIf fContrt $ "LCL FL "
       Select( M_CONTENEDOR )
       While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
          fConite := Conite
        *-fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Condma')
          fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Conhjo')

          Select( M_MERCADERIA )
          DbSeek( fSernum+fConite+fContrt )
          While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
             fMerite := Merite  ;  fMerblt := Merblt  ;  fMerclb := Merclb
             fMerpes := Merpes  ;  fMerbre := Merbre  ;  fMerpre := Merpre
             fMerbri := Merbri  ;  fMerpri := Merpri

             Select( cFiltmp1 ) ;  DbAppend()         ;  nTarjas := 0
             Repl Conite With fConite, Merite With fMerite, Condma With fCondma
             Repl Merblt With fMerblt, Merclb With fMerclb, Merpes With fMerpes
             Repl Merbre With fMerbre, Merpre With fMerpre
             Repl Merbri With fMerbri, Merpri With fMerpri

             Select( M_TARJAS )
             DbSeek( fSernum+fConite+fContrt+fMerite )
             While fSernum+fConite+fContrt+fMerite == Sernum+Conite+Contrt+Merite .And. !Eof()
                fTarite := Tarite  ;  fTarnum := Tarnum  ;  fTarfta := Tarfta
                fTardma := Tardma  ;  fTarblt := Tarblt  ;  fTarclb := Tarclb
                fTarpes := Tarpes  ;  fTarntd := Tarntd  ;  fTarftd := Tarftd
                fTarobs := Tarobs  ;  fTarpei := Tarpei  ;  fTarbli := Tarbli
                fTarnai := Tarnai  ;  fActnum := Actnum  ;  fActtpo := Acttpo
                fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2
                fBulaps := Bulaps  ;  fMerobs := Merobs  ;  fMerobs_2:= Merobs_2
                fTarfai := Tarfai  ;  fTarmai := Tarmai  ;  fTarhai := Tarhai
                fTarfds := Tarfds  ;  fTarhds := Tarhds  ;  fTarinc := Tarinc
                fTarpei_2 := Tarpei_2  ;  fTarbli_2 := Tarbli_2
                Select( cFiltmp2 ) ;  DbAppend()
                Repl Conite With fConite, Merite With fMerite, Tarite With fTarite
                Repl Tarnum With fTarnum, Tarfta With fTarfta, Tardma With fTardma
                Repl Tarblt With fTarblt, Tarclb With fTarclb, Tarpes With fTarpes
                Repl Tarntd With fTarntd, Tarftd With fTarftd, Tarobs With fTarobs
                Repl Tarbli With fTarbli, Tarpei With fTarpei, Tarnai With fTarnai
                Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
                Repl Merobs With fMerobs, Merobs_2 With fMerobs_2
                Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai
                Repl Tarfds With fTarfds, Tarhds With fTarhds, Tarinc With fTarinc
                Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
                Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
                DbCommit()
                Select( M_TARJAS ) ;  DbSkip()  ;  nTarjas ++
             Enddo

             (cFiltmp1)->Mercse := nTarjas
             Select( M_MERCADERIA );  DbSkip()
          Enddo

          Select( M_CONTENEDOR )  ;  DbSkip()
       Enddo

    ElseIf fContrt == "STO"
       DbSelect( M_TRATOS, 2)
       DbSeek( fSernum+fContrt )
       While fSernum+fContrt == Sernum+Contrt .And. !Eof()
          fConite := Conite
        *-fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Condma')
          fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Conhjo')

          Select( M_MERCADERIA )
          DbSeek( fSernum+fConite+fContrt )
          While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
             fMerite := Merite  ;  fMerblt := Merblt  ;  fMerclb := Merclb
             fMerpes := Merpes  ;  fMerbre := Merbre  ;  fMerpre := Merpre
             fMerbri := Merbri  ;  fMerpri := Merpri

             Select( cFiltmp1 ) ;  DbAppend()         ;  nTarjas := 0
             Repl Conite With fConite, Merite With fMerite, Condma With fCondma
             Repl Merblt With fMerblt, Merclb With fMerclb, Merpes With fMerpes
             Repl Merbre With fMerbre, Merpre With fMerpre
             Repl Merbri With fMerbri, Merpri With fMerpri

             Select( M_TARJAS )
             DbSeek( fSernum+fConite+fContrt+fMerite )
             While fSernum+fConite+fContrt+fMerite == Sernum+Conite+Contrt+Merite .And. !Eof()
                fTarite := Tarite  ;  fTarnum := Tarnum  ;  fTarfta := Tarfta
                fTardma := Tardma  ;  fTarblt := Tarblt  ;  fTarclb := Tarclb
                fTarpes := Tarpes  ;  fTarntd := Tarntd  ;  fTarftd := Tarftd
                fTarobs := Tarobs  ;  fTarpei := Tarpei  ;  fTarbli := Tarbli
                fTarnai := Tarnai  ;  fActnum := Actnum  ;  fActtpo := Acttpo
                fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2
                fBulaps := Bulaps  ;  fMerobs := Merobs  ;  fMerobs_2:= Merobs_2
                fTarfai := Tarfai  ;  fTarmai := Tarmai  ;  fTarhai := Tarhai
                fTarfds := Tarfds  ;  fTarhds := Tarhds  ;  fTarinc := Tarinc
                fTarpei_2 := Tarpei_2  ;  fTarbli_2 := Tarbli_2
                Select( cFiltmp2 ) ;  DbAppend()
                Repl Conite With fConite, Merite With fMerite, Tarite With fTarite
                Repl Tarnum With fTarnum, Tarfta With fTarfta, Tardma With fTardma
                Repl Tarblt With fTarblt, Tarclb With fTarclb, Tarpes With fTarpes
                Repl Tarntd With fTarntd, Tarftd With fTarftd, Tarobs With fTarobs
                Repl Tarbli With fTarbli, Tarpei With fTarpei, Tarnai With fTarnai
                Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
                Repl Merobs With fMerobs, Merobs_2 With fMerobs_2
                Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai
                Repl Tarfds With fTarfds, Tarhds With fTarhds, Tarinc With fTarinc
                Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
                Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
                DbCommit()
                Select( M_TARJAS ) ;  DbSkip()  ;  nTarjas ++
             Enddo

             (cFiltmp1)->Mercse := nTarjas
             Select( M_MERCADERIA );  DbSkip()
          Enddo

          Select( M_TRATOS );  DbSkip()
       Enddo

    ElseIf fContrt == "VEI"
       DbSelect( M_TRATOS, 2)
       DbSeek( fSernum+fContrt )
       While fSernum+fContrt == Sernum+Contrt .And. !Eof()
          fConite := Conite
        *-fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Condma')
          fCondma := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Conhjo')

          Select( M_VEHICULOS )
          DbSeek( fSernum+fConite )
          While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
             fMerite := Veiite  ;  fMerchm := Veichm  ;  fMerpes := Veipbm
             fMerchr := Veichr  ;  fMerpre := Veipre  ;  fTarite := "  1"
             fTarlla := Veilla
             Select( M_TARJAS )
             DbSeek( fSernum+fConite+fContrt+fMerite+fTarite )
             fTarnum := Tarnum  ;  fTarfta := Tarfta ; fMerobs:= Merobs; fMerobs_2:= Merobs_2
             fActnum := Actnum  ;  fActtpo := Acttpo ; fBulaps:= Bulaps
             fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2

             Select( cFiltmp1 ) ;  DbAppend()
             Repl Conite With fConite, Merite With fMerite, Condma With fCondma
             Repl Merchm With fMerchm, Merpes With fMerpes, Merchr With fMerchr
             Repl Merpre With fMerpre, Tarnum With fTarnum, Tarfta With fTarfta
             Repl Tarlla With fTarlla, Merobs With fMerobs, Merobs_2 With fMerobs_2
             Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
             Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
             DbCommit()
             Select( M_VEHICULOS );  DbSkip()
          Enddo

          Select( M_TRATOS );  DbSkip()
       Enddo
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function Savetarjas()
    Local nPeso, nTaux, nAlt, nCnt, lLineaOk
    Local fActnum, fActtpo, fBulaps, fMerobs, fMerobs_2, pConite
    Local fActnum_2, fActtpo_2, fActfem_2

    ShowTecla({"Esc"}, {"Salir"})
    nAlt:= MultiBox("¨ Grabar datos de Tarja ?"," Confirme ", {" Si "," No "}, C_Tabla)
    ShowTecla()
    If nAlt != 1
       Return( .F. )
    Endif

    Mensaje("Actualizando Informaci¢n", " Grabando ", C_Accion)

    If fContrt == "FCL"
       Select( cFiltmp1 )
       ftarite := "  1"   ;  fTarnum := Tarnum  ;  fTarfta := Tarfta; pConite:= ""
       fTarpes := Merpre  ;  fMertre := Mertre  ;  nPesoM  := Merpes
       fTarnai := Tarnai  ;  nTaux1  := nTaux2 := 0
       fTarbli := Tarbli  ;  fTarpei := Tarpei  ;  fMerobs := Merobs
       fActnum := Actnum  ;  fActtpo := Acttpo  ;  fBulaps := Bulaps; fTarinc  := Tarinc
       fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2
       fTarfai := Tarfai  ;  fTarmai := Tarmai  ;  fTarhai := Tarhai; fMerobs_2:= Merobs_2
       fTarbli_2 := Tarbli_2  ;  fTarpei_2 := Tarpei_2
       cSeekCnt:= fSernum + Subs(fCntnum,5,7) + Subs(fCntnum,1,4)

       DbSelect( M_TRATOS, 1)
       Select( M_CONTENEDOR )
       DbSeek( cSeekCnt )
       While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
          pConite := If(Len(aCntLig)>0 .and. Empty(pConite),Conite,pConite)
          Conite1 := Conite  ;  Merite1 := Cntite  ;  Cntblt1 := Cntblt
          Cntpre1 := Cntpre  ;  Cnttre1 := Cnttre
          nValor1 := Int( (Cntpbm/nPesoM)*fTarpes )
          nValor2 := Int( (Cntpbm/nPesoM)*fMertre )
          If RecordLock()
             If lOki
                Repl Cntbre With If(Empty(fTarnum), 0,1)
                Repl Cntpre With nValor1, Cnttre With nValor2
                Repl Cntnur With fCntnur, Cntslr With fCntslr
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
             Select( M_TARJAS )
             lFound  := DbSeek( fSernum+Conite1+fContrt+Merite1+fTarite )
             If If(lFound, RecordLock(), RecordAdd() )
                If !lFound
                   Repl Sernum With fSernum, Conite With Conite1
                   Repl Contrt With fContrt, Merite With Merite1
                   Repl Tarite With fTarite, Tarfre With Date()
                EndIf
                Repl Tarnum With fTarnum, Tarfta With fTarfta
                If lOki
                   Repl Tarpes With nValor1, Tarblt With 1
                EndIf
                Repl Tarfst With "P"    , Tarclb With "CTN"
                Repl Tarnai With fTarnai
                Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarinc With fTarinc
                Repl Tarbli With fTarbli, Tarhai With fTarhai
                Repl Tarpei With fTarpei, Merobs With fMerobs, Merobs_2 With fMerobs_2
                Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
                Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
                Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
                Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg))
                DbCommit(); DbUnlock()
             EndIf

             Select( M_TRATOS )
             If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
                If lOki
                 *-Repl Contcr With If(!lFound, Contcr+1, Contcr)
                 *-Repl Contpr With Contpr-Cntpre1+nValor1
                 *-Repl Conttr With Conttr-Cnttre1+nValor2
                 *-Repl Contbr With If(!lFound, Contbr+Cntblt1, Contbr)
                   Repl Contcr With If(!lFound .and. !(len(aCntLig)>0), Contcr+1, Contcr)
                   Repl Contpr With Contpr-if(!lFound .and. len(aCntLig)>0,Contpr,Cntpre1)+nValor1
                   Repl Conttr With Conttr-if(!lFound .and. len(aCntLig)>0,Conttr,Cnttre1)+nValor2
                   Repl Contbr With If(!lFound .and. !(len(aCntLig)>0), Contbr+Cntblt1, Contbr)
                EndIf
                Repl Contbi With SumaInv(fSernum+Conite1+fContrt,1)
                Repl Contpi With SumaInv(fSernum+Conite1+fContrt,2)
                Repl Contbi_2 With SumaInv(fSernum+Conite1+fContrt,3)
                Repl Contpi_2 With SumaInv(fSernum+Conite1+fContrt,4)
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
          EndIf
          Select( M_CONTENEDOR )
          DbSkip()    ;    nTaux1 += nValor1   ;   nTaux2 += nValor2
       Enddo
       DbSkip(-1)
       If RecordLock()
          Conite1 := Conite  ;  Merite1 := Cntite
          If lOki
             Repl Cntpre With Cntpre + fTarpes - nTaux1
             Repl Cnttre With Cnttre + fMertre - nTaux2
             Repl Imgflg With Flag(Imgflg,.F.)
          EndIf
          DbCommit(); DbUnlock()
          Select( M_TARJAS )
          lFound := DbSeek( fSernum+Conite1+fContrt+Merite1+fTarite )
          If RecordLock()
             If lOki
                Repl Tarpes With Tarpes + fTarpes - nTaux1
                Repl Imgflg With Flag(Imgflg,.F.)
             EndIf
             DbCommit(); DbUnlock()
          EndIf

          Select( M_TRATOS )
          If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
             If lOki
                Repl Contpr With Contpr + fTarpes - nTaux1
                Repl Conttr With Conttr + fMertre - nTaux2
                Repl Imgflg With Flag(Imgflg,.F.)
             EndIf
             DbCommit(); DbUnlock()
          EndIf

        *-If Len(aCntLig) > 0 .and. nTbrLig > 0 .and. lOki
        *-   Select(M_TRATOS)
        *-   If DbSeek(fSernum+pConite+fContrt) .and. Recordlock()
        *-      Repl Contbr With Contbr-nTbrLig
        *-      Repl Imgflg With Flag(Imgflg,.F.)
        *-      DbCommit(); DbUnlock()
        *-   EndIf
        *-EndIf
       EndIf

    ElseIf fContrt $ "LCL FL  STO"
       Select( cFiltmp1 )
       DbGotop()
       While !Eof()
          fConite := Conite  ;  fMerite := Merite  ;  fMercse := Mercse
          fMerbre := Merbre  ;  fMerpre := Merpre
          fMerbri := Merbri  ;  fMerpri := Merpri
          Select( M_MERCADERIA )
          If DbSeek( fSernum+fConite+fContrt+fMerite ) .And. RecordLock()
             Merbre1 := Merbre  ;  Merpre1 := Merpre
             Merbri1 := Merbri  ;  Merpri1 := Merpri
             Repl Merbre With fMerbre, Merpre With fMerpre
             Repl Merbri With fMerbri, Merpri With fMerpri
             Repl Imgflg With Flag(Imgflg,.F.)
             DbUnlock()

             Select( cFiltmp2 )
             DbSeek( fConite+fMerite )
             While fConite+fMerite == Conite+Merite .And. !Eof()
                fTarnum := Tarnum  ;  fTarfta := Tarfta  ;  fTarclb := Tarclb
                fTarite := Tarite  ;  fTarpes := Tarpes  ;  fTarblt := Tarblt
                fTardma := Tardma  ;  fTarntd := Tarntd  ;  fTarftd := Tarftd
                fTarobs := Tarobs  ;  fTarpei := Tarpei  ;  fTarbli := Tarbli
                fTarnai := Tarnai  ;  fActnum := Actnum  ;  fActtpo := Acttpo
                fActtpo_2:= Acttpo_2; fActnum_2:= Actnum_2; fActfem_2:= Actfem_2
                fBulaps := Bulaps  ;  fMerobs := Merobs  ;  fMerobs_2:= Merobs_2
                fTarfai := Tarfai  ;  fTarmai := Tarmai  ;  fTarhai := Tarhai
                fTarfds := Tarfds  ;  fTarhds := Tarhds  ;  fTarinc := Tarinc
                fTarpei_2 := Tarpei_2  ;  fTarbli_2 := Tarbli_2
                Select( M_TARJAS )
                lFound := DbSeek( fSernum+fConite+fContrt+fMerite+fTarite )
                If If(lFound, RecordLock(), RecordAdd() )
                   If !lFound
                      Repl Sernum With fSernum, Conite With fConite
                      Repl Contrt With fContrt, Merite With fMerite
                      Repl Tarite With fTarite, Tarfre With Date()
                   Endif
                   Repl Tarnum With fTarnum, Tarfta With fTarfta, Tarpes With fTarpes
                   Repl Tarclb With fTarclb, Tarblt With fTarblt, Tardma With fTardma
                   Repl Tarntd With fTarntd, Tarftd With fTarftd, Tarobs With fTarobs
                   Repl Tarbli With fTarbli, Tarpei With fTarpei, Tarnai With fTarnai
                   Repl Tarfst With "P"    , Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg))
                   Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
                   Repl Merobs With fMerobs, Merobs_2 With fMerobs_2
                   Repl Tarfai With fTarfai, Tarmai With fTarmai, Tarhai With fTarhai
                   Repl Tarfds With fTarfds, Tarhds With fTarhds, Tarinc With fTarinc
                   Repl Tarbli_2 With fTarbli_2, Tarpei_2 With fTarpei_2
                   Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
                   DbCommit(); DbUnlock()
                Endif
                Select( cFiltmp2 )  ;  DbSkip()
             Enddo
             Select( M_TARJAS )
             If DbSeek(fSernum+fConite+fContrt+fMerite+Padl(fMercse+1,3))
                While fSernum+fConite+fContrt+fMerite == Sernum+Conite+Contrt+Merite .And. !Eof()
                   If RecordLock()
                      Repl Imgflg With Flag(Imgflg,.F.)
                      DbCommit(); DbDelete(); DbUnlock()
                   EndIf
                   DbSkip()
                Enddo
             EndIf

             DbSelect( M_TRATOS, 1)
             If DbSeek( fSernum+fConite+fContrt ) .And. RecordLock()
                Repl Contpr With Contpr-Merpre1+fMerpre
                Repl Contbr With Contbr-Merbre1+fMerbre
                Repl Contpi With Contpi-Merpri1+fMerpri
                Repl Contbi With Contbi-Merbri1+fMerbri
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
          Endif

          Select( cFiltmp1 )  ;  DbSkip()
       Enddo
       *------------------ Actualizando Deposito Vacios -----------------*
       If fContrt $ "LCL FL "
          lLineaOk := Existe(TAB_GENERAL,1,"02"+fConlin)
          DbSelect( H_CONTENEDOR, 3)
          If DbSeek( fSernum+fCntnum ) .And. RecordLock()
             Repl Impfst With If(Empty(Impfst), Date(), Impfst)
             Repl Emtfid With If(lLineaOk .And. Empty(Emtfid), Date(), Emtfid)
             Repl Cntsit With If(lLineaOk, Cntsit, INACTIVO)
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit()  ;  DbUnlock()
             fCnttam := Cnttam   ;   fCnttpo := Cnttpo

             If lLineaOk
                DbSelect( M_CNT_VACIOS, 2)
                If !DbSeek(ACTIVO+fCntnum) .And. RecordAdd()
                   Repl Sernum With fSernum, Conite With xConite
                   Repl Cntnum With fCntnum, Cnttam With fCnttam
                   Repl Cnttpo With fCnttpo, Conlin With fConlin
                   Repl Cntfid With Date() , Cntcpl With "P"
                   Repl Cntsit With ACTIVO , Imgflg With Flag(Imgflg)
                   DbCommit()  ;  DbUnlock()
                EndIf
             EndIf
          EndIf
       EndIf
       *-----------------------------------------------------------------*
    ElseIf fContrt == "VEI"
       Select( cFiltmp1 )
       DbGotop()
       While !Eof()
          fConite := Conite   ;  nTpesoVei := nVei := 0
          While fConite == Conite .And. !Eof()
             fMerite := Merite  ;  fMerchr := Merchr  ;  fMerpre := Merpre
             fTarnum := Tarnum  ;  fTarfta := Tarfta  ;  fTarlla := Tarlla
             fTarite := Padl('1', 3)                  ;  fMerobs := Merobs
             fActnum := Actnum  ;  fActtpo := Acttpo  ;  fBulaps := Bulaps
             fActnum_2:= Actnum_2; fActtpo_2:= Acttpo_2; fActfem_2:= Actfem_2
             fMerobs_2:= Merobs_2

             Select( M_VEHICULOS )
             If DbSeek( fSernum+fConite+fContrt+fMerite ) .And. RecordLock()
                Repl Veichr With fMerchr, Veipre With fMerpre
                Repl Veilla With fTarlla, Veibre With If(!Empty(fTarnum),1,0)
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()

                Select( M_TARJAS )
                lFound  := DbSeek( fSernum+fConite+fContrt+fMerite+fTarite )
                If fMerpre > 0
                   If If(lFound, RecordLock(), RecordAdd() )
                      If !lFound
                         Repl Sernum With fSernum, Conite With fConite
                         Repl Contrt With fContrt, Merite With fMerite
                         Repl Tarite With fTarite, Tarfre With Date()
                      EndIf
                      Repl Tarnum With fTarnum, Tarfta With fTarfta
                      Repl Tarpes With fMerpre, Tarblt With 1      , Merobs_2 With fMerobs_2
                      Repl Tarfst With "P"    , Tarclb With "VEI"  , Merobs With fMerobs
                      Repl Actnum With fActnum, Acttpo With fActtpo, Bulaps With fBulaps
                      Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg))
                      Repl Actnum_2 With fActnum_2, Acttpo_2 With fActtpo_2, Actfem_2 With fActfem_2
                      DbCommit(); DbUnlock()
                   EndIf
                   nVei ++   ;   nTpesoVei += fMerpre
                ElseIf lFound .And. RecordLock()
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbDelete(); DbUnlock()
                EndIf
             Endif
             Select( cFiltmp1 ) ;  DbSkip()
          Enddo
          DbSelect( M_TRATOS, 1)
          If DbSeek( fSernum+fConite+fContrt ) .And. RecordLock()
             Repl Contcr With nVei, Contpr With nTpesoVei
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf

          Select( cFiltmp1 )
       Enddo

    EndIf

    DbCommitAll()  ;  DbUnlockAll()  ;  Mensaje()

    getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return( .T. )

Procedure SumaInv(cBuscar,nR)
   Local nSele:= Select(), nReturn:= 0
   Local nTotbli  := nTotpei:= 0
   Local nTotbli_2:= nTotpei_2:= 0

   DbSelect(M_TARJAS,1)
   DbSeek(cBuscar)
   While cBuscar == Sernum+Conite+Contrt .and. !eof()
      nTotbli+= Tarbli
      nTotpei+= Tarpei
      nTotbli_2+= Tarbli_2
      nTotpei_2+= Tarpei_2
      DbSkip()
   End
   Select(nSele)

   nReturn:= If(nR == 1,nTotbli,If(nR == 2,nTotpei,If(nR == 3,nTotbli_2,nTotpei_2)))

*-Return(If(nR == 1,nTotbli,nTotpei))
Return(nReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelTarea1()
   Local nSele:= Sele(), nTpeso2:= nTblt2:= nTvolu2:= 0
   Local lSepara:= .F., dAuxite

   DbSelect(M_DESGLOSE,3)
   If !DbSeek(fSernum+fConite+fMerite)
      DbSelect(M_DESGLOSE,1)
      DbSeek(fSernum+fConite+fMerite)
      dAuxite:= fConite
   Else
      lSepara:= .T.
      dAuxite:= Conite
   EndIf
   While DbSeek(fSernum+fConite+fMerite)
      dCntite:= Cntite; dCnttps:= Cnttps; dCnttbs:= Cnttbs
      dTarsel:= Tarsel
      DbSelect(M_CONTENEDOR,1)
      If DbSeek(fSernum+dAuxite+"FCL"+dCntite) .and. Recordlock()
         dCntnur:= Cntnur; dCnttre:= Cnttre
         Repl Cntpre With dCnttps+Cntpre+If(!lSepara,dCnttre,0)
         Repl Cntblt With dCnttbs+Cntblt
       *-Repl Cntpbm With dCnttps+Cntpbm
         Repl Cntnum_2 With "", Cntfal With Ctod("")
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf

      DbSelect(M_TARJAS,1)
      If DbSeek(fSernum+dAuxite+"FCL"+dCntite) .and. Recordlock()
         Repl Tarpes With dCnttps+Tarpes+If(!lSepara,dCnttre,0)
         Repl Tarfst With "P", Tarfcd With "", Tarfca With ""
         Repl Tarfce With "" , Tarfcn With ""
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf

      DbSelect(H_CONTENEDOR,3)
      If DbSeek(fSernum+dCntnur) .and. dTarsel == "1" .and. Recordlock()
         Repl Impfst With Ctod('')
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf

      DbSelect(M_TRATOS,1)
      If DbSeek(fSernum+dAuxite+"FCL") .and. Recordlock()
         Repl Contpr With dCnttps+Contpr+If(!lSepara,dCnttre,0)
         Repl Contbr With dCnttbs+Contbr
       *-Repl Contpm With dCnttps+Contpm
         Repl Contbm With dCnttbs+Contbm
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf

    *-DbSelect(M_MERCADERIA,1)
    *-If DbSeek(fSernum+dAuxite+"FCL  1") .and. Recordlock()
    *-   Repl Merblt With dCnttbs+Merblt
    *-   Repl Merpes With dCnttps+Merpes+If(!lSepara,dCnttre,0)
    *-   Repl Imgflg With Flag(Imgflg,.F.)
    *-   DbCommit(); DbUnlock()
    *-EndIf

      Select(M_DESGLOSE)
      If Recordlock()
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbDelete(); DbUnlock()
      EndIf
   End

   DbSelect(M_TARJAS,1)
   If DbSeek(fSernum+fConite+"STO"+fMerite) .and. Recordlock()
      nTpeso2:= Tarpes; nTblt2:= Tarblt
      nTvolu2:= nRound(nTpeso2/1000,10,3)
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbDelete(); DbUnlock()
   EndIf

   DbSelect( M_TRATOS,1 )
   If DbSeek(fSernum+fConite+"STO") .and. RecordLock()
      Repl Contpm With Contpm-nTpeso2, Contvm With Contvm-nTvolu2, Contbm With Contbm-nTblt2
      Repl Contpr With Contpr-nTpeso2, Contbr With Contbr-nTblt2
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit()
      If !(Contpm+Contpr+Contbm+Contbr > 0)
         DbDelete()
      EndIf
      DbUnlock()
   EndIf

   DbSelect(M_MERCADERIA,1)
   If DbSeek(fSernum+fConite+"STO"+fMerite) .and. Recordlock()
      Repl Imgflg With Flag(Imgflg,.F.)
      DbDelete(); DbUnlock()
      DbSkip()
      While fSernum+fConite+"STO" == Sernum+Conite+Contrt .and. !eof()
         If Recordlock()
          *-Repl Merite With Str(Val(Merite)-1,3)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         DbSkip()
      End
   EndIf

 *-If lSepara                     // 30-11-2023
   If dTarsel == "2"              // 30-11-2023
      DbSelect(M_CONOCIMIENTO,1)
      If DbSeek(fSernum+fConite) .and. Recordlock()
         Repl Consit With "A", Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
   EndIf
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure BlqBrowse()
   Local bFuncti:= { |x,y| CtrBlq(x,y) }
   Local aCampos:= {"Daritem('tsi002',1,If(lDEP_AUT,'89','74')+Blqtpo,'Left(Grlids,20)')+' '+"+;
                    "Dtoc(Blqfre)+' '+Blqdoc+' '+If(!Empty(Blqsit),If(Blqsit == '1','  ','In')+'Activo',Spac( 8))"}
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Priva eSernum:= If(lDEP_AUT,Sernum,""), eConite:= If(lDEP_AUT,Conite,"")

   Window(09,11,18,68,If(lDEP_AUT," DAMs Asociadas - "+eSernum+eConite+" "," Bloqueo x DAM "))
   Showtecla({"Esc","Ins","Barra"},{"Salir","A¤ade","[Des]Activa"})

   DbSelect(T_BLOQUEO_DOC,1)
   DbGotop()
   @10,12 Say "    Tipo Bloqueo        F.Reg.    Documento   Situacion" Color C_INTENSO
   Browsing(11,12,17,67, aCampos,, bFuncti,"","",,)
   Window(); ShowTecla()
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrBlq(nModo, oObj)
   Local nKey:= Lastkey(), nResult:= 1

   If Str(nModo,1) $ '12'; Tone(300,1)
   ElseIf nKey == INSERT
      nResult:= If(MttoBlq(), 2, nResult)
      Keyb Chr(19)
 *-ElseIf nKey == ENTER .and. !Empty(Blqtpo) .and. Blqsit == "1"
 *-   nResult:= If(MttoBlq(.F.), 2, nResult)
 *-   Keyb Chr(19)
   ElseIf nKey == BARSPACE .and. !Empty(Blqtpo)
      If Recordlock()
         Repl Blqsit With If(Blqsit == "1","0","1")
         Repl Audpak With Dtos(N_Date())+StrTran(Left(Time(),5),":","")+CD_USUARIO+Blqsit
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock(); nResult:= 2
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC
      nResult:= 0
   EndIf

Return(nResult)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure MttoBlq(lMtto)
   Local fBlqtpo, fBlqfre, fBlqdoc, cTitulo:= " "
   Local Getlist:= {}, lReturn:= .F.
   Priva eBlqtpo:= "Blqtp"+If(lDEP_AUT,"2","o")

   lMtto:= If(lMtto == NIL,.T.,lMtto)

   cTitulo+= If(lMtto,"A¤adir","Editar")+" item "
   fBlqtpo:= If(lMtto,If(lDEP_AUT,"D"," "),Blqtpo)
   fBlqfre:= If(lMtto,N_Date(),Blqfre)
   fBlqdoc:= If(lMtto,Spac(16),Blqdoc)

   Window(18,11,20,68,cTitulo)
   Showtecla({"Esc"},{"Salir"})

   @19,13 Get fBlqtpo In &eBlqtpo Show 17 When !lDEP_AUT
   @19,34 Say fBlqfre Color C_INTENSO
   @19,43 Get fBlqdoc In Blqdoc Valid (!Empty(fBlqdoc) .and. !Existe(T_BLOQUEO_DOC,1,fBlqtpo+fBlqdoc)) .Or. Lastkey() == ARROW_UPP
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC .and. Multibox("¨ A¤adir "+fBlqdoc+" a Bloqueo por documento ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
      If If(lMtto,Recordadd(),Recordlock())
         If lMtto
            Repl Blqfre With fBlqfre, Blqsit With "1"
         EndIf
         Repl Blqtpo With fBlqtpo, Blqdoc With fBlqdoc
         Repl Audpak With Dtos(N_Date())+StrTran(Left(Time(),5),":","")+CD_USUARIO
         If lDEP_AUT
            Repl Sernum With eSernum, Conite With eConite
         EndIf
         Repl Imgflg With Flag(Imgflg,lMtto)
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf

   Window(); Showtecla()

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure xCntLig(fTarnai)
   Local nSele:= Sele()
   Priva _PesTpn:= (cFiltmp1)->Merpre-(cFiltmp1)->Mertre
   Priva _PesTar:= (cFiltmp1)->Mertre
   Priva _PesTpb:= _PesTpn+_PesTar
   Priva _NewTpn:= _NewTar:= _NewTpb:= 0, _aValue, _fTarnai:= Tarnai

   xnIndi1:= (M_CONTENEDOR)->(IndexOrd())
   xnIndi2:= (M_TARJAS)->(IndexOrd())

   For _i:= 1 To Len(aCntLig)
       _aValue:= Split(aCntLig[_i],";")
       _NewTpn+= Val(_aValue[2])
       _NewTar+= Val(_aValue[3])
       _NewTpb+= Val(_aValue[4])
   Next
   _aValue:= {}

   Showtecla({"Esc","Enter","F2","Tab"},{"Salir","Editar","Grabar","Acta I"})
   Window(06,05,18,74," Reajuste manual de Pesos para contenedor ligado ")
   @08,06 Say "Contenedor     P.Neto    Tara   P.Bruto      Conocimiento" Color C_INTENSO
   @14,05 Say "Ã"+Repl("Ä",67)+"´" Color C_INTENSO
   @15,06 Say "Recibido  ¯ "
   @16,06 Say "Totales   ¯ "
   @15,18 Say Str(_NewTpn,12,3)+" "+Str(_NewTar,4)+" "+Str(_NewTpb,12,3) Color C_INTENSO
   @16,18 Say Str(_PesTpn,12,3)+" "+Str(_PesTar,4)+" "+Str(_PesTpb,12,3) Color C_INTENSO
   Achoice(09,06,13,73,aCntLig,,"xCtrLig")
   Window()
   Showtecla()

   (M_CONTENEDOR)->(DbSetOrder(xnIndi1))
   (M_TARJAS)->(DbSetOrder(xnIndi2))
   Select(nSele)

Return

*---------------------------------------------------------------------------*
* Funci¢n que controla el movimiento el movimiento del cursor y la pulsa-   *
* ci¢n de cualquier tecla dentro del Achoice.                               *
*---------------------------------------------------------------------------*
Function xCtrLig(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2
   If     nModo == 1
      Tone(300,1)
   ElseIf nModo == 2
      Tone(300,1)
   Else
      If Chr(nKey) $ Chr(ARROW_DOW)+Chr(ARROW_UPP)+Chr(PGUP)+;
                     Chr(PGDN)+Chr(30)+Chr(31)+Chr(19)
         @15,18 Say Str(_NewTpn,12,3)+" "+Str(_NewTar,4)+" "+Str(_NewTpb,12,3) Color C_INTENSO
    *-ElseIf nKey == ESC .and. MultiBox("¨ Salir de Reajuste ?"," Confirme ", {" No ", " Si "}, C_TABLA) > 1
      ElseIf nKey == ESC .and. MultiBox("¨ Salir de reajuste manual de pesos ?"," Confirme ", {" No ", " Si "}, C_TABLA) > 1
         nReturn:= 0
      ElseIf nKey == ENTER
         _aValue:= Split(aCntLig[nPos],";"); cGet:= " "
         _CntTpn:= Val(_aValue[2])
         _CntTar:= Val(_aValue[3])
         _CntTpb:= Val(_aValue[4])

         _NewTpn-= _CntTpn
         _NewTar-= _CntTar
         _NewTpb-= _CntTpb

         Window(11,28,15,52," Editar ")
         Showtecla({"Esc"},{"Salir"})

         @12,30 Say "P.Neto ¯" Get _CntTpn Pict "@R 999,999.999" Valid _CntTpn>0
         @13,30 Say "P.Tara ¯" Get _CntTar Pict "@R 9,999" When CalcTar(_CntTpn,_PesTar,_PesTpn,@_Cnttar) Valid _CntTar>0
         @14,30 Say "P.Brut ¯" Get _CntTpb Pict "@R 999,999.999" When xSumValue(_CntTpn+_CntTar,@_CntTpb)
         @00,80 Get cGet
         SetCursor(ON); Read; SetCursor(OFF)
         If Lastkey() <> ESC
            _aValue[2]:= Str(_CntTpn,12,3)
            _aValue[3]:= Str(_CntTar,4)
            _aValue[4]:= Str(_CntTpb,12,3)
            aCntLig[nPos]:= ""

            For b:= 1 To Len(_aValue)
                If !Empty(aCntLig[nPos])
                   aCntLig[nPos]+= ";"
                EndIf
                aCntLig[nPos]+= _aValue[b]
            Next
         EndIf
         _NewTpn+= Val(_aValue[2])
         _NewTar+= Val(_aValue[3])
         _NewTpb+= Val(_aValue[4])

         Window(); Showtecla(); Keyb Chr(19)
      ElseIf nKey == F2
         If nRound(_NewTpb-_PesTpb,12,3) <> nRound(0,12,3)
            Error("El reajuste manual de pesos difiere del recibido, verifique")
         ElseIf MultiBox("¨ Grabar reajuste manual de pesos ?"," Confirme ", {" No ", " Si "}, C_TABLA) > 1
            lReajuste:= GrabaReaj(); nReturn:= 0
         EndIf
         Keyb Chr(19)
      ElseIf nKey == TAB
         xPutValActI(nPos)
         Keyb Chr(19)
      EndIf
   EndIf
Return(nReturn)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure CalcTar(_CntTpn,_PesTar,_PesTpn,_Cnttar)
   _Cnttar:= Int((_CntTpn*_PesTar)/_PesTpn)
Return(.T.)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure xSumValue(nTotal,_CntTpb)
   _CntTpb:= nTotal
Return(.F.)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure GrabaReaj()
   Local nSele:= Sele(), b:= 0

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   For b:= 1 To Len(aCntLig)
       _aValue := Split(aCntLig[b],";")
       _fCntpre:= Val(_aValue[4])
       _fCnttre:= Val(_aValue[3])
       _fOldpre:= Val(_aValue[7])
       _fOldtre:= Val(_aValue[8])
       _cBuscar:= _aValue[6]

       DbSelect(M_CONTENEDOR,1)
       If DbSeek(_cBuscar) .and. Recordlock()
          Repl Cntpre With _fCntpre
          Repl Cnttre With _fCnttre
          DbCommit(); DbUnlock()
       EndIf

       DbSelect(M_TARJAS,1)
       If DbSeek(_cBuscar) .and. Recordlock()
          Repl Tarpes With _fCntpre
          DbCommit(); DbUnlock()
       EndIf

       DbSelect(M_TRATOS,1)
       If DbSeek(Left(_cBuscar,12)) .and. Recordlock()
          Repl Contpr With (Contpr-_fOldpre)+_fCntpre
          Repl Conttr With (Conttr-_fOldtre)+_fCnttre
          DbCommit(); DbUnlock()
       EndIf
   Next
   Mensaje()
   Select(nSele)

   getInfoTal(left(_cBuscar,12),"T","I")  // Generar JSON

Return(.T.)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure DelCntLig()
   Local cSeekCnt:= fSernum + Subs(fCntnum,5,7) + Subs(fCntnum,1,4), nSele:= Sele()
   Local cBuscar, cPrimero:= DarItem(M_CONTENEDOR,2,cSeekCnt,"Sernum+Conite+Contrt+Cntite")
   Local lPrimero
   Local pCntblt:= pCntpre:= pCnttre:= 0

   If MultiBox("¨ Desligar contenedor "+fCntnum+" ?"," Confirme ", {" No "," Si "}, C_TABLA) < 2
      Return(.F.)
   Endif

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   DbSelect(M_CONTENEDOR,2)
   If EndSeek(cSeekCnt)
      While fSernum+fCntnum == Sernum+Cntnum .and. !bof()
         cBuscar := Sernum+Conite+Contrt+Cntite
         lPrimero:= cBuscar == cPrimero
         nBlt:= Cntblt; nPre:= Cntpre; nTre:= Cnttre
         pCntblt += If(!lPrimero,Cntblt,0)
         pCntpre += If(!lPrimero,Cntpre,0)
         pCnttre += If(!lPrimero,Cnttre,0)
         If Recordlock()
            Repl Cntnur With If(!lPrimero,"",Cntnur)
            Repl Cntbre With If(!lPrimero,0,Cntbre)
            Repl Cntpre With If(!lPrimero,0,Cntpre+pCntpre)
            Repl Cnttre With If(!lPrimero,0,Cnttre+pCnttre)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf

         DbSelect(M_TARJAS,1)
         If DbSeek(cBuscar) .and. Recordlock()
            Repl Tarpes With Tarpes+If(!lPrimero,0,pCntpre)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit()
            If !lPrimero
               DbDelete()
            EndIf
            DbUnlock()
         EndIf

         DbSelect(M_TRATOS,1)
         If DbSeek(Left(cBuscar,12)) .and. Recordlock()
            Repl Contcr With Contcr-If(!lPrimero,1,0)
            Repl Contpr With Contpr-If(!lPrimero,nPre,-pCntpre)
            Repl Contbr With Contbr-If(!lPrimero,nBlt,-pCntblt)
            Repl Conttr With Conttr-If(!lPrimero,nTre,-pCnttre)
            DbCommit(); DbUnlock()
         EndIf

         Select(M_CONTENEDOR)
         DbSkip(-1)
      End
   EndIf
   Mensaje()
   Sele(nSele)

Return(.T.)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure ResetCampo(cCampo,cValue)
   cCampo:= &cValue
Return(.F.)

*---------------------------------------------------------------------------*
*                                                                           *
*                                                                           *
*---------------------------------------------------------------------------*
Procedure xPutValActI(nPos)
   Local nSele := Sele()
   Local aValue:= Split(aCntLig[nPos],";")
   Local fCntpei, fCntpei_2, fCntbli, fCntbli_2
   Local ccBuscar:= aValue[6]

   DbSelect(M_CONTENEDOR,1)
   DbSeek(ccBuscar)
   fCntpei:= Cntpei; fCntpei_2:= Cntpei_2
   fCntbli:= Cntbli; fCntbli_2:= Cntbli_2

   Window(08,18,14,61," Acta de Inventario ")
   Showtecla({"Esc"},{"Salir"})
   @10,20 Say "Conocimiento ¯"
   @10,35 Say aValue[5] Color C_INTENSO
   @11,20 Say "Bul Bue ¯" Get fCntbli In Tarblt Valid fCntbli >= 0
   @11,38 Say "Peso Bue¯" Get fCntpei In Tarpes When If(fCntbli > 0,.T.,ResetCampo(@fCntpei,"Val(Str(0,12,3))")) Valid fCntpei > 0
   @12,20 Say "Bul Mal ¯" Get fCntbli_2 In Tarblt Valid fCntbli_2 >= 0
   @12,38 Say "Peso Mal¯" Get fCntpei_2 In Tarpes When If(fCntbli_2 > 0,.T.,ResetCampo(@fCntpei_2,"Val(Str(0,12,3))")) Valid fCntpei_2 > 0
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC .and. Recordlock()
      Repl Cntpei   With fCntpei  , Cntbli   With fCntbli
      Repl Cntpei_2 With fCntpei_2, Cntbli_2 With fCntbli_2
      DbCommit(); DbUnlock()
   EndIf
   Showtecla(); Window()
   Select(nSele)

Return(.T.)
