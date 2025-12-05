*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Servicios                                                    *
* PROGRAMA    ¯ TA16                                                         *
* DESCRIPCION ¯ Ingreso de Mercaderia                                        *
* AUTOR(ES)   ¯ Alfredo Cordova Arandia                                      *
* DURACION    ¯ Del 14.11.96 al 14.11.96                                     *
* MODIFICADO  ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 03.01.07 al 03.01.07                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define  CTRL_LEFT  26
#Define  CTRL_RIGHT 2
Procedure Ta16
   Priva lSeguir:=.T., cScr, cModoTrt, lIngreso, fInghsa, fIngfre, lChange :=.F., fIngfre_2
   Priva fIngtar, fIngemb, fIngtpn, fNavdes, fServje, fInghin, fCnttam, fConite, fMerclb, fConhjo, fConlin, fPpimot
   Priva fIngpla, fIngnum, fIngtpb, fIngbre, fIngcho, fTarnum, fSernum, fContrt, fIngdni, fIngruc, fSerlyd, fConmdr
   Priva fCntnum, fCntnur, fCnttre, fVeichm, fVeichr, fMerblt, fMerdes, fIngGui, fCntiso, fConit2, fSeradu
   Priva fImpnav, fImpfud, fCnttpo, fImpite, fImplin, fImpori, fAuxbre, fOrdnum
   Priva aFiles := { T_NUM3R4C1ON  , T_LIGADOS,M_MERCADERIA, M_INGRESOS, M_CONTENEDOR, M_TARJAS, M_VEHICULOS,;
                     T_PESO_MANUAL , M_SERVICIO, T_DOCUMENTOS, M_TRATOS, TAB_GENERAL,;
                     M_CONOCIMIENTO, H_CONTENEDOR, T_BREVETES }
   Priva cChange:= "PesoManual(fSernum+fConit2+'I',Dtos(Date())+Left(Time(),5))"
   Priva NOPROCESADO:= "999999", lFastOk, fSendto
   Priva cFileHtm:= Left(Filetmp(),8)+".htm", fIngtpt
   Priva fCnttrt:= "FL FCL.LCL"

   If !Aopen(aFiles)
      AClose(aFiles) ; Return
   EndIf

   SetKey(F3 , {|| PptInv() } )
   SetKey(F8 , {|| AsignePeso() } )

   ShowTecla({"Esc", "F3","F8"}, {"Salir", "Ppt Inv","Balanza"})
   Window(7,2,22,77, " Ingreso de Mercaderia ")
   @09,04 Say "Placa       ¯            RUC              Ticket ¯"
   @10,04 Say "Brevete     ¯            Doc              Chofer ¯"
   @11,04 Say "Servicio    ¯                         Nave   ¯"
   @12,04 Say "              Manifestado             Recibido            Tara" Color C_Intenso
   @13,04 Say "Contenedor  ¯"
   @14,04 Say "Chasis      ¯"
   @15,04 Say "Bultos      ¯"
   @16,04 Say "Descripcion ¯"
   @17,04 Say "Peso Bruto  ¯                  Tarja ¯         Ticket¯"
   @18,04 Say "Tara Camion ¯                         Neto       ¯"
   @19,04 Say "Embarcador  ¯"
   @20,04 Say "Conocimiento¯"
   cScr := SaveScreen(07,02,22,77)
   While lSeguir
      If lChange
         lChange:= .F.
      EndIf
      ClearVars()
      RestScreen(07,02,22,77, cScr)
      @9,18 Get fIngpla In Placod Key "1" View Placod Ret Left(Placod,8) Valid ChkIngreso( @fIngpla )
      @9,55 Get fIngnum In Ingnum Valid ChkTickIng( @fIngnum )
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() != ESC
         If Empty(fIngpla+fIngnum)
            Loop
         EndIf
         Proced18()
      Else
        lSeguir := FALSE
      EndIf
   EndDo
   Window()  ;  ShowTecla()
   SetKey(F8 , NIL)
   SetKey(F3 , NIL); Ferase(cFileHtm)
 *-SetKey(CTRL_RIGHT, NIL)
 *-SetKey(CTRL_LEFT, NIL)

   Aclose(aFiles)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Proced18()
    Local cPad := " "

    ShwFast()
    @09,18 Say fIngpla
    @09,55 Say fIngnum +' - '+ If(cModoTrt == "1", "CONSULTA",;
           If(lIngreso, "INGRESO","SALIDA")) Color C_Intenso
    @09,33 Get fIngruc Pict "@K 99999999999" When lIngreso .and. !Existe(T_BREVETES,1,"1"+fIngpla);
           Valid If(!Empty(fIngruc),ValidRUC(fIngruc),.T.) .and. GetRazonSoc("tal_"+fIngnum+"_"+fIngruc+".ruc",fIngnum+"_"+fIngruc)
         *-Valid Len(allTrim(fIngruc)) >= 11
    @10,18 Get fIngbre In Emplic Key "2" View Placod+' '+Empdes Ret Placod When lIngreso .Or. Alltrim(fIngpla) == "VEI" ;
           Valid ChkLic(@fIngcho,@fIngdni,fIngbre)
    @10,33 Get fIngdni Pict "@!" When (lIngreso .Or. Alltrim(fIngpla) == "VEI") .and. !Existe(T_BREVETES,1,"2"+fIngbre) ;
           Valid !Empty(fIngdni) .and. Len(allTrim(fIngdni)) >= 8
    @10,55 Get fIngcho In Brenom When (lIngreso .Or. Alltrim(fIngpla) == "VEI") .and. !Existe(T_BREVETES,1,"2"+fIngbre) ;
           Valid ChkNom(fIngbre) .and. Len(allTrim(fIngcho)) > 4
    @11,18 Get fSernum In Auxser When lIngreso .Or. Alltrim(fIngpla) == "VEI" ;
           Valid PadNumero(@fSernum, 6) .And. ChkServIng( fSernum )
    @13,18 Get fCntnum In Auxcnt When lIngreso ;
           View Cntnum+'-'+Contrt Key fSernum Ret Cntnum ;
           Valid ChkCntVei( 1 )
    @13,42 Get fCntnur In Cntnur When !Empty(fCntnum) .And. lIngreso
    @13,62 Get fCnttre In Cnttre When !Empty(fCntnum) .And. lIngreso
    @14,18 Get fVeichm In Auxchm When (Empty(fCntnum) .And. lIngreso) .Or.;
           Alltrim(fIngpla) == "VEI"  View Veichm Key fSernum Ret Veichm  ;
           Valid ChkCntVei( 2 )
    @14,42 Get fVeichr In Veichr When !Empty(fVeichm) .And. Alltrim(fIngpla) == "VEI"
    @15,18 Get fMerblt In Merblt When  Empty(fCntnum+fVeichm) .And. lIngreso
    @16,18 Get fMerdes In Merde1 Key fSernum+'STO' View Merdes+'-'+Merclb+' '+;
                                      DarItem(M_CONOCIMIENTO,1,fSernum+Conite,'Conhjo');
                                      Ret Merdes When !Empty(fMerblt) .and. lIngreso Valid CheckSTO()
    @16,51 Get fMerclb Pict "@!" When .F. Color C_INTENSO
  *-@17,20 Get fIngtpb When lChange .And. (lIngreso .Or. Alltrim(fIngpla) == "VEI") ;
    @17,18 Get fIngtpb When &cChange .And. (lIngreso .Or. Alltrim(fIngpla) == "VEI") ;
           Pict "9,999,999.99" Color C_Error ;
           Valid fIngtpb > 0 .And. CalIngNeto()
  *-@17,43 Get fTarnum In Tarnum When lIngreso .Or. Alltrim(fIngpla) == "VEI" ; // 12.01.23
  *-       Valid PadNumero(@fTarnum, 7) .And. Val(fTarnum) > 0                  // 12.01.23

    @17,43 Get fTarnum In Tarnum When If(lIngreso .Or. Alltrim(fIngpla) == "VEI",BuildTarnum(),.F.) ; // 12.01.23

    @17,58 Get fIngGui In IngGui When lIngreso .Or. Alltrim(fIngpla) == "VEI" ;
           Valid padNumero(@fIngGui,15) .and. if(fSerAdu == "118",val(fIngGui) > 0,.T.)

  *-@18,20 Get fIngtar When lChange .And. !lIngreso Valid CalIngNeto() ;
    @18,18 Get fIngtar When &cChange .And. !lIngreso Valid CalIngNeto() ;
           Pict "999,999" Color C_Error
    @19,18 Get fIngemb In Ingemb When !lIngreso
    @20,18 Get fConhjo Pict "@!" When .F. Color C_INTENSO
    If cModoTrt == "1"
     *-SetKey(F7 , {|| PrnTickIng() } )
       SetKey(F9 , {|| PrnTickIng(.F.) } )
       SetKey(DEL, {|| DelIngreso() } )
       SetKey(F11, {|| If(!lFastOk,CmbOrden(),.T.) } )
     *-ShowTecla({"Esc", "Del", "F7","F9","F11"}, {"Salir", "Anula", "Imprime","PDF","Cmb Orden"})
       ShowTecla({"Esc", "Del", "F9","F11"}, {"Salir", "Anula", "PDF","Cmb Orden"})
       Clear Gets
       @0,85 Get cPad
       Read   ;   ShowTecla()
       SetKey(DEL, NIL)
     *-SetKey(F7 , NIL)
       SetKey(F9 , NIL)
       SetKey(F11, NIL)
    Else
       SetCursor( ON )   ;   Read   ;   SetCursor( OFF)
    EndIf
    If Lastkey() != ESC
       If cModoTrt == " " .And. fIngtpb > 0 .And. fIngtpb <= 9999999.99
          SaveIngreso()
          If !lIngreso .Or. Alltrim(fIngpla) == "VEI"
           *-PrnTickIng()
             PrnTickIng(.F.)
          EndIf
       ElseIf fIngtpb = 0
          Error("Peso de Balanza no ha sido leido")
       ElseIf fIngtpb > 9999999.99
          Error("Peso de Balanza incorrecto")
       EndIf
    EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkIngreso( fIngpla )
    Local lOkey := .T.

    If !ChkPlaca(@fIngpla)
       Return(.F.)
    EndIf
    fAuxbre:= ""

    DbSelect(M_INGRESOS,2)
    If !Empty(fIngpla)
       If Alltrim(fIngpla) == "VEI" .Or. DbSeek("I"+ fIngpla)
          lIngreso := .F.
          If Alltrim(fIngpla) == "VEI"
             fIngnum := GenCodigo("7", FALSE)
             fContrt := "VEI"
          Else
             fIngnum := Ingnum  ;  fIngtpb := Ingtpb  ;  fIngbre := Ingbre; fConit2:= Conite
             fIngcho := Ingcho  ;  fTarnum := Tarnum  ;  fSernum := Sernum; fIngGui:= IngGui
             fCntnum := Cntnum  ;  fCntnur := Cntnur  ;  fCnttre := Cnttre; fMerclb:= DarItem(M_MERCADERIA,1,fSernum+Conite,"Merclb")
             fConhjo := DarItem(M_CONOCIMIENTO,1,fSernum+Conite,"Conhjo")
             fConmdr := (M_CONOCIMIENTO)->Conmdr
             fConlin := (M_CONOCIMIENTO)->Conlin
             fContrt := DarItem(M_CONTENEDOR, 2,;
                        fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4), "Contrt")
             fCnttam := (M_CONTENEDOR)->Cnttam
             fCntiso := (M_CONTENEDOR)->Cntiso
             fPpimot := (M_CONTENEDOR)->Ppimot
             fOrdnum := Ordnum
             lFastOk := !Empty(fOrdnum)
             If !lFastOk
                fOrdnum:= DarItem(T_NUM3R4C1ON,4,SubS(fIngnum,3),"Ordnum")
             EndIf

             fVeichm := Veichm  ;  fVeichr := Veichr  ;  fMerblt := Merblt
             fMerdes := Merdes  ;  fInghin := Inghin  ;  fIngfre := Ingfre
             fIngfre_2:= Ingfre_2
             fIngdni := DarItem(T_BREVETES,1,"2"+fIngbre,"Emplic")
             fIngruc := DarItem(T_BREVETES,1,"1"+fIngpla,"Emplic")
             fIngtpt := (T_BREVETES)->Empdes
             fServje := DarItem(M_SERVICIO, 1, fSernum, "Servje")
             fSernav := (M_SERVICIO)->Sernav
             fSerlyd := (M_SERVICIO)->Serlyd
             fSeradu := (M_SERVICIO)->Seradu
             fNavdes := DarItem(TAB_GENERAL, 1, "03"+fSernav, "Grlids")
             @08,33 Say Left(fIngtpt,21) Color C_INTENSO
             @12,51 Say Left(fNavdes, 19)
          EndIf
       Else
          fIngpla:= PadR(Charrem('-',fIngpla),8)
          If !(PosAlpha(Rtrim(fIngpla)) > 0) .Or. !(PosAlpha(Rtrim(fIngpla),.T.) > 0)
             Error("Numero Placa "+Rtrim(fIngpla)+" no es valida, verifique")
             lOkey:= .F.
          EndIf
          If lOkey
             lIngreso := .T.; fIngnum := GenCodigo("7", FALSE)
             fIngruc := DarItem(T_BREVETES,1,"1"+fIngpla,"Emplic")
             fIngtpt := (T_BREVETES)->Empdes
             @08,33 Say Left(fIngtpt,21) Color C_INTENSO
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
Function ChkTickIng( fIngnum )
    Local lOkey := .T.

    fIngnum := Padl(Val(fIngnum),8,'0')
    DbSelect(M_INGRESOS,1)
    If DbSeek( fIngnum ) .And. Ingsit != "A"
       fIngpla := Ingpla  ;  fIngtar := Ingtar  ;  fIngtpn := Ingtpn
       fIngtpb := Ingtpb  ;  fIngbre := Ingbre  ;  fIngcho := Ingcho  ; fConit2:= Conite
       fTarnum := Tarnum  ;  fSernum := Sernum  ;  fCntnum := Cntnum  ; fIngGui:= IngGui
       fCntnur := Cntnur  ;  fCnttre := Cnttre  ;  fVeichm := Veichm  ; fMerclb:= DarItem(M_MERCADERIA,1,fSernum+Conite,"Merclb")
       fConhjo := DarItem(M_CONOCIMIENTO,1,fSernum+Conite,"Conhjo")
       fConmdr := (M_CONOCIMIENTO)->Conmdr
       fConlin := (M_CONOCIMIENTO)->Conlin
       fOrdnum := Ordnum
       lFastOk := !Empty(fOrdnum)
       If !lFastOk
          fOrdnum:= DarItem(T_NUM3R4C1ON,4,SubS(fIngnum,3),"Ordnum")
       EndIf

       fVeichr := Veichr  ;  fMerblt := Merblt  ;  fMerdes := Merdes
       fInghin := Inghin  ;  fInghsa := Inghsa  ;  fIngfre := Ingfre
       fIngfre_2:= Ingfre_2
       fIngdni := DarItem(T_BREVETES,1,"2"+fIngbre,"Emplic")
       fIngruc := DarItem(T_BREVETES,1,"1"+fIngpla,"Emplic")
       fIngtpt := (T_BREVETES)->Empdes
       fServje := DarItem(M_SERVICIO, 1, fSernum, "Servje")
       fSernav := (M_SERVICIO)->Sernav
       fSerlyd := (M_SERVICIO)->Serlyd
       fSeradu := (M_SERVICIO)->Seradu
       fNavdes := DarItem(TAB_GENERAL, 1, "03"+fSernav, "Grlids")
       If !Empty(fVeichm+fVeichr)
          fContrt := "VEI"
       ElseIf !Empty(fCntnum+fCntnur)
          fContrt := DarItem(M_CONTENEDOR, 2,;
                     fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4), "Contrt")
          fCnttam := (M_CONTENEDOR)->Cnttam
          fCntiso := (M_CONTENEDOR)->Cntiso
          fPpimot := (M_CONTENEDOR)->Ppimot
       EndIf

       @08,33 Say Left(fIngtpt,21) Color C_INTENSO
       @11,55 Say Left(fNavdes, 19)
       @18,55 Say Tran(fIngtpn, '9,999,999.99') Color C_Intenso
       cModoTrt:= "1"     ;  lIngreso:= .F.  // Consulta
    Else
       Error("Numero de Ticket no Existe")  ;  lOkey := .F.
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkCntVei( nGet )
    Local lOKey := .T., bSet := SetKey(F4, NIL)

    If nGet == 1
       If !Empty(fCntnum)
          DbSelect(M_CONTENEDOR, 2)
          If !DbSeek(fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4))
             Error("Numero de Contenedor no Existe")    ;  lOKey := .F.
          ElseIf Cntpre > 0
             Error("Contenedor ya ingreso al Terminal") ;  lOKey := .F.
          EndIf
          fCnttam := Cnttam  ;  fCnttpo := Cntclb  ;  fConit2:= fImpite := Conite
          fCntiso := Cntiso  ;  fPpimot := Ppimot
          fImplin := DarItem(M_CONOCIMIENTO,1,fSernum+fImpite, 'Conlin')
          fImpori := (M_CONOCIMIENTO)->Puecod
       EndIf
    Else
       If !Empty(fVeichm)
          DbSelect(M_VEHICULOS, 2)
          If !DbSeek(fSernum+fVeichm)
             Error("Numero de Chasis no Existe")      ;   lOKey := .F.
          ElseIf Veipre > 0
             Error("Vehiculo ya ingreso al Terminal") ;   lOKey := .F.
          EndIf
          fConit2:= Conite
       EndIf
    EndIf
    SetKey(F4, bSet)

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CalIngNeto()
     fIngtpn := fIngtpb - fIngtar - fCnttre
     @18,55 Say Tran(fIngtpn, '9,999,999.99') Color C_Intenso
Return( .T. )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkServIng( fSernum )
    Local lOkey:= .T.

    Select( M_SERVICIO )
    If DbSeek( fSernum )
       fServje:= Servje; fImpnav:= Sernav; fImpfud:= Serfud; fSerlyd:= Serlyd
       fSeradu:= Seradu
       fNavdes:= DarItem(TAB_GENERAL, 1, "03"+Sernav, "Grlids")
       @11,55 Say Left(fNavdes, 19)
     *-lChange:= Serloc == "N"
    Else
       Error("Numero de Servicio no existe")  ;  lOkey:= .F.
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function SaveIngreso()
    Local aCampo:= {"Placod","Emplic"}

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("¨ Grabar Informaci¢n ?", " Confirme ",;
                     { " Si ", " No "}, C_Tabla)
    If nAlt == 1
       cHoraAc := Left(Time(),2) + Subs(Time(),4,2)
       Select( M_INGRESOS )
       If lIngreso .Or. Alltrim(fIngpla) == "VEI"
          If RecordAdd()
             fInghin := fInghsa := cHoraAc
             fIngnum := GenCodigo("7", TRUE)
             fIngfre := fIngfre_2:= Date()
             Repl Ingnum With fIngnum, Ingfre With fIngfre,Ingpla With fIngpla
             Repl Ingtpb With fIngtpb, Ingbre With fIngbre,Ingcho With fIngcho
             Repl Tarnum With fTarnum, Sernum With fSernum,Cntnum With fCntnum
            *-----------------------------------------------------------------
           *-Repl Conite With If(fMerblt > 0,(M_MERCADERIA)->Conite, fConit2)
             Repl Conite With fConit2
            *-----------------------------------------------------------------
             Repl Cntnur With If(Empty(fCntnur),fCntnum,fCntnur)
            *-----------------------------------------------------------------
             Repl Cnttre With fCnttre, Veichm With fVeichm
             Repl Merblt With fMerblt, Merdes With fMerdes
            *-----------------------------------------------------------------
             Repl Veichr With If(Empty(fVeichr),fVeichm,fVeichr)
            *-----------------------------------------------------------------
             Repl Ingtar With fIngtar, Ingtpn With fIngtpn,Ingemb With fIngemb
             Repl Inghin With fInghin, IngGui With fIngGui
             Repl Ingfre_2 With If(Alltrim(fIngpla) == "VEI", fIngfre_2, Ctod(''))
             Repl Inghsa   With If(Alltrim(fIngpla) == "VEI", fInghsa, "")
             Repl Ingsit With If(Alltrim(fIngpla) == "VEI", "S", "I")
             Repl Ingmnl With If(lChange,"S","")
             Repl Imgflg With Flag(Imgflg)
             DbCommit()
             If Alltrim(fIngpla) == "VEI"
                UpdateTarja()
             EndIf

             xCntnum := If(Empty(fCntnur), fCntnum, fCntnur)
             If !Empty(xCntnum)
                DbSelect(H_CONTENEDOR, 2)
                lExiste := DbSeek( ACTIVO+xCntnum )
                If !lExiste .And. RecordAdd()
                   Repl Cntnum With xCntnum, Cnttam With fCnttam
                   Repl Cnttpo With fCnttpo, Impser With fSernum
                   Repl Impite With fImpite, Impnav With fImpnav
                   Repl Impfud With fImpfud, Implin With fImplin
                   Repl Impori With fImpori, Impfit With fIngfre
                   Repl Cntsit With ACTIVO , Imgflg With Flag(Imgflg)
                   Repl Imgflg With Flag(Imgflg)
                   DbCommit()
                EndIf
                SaveLigados()
             EndIf

             If !Existe(T_BREVETES,1,"1"+fIngpla)
              *-GrabaLic(fIngpla,fIngcho,fIngbre)
              *-fPlacia:= "X"; GrabaLic(fIngpla,"",fIngruc)
                fPlacia:= "X"; GrabaLic(fIngpla,fIngtpt,fIngruc)
             EndIf
             If !Existe(T_BREVETES,1,"2"+fIngbre)
              *-GrabaLic(fIngpla,fIngcho,fIngbre)
                fPlacia:= "Y"; GrabaLic(fIngbre,fIngcho,fIngdni)
             EndIf
          EndIf
       Else
          fInghsa := cHoraAc
          fIngfre_2:= Date()
          If RecordLock()
             Repl Ingtar With fIngtar, Ingtpn With fIngtpn
             Repl Ingemb With fIngemb, Inghsa With fInghsa, Ingsit With "S"
             Repl Ingmnl With If(Empty(Ingmnl),If(lChange,"S",""),Ingmnl)
             Repl Ingfre_2 With fIngfre_2
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); UpdateTarja()
          EndIf
       EndIf
       DbUnlockAll()  ;  DbCommitAll()

    EndIf
    ShowTecla()

Return( nAlt == 1 )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure UpdateTarja()
    Local fContrt, cSeekCnt

    If !Empty(fCntnum)
       cSeekCnt:= fSernum + Subs(fCntnum,5,7) + Subs(fCntnum,1,4)
       DbSelect(M_CONTENEDOR, 2)
       DbSeek(cSeekCnt); fContrt := Contrt
       If fContrt $ "FL FCL"      // 17.10.24
     *-If fContrt $ fCnttrt       // 17.10.24
          fTarite := "  1"    ;  nTaux1  := nTaux2 := nPesoM := 0
          fMertre := fCnttre  ;  fTarpes := fIngtpb - fIngtar
          DbEval({|| nPesoM += Cntpbm },,{|| fSernum+fCntnum==Sernum+Cntnum },,,.T.)

          DbSelect(M_TRATOS, 1)
          Select(M_CONTENEDOR)
          DbSeek(cSeekCnt)
          While fSernum+fCntnum == Sernum+Cntnum .and. !Eof()
             Conite1 := Conite  ;  Merite1 := Cntite  ;  Cntblt1 := Cntblt
           *-nValor1 := Round( (Cntpbm/nPesoM)*fTarpes, 3 )
             nValor1 := Int( (Cntpbm/nPesoM)*fTarpes )
             nValor2 := Int( (Cntpbm/nPesoM)*fMertre )
             If RecordLock()
                Repl Cntbre With 1      , Cntnur With If(Empty(fCntnur),fCntnum,fCntnur)
                Repl Cntpre With nValor1, Cnttre With nValor2
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
                Select( M_TARJAS )
                If RecordAdd() .and. fContrt == "FCL"   // 17.10.24
              *-If RecordAdd()                          // 17.10.24
                   Repl Sernum With fSernum, Conite With Conite1
                   Repl Contrt With fContrt, Merite With Merite1
                   Repl Tarite With fTarite, Tarfre With Date()
                   Repl Tarnum With fTarnum, Tarfta With Date()
                   Repl Tarpes With nValor1, Tarblt With 1
                   Repl Tarfst With "P"    , Tarclb With "CTN"
                   Repl Imgflg With Flag(Imgflg)
                   DbCommit(); DbUnlock()
                EndIf

                Select( M_TRATOS )
                If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
                   Repl Contcr With Contcr + 1
                   Repl Contpr With Contpr + nValor1
                   Repl Conttr With Conttr + nValor2
                   Repl Contbr With Contbr + Cntblt1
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
             Repl Cntpre With Cntpre + fTarpes - nTaux1
             Repl Cnttre With Cnttre + fMertre - nTaux2
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
             Select( M_TARJAS )
             If DbSeek( fSernum+Conite1+fContrt+Merite1+fTarite ) .and. RecordLock() .and. fContrt == "FCL" // 17.10.24
           *-If DbSeek( fSernum+Conite1+fContrt+Merite1+fTarite ) .and. RecordLock()                        // 17.10.24
                Repl Tarpes With Tarpes + fTarpes - nTaux1
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf

             Select( M_TRATOS )
             If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
                Repl Contpr With Contpr + fTarpes - nTaux1
                Repl Conttr With Conttr + fMertre - nTaux2
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
          EndIf
       EndIf
    ElseIf !Empty(fVeichm)
       DbSelect(M_VEHICULOS, 2)
       DbSeek( fSernum+fVeichm )  ;  fContrt := Contrt
       fConite := Conite  ;  nTpesoVei := nVei := 0
       fVeipre := fIngtpb - fIngtar
       fMerite := Veiite  ;  fTarite := Padl('1', 3)

       If RecordLock()
          Repl Veichr With If(Empty(fVeichr),fVeichm,fVeichr)
          Repl Veipre With fVeipre, Veibre With 1
          Repl Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()

          Select( M_TARJAS )
          If RecordAdd()
             Repl Sernum With fSernum, Conite With fConite
             Repl Contrt With fContrt, Merite With fMerite
             Repl Tarite With fTarite, Tarfre With Date()
             Repl Tarnum With fTarnum, Tarfta With Date()
             Repl Tarpes With fVeipre, Tarblt With 1
             Repl Tarfst With "P"    , Tarclb With "VEI"
             Repl Imgflg With Flag(Imgflg)
             DbCommit(); DbUnlock()
          EndIf

          DbSelect( M_TRATOS, 1)
          If DbSeek( fSernum+fConite+fContrt ) .And. RecordLock()
             Repl Contcr With Contcr+1, Contpr With Contpr+fVeipre
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf
       EndIf
    EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function DelIngreso()
    Local fEntsll, aCntsll_3, fCntsll_3, aEDI
    Local bSet := SetKey(DEL, NIL), fContrt, cSeekCnt

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("¨ Anular Ticket ?", " Confirme ",;
                     { " Si ", " No "}, C_Tabla, 2)
    If nAlt == 1
       Select( M_INGRESOS )
       If RecordLock()
          Repl Ingsit With "A" , Imgflg With Flag(Imgflg,.F.)

          DbSelect(T_LIGADOS,1)
          If DbSeek(fIngnum)
             While fIngnum == Ingnum .and. !eof()
                If Recordlock()
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbDelete(); DbUnlock()
                EndIf
                DbSkip()
             End
          EndIf
          Select( M_INGRESOS )

          If !Empty(fCntnum)
             cSeekCnt:= fSernum + Subs(fCntnum,5,7) + Subs(fCntnum,1,4)
             DbSelect(M_TRATOS, 1)
             DbSelect(M_CONTENEDOR, 2)
             DbSeek(cSeekCnt); fContrt := Contrt
           *-If fContrt $ fCnttrt
                While fSernum+fCntnum == Sernum+Cntnum .And. !Eof()
                   Conite1:= Conite  ;  Merite1 := Cntite; Cntbre1:= Cntbre
                   Cntblt1:= If(Cntbre > 0,Cntblt,0)     ; Cntpre1:= Cntpre
                   Cnttre1:= Cnttre
                   If RecordLock()
                      Repl Cntbre With 0, Cntnur With ""
                      Repl Cntpre With 0, Cnttre With 0
                      Repl Imgflg With Flag(Imgflg,.F.)
                      DbCommit(); DbUnlock()

                      Select( M_TARJAS )
                      DbSeek( fSernum+Conite1+fContrt+Merite1 )
                      If RecordLock() .and. fContrt == "FCL"   // 17.10.24
                    *-If RecordLock()                          // 17.10.24
                         Repl Imgflg With Flag(Imgflg,.F.)
                         DbCommit(); DbDelete() ; DbUnlock()
                      EndIf

                      Select( M_TRATOS )
                      If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
                         Repl Contcr With Contcr - Cntbre1
                         Repl Contpr With Contpr - Cntpre1
                         Repl Conttr With Conttr - Cnttre1
                         Repl Contbr With Contbr - Cntblt1
                         Repl Imgflg With Flag(Imgflg,.F.)
                         DbCommit(); DbUnlock()
                      EndIf
                   EndIf
                   Select( M_CONTENEDOR )
                   DbSkip()

                   getInfoTal(fSernum+conIte1+fContrt,"T","I")  // Generar JSON

                Enddo

                If fConlin == "MED" .and. !Empty(DarItem(M_INGRESOS,1,fIngnum,"Inglin"))
                   GenSll(M_CONTENEDOR,2,cSeekCnt,@fCntsll_3,@aCntsll_3,@fEntsll,"Cntsll_3")
                   aEDI:= {"34",fIngnum,"1",fServje,fSerlyd,fNavdes,;
                           fCntnum,fCntiso,"5",fConmdr,fIngnum,Dtos(fIngfre),fInghin,;
                           fIngtpb,aCntsll_3,fEntsll,;
                           fIngpla,fIngruc,fIngcho,fIngbre,13,"","",,"IPI"}
                   GenFileEDI(aEDI)
                EndIf

           *-EndIf
          ElseIf !Empty(fVeichm)
             DbSelect(M_VEHICULOS, 2)
             DbSeek( fSernum+fVeichm )
             fContrt := Contrt  ;  Conite1 := Conite ; Veibre1:= Veibre
             Merite1 := Veiite  ;  Veipre1 := Veipre
             If RecordLock()
                Repl Veichr With "", Veipre With 0, Veibre With 0
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()

                Select( M_TARJAS )
                DbSeek( fSernum+Conite1+fContrt+Merite1 )
                If RecordLock()
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbDelete(); DbUnlock()
                EndIf

                DbSelect( M_TRATOS, 1)
                If DbSeek( fSernum+Conite1+fContrt ) .And. RecordLock()
                   Repl Contcr With Contcr-Veibre1, Contpr With Contpr-Veipre1
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbUnlock()
                EndIf

                getInfoTal(fSernum+conIte1+fContrt,"T","I")  // Generar JSON

             EndIf
          EndIf
          DbUnlockAll()  ;  DbCommitAll()
          Clear Gets
       EndIf
    EndIf
    SetKey(DEL, bSet)

Return( nAlt == 1 )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CmbOrden()
 *-Local bSetF7, bSetDEL, bSetF11, bSetF9
   Local bSetDEL, bSetF11, bSetF9
   Local nSele, _Opc

   If cModoTrt == "1"
    *-bSetF7 := SetKey(F7 , NIL)  ;  bSetDEL:= SetKey(DEL, NIL)
      bSetDEL:= SetKey(DEL, NIL)
      bSetF11:= SetKey(F11, NIL)  ;  bSetF9 := SetKey(F9 , NIL)
   EndIf

   _Opc:= 0
   While !(_Opc > 0)
      _Opc:= Multibox("¨ Cambiar Orden "+Tran(fOrdnum,'@R 9999-999999')+" ?","Confirme",{" No "," Si "},C_TABLA)
   End
   If _Opc > 1
      nSele:= Sele()
      DbSelect(T_NUM3R4C1ON,4)
      If DbSeek(SubS(fIngnum,3)) .and. !(Val(Ordpol) > 0) .and. Recordlock()
         fOrdnum:= Str(Year(Date()),4)+GenCodigo("W",.T.)
         Repl Ordnum_2 With Ordnum
         Repl Ordpol_2 With Ordpol, Ordfnm_2 With Ordfnm
         Repl Ordpol With "", Ordfnm With Ctod('')
         Repl Ordnum With fOrdnum
         Repl Ordtik With ""
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      Multibox("El nuevo numero de orden es "+Tran(fOrdnum,'@R 9999-999999')," Aviso ",,C_TABLA)
      ShwFast()
      Select(nSele)
   EndIf

   If cModoTrt == "1"
    *-SetKey(F7 , bSetF7)   ;  SetKey(DEL, bSetDEL)
      SetKey(DEL, bSetDEL)
      SetKey(F11, bSetF11)  ;  SetKey(F9 , bSetF9)
   EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ShwFast()
   @08,55 Say If(lFastOk,"FAST OK",Spac( 7))+"  - "+fOrdnum Color "RG+/B"
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrnTickIng(lNoPDF)
    Local nSele:= Sele(), nReg:= Recno()
    Local n:= 0, aRuc:= Split(VAL_CDC,";")
    Local bSetDEL, bSetF11, bSetF9
    Local cFilePDF, cHtml:= "", c_Aux1, c_Aux2, oCntnur
    Local fEntsll, aCntsll_3, fCntsll_3, aEDI

    lNoPDF:= If(lNoPDF == NIL,.T.,lNoPDF)

    If cModoTrt == "1"
       bSetDEL:= SetKey(DEL, NIL)
       bSetF11:= SetKey(F11, NIL)  ;  bSetF9 := SetKey(F9 , NIL)
    EndIf
    cRuc:= aRuc[2]

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("Imprimir Ticket "+ fIngnum+If(!lNoPDF," a PDF",""), " Confirme ",;
                   { " Si ", " No "}, C_Tabla)
    ShowTecla()

    If nAlt == 1
       cHtml:= Memoread(PATH_PTL+"tiking_t.htm")

       cHtml:= StrTran(cHtml,"<#LOGO#>",PATH_PTL+"logoalm.jpg")
       cHtml:= StrTran(cHtml,"<#DS_EMPRESA#>",DS_EMPRESA)
       cHtml:= StrTran(cHtml,"<#INGNUM#>",fIngnum)
       cHtml:= StrTran(cHtml,"<#CD_RUC#>",cRuc)
       cHtml:= StrTran(cHtml,"<#INGFRE#>",Dtoc(fIngfre))
       cHtml:= StrTran(cHtml,"<#INGHIN#>",Tran(fInghin, '@R 99:99'))
       cHtml:= StrTran(cHtml,"<#INGTAR#>",Tran(fIngtar,'@R 999,999'))
       cHtml:= StrTran(cHtml,"<#CNTTRE#>",Tran(fCnttre,'@R 999,999'))
       cHtml:= StrTran(cHtml,"<#INGFRE2#>",Dtoc(fIngfre_2))
       cHtml:= StrTran(cHtml,"<#INGHSA#>",Tran(fInghsa, '@R 99:99'))
       cHtml:= StrTran(cHtml,"<#INGTPB#>",Tran(fIngtpb,'@R 999,999.999'))
       cHtml:= StrTran(cHtml,"<#INGTPN#>",Tran(fIngtpn,'@R 999,999.999'))

       cHtml:= StrTran(cHtml,"<#SERNUM#>",fSernum +'-'+fConit2)
       cHtml:= StrTran(cHtml,"<#INGPLA#>",fIngpla)
       cHtml:= StrTran(cHtml,"<#INGTPT#>",If(!Empty(fIngtpt)," - "+fIngtpt,"&nbsp"))
       cHtml:= StrTran(cHtml,"<#NAVDES#>",fNavdes)
       cHtml:= StrTran(cHtml,"<#SERVJE#>",fServje)
       cHtml:= StrTran(cHtml,"<#INGCHO#>",GetAscToChr(allTrim(fIngcho)))
       cHtml:= StrTran(cHtml,"<#INGBRE#>",fIngbre)
       cHtml:= StrTran(cHtml,"<#INGGUI#>",fInggui)
       If !Empty(fVeichm)
          c_Aux1:= "CHASIS:&nbsp"
          c_Aux2:= If(Empty(fVeichr),fVeichm,fVeichr)
       ElseIf !Empty(fCntnum)
          c_Aux1 := "CONTENEDOR:&nbsp"
          c_Aux2 := If(Empty(fCntnur),fCntnum,fCntnur)+"&nbsp&nbspTAM:&nbsp"+fCnttam+"&nbsp&nbspCOND:&nbsp"+fContrt
          oCntnur:= If(Empty(fCntnur),fCntnum,fCntnur)
       Else
          c_Aux1:= "&nbsp"
          c_Aux2:= "&nbsp"
       EndIf
       cHtml:= StrTran(cHtml,"<#C_VEICNT#>",c_Aux1)
       cHtml:= StrTran(cHtml,"<#VEICNT#>",c_Aux2)
       cHtml:= StrTran(cHtml,"<#TARNUM#>",fTarnum)
       cHtml:= StrTran(cHtml,"<#INGEMB#>",fIngemb)

       cHtml:= StrTran(cHtml,"<#MERBLT#>",Tran(fMerblt,'@R 999,999'))
       cHtml:= StrTran(cHtml,"<#MERDES#>",fMerdes+'&nbsp-&nbsp'+fMerclb)
       cHtml:= StrTran(cHtml,"<#BL#>",DarItem(M_CONOCIMIENTO,1,fSernum+fConit2,'Conhjo'))

     *-If fConlin == "MED" .and. fContrt $ "FL FCL.LCL" .and. Empty(DarItem(M_INGRESOS,1,fIngnum,"Inglin"))  // 17.10.24
       If fConlin == "MED" .and. !Empty(fCntnum) .and. Empty(DarItem(M_INGRESOS,1,fIngnum,"Inglin"))         // 17.10.24
          GenSll(M_CONTENEDOR,5,fSernum+Rtrim(oCntnur),@fCntsll_3,@aCntsll_3,@fEntsll,"Cntsll_3")
          aEDI:= {"34",fIngnum,"9",fServje,fSerlyd,fNavdes,;
                  oCntnur,fCntiso,"5",fConmdr,fIngnum,Dtos(fIngfre),fInghin,;
                  fIngtpb,aCntsll_3,fEntsll,;
                  fIngpla,fIngruc,fIngcho,fIngbre,13,M_INGRESOS,"Inglin",fConlin,"IPI"}
          GenFileEDI(aEDI)
       EndIf

       cFilePDF:= "It"+fIngnum
       xGrabaHtm(cFileHtm,cFilePDF,cHtml)

       nn:= LF_Fcreate(PATH_XLS+cFilePDF+".pd0")
       Fclose(nn)

       Select(nSele)
       DbGoto(nReg)

       getInfoTal(fSernum+fConit2+fContrt,"T","I")  // Generar JSON

    EndIf

    If cModoTrt == "1"
       SetKey(DEL, bSetDEL)
       SetKey(F11, bSetF11)  ;  SetKey(F9 , bSetF9)
    EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure AsignePeso()
    Local bSet:= SetKey(F8 , NIL)

    If Len(GetList) > 2 .And. cModotrt != "1"
       If (lIngreso .Or. Alltrim(fIngpla) == "VEI")
          fIngtpb := LeeBalanza()
          GetList[13]:Display()
       Else
          fIngtar := LeeBalanza()
          GetList[16]:Display()
       EndIf
    EndIf
    r := CalIngNeto()
    SetKey(F8 , bSet)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkLic(fIngcho,fIngdni,fIngbre)
   Local lReturn:= .T., bBlock:= Setkey(F4,NIL), fAuxcho:= fIngcho
   Local fAuxdni:= fIngdni

   fIngcho:= DarItem(T_BREVETES,1,"2"+fIngbre,"Empdes")
   fIngdni:= (T_BREVETES)->Emplic
   If Empty(fIngcho)
      If Len(allTrim(fIngbre)) < 9
         lReturn:= .F.
      Else
         If fAuxbre == fIngbre
            fIngcho:= fAuxcho
            fIngdni:= fAuxdni
         EndIf
      EndIf
   EndIf

   Setkey(F4,bBlock)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GrabaLic(fIngpla,fIngcho,fIngbre)
   Select(T_BREVETES)
   If Recordadd()
      Repl Placia with fPlacia, Placod with fIngpla
      Repl Empdes with fIngcho, Emplic with fIngbre
      Repl Imgflg with Flag(Imgflg)
      DbCommit(); DbUnlock()
   EndIf
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkPlaca(fIngpla)
   Local lReturn:= .T., nn:= 0

   If allTrim(fIngpla) <> "VEI"
      For nn:= 1 To Len(fIngpla)
          nAsc:= Asc(SubS(fIngpla,nn,1))
          If (nAsc > 47 .and. nAsc < 58) .Or. (nAsc > 64 .and. nAsc < 91)
             // Validacion ok
          Else
             fIngpla:= StrTran(fIngpla,Chr(nAsc),"",,1)
             fIngpla+= Spac(1)
          EndIF
      Next

      If !Empty(fIngpla) .and. len(allTrim(fIngpla)) < 6
         lReturn:= .F.
      EndIf

   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkNom(fIngbre)
   fAuxbre:= fIngbre
Return(.T.)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CheckSTO()
   Local nSele:= Sele(), bSet:= SetKey(F4,NIL), lReturn:= .T.

   DbSelect(M_MERCADERIA,1)
   If !DbSeek(fSernum+(M_CONOCIMIENTO)->Conite+'STO')
      Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
      lReturn:= .F.
   Else
      fMerclb:= Merclb; fConhjo:= (M_CONOCIMIENTO)->Conhjo
      fConmdr := (M_CONOCIMIENTO)->Conmdr
      fConlin := (M_CONOCIMIENTO)->Conlin
      fConit2:= Conite
   EndIf
   SetKey(F4,bSet)
   Select(nSele)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PesoManual(cBuscar,fUlkvig)
   Local nSele:= Sele()

   lChange:= .F.
   DbSelect(T_PESO_MANUAL,1)
   If EndSeek(cBuscar)
      If fUlkvig <= Ulkvig
         lChange:= .T.
      EndIf
   EndIf
   Select(nSele)

Return(lChange)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure SaveLigados()
   Local cSeekCnt:= fSernum + Subs(fCntnum,5,7) + Subs(fCntnum,1,4)
   Local fConite, nSele:= Sele()

   DbSelect(M_CONTENEDOR, 2)
   DbSeek(cSeekCnt)
   While fSernum+fCntnum == Sernum+Cntnum .and. !Eof()
 *-While cSeekCnt == Sernum+Subs(Cntnum,5,7) + Subs(Cntnum,1,4) .and. !eof()
      fConite:= Conite
      If fConite <> fConit2 .and. !Existe(T_LIGADOS,2,fSernum+fConite) .and. (T_LIGADOS)->(Recordadd())
         Repl (T_LIGADOS)->Ingnum With fIngnum, (T_LIGADOS)->Sernum With fSernum
         Repl (T_LIGADOS)->Conite With fConite, (T_LIGADOS)->Imgflg With Flag(Imgflg)
         (T_LIGADOS)->(DbCommit()); (T_LIGADOS)->(DbUnlock())
      EndIf
      DbSkip()
   End
   Select(nSele)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PptInv()
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno(), bSet := SetKey(F4, NIL)
   Local bFunct := { |x, y| CtrPpInv(x, y) }, cBuscar:= "1"
   Local bFiltro:= { || cBuscar == If(!Empty(Ppinum),"1","0") }
   Local aCampos:= {"If(Ppinum == NOPROCESADO,If(allTrim(Cntubi) == '8','SUNAT',Spac( 6)),Ppinum)+' '+Cntnur+' '+Cnttam+' '+"+;
                    "DarItem(M_TARJAS,1,Sernum+Conite+Contrt+Cntite,'Tarnum')+' '+"+;
                    "Sernum+Conite+' '+ViewNave()+' '+If(Empty(Ppiobs),Spac(15),Left(Ppiobs,15))"}
   Local nGoto2:= (DICC_DATOS)->(Recno())
   Local bSetF8:= SetKey(F8,NIL)

   DbSelect(M_CONTENEDOR,6)
   Window(07,01,22,78," Papeletas de Inventario ")
   Showtecla({"Esc","Ins","Enter","Del","F2","F7"},{"Salir","A¤ade","Edita","Borra","Gen PpI","Imprime"})
   @08,03 Say "F.Ing ¯"
   @09,03 Say "F.Inv ¯"
   @08,20 Say "Nave     ¯"
   @09,20 Say "BL Hijo  ¯"
   @10,01 Say "Ã"+Repl("Ä",76)+"´" Color C_INTENSO
   @11,02 Say "PpInve  Contenedor Tm  Tarja   Servicio        Nave             Obs" Color C_INTENSO
   Keyb Chr(31)
   Browsing(12,02,21,77,aCampos,,bFunct,""," ",cBuscar,bFiltro)
   Window(); Showtecla()

   Select(DICC_DATOS)
   DbGoto(nGoto2)

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)
   SetKey(F4, bSet)
   SetKey(F8, bSetF8)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CtrPpInv(nMod,oObj)
   Local nKey:= Lastkey(), nReturn:= 1, nGoto, nIndi, cBuscar

   If Chr(nKey) $ Chr(ARROW_DOW)+Chr(ARROW_UPP)+Chr(PGUP)+Chr(PGDN)+;
                  Chr(19)+Chr(30)+Chr(31)+Chr(65)
      @08,11 Say DarItem(M_INGRESOS,6,Sernum+Cntnur,"Dtoc(Ingfre)")
      @09,11 Say Ppifre Color C_INTENSO
      @08,31 Say Daritem(TAB_GENERAL,1,'03'+Daritem(M_SERVICIO,1,Sernum,'Sernav'),'Grlids')
      @09,31 Say DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conhjo")
      @08,60 Say Spac(18)
    *-If !Empty(Ppisit)
      If Left(Ppisit,1) == "A"
         @08,60 Say "ANULADO "+DarItem2(DICC_USUARIOS,1,Right(Ppisit,1),"Usunom") Color C_INTENSO
      EndIf
   ElseIf nKey == INSERT
      nReturn:= If(MttoPpInv(),2,nReturn)
      Keyb Chr(19)
 *-ElseIf nKey == ENTER .and. !Empty(Cntnur) .and. Empty(Ppinum)
   ElseIf nKey == ENTER .and. !Empty(Cntnur)
      nReturn:= If(MttoPpInv(.F.),2,nReturn)
      Keyb Chr(19)
 *-ElseIf nKey == DEL .and. !Empty(Cntnur) .and. Empty(Ppisit)
   ElseIf nKey == DEL .and. !Empty(Cntnur) .and. Left(Ppisit,1) <> "A"
      nIndi:= IndexOrd(); nGoto:= Recno(); cBuscar:= Sernum+Cntnur
      If Ppinum <> NOPROCESADO
         If CD_USUARIO $ CD_USUPPI
            If Multibox("¨ Anular Papeleta de Inventario # "+Ppinum+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
               DbSetOrder(5)
               DbSeek(cBuscar)
               While cBuscar == Sernum+Cntnur .and. !eof()
                  If Recordlock()
                     Repl Cntubi With ""
                     Repl Ppisit With "A"+CD_USUARIO
                     Repl Imgflg With Flag(Imgflg,.F.)
                     DbCommit(); DbUnlock()
                  EndIf
                  DbSkip()
               End
               DbSetOrder(nIndi)
               DbGoto(nGoto)
            EndIf
         Else
            Error("Ud. no esta autorizado a Anular Papeletas de Inventario")
         EndIf
         Keyb Chr(19)
      Else
         DbSetOrder(5)
         DbSeek(cBuscar)
         While cBuscar == Sernum+Cntnur .and. !eof()
            If Recordlock()
               Repl Ppinum With "", Ppiobs With ""
               Repl Ppimot With "", Cntubi With ""
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
            DbSkip()
         End
         DbSetOrder(nIndi)
         DbGoto(nGoto)
         Keyb Chr(31)
      EndIf
      nReturn:= 2
 *-ElseIf nKey == F2 .and. allTrim(Cntubi) <> "8" .and. !Empty(Cntnur) .and. Multibox("¨ Generar Papeleta(s) de Inventario ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
   ElseIf nKey == F2 .and. !Empty(Cntnur) .and. Multibox("¨ Generar Papeleta(s) de Inventario ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
      nReturn:= uChoicePrn()
    *-nReturn:= GenPpi()
      Keyb Chr(19)
   ElseIf nKey == F7 .and. !Empty(Cntnur)
      nReturn:= xPrnPpi()
      Keyb Chr(19)
   ElseIf nKey == ESC
       If Multibox("¨ Salir de Papeletas de Inventario ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
          nReturn:= 0
       EndIf
       Keyb Chr(19)
   EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ViewNave()
Return(Daritem(TAB_GENERAL,1,'03'+Daritem(M_SERVICIO,1,Sernum,'Sernav'), 'Left(Grlids,20)'))

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure MttoPpInv(lAdd)
   Local nSele:= Sele()
   Local Getlist:= {}, lReturn:= .F., nGoto:= Recno(), nIndi:= IndexOrd()
   Local fSernum, fCntnur, fPpiobs, fCntubi, cTitulo, fCntsll_2
   Local aCntsll_2, fEntsll, q, qq:= 1, aBuscar:= {}, oBuscar

   lAdd   := If(lAdd == NIL,.T.,lAdd)
   cTitulo:= If(lAdd,"A¤adi","Edita")+"r Item"

   fSernum  := If(lAdd,Spac( 6),Sernum)
   fCntnur  := If(lAdd,Spac(11),Cntnur)
   fCntubi  := If(lAdd,Spac( 3),Ppimot)
   fCntsll_2:= If(lAdd,Spac(95),Cntsll_2)
   fEntsll  := If(lAdd,Spac(12),Entsll)

   fPpiobs_1:= If(lAdd,Spac(30),If(!Empty(SubS(Ppiobs, 1,30)),SubS(Ppiobs, 1,30),Spac(30)))
   fPpiobs_2:= If(lAdd,Spac(30),If(!Empty(SubS(Ppiobs,31,30)),SubS(Ppiobs,31,30),Spac(30)))
   fPpiobs_3:= If(lAdd,Spac(30),If(!Empty(SubS(Ppiobs,61,30)),SubS(Ppiobs,61,30),Spac(30)))
   fPpiobs_4:= If(lAdd,Spac(30),If(!Empty(SubS(Ppiobs,91,30)),SubS(Ppiobs,91,30),Spac(30)))

   For q:= 1 To 6
     &("fEntsl"+Str(q,1)):= SubS(fEntsll,qq,2); qq+= 2
   Next

   Window(11,17,22,63,cTitulo)
   Showtecla({"Esc"},{"Salir"})
   @13,19 Say "Servicio   ¯" Get fSernum In Sernum Show 22;
                             View Sernum+' '+DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
                             ' V: '+ Servje +' '+ Dtoc(Serflg)+' '+Sernma+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,10)');
                             Ret Sernum Alias M_SERVICIO When lAdd Valid ValPpinum(@fSernum) .and. Existe(M_SERVICIO,1,fSernum)
   @14,19 Say "Contenedor ¯" Get fCntnur In Cntnur When lAdd Valid ChkCntPpi(fSernum,fCntnur)
   @15,19 Say "Situacion  ¯" Get fCntubi Pict "@!" When AddActas(@fCntubi)
   @16,19 Say "Precinto(s)¯" Get fCntsll_2 In Cntslx When GenSll(M_CONTENEDOR,5,fSernum+fCntnur,@fCntsll_2,@aCntsll_2,@fEntsll,"Cntsll_3",.T.);
                             Valid !Empty(fCntsll_2) .and. GetSll(fCntsll_2,@aCntsll_2)
   @17,19 Say "Entidad(es)¯"

      *- Entidad que coloca Precinto
   @17, 32 Get fEntsl1 In Auxent Ret Grlicd When !Empty(fCntsll_2) .and. Len(aCntsll_2) > 0
   @17, 34 Get fEntsl2 In Auxent Ret Grlicd When !Empty(fEntsl1) .and. Len(aCntsll_2) > 1;
           Valid Existe(TAB_GENERAL,1,"88"+fEntsl2)
   @17, 36 Get fEntsl3 In Auxent Ret Grlicd When !Empty(fEntsl2) .and. Len(aCntsll_2) > 2;
           Valid Existe(TAB_GENERAL,1,"88"+fEntsl3)
   @17, 38 Get fEntsl4 In Auxent Ret Grlicd When !Empty(fEntsl3) .and. Len(aCntsll_2) > 3;
           Valid Existe(TAB_GENERAL,1,"88"+fEntsl4)
   @17, 40 Get fEntsl5 In Auxent Ret Grlicd When !Empty(fEntsl4) .and. Len(aCntsll_2) > 4;
           Valid Existe(TAB_GENERAL,1,"88"+fEntsl5)
   @17, 42 Get fEntsl6 In Auxent Ret Grlicd When !Empty(fEntsl5) .and. Len(aCntsll_2) > 5;
           Valid Existe(TAB_GENERAL,1,"88"+fEntsl6)

   @18,19 Say "Observac.  ¯" Get fPpiobs_1 Pict "@!"
   @19,32 Get fPpiobs_2 Pict "@!"
   @20,32 Get fPpiobs_3 Pict "@!"
   @21,32 Get fPpiobs_4 Pict "@!"
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      fEntsll:= ""
      For q:= 1 To 6
          fEntsll+= &("fEntsl"+Str(q,1))
      Next

      If ChkSll(aCntsll_2, fEntsll) .and.;
         Multibox("¨ Asociar "+allTrim(Str(Len(aCntsll_2)))+" precinto(s) a "+fCntnur+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
         GetGoto(M_INGRESOS)

         DbSelect(M_CONTENEDOR,5)
         lReturn:= DbSeek(fSernum+fCntnur)
         While fSernum+fCntnur == Sernum+Cntnur .and. !eof()
            If Recordlock()
               If lAdd
                  Repl Ppinum With NOPROCESADO
               EndIf
               Repl Cntubi With fCntubi, Ppimot With fCntubi
               Repl Cntsll_2 With fCntsll_2, Entsll With fEntsll
               Repl Ppiobs With fPpiobs_1+fPpiobs_2+fPpiobs_3+fPpiobs_4
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()

               If !(aScan(aBuscar,Cntiso+fSernum+fCntnur) > 0) .and.;
                  DarItem(M_INGRESOS,6,fSernum+fCntnur,"Inglin") == "MED" .and. ChkMotPpi(fCntubi)
                  aadd(aBuscar,Cntiso+fSernum+fCntnur)
               EndIf

            EndIf
            DbSkip()
         End
         DbSelect(M_CONTENEDOR,nIndi)

         If Len(aBuscar) > 0
            DbSelect(M_INGRESOS,6)
            For q:= 1 To Len(aBuscar)
                oBuscar:= SubS(aBuscar[q],5)
                DbSeek(oBuscar)

                fServje:= DarItem(M_SERVICIO,1,Sernum,"Servje")
                fSerlyd:= (M_SERVICIO)->Serlyd
                fSeradu:= (M_SERVICIO)->Seradu
                fSernav:= (M_SERVICIO)->Sernav
                fNavdes:= DarItem(TAB_GENERAL, 1, "03"+fSernav, "Grlids")
                fConhjo:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conhjo")
                fConmdr:= (M_CONOCIMIENTO)->Conmdr
                fConlin:= (M_CONOCIMIENTO)->Conlin
                fIngruc:= DarItem(T_BREVETES,1,"1"+Ingpla,"Emplic")

                GenSll(M_CONTENEDOR,5,oBuscar,@fCntsll_2,@aCntsll_2,@fEntsll,"Cntsll_3")
                aEDI:= {"34",Ingnum,"5",fServje,fSerlyd,fNavdes,;
                        Cntnur,Left(aBuscar[q],4),"5",fConmdr,Ingnum,Dtos(Ingfre),Inghin,;
                        Ingtpb,aCntsll_2,fEntsll,;
                        Ingpla,fIngruc,Ingcho,Ingbre,13,"","","","IPI"}
                GenFileEDI(aEDI)
            Next
            ClearVars()
         EndIf

         GetGoto()
      EndIf
   EndIf

   Select(nSele)
   DbGoto(nGoto)

   Window(); Showtecla()

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkCntPpi(fSernum,fCntnur)
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local lReturn:= .T.

   DbSelect(M_CONTENEDOR,5)
   If DbSeek(fSernum+fCntnur)
      If Ppinum == NOPROCESADO
         Error("Contenedor "+fCntnur+" ya fue ingresado"); lReturn:= .F.
      ElseIf !Empty(Ppinum)
         Error("Contenedor "+fCntnur+" ya tiene Papeleta de Inventario "+Ppinum); lReturn:= .F.
      Else
         nGoto:= Recno()
      EndIf
   Else
      Error("Contenedor "+fCntnur+" no pertenece a servicio "+fSernum+", verifique"); lReturn:= .F.
   EndIf
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GenPpi()
   Local cFiltro, nSele:= Sele(), nGoto:= Recno(), aPpinum:= {}, cCodigo
   Local cBuscar:= "11", n:= 0, nReturn:= 2, jPpinum:= "999999", lPrimero, aCodigo:= {}

   Mensaje("Escpere un momento por favor"," Procesando ",C_ACCION)
   DbSelect(M_CONTENEDOR,6)
   DbSeek(cBuscar)
   While cBuscar == If(!Empty(Ppinum),"1","0")+If(Ppinum == jPpinum,"1","2") .and. !eof()
      cFiltro:= jPpinum+Sernum+Cntnur; lPrimero:= .F.
      While cFiltro == Ppinum+Sernum+Cntnur .and. !eof()
         If allTrim(Cntubi) <> "8"
            If !lPrimero
               cCodigo:= GenCodigo("Y", TRUE); lPrimero:= .T.
               aadd(aCodigo,cCodigo)
            EndIf
            aadd(aPpinum,cCodigo+";"+Dtos(N_Date())+";"+Str(Recno(),5))
         EndIf
         DbSkip()
      End
   End

   For n:= 1 To Len(aPpinum)
       aCampos:= Split(aPpinum[n],";")
       DbGoto(Val(aCampos[3]))
       If Recordlock()
          Repl Ppinum With aCampos[1]
          Repl Ppifre With Stod(aCampos[2])
          Repl Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()
       EndIf
   Next

   Mensaje()
   If Len(aCodigo) > 0
      If Multibox("¨ Se genero "+ allTrim(Str(Len(aCodigo),6))+" papeleta(s), desea imprimirla(s) ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
         For n:= 1 To Len(aCodigo)
             PrnPpi(aCodigo[n])
         Next
      EndIf
   Else
      Error("No hay Contenedores pendientes, verifique")
   EndIf
   Select(nSele)
   DbGoto(nGoto)

Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure xPrnPpi()
   Local Getlist:= {}, nReturn:= 1
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno(), n1:= n2:= n:= 0
   Local fPpinum_1:= fPpinum_2:= Ppinum

   fSendto:= "3"
   Window(10,23,16,56," Imprimir Papeletas ")
   Showtecla({"Esc"},{"Salir"})
   @12,26 Say "Enviar a     ¯" Get fSendto IN Sendt3 Show 10
   @13,26 Say "PpI. Inicial ¯" Get fPpinum_1 Pict "@K 999999" Valid Existe(M_CONTENEDOR,6,"12"+PadL(Val(fPpinum_1),6,"0")) .and. ValPpinum(@fPpinum_1)
   @14,26 Say "PpI. Final   ¯" Get fPpinum_2 Pict "@K 999999" Valid Existe(M_CONTENEDOR,6,"12"+PadL(Val(fPpinum_2),6,"0")) .and. ValPpinum(@fPpinum_2) .and. fPpinum_2 >= fPpinum_1
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC .and. Multibox("¨ Imprimir "+fPpinum_1+" - "+fPpinum_2+" ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
      n1:= Val(fPpinum_1); n2:= Val(fPpinum_2)
      For n:= n1 To n2
          PrnPpi(PadL(n,6,"0"))
      Next
   EndIf
   Window(); Showtecla()
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ValPpinum(c)
   c:= PadL(Val(c),6,"0")
Return(.T.)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Prnppi(fPpinum)
   Local cBuscar:= "12", n:= 0, nGoto, nIndi, cBuscar_2

   Mensaje("Escpere un momento por favor"," Procesando ",C_ACCION)
   DbSelect(M_CONTENEDOR,6)
   DbSeek(cBuscar+fPpinum)
   Print_On(cFileTxt:= Filetmp())
   For n:= 1 To 2-If(fSendto == "3",1,0)
       ?? Chr(ESC) + Chr(67) + Chr(33)
       ?? PadR(DS_EMPRESA,40)+PadL("Callao "+Fecha(Ppifre),40); ?
       ? Typelet(L_NEGRITA)+PadC("PAPELETA DE INVENTARIO "+fPpinum,80)+Typelet(L_NEGRITA,.F.)
       *-If !Empty(Ppisit)
         If Left(Ppisit,1) == "A"
            ?; ? TypeLet(L_NEGRITA)+"ANULADA POR "+DarItem2(DICC_USUARIOS,1,Right(Ppisit,1),"Usunom")+TypeLet(L_NEGRITA,.F.)
         Else
            If Recordlock()
               Repl Ppisit With If(Empty(Ppisit),Chr(0),Chr(Asc(Left(Ppisit,1))+1))
               DbCommit(); DbUnlock()
            EndIf
            If Asc(Left(Ppisit,1)) > 0
               ?; ? " R E I M P R E S I O N  # "+allTrim(Str(Asc(Left(Ppisit,1)),5))
            EndIf
         EndIf
       ?

       nGoto:= Recno(); nIndi:= IndexOrd()
       cBuscar_2:= Sernum+Cntnur; aActinv:= {}
       DbSetOrder(5)
       DbSeek(cBuscar_2)
       While cBuscar_2 == Sernum+Cntnur .and. !eof()
          _cItem:= Conite+";"+DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conmdr")+";"
          _cItem+= (M_CONOCIMIENTO)->Conhjo
          aadd(aActinv,_cItem)
          DbSkip()
       End
       DbSetOrder(nIndi); DbGoto(nGoto)

       uConite:= uConmdr:= uConhjo:= ""
       _aValue:= {"uConite","uConmdr","uConhjo"}

       For _j:= 1 To Len(aActinv)
           _aCampo:= Split(aActinv[_j],";")
           For _x:= 1 To Len(_aCampo)
               _cValue:= &(_aValue[_x])
               If !Empty(_cValue)
                  _cValue+= ","
               EndIf
               _cValue+= allTrim(_aCampo[_x])
               &(_aValue[_x]):= _cValue
           Next
       Next

       ? "Manifiesto : "+DarItem(M_SERVICIO,1,Sernum,"Sernma")
       ? "Servicio   : "+Sernum+"-"+uConite
       ? "Nave       : "+Daritem(TAB_GENERAL,1,'03'+Daritem(M_SERVICIO,1,Sernum,'Sernav'),'Grlids')
       ?? "Llegada : "+(M_SERVICIO)->(Dtoc(Serflg))

       ? "BL Madre   : "+uConmdr
       ? "BL Hijo    : "+uConhjo

       ? "Contenedor : "+Typelet(L_NEGRITA)+Cntnur+Typelet(L_NEGRITA,.F.)
       ? "F.Ingreso  : "+DarItem(M_INGRESOS,6,Sernum+Cntnur,"Dtoc(Ingfre)")
       ? "Tarja      : "+DarItem(M_TARJAS,1,Sernum+Conite+Contrt+Cntite,'Tarnum')
       ? "Motivo Inv : "

       uCad:= allTrim(Ppimot)
       For u:= 1 To Len(uCad)
           ?? Spac(If(u>1,14,0))+DarItem(TAB_GENERAL,1,"63"+SubS(uCad,u,1),"Grlids"); ?
       Next
       ? "Precinto(s): "+allTrim(Cntsll_2)
       ? "Entidad(es): "+Tran(Entsll,"@R !!.!!.!!.!!.!!.!!")
       ? "Observac.  : "
       For u:= 1 To MlCount(Ppiobs,60)
           ?? Spac(If(u>1,14,0))+Memoline(Ppiobs,60,u); ?
       Next
       ?; ?; ?
       ? PadC(Repl("-",20),40)+Spac(10)+PadC(Repl("-",20),40)
       ? PadC("BALANZA",40)+Spac(10)+PadC("ADMINISTRACION",40)
       Eject
   Next
   ?? Chr(ESC) + "@"
   Print_Off()
   Mensaje()

   If fSendto == "3"
      cFilePDF:= Filetmp2('txt',PATH_XLS)
      FileCopy(cFileTxt,PATH_XLS+cFilePDF)
      uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
      FClose(uF)
   Else
      PrintFile(cFileTxt,1)
   EndIf
   Ferase(cFileTxt)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure BuildTarnum()
   fTarnum:= "9"+SubS(fIngnum,3)
   @17,43 Say fTarnum Color "I"
   Keyb Chr(13)
Return(.T.)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure uChoicePrn()
   Local GetList:= {}, nReturn:= 1

   fSendto:= "3"
   Window(11,23,15,56," Generar Papeleta ")
   Showtecla({"Esc"},{"Salir"})
   @13,26 Say "Enviar a     " Get fSendto IN Sendt3 Show 10
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      nReturn:= GenPpi()
   EndIf
   Window(); Showtecla()

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure xGrabaHtm(cFileHtm,cVolname,cHtml)
   Print_On( cFileHtm )
   ?? cHtml
   Print_Off()
   LF_Ferase(PATH_XLS+cVolname+".htm")
   LF_Frename(cFileHtm,PATH_XLS+cVolname+".htm")
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
*-Procedure GetGoto(cFile)
*-   Local nIndi, nGoto
*-   Local nLen:= Len(aGoto)
*-   Static aGoto:= {}
*-
*-   If !(PCount() > 0)
*-      (aGoto[nLen,1])->(DbSetOrder(aGoto[nLen,2]))
*-      (aGoto[nLen,1])->(DbGoto(aGoto[nLen,3]))
*-      aSize(aGoto, nLen-1)
*-   Else
*-      nIndi:= (cFile)->(IndexOrd())
*-      nGoto:= (cFile)->(Recno())
*-      aadd(aGoto,{cFile,nIndi,nGoto})
*-   EndIf
*-
*-Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GenSll(cFile,nIndi,cBuscar,fCntsll_x,aCntsll_x,fEntsll_x,cReturn,lFillEnt)
   Local nSele:= Sele()
   Local q, qq:= 1

   lFillEnt:= If(lFillEnt == NIL,.F.,lFillEnt)

   GetGoto(cFile)
   fCntsll_x:= DarItem(cFile,nIndi,cBuscar,cReturn)
   If Empty(fCntsll_x)
      fCntsll_x:= (cFile)->Cntsll_2
      If Empty(fCntsll_x)
         fCntsll_x:= (cFile)->Cntsll
      EndIf
   EndIf
   fCntsll_x:= allTrim(fCntsll_x)

   aCntsll_x:= Split(fCntsll_x,"/")
   If !(Len(aCntsll_x) > 0)
      aadd(aCntsll_x,fCntsll_x)
   EndIf

   fEntsll_x:= (cFile)->Entsll_3
   If Empty(fEntsll_x)
      fEntsll_x:= (cFile)->Entsll
   EndIf
   GetGoto()
   Select(nSele)

   If lFillEnt
      fCntsll_x+= Spac(95-Len(fCntsll_x))
      For q:= 1 To 6
        &("fEntsl"+Str(q,1)):= SubS(fEntsll_x,qq,2); qq+= 2
      Next
   EndIf

Return(.T.)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ClearVars()
   fIngpla := fIngnum := Space(08)  ;  fSernum := Space(6); fConit2:= Spac( 3); fConmdr:= Spac(25); fConlin:= "   "
   fCntnum := fCntnur := Space(11)  ;  fInghin := fInghsa := Space(4); fMerclb:= Spac( 3); fConhjo:= Spac(25)
   fVeichm := fVeichr := Space(18)  ;  fIngfre := fIngfre_2:= Date() ; fOrdnum:= Spac(10); lFastOk:= .F.
   fMerdes := Spac(30);  fIngcho := Space(35); fContrt := Space(3)   ; fCnttam:= Space(2); fCntiso:= Spac( 4); fPpimot:= ""
   fIngtpb := fIngtar := fCnttre := fMerblt := fIngtpn := 0  ;  cModoTrt:= " "
   fTarnum := Space(7);  fIngbre := Space(10)   ;  fIngemb := Space(25); fIngtpt:= Spac(35)
   fIngGui := Space(15);  fPlacia := "X"        ;  fIngdni := fIngruc := Spac(11)
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ChkMotPpi(fCntubi)
   Local aMot:= {"1","2","6","7"}
   Local q, lReturn:= .F.

   For q:= 1 To Len(aMot)
       If aMot[q] $ allTrim(fCntubi)
          lReturn:= .T.; Exit
       EndIf
   Next

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetRazonSoc(cFile,cRUC)
   Local uF, cName, nT:= 9, nE:= 0

   uF:= LF_FCreate(PATH_API+cFile)
   FClose(uF); Inkey(1)

   cName:= cRUC+".txt"

   Mensaje("Espere un momento por favor", " Mensaje ",C_ACCION)
   While !(GetLonFile(PATH_TA+"API\"+cName) > 0) .and. nE <= nT
      Inkey(1); nE+= 1
   End
   Mensaje()

   @08,33 Say Spac(21)
   If !(nE > nT)
      fIngtpt:= allTrim(LF_Memoread(PATH_TA+"API\"+cName))
      @08,33 Say Left(fIngtpt,21) Color C_INTENSO
      LF_FErase(PATH_TA+"API\"+cName)
   EndIf

Return(.T.)
