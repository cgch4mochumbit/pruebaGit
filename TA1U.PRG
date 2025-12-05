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
Procedure Ta1u
   Priva lContinuar:= .T., fOrdnum, fOrdpol, fC0nenv
   Priva fSeragm, fSernum, fSernav, fServje, fSeretd, fSernma, ffConite
   Priva fSeradu, fSerori, fSerbkg, fPuecod, fServia, fSeradu_2, ffPernum, ffDamnum, fDamcnl
   Priva lConsulta:= (CD_USUARIO $ CD_CONSULTA), lAnulada, lRoleo
 *-Priva aFiles := { M_EXP_SERVICIO, M_DAMS_EXP    , M_DAMS_IND_EXP, M_DAMS_ING_EXP , M_TIKEXP_REG,;
   Priva aFiles := { M_EXP_SERVICIO, M_DAMS_EXP    , M_DAMS_ING_EXP, M_TIKEXP_REG   ,;
                     M_PERMISOS_EXP, D_PERMISOS_EXP, M_CTN_EXP     , M_TIKEXP_ING   , T_PUERTOS   , T_DESPACHADOR,;
                     T_AGENTES     , T_DOCUMENTOS  , TAB_GENERAL   , T_NUMERA_EXP   , T_AGENCIAS  , M_CLIENTES}
   Priva lNewMani:= .T., cGet:= " ", nMertpn, nMertbl

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf
   (M_TIKEXP_ING)->(DbSetFilter( {|| Ingsit <> "A"}, "Ingsit <> 'A'" ))

   SetKey(F3, {|| _LookValue(5,3,50,"0","Sernum")})
   ShowTecla({"Esc","F3"}, {"Salir","Buscar x"})
   Window(04,01,22,78, " Control de Manifiestos Exportacion ",,FALSE)
   @05,03 Say "Servicio    ¯"; @05,51 Say "Aduana ¯"
   @06,03 Say "Nave        ¯"; @06,51 Say "Viaje  ¯"
   @07,03 Say "Booking     ¯"; @07,51 Say "F.Emb. ¯"
   @08,03 Say "Ag.Maritimo ¯"; @08,51 Say "Manif. ¯"
   @09,03 Say "Ope Portua. ¯"; @09,51 Say "Pto D. ¯"
   @10,03 Say "Orden       ¯" + Space(14)+"DUA ¯"+Spac(14)+"Numer ¯"+Spac(10)+"Tipo ¯"

   @11, 01 Say "Ã"+Padc(" DAMs ",76,"Ä")+"´" Color C_INTENSO
   @12, 02 To 21, 77 Color C_INTENSO
   @13, 04 Say "Ite   Numero de DAM       Consignatario         Agente        Canal    S" Color C_INTENSO
   cScreen1:= SaveScreen(05,02,21,78)

   While lContinuar
      RestScreen(05,02,21,78,cScreen1)
      fSernum := Space(6)
      @05,17 Get fSernum In S3rnum View Sernum+ ' '+;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,12)')+;
             ' B: '+ SubS(Serbkg,5) +' '+ Dtoc(Seretd)+' '+Right(Sernma,10)+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,7)');
             Ret Sernum Alias M_EXP_SERVICIOS Valid _ChkServicio( @fSernum )
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         @05, 17 Say fSernum Color If(lRoleo,"6+/B",C_INTENSO)
         GetTa1u01()
         If lNewMani .And. Lastkey() <> ESC .and. !lConsulta
            nAlt := MultiBox("¨ Crear servicio ?", " Confirme ",;
                            {" Si ", " No "}, C_Tabla)

            DbSelect(M_EXP_SERVICIO, 1)
            If nAlt == 1 .And. RecordAdd()
               fSernum := GenCodigo("0", TRUE)
               Repl Sernum With fSernum, Sernav With fSernav, Servje With fServje
               Repl Serbkg With fSerbkg, Seretd With fSeretd, Sernma With fServia+fSeradu_2+fSernma
               Repl Seradu With fSeradu, Seragm With fSeragm, Imgflg With Flag(Imgflg)
               Repl Serfre With Date() , Serori With fSerori, Puecod With fPuecod
               Repl Audpak With Packet()
               DbCommit()  ;  DbUnlock()
               ProcTa1u()
            Endif
         ElseIf Lastkey() <> ESC
            ProcTa1u()
         EndIf
      Else
         lContinuar := FALSE
      EndIf
   Enddo

   (M_TIKEXP_ING)->(DbClearFilter())
   Aclose( aFiles )  ;  Window()  ;  ShowTecla()
   SetKey(F3,NIL)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa1u()
   Priva cAuxLine := Space(3), cAuxPuer := Space(6)

   aView1 := {"Conite+' '+Tran(Damnum,'@R 999-9999-99-999999')+' '+"+;
              "DarItem(M_CLIENTES,1,Clicod,'Left(Clides,20)')+' '+"+;
              "DarItem(T_AGENCIAS,1,Agecod,'Left(Agedes,15)')+' '+"+;
              "DarItem('Tsi002',1,'75'+Damcnl,'Left(Grlids,10)')+' '+Damsit"}

   DbSelect(M_DAMS_EXP,1)
 *-ShowTecla({"Esc","Ins","Enter","Del","Tab","F8","F10","F11"},{"Salir","A¤ade","Edita","Anula","Tickets","Cabe","Roleo","Cmb Ord"})
   ShowTecla({"Esc","Ins","Enter","Del","Tab","F8","F10"},{"Salir","A¤ade","Edita","Anula","Tickets","Cabe","Roleo"})
   bFunct  := { |x, y| CtrTa1u(x, y) }
   bFiltro := { || fSernum == Sernum }
   bSet  := SetKey(F3,"")
   Browsing(14,04,20,75, aView1,, bFunct,"","", fSernum, bFiltro)
   SetKey(F3,bSet)
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa1u(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1, fConfex

   If Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(19) + Chr( 4)
      ffConhjo:= allTrim(Damnum)
      cCond1 := "Conenv $ '4010.4011' .and. !Empty(Ordpol) .and. Empty(Confcs)"
      fOrdnum:= fOrdpol:= fC0nenv:= ""; f0rdfnm:= Ctod("")

      nnSele:= Sele()
      DbSelect(T_NUMERA_EXP,5)
      Set Filter TO &cCond1
      If EndSeek(fSernum+ffConhjo)
         fOrdnum:= Ordnum
         fOrdpol:= Ordpol
         f0rdfnm:= Ordfnm
         fC0nenv:= Conenv
      EndIf
      Set Filter TO
      Select(nnSele)

      @10,17 Say Tran(fOrdnum,'@R 9999-999999') Color C_INTENSO
      @10,36 Say Tran(fOrdpol,'@R 9999-999999') Color C_INTENSO
      @10,57 Say Dtoc(f0rdfnm) Color C_INTENSO
      @10,73 Say fC0nenv Color C_INTENSO
      //
   ElseIf nKey == INSERT .And. !lConsulta .and. !lRoleo
      lAnulada:= .F.
      If Ta1uDams()
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Else
         Keyb Chr(19)
      Endif
   ElseIf nKey == ENTER
      lAnulada:= Damsit == "A"
      If !Empty(Conite)
         Ta1uDams(.F.)
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == DEL .and. Damsit <> "A" .and. !(fC0nenv $ "4010.4011") .and. !lConsulta .and. !lRoleo
      If !Empty(Conite) .And. !lConsulta
         ffPernum:= DarItem(D_PERMISOS,2,Sernum+Conite,"Pernum")
         ffDamnum:= Damnum
         nResult:= If(_DeleteDam(),2,nResult)
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == TAB
      ffPernum:= DarItem(D_PERMISOS,2,Sernum+Conite,"Pernum")
      ffDamnum:= Damnum; ffConite:= Conite
      If !Empty(ffConite)
         Ta1uTikIng()
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
 *-ElseIf nKey == F11 .and. !Empty(fOrdnum) .and. !lConsulta .and. !lRoleo
 *-   _Opc:= 0
 *-   While !(_Opc > 0)
 *-      _Opc:= Multibox("¨ Cambiar Orden "+Tran(fOrdnum,'@R 9999-999999')+" ?","Confirme",{" No "," Si "},C_TABLA)
 *-   End
 *-   If _Opc > 1
 *-      nSele:= Sele()
 *-      fOrdnew:= GenCodigo("W",.T.)
 *-      DbSelect(T_NUMERA_EXP,2)
 *-      While DbSeek(fOrdnum) .and. Recordlock()
 *-         If !Empty(Ordpol)
 *-            Repl Ordnum_2 With Ordnum
 *-            Repl Ordpol_2 With Ordpol, Ordfnm_2 With Ordfnm
 *-            Repl Ordpol With "", Ordfnm With Ctod('')
 *-         EndIf
 *-         Repl Ordnum With Str(Year(Date()),4)+fOrdnew
 *-         If Right(T_NUMERA_EXP,1) == "5"
 *-            Repl Ordtik With ""
 *-         EndIf
 *-         Repl Imgflg With Flag(Imgflg,.F.)
 *-         DbCommit(); DbUnlock()
 *-      End
 *-      Multibox("El nuevo numero de orden es "+Tran(Str(Year(Date()),4)+fOrdnew,'@R 9999-999999')," Aviso ",,C_TABLA)
 *-      Select(nSele)
 *-   EndIf
 *-   Keyb Chr(19)
 *-ElseIf nKey == F8 .and. !lConsulta .and. !lRoleo
   ElseIf nKey == F8 .and. !lConsulta
      GetTa1u01()
      If Lastkey() <> ESC
         Select(M_EXP_SERVICIO)
         If RecordLock()
            Repl Sernav With fSernav, Servje With fServje, Seretd With fSeretd
            Repl Serbkg With fSerbkg, Sernma With fServia+fSeradu_2+fSernma, Seradu With fSeradu
            Repl Seragm With fSeragm, Puecod With fPuecod
            Repl Serori With fSerori, Imgflg With Flag(Imgflg,.F.)
            Repl Audpak With Packet()
            DbCommit()  ;  DbUnlock()
         EndIf
         Select(M_DAMS_EXP)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F10 .and. !lConsulta .and. !lRoleo
      nSele:= Sele()
      Select(M_EXP_SERVICIO)
      If MultiBox("¨ Aplicar Roleo a Nave ?", " Confirme ",;
                 {" No ", " Si "}, C_TABLA) > 1 .and. RecordLock()
         Repl Imgflg With Flag(Imgflg,.F.)
         Repl Audpak With Packet(), Serrna With "S"
         DbCommit(); DbUnlock(); lRoleo:= .T.
         Keyb fSernum; nResult:= 0
      Else
         Keyb Chr(19)
      EndIf
      Select(nSele)
   ElseIf nKey == ESC
      nAlt := MultiBox("¨ Salir de Manifiesto ?", " Confirme ",;
                        {" Si ", " No "}, C_TABLA)
      If nAlt == 1
         nResult := 0
      EndIf
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetTa1u01()

   ShowTecla({"Esc"}, {"Salir"})
   @05,60 Get fSeradu In Seradu Show 13 When _WhenCab()
   @06,17 Get fSernav In Sernav Show When _WhenCab()
   @06,60 Get fServje In Servje When _WhenCab()
   @07,17 Get fSerbkg In Serbkg When _WhenCab()
   @07,60 Get fSeretd In Serfud When _WhenCab()
   @08,17 Get fSeragm In Ageco2 Show 27 Key If(fSernav=="VTE","3","2") Ret Agecod When _WhenCab()
   @08,60 Get fServia In S3rv14 When _WhenCab()
   @08,61 Say "-" Color "I"
   @08,62 Get fSeradu_2 In Seradu When _WhenCab()
   @08,65 Say "-" Color "I"
   @08,66 Get fSernma In Sernma When _WhenCab();
          Valid Val(Left(fSernma,4)) == Year(date())     .Or.;
                Val(Left(fSernma,4)) == Year(date()) - 1 .Or.;
                Val(Left(fSernma,4)) == Year(date()) + 1 .Or. Empty(fSernma)
   @09,17 Get fSerori In Serori Show 30
   @09,60 Get fPuecod In Puecod Show 10
   SetCursor(ON); Read; SetCursor(OFF)
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function _ChkServicio( fSernum )
    Local lOkey:= .T.

    If Empty( fSernum )
       lNewMani := .T.
       fSernav := Space(03); fServje:= Space(10); fSerbkg:= Spac(20)
       fSeragm := Space(04); fSeretd:= Ctod("") ; fPuecod:= Spac( 6)
       fSernma := Space(10); fSernum:= GenCodigo("0", .F.); lRoleo:= .F.
       fServia := "1"      ; fSeradu:= fSeradu_2:= "118"   ; fSerori := " "
    Else
       fSernum := Padl(Val(fSernum),6,'0')
       DbSelect(M_EXP_SERVICIO, 1)
       If DbSeek( fSernum )
          fSernav:= Sernav; fServje:= Servje; fSerbkg:= Serbkg
          fSeretd:= Seretd; fSerori:= Serori; fPuecod:= Puecod
          fSeradu:= Seradu; fSeragm:= Seragm; lRoleo := Serrna == "S"
          fServia:= SubS(Sernma,1,1); fSeradu_2:= SubS(Sernma,2,3)
          fSernma:= SubS(Sernma,5)
          lNewMani := .F.  ; Clear Type      ; Keyb Chr( PGDN )
       Else
          Error("Numero de Servicio no existe")  ;  lOkey:= .F.
       EndIf
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function _ChkDamnum()
    Local lOkey:= .T., nReg := Recno()

    DbSelect(M_DAMS_EXP, 4)
    If DbSeek( " "+fSernum+fDamnum )
       Error("DAM ya fue ingresada, verifique");  lOkey:= .F.
    Endif
    DbGoto( nReg )
    DbSelect( M_DAMS_EXP, 1)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _DeleteDam()
    Local lExito:= .T., fConite:= Conite, nArea:= Select()
    Local fDamnum:= Damnum, fCntnum, fMerclb

    If !Empty(Damsit)
       Error("DAM tiene canal asignado, verifique"); lExito:= .F.
    ElseIf Empty(ffPernum)
       If Damsit <> "A"
          MultiBox("! Al eliminar la DAM todo su detalle se perdera !",;
                   " Advertencia ", {" Ok "}, C_ERROR)
          nAlt:= MultiBox("¨ Eliminar DAM " + Tran(fDamnum,'@R 999-9999-99-999999')+ " ?",;
                          " Confirme ", {" No ", " Si "}, C_TABLA)

        *-If Str(nAlt,1) == "2" .And. RecordLock() .And.;
                        *-(M_DAMS_IND_EXP)->( FileLock() ) .and.;

          If Str(nAlt,1) == "2" .And. RecordLock() .And.;
                          (M_DAMS_ING_EXP)->( FileLock() ) .and.;
                          (M_CTN_EXP     )->( FileLock() )

             Repl Damsit With "A", Audpak With Packet()
             Repl Imgflg With Flag(Imgflg,.F.)

             *------------- Quitando indicadores --------------*
           *-DbSelect(M_DAMS_IND_EXP, 1)
           *-DbSeek( fSernum+fConite )
           *-While fSernum+fConite == Sernum+Conite .And. !Eof()
           *-   Repl Imgflg With Flag(Imgflg,.F.)
           *-   DbDelete()  ;  DbSkip()
           *-Enddo

             *---------- Quitando tickets de ingreso ----------*
             DbSelect(M_DAMS_ING_EXP, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)

                *----- Quitando CTN sino esta para embarque ------*
                fMerclb:= Merclb; fCntnum:= Cntnum
                If fMerclb == "CTN"
                   If !Existe(M_PERMISOS_EXP,2,fSernum+fCntnum)
                      DbSelect(M_CTN_EXP,1)
                      If DbSeek(fSernum+"0"+fCntnum)
                         Repl Imgflg With Flag(Imgflg,.F.)
                         DbDelete()
                      EndIf
                   EndIf
                EndIf

                Select(M_DAMS_ING_EXP)
                DbDelete(); DbSkip()
             Enddo
             DbCommitAll()  ;  DbUnlockAll()
          EndIf
       EndIf
    Else
       Error("DAM "+Tran(ffDamnum,'@R 999-9999-99-999999')+" ha sido seleccionada "+;
             "para embarque en Permiso "+ffPernum+", verifique"); lExito:= .F.
    EndIf
    Select(nArea)

Return(lExito)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _WhenCab()

   If lConsulta
      KBDEMULATE(Chr(13))
   EndIf

Return(.T.)

*-Static Procedure Quiebra(oError)  // 18-08-24

*-   Break oError                   // 18-08-24

*-Return                            // 18-08-24

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1uDams(lNuevo)
   Local fClicod, fAgedsp, fDamfai, fDamhai, fDamope, fDamnem
   Local lReturn:= .F.
   Priva fDamnum, fAgecod
   Priva ccCondi:= "SubS(fDamnum,8,2) $ '40.41.48'"

   lNuevo := If(lNuevo == NIL,.T.,lNuevo)

   fClicod:= If(lNuevo,Spac( 6),Clicod)
   fAgecod:= If(lNuevo,Spac( 4),Agecod)
   fAgedsp:= If(lNuevo,Spac( 4),Agedsp)
   fDamnum:= If(lNuevo,Spac(15),Damnum)
   fDamcnl:= If(lNuevo,Spac( 1),Damcnl)
   fDamfai:= If(lNuevo,Ctod(''),Damfai)
   fDamhai:= If(lNuevo,Spac( 4),Damhai)
   fDamope:= If(lNuevo,Spac( 2),Damope)
   fDamnem:= If(lNuevo,       0,Damnem)
   fConite:= If(lNuevo,(M_EXP_SERVICIOS)->Sercrr+1,Val(Conite))
   nMertpn:= Mertpn
   nMertbl:= Mertbl

   Window(09,10,19,69," DAM - "+Str(fConite,4)+If(lAnulada," - Anulada",""))
   Showtecla({"Esc"},{"Salir"})

   @11,12 Say "Consignatario ¯" Get fClicod In Clicod Show 25
   @12,12 Say "DAM ¯" Get fDamnum In F4cp0l
   @12,37 Get fDamcnl In Conenv Show 7 Valid Empty(fDamcnl) .Or. Existe(TAB_GENERAL,1,"75"+fDamcnl)
   @12,47 Say "N.Emb ¯" Get fDamnem Pict "@K 99" When &ccCondi
   @12,58 Say "OpAso ¯" Get fDamope In Damope When &ccCondi
   @13,12 Say "Se informa de DAM a DT:" Color C_INTENSO
 *-@14,12 Say "Fecha y Hora  ¯" Get fDamfai In Serfud When &ccCondi Valid !Empty(fDamfai)
   @14,12 Say "Fecha y Hora  ¯" Get fDamfai In Serfud When &ccCondi
   @14,37 Get fDamhai Pict "@R 99:99" When &ccCondi Valid !Empty(fDamhai) .Or. Lastkey() == ARROW_UPP
   @15,12 Say "Ag.Aduana RCE ¯" Get fAgecod In Agecod Show 15 Valid Existe(T_AGENCIAS,1,fAgecod) .Or. Empty(fAgecod)
   @16,12 Say "Auxi Despacho ¯" Get fAgedsp In Facdsp Key "1"+fAgecod Ret Tracod Show 25 When !Empty(fAgecod) Valid ChkDesp(fAgedsp)
   @17,12 Say "Total Peso N. ¯"
   @17,28 Say Tran(nMertpn,"@R 9,999,999.999") Color C_INTENSO
   @17,44 Say "Total Bultos ¯"
   @17,59 Say Tran(nMertbl,"@R 9,999,999") Color C_INTENSO
   If !lConsulta .and. !lAnulada .and. !lRoleo
      SetCursor(ON); Read; SetCursor(OFF)
      If LastKey() <> ESC
         If If(lNuevo,Recordadd(),Recordlock())
            If lNuevo
               Select(M_EXP_SERVICIO)
               If Recordlock()
                  Repl Sercrr With fConite
                  DbCommit(); DbUnlock()
               EndIf
               Select(M_DAMS_EXP)
               Repl Sernum With fSernum, Conite With Str(fConite,3)
            EndIf
            Repl Damnum With fDamnum , Clicod With fClicod, Damcnl With fDamcnl
            Repl Agecod With fAgecod , Agedsp With fAgedsp
            Repl Damfai With fDamfai , Damhai With fDamhai
            Repl Damope With fDamope , Damnem With fDamnem
            Repl Audpak With Packet(), Imgflg With Flag(Imgflg,lNuevo)
            DbCommit(); DbUnlock(); lReturn:= .T.
            Pdf2Box("tex")
         EndIf
      EndIf
   Else
      Clear Gets
      @0,85 Get cGet
      Read
      Pdf2Box("tex")
   EndIf

   Window(); Showtecla()

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1uTikIng()
   Local lReturn:= .T., nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local bFunct, bFiltro, aView2

   Window(04,01,22,12,"Tik Ing.",,.F.)
   Window(04,12,22,79," DAM - "+Tran(Damnum,'@R 999-9999-99-999999'),,.F.)
   Showtecla({"Esc","Ins","Enter","Del"},{"Salir","A¤ade","Edita","Borra"})

   @04,12 Say "Â" Color C_INTENSO
   @22,12 Say "Á" Color C_INTENSO

   @06,14 Say "Ticket Ing ¯"
   @07,14 Say "Peso Neto  ¯"
   @06,41 Say "Trato  ¯"
   @06,55 Say "Guia T. ¯"
   @07,41 Say "Bultos ¯"
   @08,14 Say "Mercaderia:" Color "6+/B"
   @14,14 Say "Contenedor:" Color "6+/B"
   @15,14 Say "Numero ¯"
   @15,36 Say "Tam ¯"
   @15,49 Say "Condi ¯"
   @15,67 Say "Tipo ¯"
   @16,14 Say "Tara ¯"
   @17,14 Say "Precintos                        Condic Entidad      Cambio"

   nMertpn:= Mertpn
   nMertbl:= Mertbl

   DbSelect(M_DAMS_ING_EXP,1)
   bFunct  := { |x, y| CtrTikIng(x, y) }
   bFiltro := { || fSernum+ffConite == Sernum+Conite }
   aView2  := {"' '+Ingnum+' '"}; Keyb Chr(19)
   Browsing(05,02,21,11, aView2,, bFunct,"","", fSernum+ffConite, bFiltro)
   Window(); Window(); Showtecla()
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

   If Recordlock()
      Repl Mertpn With nMertpn, Mertbl With nMertbl
      Repl Merclb With DarItem(M_DAMS_ING_EXP,1,fSernum+ffConite,"Merclb")
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()
   EndIf

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTikIng(nModo, oObj)
   Local nKey:= Lastkey(), nResult:= 1, fConfex

   If Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(19)
      @06,27 Say Ingnum Color C_INTENSO
      @06,50 Say Merclb Color C_INTENSO
      @06,65 Say DarItem(M_TIKEXP_ING,1,Ingnum,"Tran(Inggui,'@R XXXX-99999999')") Color C_INTENSO
      @07,27 Say Tran(Merpes,'@R 9,999,999.999') Color C_INTENSO
      @07,50 Say Tran(Merbul,'@R 999,999') Color C_INTENSO
      @07,62 Say (M_TIKEXP_ING)->(Dtoc(Ingfre))+" - "+Tran((M_TIKEXP_ING)->Inghin,'@R 99:99') Color C_INTENSO
      @09,14 Say SubS(Merdes,  1,52) Color C_INTENSO
      @10,14 Say SubS(Merdes, 53,52) Color C_INTENSO
      @11,14 Say SubS(Merdes,105,52) Color C_INTENSO
      @12,14 Say SubS(Merdes,157,52) Color C_INTENSO
      @13,14 Say SubS(Merdes,209) Color C_INTENSO
      @15,23 Say Tran(Cntnum,'@R XXXX-!!!!!!!') Color C_INTENSO
      @15,42 Say DarItem(M_CTN_EXP,1,fSernum+"0"+Cntnum,"Cnttam") Color C_INTENSO
      @15,44 Say "-" Color C_INTENSO
      @15,45 Say (M_CTN_EXP)->Cnttam_2 Color C_INTENSO
      @15,57 Say (M_CTN_EXP)->Cntcnd Color C_INTENSO
      @15,59 Say DarItem(TAB_GENERAL,1,"SI"+(M_CTN_EXP)->Cntcnd,"Left(Grlids,7)")
      @15,74 Say (M_CTN_EXP)->Cntclb Color C_INTENSO
      @16,23 Say Tran((M_CTN_EXP)->Cnttre,'@R 9,999') Color C_INTENSO
      @18,14 Say SubS((M_CTN_EXP)->Cntsll,  1,32) Color C_INTENSO
      @19,14 Say SubS((M_CTN_EXP)->Cntsll, 33,32) Color C_INTENSO
      @20,14 Say SubS((M_CTN_EXP)->Cntsll, 65) Color C_INTENSO
      @18,47 Say (M_CTN_EXP)->Cntslr Color C_INTENSO
      @18,54 Say (M_CTN_EXP)->Entsll Color C_INTENSO
      @18,67 Say (M_CTN_EXP)->Cntcmb Color C_INTENSO
   ElseIf nKey == INSERT .and. !lConsulta .and. !lRoleo
      If AddTikIng()
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Else
         Keyb Chr(19)
      Endif
   ElseIf nKey == ENTER .and. !Empty(Ingnum) .and. !lConsulta
      nResult:= If(AddTikIng(.F.),2,nResult)
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(Ingnum) .and. !lConsulta .and. !lRoleo
      nResult:= If(DelTikIng(),2,nResult)
      If fSernum+ffConite <> Sernum+Conite
         oObj:Refreshall(); oObj:Gotop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC
      nAlt := MultiBox("¨ Salir de Tickets de Ingreso ?", " Confirme ",;
                        {" Si ", " No "}, C_TABLA)
      If nAlt == 1
         nResult := 0
      EndIf
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure AddTikIng(lNuevo)
   Local nSele:= Sele(), lReturn:= .F.
   Local fAuxpes, fAuxbul

   lNuevo := If(lNuevo == NIL,.T.,lNuevo)
   fIngnum:= fAuxing:= If(lNuevo,Spac( 8),Ingnum)
   fAuxpes:= fMerpes:= If(lNuevo,   0.000,Merpes)
   fAuxbul:= fMerbul:= If(lNuevo,       0,Merbul)
   fMerclb:= If(lNuevo,Spac( 3),Merclb)
   fCntnum:= If(lNuevo,Spac(11),Cntnum)
   fVeinum:= If(lNuevo,Spac(18),Veinum)
   fMerde1:= If(lNuevo,Spac(52),SubS(Merdes,  1,52))
   fMerde2:= If(lNuevo,Spac(52),SubS(Merdes, 53,52))
   fMerde3:= If(lNuevo,Spac(52),SubS(Merdes,105,52))
   fMerde4:= If(lNuevo,Spac(52),SubS(Merdes,157,52))
   fMerde5:= If(lNuevo,Spac(52),SubS(Merdes,209))
   fCntsll1:= fCntsll2:= fCntsll3:= Spac(32)
   fCntslr1:= fCntslr2:= fCntslr3:= fCntslr4:= fCntslr5:= fCntslr6:= " "
   fCntcmb1:= fCntcmb2:= fCntcmb3:= fCntcmb4:= fCntcmb5:= fCntcmb6:= "  "
   fEntsll1:= fEntsll2:= fEntsll3:= fEntsll4:= fEntsll5:= fEntsll6:= "  "

   If !lRoleo
      nMertpn -= fMerpes
      nMertbl -= fMerbul
   EndIf

   If lNuevo
      fCnttam_2:= fCntcnd:= " "; fCntclb:= fCnttam := "  "; fCnttre:= 0
   Else
      DbSelect(M_CTN_EXP,1)
      DbSeek(fSernum+"0"+fCntnum)
      fCnttam_2:= Cnttam_2; fCntcnd:= Cntcnd; fCntclb:= Cntclb; fCnttam:= Cnttam; fCnttre:= Cnttre
      fCntslr  := Cntslr  ; fCntsll:= Cntsll; fCntcmb:= Cntcmb; fEntsll:= Entsll; qq:= 1; qqq:= 1

      For q:= 1 To 6
          &("fCntslr"+Str(q,1)):= SubS(fCntslr,q ,1)
          &("fEntsll"+Str(q,1)):= SubS(fEntsll,qq,2)
          &("fCntcmb"+Str(q,1)):= SubS(fCntcmb,qq,2) ; qq+= 2
          &("fCntsll"+Str(q,1)):= SubS(fCntsll,qqq,32); qqq+= 32
      Next
      Select(nSele)
   EndIf

   @06,27 Get fIngnum In Ingnum When lNuevo Valid ChkTikIng(@fIngnum)
 *-@07,27 Get fMerpes Pict "@R 9,999,999.999" Valid fMerpes > 0
   @07,27 Get fMerpes Pict "@R 9,999,999.999" Valid If(SubS(ffDamnum,8,2) <> "01",fMerpes > 0,fMerpes >= 0)
   @07,50 Get fMerbul In Rettar Valid If(SubS(ffDamnum,8,2) <> "01",fMerbul > 0,fMerbul >= 0)
   @09,14 Get fMerde1 Pict "@!" Valid !Empty(fMerde1)
   @10,14 Get fMerde2 Pict "@!" When !Empty(fMerde1)
   @11,14 Get fMerde3 Pict "@!" When !Empty(fMerde2)
   @12,14 Get fMerde4 Pict "@!" When !Empty(fMerde3)
   @13,14 Get fMerde5 Pict "@!" When !Empty(fMerde4)
   @15,45 Get fCnttam_2 In Cntt4m Key "SG"+fCnttam Ret SubS(Grlicd,3,1) When fMerclb == "CTN";
          Valid Existe(TAB_GENERAL,1,"SG"+fCnttam) .Or. Empty(fCnttam_2)
   @15,57 Get fCntcnd In Cntcnd Show 7 When fMerclb == "CTN" .and. !Empty(fCnttam_2)
   @15,74 Get fCntclb In Cntclb  When fMerclb == "CTN" .and. !Empty(fCnttam_2)
   @18,14 Get fCntsll1 Pict "@!" When fMerclb == "CTN" .and. !Empty(fCnttam_2) Valid !Empty(fCntsll1) .Or. Lastkey() == ARROW_UPP
   @19,14 Get fCntsll2 Pict "@!" When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @20,14 Get fCntsll3 Pict "@!" When !Empty(fCntsll2) .and. !Empty(fCnttam_2)

   *- Condicion de Precintos
   @18,47 Get fCntslr1 In Auxslr Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @18,48 Get fCntslr2 In Auxslr Ret Grlicd When !Empty(fCntslr1);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr2) .Or. Empty(fCntslr2)
   @18,49 Get fCntslr3 In Auxslr Ret Grlicd When !Empty(fCntslr2);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr3) .Or. Empty(fCntslr3)
   @18,50 Get fCntslr4 In Auxslr Ret Grlicd When !Empty(fCntslr3);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr4) .Or. Empty(fCntslr4)
   @18,51 Get fCntslr5 In Auxslr Ret Grlicd When !Empty(fCntslr4);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr5) .Or. Empty(fCntslr5)
   @18,52 Get fCntslr6 In Auxslr Ret Grlicd When !Empty(fCntslr5);
          Valid Existe(TAB_GENERAL,1,"66"+fCntslr6) .Or. Empty(fCntslr6)

   *- Entidad que coloca Precinto
   @18,54 Get fEntsll1 In Auxent Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @18,56 Get fEntsll2 In Auxent Ret Grlicd When !Empty(fEntsll1);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll2) .Or. Empty(fEntsll2)
   @18,58 Get fEntsll3 In Auxent Ret Grlicd When !Empty(fEntsll2);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll3) .Or. Empty(fEntsll3)
   @18,60 Get fEntsll4 In Auxent Ret Grlicd When !Empty(fEntsll3);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll4) .Or. Empty(fEntsll4)
   @18,62 Get fEntsll5 In Auxent Ret Grlicd When !Empty(fEntsll4);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll5) .Or. Empty(fEntsll5)
   @18,64 Get fEntsll6 In Auxent Ret Grlicd When !Empty(fEntsll5);
          Valid Existe(TAB_GENERAL,1,"88"+fEntsll6) .Or. Empty(fEntsll6)

   *- Motivos de cambio de Precinto
   @18,67 Get fCntcmb1 In Auxslc Ret Grlicd When !Empty(fCntsll1) .and. !Empty(fCnttam_2)
   @18,69 Get fCntcmb2 In Auxslc Ret Grlicd When !Empty(fCntcmb1);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb2) .Or. Empty(fCntcmb2)
   @18,71 Get fCntcmb3 In Auxslc Ret Grlicd When !Empty(fCntcmb2);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb3) .Or. Empty(fCntcmb3)
   @18,73 Get fCntcmb4 In Auxslc Ret Grlicd When !Empty(fCntcmb3);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb4) .Or. Empty(fCntcmb4)
   @18,75 Get fCntcmb5 In Auxslc Ret Grlicd When !Empty(fCntcmb4);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb5) .Or. Empty(fCntcmb5)
   @18,77 Get fCntcmb6 In Auxslc Ret Grlicd When !Empty(fCntcmb5);
          Valid Existe(TAB_GENERAL,1,"SJ"+fCntcmb6) .Or. Empty(fCntcmb6)
   If !lRoleo
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         lReturn:= .T.
         If If(lNuevo,Recordadd(),Recordlock())
            If lNuevo
               If fMerclb == "CTN" .and. Empty(fCnttam_2) .and. SubS(ffDamnum,8,2) <> "01"
                  fMerclb:= "STO"; jSele:= Sele()
                  DbSelect(M_TIKEXP_REG,4)
                  If DbSeek("C1"+fCntnum) .and. Recordlock()
                     Repl Mertks With Mertki
                     Repl Imgflg With Flag(Imgflg,.F.)
                     DbCommit(); DbUnlock()
                  EndIf
                  Select(jSele); fCntnum:= ""
               EndIf
               Repl Sernum With fSernum, Conite With ffConite
               Repl Ingnum With fIngnum
               Repl Merclb With fMerclb, Cntnum With fCntnum
               Repl Veinum With fVeinum
            EndIf
            Repl Merdes With fMerde1+fMerde2+fMerde3+fMerde4+fMerde5
            Repl Merpes With fMerpes, Merbul With fMerbul
            Repl Imgflg With Flag(Imgflg,lNuevo)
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
               Repl Cntsll With fCntsll1+fCntsll2+fCntsll3
               Repl Cntslr With fCntslr1+fCntslr2+fCntslr3+fCntslr4+fCntslr5+fCntslr6
               Repl Cntcmb With fCntcmb1+fCntcmb2+fCntcmb3+fCntcmb4+fCntcmb5+fCntcmb6
               Repl Entsll With fEntsll1+fEntsll2+fEntsll3+fEntsll4+fEntsll5+fEntsll6
               Repl Imgflg With Flag(Imgflg,lNuevo)
               DbCommit(); DbUnlock()
            EndIf
         EndIf
         nMertpn+= fMerpes
         nMertbl+= fMerbul
      Else
         nMertpn+= fAuxpes
         nMertbl+= fAuxbul
      EndIf
    *-nMertpn+= fMerpes
    *-nMertbl+= fMerbul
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
Procedure ChkTikIng(fIngnum)
   Local nSele:= Sele(), lReturn:= .T., cBuscar
   Local fAuxrna, fDamnum, fAuxser
   Local nIndi1:= (M_EXP_SERVICIO)->(IndexOrd()), nGoto1:= (M_EXP_SERVICIO)->(Recno())
   Local nIndi2:= (M_DAMS_ING_EXP)->(Recno())   , nGoto2:= (M_DAMS_ING_EXP)->(Recno())
   Local nIndi3:= (M_DAMS_EXP    )->(Recno())   , nGoto3:= (M_DAMS_EXP    )->(Recno())

   fIngnum:= PadL(Val(fIngnum),8,"0")
   cBuscar:= DarItem(M_DAMS_ING_EXP,2,fIngnum,"Sernum+Conite") // Saber si ticket ya esta en registrado en algun servicio
   fAuxser:= Left(cBuscar,6)
   fDamnum:= DarItem(M_DAMS_EXP,1,cBuscar,"Damnum")
   fAuxrna:= DarItem(M_EXP_SERVICIO,1,fAuxser,"Serrna") // Saber si servicio tiene roleo de nave

   (M_EXP_SERVICIO)->(DbSetOrder(nIndi1)); (M_EXP_SERVICIO)->(DbGoto(nGoto1))
   (M_DAMS_ING_EXP)->(DbSetOrder(nIndi2)); (M_DAMS_ING_EXP)->(DbGoto(nGoto2))
   (M_DAMS_EXP    )->(DbSetOrder(nIndi3)); (M_DAMS_EXP    )->(DbGoto(nGoto3))

   If !Empty(fAuxser) .and. fAuxser <> fSernum
      If fAuxrna <> "S"
         Error("Ticket "+fIngnum+" ya fue ingresado en S: "+Left(cBuscar,6)+", verifique")
         lReturn:= .F.
      EndIf
 *-ElseIf fAuxser == fSernum
 *-   If !Empty(cBuscar)
 *-      Error("Ticket "+fIngnum+" ya fue ingresado, verifique")
 *-      lReturn:= .F.
 *-   EndIf
   EndIf

   If lReturn
      DbSelect(M_TIKEXP_ING,1)
      If DbSeek(fIngnum)
         If fIngnum <> fAuxing
            ClearDesc()

            fMerclb:= "STO"
            fCntnum:= Spac(11); fCnttam:= "  "; fCnttre:= 0

            If !Empty(Cntnur) .and. !Existe(TAB_GENERAL,1,"96"+allTrim(Cntnur)) // Verificar que contenedor no sea propio
               fMerclb:= "CTN"
               fCntnum:= Cntnur; fCnttam:= Cnttam; fCnttre:= Cnttre
            EndIf

            If !Empty(Veichr)
               fMerclb:= "VEI"
               fVeinum:= Veichr
               If Empty(fMerde1)
                  fMerde1:= PadR("VIN: "+allTrim(fVeinum),52," ")
               EndIf
            EndIf
            @06,50 Say fMerclb Color C_INTENSO
            @06,65 Say Tran(Inggui,'@R XXXX-99999999') Color C_INTENSO
          *-@07,27 Say Tran(Ingtpn,'@R 9,999,999.999') Color C_INTENSO
          *-@07,50 Say Tran(Merblt,'@R 999,999') Color C_INTENSO
            fMerpes:= Ingtpn
            fMerbul:= Merblt
            @07,62 Say Dtoc(Ingfre)+" - "+Tran(Inghin,'@R 99:99') Color C_INTENSO
            @15,23 Say Tran(fCntnum,'@R XXXX-9999999') Color C_INTENSO
            @15,42 Say fCnttam Color C_INTENSO
            @15,44 Say "-"
            @16,23 Say Tran(fCnttre,'@R 9,999') Color C_INTENSO
            fCntsll1:= SubS(Cntsll, 1,32)
            fCntsll2:= SubS(Cntsll,33,32)
            fCntsll3:= SubS(Cntsll,65)
            fAuxing := Ingnum
            Aeval(Getlist, { |x| x:Display()})
         EndIf
      Else
         Error("Ticket "+fIngnum+" no existe, verifique"); lReturn:= .F.
      EndIf
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ClearDesc()
   fMerde1 := fMerde2 := fMerde3 := fMerde4 := fMerde5 := Spac(52)
   fCntsll1:= fCntsll2:= fCntsll3:= Spac(32)
   fCntslr1:= fCntslr2:= fCntslr3:= fCntslr4:= fCntslr5:= fCntslr6:= " "
   fCntcmb1:= fCntcmb2:= fCntcmb3:= fCntcmb4:= fCntcmb5:= fCntcmb6:= "  "
   fEntsll1:= fEntsll2:= fEntsll3:= fEntsll4:= fEntsll5:= fEntsll6:= "  "
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelTikIng()
   Local fIngnum, fMerclb, fCntnum
   Local nSele:= Sele(), nOpci:= 0, lReturn:= .F., nGoto

   Do While !(nOpci > 0)
      nOpci:= Multibox("¨ Eliminar Ticket "+Ingnum+" ?"," Confirme ",{" No "," Si "},C_TABLA)
   EndDo

   If nOpci > 1
      If !Empty(ffPernum)
         Error("DAM "+Tran(ffDamnum,'@R 999-9999-99-999999')+" ha sido seleccionada "+;
               "para embarque en Permiso "+ffPernum+", verifique")
      Else
         nMertpn-= Merpes
         nMertbl-= Merbul; fIngnum:= Ingnum
         fMerclb:= Merclb; fCntnum:= Cntnum; lReturn:= .T.
         DbSkip(); nGoto:= Recno(); DbSkip(-1)

         If Recordlock()
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbDelete(); DbUnlock()
         EndIf
         DbGoto(nGoto)

         If fMerclb == "CTN"
            If !Existe(M_PERMISOS_EXP,2,fSernum+fCntnum)
               DbSelect(M_CTN_EXP,1)
               If DbSeek(fSernum+"0"+fCntnum) .and. Recordlock()
                  Repl Imgflg With Flag(Imgflg,.F.)
                  DbCommit(); DbDelete(); DbUnlock()
               EndIf
            EndIf
         EndIf

         DbSelect(M_TIKEXP_REG,2)
         If DbSeek(fIngnum) .and. Recordlock()
            If Mertki == Mertks
               Repl Mertks With "", Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
         EndIf

      EndIf
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure _LookValue(nF,nC,nC2,cKey,cRet)
   Local Getlist:= {}, lWhile:= .T.
   Local bSet := SetKey(F3,""), bSave:= SaveScreen(nF,nC,nF,nC2)
   Local bSet2:= SetKey(F4,""), jGoto:= (DICC_DATOS)->(Recno())
   Local nSele:= Sele(), nIndi:= IndexOrd()
   Local cLook:= " ", cValue, cPictu, aValue, cCursor:= SetCursor()

   Scroll(nF,nC,nF,nC2)
   While lWhile
      @nF,nC Get cLook In Lokfor View Left(Grlids,15) Key "SM"+cKey Ret SubS(Grlicd,2,1) Show 14
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         aValue:= Split(DarItem(TAB_GENERAL,1,"SN"+cKey+cLook,"Rtrim(Grlids)"),";")
         cValue:= Spac(Val(aValue[1]))
         cPictu:= aValue[2]
         @nF,nC+19 Get cValue Pict cPictu
         SetCursor(ON); Read; SetCursor(OFF)
         If LastKey() <>  ESC
            aValue:= Split(DarItem(TAB_GENERAL,1,"SM"+cKey+cLook,"Rtrim(Grlids)"),";")
            DbSelect(aValue[2],Val(aValue[3]))
            If DbSeek(Rtrim(cValue))
               Keyb Chr(13)
               &("f"+cRet):= &cRet; lWhile:= .F.; Exit
            Else
               Error("Valor no encontrado, verifique")
            EndIf
         EndIf
      Else
         lWhile:= .F.; (DICC_DATOS)->(DbGoto(jGoto))
      EndIf
   End
   RestScreen(nF,nC,nF,nC2,bSave)
   SetKey(F3,bSet)
   SetKey(F4,bSet2)
   DbSelect(nSele,nIndi); SetCursor(cCursor)

Return
