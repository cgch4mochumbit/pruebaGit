*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1J                                                      *
* DESCRIPCION : Facturas - Consulta                                       *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 23/07/96 al 23/07/96                                      *
* MODIFICACION: Carlos Chamochumbi Tejada, Alberto Sandoval               *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Define   K_CTRL_W  23
#define   K_ALT_P   281     // Alt-P
#define   K_CTRL_F12  -45   // Ctrl-F12
#define   K_ALT_R   275
#Define   AMERICAS  "1784"
#DEFINE   CRLF      Chr(13)+Chr(10)
#Define  RUB_GTOADM "32"
#Include "Atlantis.ch"
Procedure Ta1j
   CargaTa14(.F.)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProTa1J()
    Local _aKey
    Priva nVentana:= 1, lSeguir := .T., cPad := " "

    If cModoFact == '2'
       If !Empty(sPernum)
          SetKey(K_ALT_P, {||  PrnPermiso(sPernum) } )
       EndIf
       SetKey(F7 ,{||  PrnFactura(,&cCondiXML) } )
       If !(&cCondiXML)
          SetKey(F8 ,{||  PrnFactura("PDF") } )
       EndIf
       SetKey(F9,{|| ViewDetalle()})
       SetKey(K_ALT_R,{|| reGenFac()})

     *-SetKey(DEL,{||__Keyboard(Chr(K_CTRL_W)) } )
     *-aTecla := { {"Esc","PgDn","Del",If(!Empty(sPernum),"ALT-P",""),"F3","F5",If(&cCondiXML,"","F8"),"F9",If(lResumen,"F11",""),"Ctrl+F12"},;
     *-            {"Salir","Sgte","Anula",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Serv",If(&cCondiXML,"","PDF"),"Fac.Asoc",If(lResumen,"Per.Sali",""),"List PreLiq"},;
     *-            {"Esc","PgUp","Del",If(!Empty(sPernum),"ALT-P",""),"F3","F5",If(&cCondiXML,"","F8"),"F9",If(lResumen,"F11",""),"Ctrl+F12"},;
     *-            {"Salir","Antes","Anula",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Serv",If(&cCondiXML,"","PDF"),"Fac.Asoc",If(lResumen,"Per.Sali",""),"List PreLiq"} }
       aTecla := { {"Esc","PgDn",If(!Empty(sPernum),"ALT-P",""),"F3","F5",If(&cCondiXML,"","F8"),"F9",If(lResumen,"F11",""),"Ctrl+F12"},;
                   {"Salir","Sgte",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Serv",If(&cCondiXML,"","PDF"),"Fac.Asoc",If(lResumen,"Per.Sali",""),"List PreLiq"},;
                   {"Esc","PgUp",If(!Empty(sPernum),"ALT-P",""),"F3","F5",If(&cCondiXML,"","F8"),"F9",If(lResumen,"F11",""),"Ctrl+F12"},;
                   {"Salir","Antes",If(!Empty(sPernum),"Imp Perm",""),"Alm/SGC","Serv",If(&cCondiXML,"","PDF"),"Fac.Asoc",If(lResumen,"Per.Sali",""),"List PreLiq"} }

    EndIf

    SetKey(F3,{|| FactxVol(.F.)})
    SetKey(F5, {|| ViewOrdenes() } )

    If lResumen
       SetKey(F11, {|| ResumenPS() } )
    EndIf

    While lSeguir
       If nVentana == 1
          ShowTecla(aTecla[1], aTecla[2])
          @08, 09 Get fFacexp In Facexp When .F.
          @08, 24 Get fFacare In Facare When .F.
          @08, 36 Get fFacdsp Picture "@!" When .F.
          @08, 56 Get fFactpg In Factpg Show 2 When .F.
          @09, 09 Get fFacrgp In Facrgp Show 4 Valid ChkRegimen() When .F.
          @09, 24 Get fFacpol In Facpol When .F.
          @09, 42 Get fFacref In Facref When .F.
          @09, 64 Get fFacref_2 In Facref When .F.
          @10, 09 Get fFacfnp In Facfnp When .F.
          @10, 24 Get ffacfcp In Facfcp When .F.
          @10, 42 Get fFaccif In Faccif When .F.
          @10, 75 Get fSsdcod In Ssdcod Key "SD" Ret Left(Grlicd,3) When .F.
          @15, 53 Get fFactpd In Factpd When .F.;
                  Valid fFactpd>=0 .And. fFactpd<=100 .And. ChkDescuento()
          @15, 65 Get fFactdc In Factdc When When .F. ;
                  Valid (fFactdc>=0 .And. fFactdc<=fFactal) .And. ChkDescuento()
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
     *-ElseIf Lastkey() == K_CTRL_W .And. cModoFact== '2' .And. fFactip != 'Z'
     *-   _aKey:= {DEL,F7,F9,F3,F5,K_CTRL_F12}
     *-   If !Empty(sPernum)
     *-      aadd(_aKey,K_ALT_P)
     *-   EndIf
     *-   If lResumen
     *-      aadd(_aKey,F11)
     *-   EndIf
     *-
     *-   ActiveKey(_aKey,.F.)
     *-   nAlt := MultiBox("¨ Anular Factura # "+fFacnum+" ?", " Confirme ",;
     *-           {" Anular ", " Transferir "," Cancelar "}, C_Tabla, 3)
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

  *-_aKey:= {F5,DEL,F7,F9,F3,K_CTRL_F12}
    _aKey:= {F5,F7,F9,F3,K_CTRL_F12,K_ALT_R}
    If !Empty(sPernum)
       aadd(_aKey,K_ALT_P)
    EndIf
    If !(&cCondiXML)
       aadd(_aKey,F8)
    EndIf
    If lResumen
       aadd(_aKey,F11)
    EndIf
    ActiveKey(_aKey,.F.)

Return
*-------------------------------------------------------------------------*

Function ChkJFactura( fFacnum )
    Local lOkey := .T.

    fFacnum:= If(Left(fFacnum,1)=='Z', 'Z'+Padl(Val(Right(fFacnum,7)),7,'0'),;
              If(Left(fFacnum,1)=='T', 'T'+Padl(Val(Right(fFacnum,7)),7,'0'),;
              If(Left(fFacnum,1)=='J', 'J'+Padl(Val(Right(fFacnum,7)),7,'0'),;
                                           Padl(Val(fFacnum),8,'0'))))

    sPernum:= DarItem(M_FACTURAS,2,fFacnum,"Pernum")
    DbSelect(M_FACTURAS, 2)
    If DbSeek(fFacnum) .And. Facsit == ACTIVO
       cModoFact := "2"
       fVolnum := Volnum ;  fVolite := Volite; ffFacmnd:= Facmnd; fFacvgn:= Facvgn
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

       fClifac := Clifac
       fFactcc := If(Existe(T_AGENCIAS,1,Rtrim(fClifac)),"A",If(!Empty(oClicod_T),"T","C"))

       fTrfcod := allTrim((M_VOLANTES)->Comatt)

     *-If fTrfcod <> "ZZ"      // 11.01.23
       If !(fTrfcod $ "YY.ZZ") // 11.01.23
          fTrfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'TrfCod')
          fComcod:= (M_CONOCIMIENTO)->Comcod
          fConcen:= (M_CONOCIMIENTO)->Concen
       Else
          fComcod:= "00"
          fConcen:= "  "
       EndIf
       __Tracod := "Tracod"+If(Sernum < CMB_TRACOD,"_2","")
       lXVolante := .F.
    Else
       Error("Numero de Factura no existe")  ;  lOkey := .F.
    EndIf
Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure reGenFac()
   local lSigue:= .T.
   local nIndi, nGoTo

   if !empty(fSntcod)
      if allTrim(fSntcod) == "2108"  // CPE fuera de plazo para envio
         if !empty(fFacfca)
            error("Factura "+fFacnum+" parcial o totalmente cancelada, verifique")
            lSigue:= .F.
         endIf
      elseIf allTrim(fSntcod) == "0" // Aceptado por SUNAT
         nIndi:= (M_FACTURAS)->(IndexOrd()); nGoTo:= (M_FACTURAS)->(Recno())

         If !(darItem(M_FACTURAS,9,fFacnum+"1C","facbco") $ "01.02")
            error("Factura "+fFacnum+" no cuenta con NCE por anulacion, verifique")
            lSigue:= .F.
         endIf

         (M_FACTURAS)->(dbSetOrder(nIndi)); (M_FACTURAS)->(dbGoTo(nGoTo))
      endIf

      if lSigue
         if multiBox("Exportar datos de factura "+fFacnum+" a una nueva ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
            multiBox("Se genero la factura "+genNewFac(fFacnum)," Aviso ",,C_TABLA)
         endIf
      endIf
   else
      error("Factura "+fFacnum+" no ha sido aceptada o rechazada por SUNAT, verifique")
   endIf

Return
