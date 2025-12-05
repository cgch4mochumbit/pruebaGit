*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA15                                                      *
* DESCRIPCION : Cancelaci¢n de Facturas                                   *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 24/10/96 al 24/10/96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define SPACEBAR  32
Procedure Ta15
   Priva lContinuar:=.T., aStr, lPrimero:= .T., cFiletmp, fAgecod, nTotFac
   Priva aFiles := { M_SERVICIOS, M_CONOCIMIENTO, M_MERCADERIA, M_TARJAS,;
                     M_CONTENEDOR, M_VEHICULOS, M_FACTURAS, D_FACTURAS,;
                     M_CANCELACION, M_VOLANTES, T_DOCUMENTOS, TAB_GENERAL,;
                     T_AGENCIAS, T_CAMBIO, T_PUERTOS }, nItems, fAgeapc

   Priva aStr := { {"Facnum", "C", 8,0}, {"Facfre", "D", 8,0},;
                   {"Volnum", "C", 8,0}, {"Volite", "C", 3,0},;
                   {"Facpol", "C",10,0}, {"Factot", "N",12,2},;
                   {"Factip", "C", 1,0}, {"Flgsit", "C", 1,0},;
                   {"Facmnd", "C", 1,0}}

   Priva aPrinte:= {}, cI:= "", fCodmnd

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

 *-(M_FACTURAS)->( DbSetFilter( {|| Factip $ "FABZ" .and. ;
 *-                                 If(Clifac $ Aux_PAGO .and. Dtos(Facfre) >= FEC_CDC,Empty(Facnfa),!(Factvr > 0)) } ) )

   (M_FACTURAS)->( DbSetFilter( {|| Factip $ "FABZ" .and. !(Factvr > 0) } ) )
 *-(M_FACTURAS)->( DbSetFilter( {|| Factip $ "FABZ" } ) )

   nCambio := DarItem(T_CAMBIO, 1, Date(), "Tcavve")
   ShowTecla({"Esc"}, {"Salir"})
   Window(5,4,22,75, " Cancelaci¢n de Facturas ")
   @07, 06 Say "Agencia ¯"
   @07, 57 Say "T. Cambio ¯"
   @08, 04 Say "Ã"+Padc(" Facturas Pendientes de Pago ",70,"Ä")+"´" Color C_Intenso
   @09, 05 To 21, 74 Color C_Intenso
   @10, 07 Say " "+ Chr(31) + "  Factura    Fecha      Volante         DUA   M      Importe     " Color C_Intenso
   @07, 68 Say Tran(nCambio, '99.999') Color C_Intenso
   If nCambio > 0
      While lContinuar
         fAgecod := Space(4); fCodmnd:= " "
         @07, 16 Get fAgecod In Agecod Show
         SetCursor( ON )
         Read
         SetCursor( OFF)
         If Lastkey() <> ESC
            If lPrimero
               cFiletmp := Left(FileTmp("DBF"), 8)
               cFilentx := cFiletmp
               DbCreate(cFiletmp, aStr)
               If !NetUse(cFiletmp,, FALSE)
                  Return
               EndIf
               Index On Descend(Dtos(Facfre))+Descend(Facnum) To &(cFilentx)
               lPrimero := .F.
            EndIf
            ProcTa15()
         Else
            lContinuar := FALSE
         EndIf
      Enddo
   Else
      Error("No se ha ingresado tipo de Cambio")
   EndIf

   (M_FACTURAS)->( DbClearFilter() )
   If !lPrimero
      (cFiletmp)->( DbCloseArea() )   ;   Ferase( cFiletmp+".DBF" )
      Ferase( cFiletmp+".ntx" )
   EndIf
   Aclose( aFiles )
   Window()  ;  ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa15()
   Local aView:= { "' '+ Flgsit +'  '+ Facnum +'  '+ Dtoc(Facfre) +' '+" +;
                   "Volnum + If(Empty(Volite),' ','-') + Volite +' '+"+;
                   "Tran(Facpol,'@R 99-99999999') +' '+Facmnd+' '+"+;
                   "Tran(Factot,'999,999,999.99') +' '" }

   fAgeapc := DarItem(T_AGENCIAS, 1, fAgecod, 'Ageapc')
   CargaFacPend()      ;  nTotFac := nItems := 0
   Select( cFileTmp )  ;  DbGotop()
   ShowTecla({"Esc", "Enter", "SpaceBar", "Del", "F7"},;
             {"Salir ","Cancelar ","Selecc.", "Anular Permiso ", "Imp. Permiso"})
   Dbedit(11,07,20,72, aView, "CtrTa15",,"","")
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa15(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1, fFacnum, fPernum
   Priva fCanmef, fCanief, fCanmc1, fCanic1, fCanbc1, fCannc1, fCanmc2
   Priva fCanic2, fCanbc2, fCannc2, fCaninc, fCannnc, fMoncod, nTotCan
   Priva xCanief, xCanic1, xCanic2, xCaninc

   If nModo == 0
      //
   ElseIf nKey == SPACEBAR
      fCodmnd:= If(Empty(fCodmnd),Facmnd,fCodmnd)
      If fCodmnd # Facmnd
         Error("Tipo de moneda distinto, verifique")
      Else
         If Facfre == Date() .Or. Factip == 'L'
            Repl Flgsit With If(Empty(Flgsit), Chr(251), "")
            nReg := Recno()  ;  DbGotop()  ;  nTotFac := nItems := 0
            DbEval({|| nTotFac += If(Empty(Flgsit),0,Factot),;
                       nItems  += If(Empty(Flgsit),0,1) },,{|| !Eof() },,,.T.)
            DbGoto( nReg )
         Else
            Error("La factura " + Facnum + " se encuentra fuera de fecha")
         EndIf
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ENTER .And. nItems > 0
      nTotCan:= xCanief:= xCanic1:= xCanic2:= xCaninc:= 0; lSeguir := .T.
      ShowTecla({"Esc"}, {"Salir"})
      Window(10,09,19,70, " Detalle de Cancelaci¢n ")
      @11,11 Say "F => " + Space(9) + "M    Importe     Bc  Nro.Doc       "+If(fCodmnd == "S","Soles","Dolares")
      @11,16 Say Padl(nItems,2) Color C_Intenso
      @18,11 Say "Facturado   ¯ "+fCodmnd+"                    Pagado ¯"
      @12,09 Say "Ã" + Repl("Ä", 60) + "´" Color C_Intenso
      @17,09 Say "Ã" + Repl("Ä", 60) + "´" Color C_Intenso
      @18,28 Say Tran(nTotFac, '9,999,999.99') Color C_Intenso
      While lSeguir
         @13,11 Say "Efectivo    ¯" Get fCanmef In Moncod  Valid fCanmef $ " SD"
         @13,28 Get fCanief In Canief When !Empty(fCanmef);
                Valid fCanief >= 0 .and. CalcPago(fCanmef,"fCanief","xCanief",13)

         @14,11 Say "Cheque #1   ¯" Get fCanmc1 In Moncod  Valid fCanmc1 $ " SD"
         @14,28 Get fCanic1 In Canic1 When !Empty(fCanmc1);
                Valid fCanic1 >= 0 .and. CalcPago(fCanmc1,"fCanic1","xCanic1",14)
         @14,42 Get fCanbc1 In Canbc1 When !Empty(fCanmc1)
         @14,46 Get fCannc1 In Cannc1 When !Empty(fCanmc1)

         @15,11 Say "Cheque #2   ¯" Get fCanmc2 In Moncod  Valid fCanmc2 $ " SD"
         @15,28 Get fCanic2 In Canic2 When !Empty(fCanmc2);
                Valid fCanic2 >= 0 .and. CalcPago(fCanmc2,"fCanic2","xCanic2",15)
         @15,42 Get fCanbc2 In Canbc2 When !Empty(fCanmc2)
         @15,46 Get fCannc2 In Cannc2 When !Empty(fCanmc2)

         @16,11 Say "Not.Credito ¯" Get fMoncod In Moncod  Valid fMoncod $ " SD"
         @16,28 Get fCaninc In Caninc When !Empty(fMoncod);
                Valid fCaninc >= 0 .and. CalcPago(fMoncod,"fCaninc","xCaninc",16)
         @16,46 Get fCannnc In Cannnc When !Empty(fMoncod)
         SetCursor(ON)
         Read
         SetCursor(OFF)
         If Lastkey() != ESC .And. Str(nTotCan,12,2) == Str(nTotFac,12,2)
            nAlt := MultiBox("Esta seguro de Cancelar la(s) factura(s)",;
                             " Confirme ", { " Si ", " No "}, C_Tabla)
            If nAlt == 1
               CancelaFa15()  ;  nItems := 0
            EndIf
         ElseIf Lastkey() != ESC .And. Str(nTotCan,12,2) != Str(nTotFac,12,2)
            Error("Importe a cancelar diferente a lo facturado")  ;  Loop
         EndIf
         lSeguir := .F.
      Enddo
      Window()  ;  ShowTecla()

   ElseIf nKey == F7
      ShowTecla({"Esc"}, {"Salir"})
      Window(12,24,16,55, " Impresi¢n de Permiso ")
      @14, 26 Say "Nro. Factura ¯" Get fFacnum In Facnum ;
              Valid ValidTa15( @fFacnum )
      SetCursor(ON)
      Read
      SetCursor(OFF)
      If Lastkey() != ESC
         If DarItem(M_FACTURAS, 2, fFacnum, 'Factip') $ 'LG'
            Error("Factura x servicios no generan permiso de salida")
         ElseIf (M_FACTURAS)->Persit == INACTIVO
            Error("Permiso se encuentra anulado")
         ElseIf (M_FACTURAS)->(Empty(Facfca))
            Error("Factura no ha sido Cancelada")
         ElseIf (M_FACTURAS)->(Empty(Pernum))
            Error("Permiso no ha sido Generado")
         ElseIf Bloqueo(fFacnum)
            ImpPermiso( fFacnum )
         EndIf

      Endif
      Window()  ;  ShowTecla()
   ElseIf nKey == DEL
      ShowTecla({"Esc"}, {"Salir"})
      Window(12,24,16,55, " Anulaci¢n de Permiso ")
      @14, 26 Say "Nro. Permiso ¯" Get fPernum In Pernum ;
              Valid PadNumero(@fPernum, 8) .And. Existe(M_FACTURAS,4,fPernum)
      SetCursor(ON)
      Read
      SetCursor(OFF)
      If Lastkey() != ESC
         DbSelect(M_FACTURAS, 4)
         If DbSeek( fPernum ) .And. Factbr == 0 .And. RecordLock()
            Repl Persit With INACTIVO
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit()  ;  DbUnlock()
         Else
            Error("Permiso no puede ser anulado")
         EndIf
      Endif
      Select( cFileTmp )
      Window()  ;  ShowTecla()

   ElseIf nKey == ESC
      @11,07 Clear To 20,72
      nResult := 0
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaFacPend()
    Local cBuscar:= "1"+fAgecod+Spac( 8)

    ( cFileTmp )->( __DbZap() )
    DbSelect(M_FACTURAS,10)
    DbSeek(cBuscar)
    Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
    While Facsit+Agecod+Dtos(Facfca) == cBuscar .And. !Eof()
       fFacnum := Facnum  ;  fFacfre := Facfre  ;  fVolnum := Volnum
       fVolite := Volite  ;  fFactot := Factot  ;  fFactip := Factip
       fFacmnd := Facmnd
       Select( cFileTmp )
       DbAppend()
       Repl Facnum With fFacnum, Facfre With fFacfre, Volnum With fVolnum
       Repl Volite With fVolite, Factot With fFactot, Factip With fFactip
       Repl Facmnd With fFacmnd
       Select(M_FACTURAS)  ;  DbSkip()
    Enddo
    Mensaje()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CancelaFa15()
    Local nReg := Recno(), I, aFacturas := {}

    DbSelect(M_FACTURAS,2)
    fCannum := GenCodigo("5", TRUE)
    fCanfca := Date()
    Select(M_CANCELACION)
    If RecordAdd()
       Repl Cannum With fCannum, Canfca With fCanfca, Canmef With fCanmef
       Repl Canief With fCanief, Canmc1 With fCanmc1, Canic1 With fCanic1
       Repl Canbc1 With fCanbc1, Cannc1 With fCannc1, Canmc2 With fCanmc2
       Repl Canic2 With fCanic2, Canbc2 With fCanbc2, Cannc2 With fCannc2
       Repl Caninc With fCaninc, Cannnc With fCannnc, Cantca With nTotCan
       Repl Imgflg With Flag(Imgflg)
       DbCommit() ; DbUnlock()

       Select( cFiletmp )
       DbGotop()
       While !Eof()
          If !Empty(Flgsit)
             fFacnum := Facnum   ;   DbDelete()
             Select(M_FACTURAS)
             If DbSeek( fFacnum ) .And. RecordLock()
                Repl Facfca With fCanfca, Cannum With fCannum
                Repl Imgflg With Flag(Imgflg,.F.)
                If Factbf > 0 .And. !(Factip $ 'LG')
                   AAdd(aFacturas, fFacnum)
                   fPernum := GenCodigo("3", TRUE)
                   Repl Pernum With fPernum, Persit With ACTIVO
                   Repl Perfre With fCanfca
                   Repl Perhor With If(Empty(Perhor),CharRem(":",Left(Time(),5)),Perhor)
                EndIf
                DbCommit()  ;  DbUnlock()
             EndIf
          EndIf
          Select( cFiletmp )  ;  DbSkip()
       Enddo
    EndIf
    *-------------------- Generando Permisos de Salida -------------------*

    For I:=1 To Len(aFacturas)
        If Bloqueo(aFacturas[I])                       // 21.Jul.04 CCHT
           ImpPermiso(aFacturas[I])
        EndIf
    Next

    Select( cFiletmp )
    DbGotop()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ImpPermiso( Facnum1 )
    Local nItems := 0, cFileTxt := FileTmp(), nArea := Select()
    Local nTbultos := 0, aMarca:= { "", "", "" }, I
    Priva fPerfre, fPerhor

    DbSelect(M_FACTURAS,2)
    DbSeek( Facnum1 )  ;  fFactpm := Factpm  ;  fFacfre := Facfre
    fFacfca := Facfca  ;  fFacpol := Facpol  ;  fFacfnp := Facfnp
    fFacfcp := facfcp  ;  fSernum := Sernum  ;  fConite := Conite
    fContrt := Contrt  ;  fVolnum := Volnum  ;  fVolite := Volite
    fAgecod := Agecod  ;  fPernum := Pernum  ;  fFacnum := Facnum
    fVolfre := DarItem(M_VOLANTES, 1, fVolnum+fVolite, 'Volfre')
    fPerfre := Perfre  ;  fPerhor := Perhor

    DbSelect(M_SERVICIOS,1)
    DbSeek( fSernum )
    fSernav := Sernav  ;  fServje := Servje
    fSerflg := Serflg  ;  fSernma := Sernma
    fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')

    DbSelect(M_CONOCIMIENTO, 1)
    DbSeek( fSernum+fConite )
    fConhjo := Conhjo  ;  fConlin := Conlin  ;  fPuecod := Puecod; fContpo:= Contpo
    fPuedes := DarItem(T_PUERTOS, 1, fPuecod, 'Puedes')
    fAgedes := DarItem(T_AGENCIAS,1, fAgecod, 'Agedes')

    aPrinte:= ChossePrn()
    If Len(aPrinte) > 0
       cI:= If(aPrinte[1] > 9,"+","3")
       Print_On(cFileTxt)
       SetPrc(00,00)
       ?? Chr(ESC) + Chr(67) + Chr(44)
       CabPermiso( .F. )

       Select(D_FACTURAS)
       DbSeek( fFacnum )
       cClave := fSernum+fConite+fContrt+Merite
       If !(fContrt $ "FCL VEI")
          fTardma := DarItem(M_TARJAS, 1, cClave, 'Tardma')
          fMerdes := DarItem(M_MERCADERIA,1, cClave, 'Merdes')
          aMarca[1] := Subs(fTardma,  1, 30)
          aMarca[2] := Subs(fTardma, 31, 30)
          aMarca[3] := Subs(fTardma, 61, 30)
       EndIf

       While fFacnum == Facnum .And. !Eof()
          fFaccbf := Faccbf  ;  fFacclb := Facclb  ;  fMerite := Merite
          If fContrt == "FCL"
             Select(M_CONTENEDOR)
             DbSeek(fSernum+fConite+fContrt+fMerite)
             fCntnum := If(Empty(Cntnur), Cntnum, Cntnur)
             ? fCntnum + Space(19)+ Tran(fFaccbf,'99') +' '+ fFacclb +;
               Space(6)+ Tran(Cntpre-Cnttre, '999,999') + Space(13)+;
               If(!Empty(fFactpm), Tran(fFactpm, '9999,999'), "")
          ElseIf fContrt == "VEI"
             Select(M_VEHICULOS)
             DbSeek(fSernum+fConite+fContrt+fMerite)
             fVeichm := If(Empty(Veichr), Veichm, Veichr)
             ? fVeichm +Space(12)+ Tran(fFaccbf,'99') +' '+ fFacclb +Space(26)+;
               If(!Empty(fFactpm), Tran(fFactpm, '9999,999'), "")
          Else
             ? If(nItems+1<4, aMarca[nItems+1], Space(30)) +' '+;
               Tran(fFaccbf,'999,999') +' '+ fFacclb +' '+ DarItem(M_MERCADERIA,1,fSernum+fConite+fContrt+fMerite,'Left(Merdes,21)') +' '+;
               If(!Empty(fFactpm), Tran(fFactpm, '9999,999'), "")
          EndIf

          nTbultos += fFaccbf  ;  nItems ++  ;  fFactpm := ""
          Select(D_FACTURAS)   ;  DbSkip()

          If nItems < 8
             If fFacnum != Facnum
                For I:=nItems+1 To 8
                   ? If(I<4, aMarca[I], "")
                Next
                ? ; ? ; ? Space(28) + Tran(nTbultos,'9,999,999')
             EndIf
          Else
             ? ; ? Space(28) + Tran(nTbultos,'9,999,999')
             If fFacnum == Facnum .And. !Eof()
                Eject  ;  nItems := nTbultos := 0  ;  CabPermiso( .T. )
             EndIf
          EndIf
       Enddo
       Eject
       ?? Chr(ESC) + "@"
       Print_Off()
       If Upper(DIS_SAL) <> "TXT"
          PrintFile(cFileTxt, 1)   ;   Ferase( cFileTxt )
       EndIf
    Else
       Error("No Seleccion¢ ninguna Impresora")
    EndIf
    Select( nArea )

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabPermiso( lAdicional )

  *-?
    ? Chr(27) + cI + Chr(aPrinte[5])
    ? Space(63) + TypeLet(L_NEGRITA,.T.) + fPernum + TypeLet(L_NEGRITA,.F.)
    ? Chr(27) + cI + Chr(aPrinte[4])
    ? Space(63) + If( !lAdicional, "",;
      TypeLet(L_NEGRITA,.T.) + "ADICIONAL" + TypeLet(L_NEGRITA,.F.) )

    ? TypeLet(L_NEGRITA)+'SERVICIO : '+ fSernum+'-'+fConite+Spac( 6)+TypeLet(L_CONDENSADO)+"Emision: "+Dtoc(fPerfre)+" - "+;
      Left(fPerhor,2)+":"+Right(fPerhor,2)+TypeLet(L_CONDENSADO,.F.)
    If fContpo <> "00"
       ?? Spac( 8)+DarItem(TAB_GENERAL,1,"62"+fContpo,"Left(Grlids,10)")
    EndIf
    ?? TypeLet(L_NEGRITA,.F.)

    ?
    ? fAgedes  +'  '+ fAgecod +'    '+ fFacnum +'  '+ fVolnum +;
      If(!Empty(fVolite), '-',' ') + fVolite  +'  '+ Dtoc(fFacfre)  // Dtoc(fVolfre)
    ?
    ? fConlin  +'    '+ fNavdes +'  '+ fServje +'  '+ Left(fPuedes,12) +;
      '  '+ Dtoc(fSerflg)
    ?
    ? fFacpol  +Space(10)+ Dtoc(fFacfnp) +'  '+ Dtoc(fFacfcp) +'  '+;
      Tran(fSernma, '@R 9999-999999') +' '+ fConhjo
    ? ; ?

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ValidTa15( fFacnum )
   Local lOkey := .T.
   Local fFacIde := Left(fFacnum,1)

   fFacnum:= If( fFacIde$'TZ', fFacIde+Padl(Val(Right(fFacnum,7)),7,'0'),;
                                       Padl(Val(fFacnum),8,'0'))
   If !Existe(M_FACTURAS,2,fFacnum)
      Error("Numero de Factura no existe")  ;  lOkey := .F.
   EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function Bloqueo( fFacnum )
   LOCAL lOkey := .T.
   Private _SerNum, _ConIte, _ConIsa, _ConInf, _ConNav, _ConDua
   _SerNum = DarItem(M_FACTURAS, 2, fFacnum, 'SerNum')
   _ConIte = (M_FACTURAS)->(ConIte)
   _ConIsa = DarItem(M_CONOCIMIENTO, 1, _SerNum+_ConIte, 'ConIsa')
   _ConInf = (M_CONOCIMIENTO)->(ConInf)
   _ConNav = (M_CONOCIMIENTO)->(ConNav)
   _ConDua = (M_CONOCIMIENTO)->(ConDua)
   If _Conisa == "S"
      Error("Factura # "+fFacnum+", Mercaderia con Inspecci¢n Sanitaria") ;lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Coninf == "S"
      Error("Factura # "+fFacnum+", Mercaderia con Bloqueo INFA")         ;lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Connav == "S"
      Error("Factura # "+fFacnum+", Mercaderia con Bloqueo de la Naviera");lOkey := .F.   // 21.Jul.04  CCHT
   ElseIf _Condua == "S"
      Error("Factura # "+fFacnum+", Mercaderia con Bloqueo x DUA")        ;lOkey := .F.   // 03.Dic.10  CCHT
   EndIf
Return( lOkey )
*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChossePrn()
   Local _Prncod:= "1", lWhile:= .T.
   Local aPrinte:= {}, x:= n:= 0, Getlist:= {}

   Set Confirm On
   Window(12,24,16,55," Seleccionar Impresora ")
   Showtecla({"Esc"},{"Salir"})

   While lWhile
      @14,26 Say "Impresora ¯" Get _Prncod In Prncod Show 14
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() == ESC
         lWhile:= .F.
      Else
         For x:= 1 To 30
             aadd(aPrinte,n+= If(_Prncod == "1",9,15))
         Next
         lWhile:= .F.
      EndIf
   End

   Showtecla()
   Window()
   Set Confirm Off

Return(aPrinte)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CalcPago(fPagmnd,fPagimp,fPagaux,nF)
   Local lReturn:= .T.

   If !Empty(fPagmnd)
      If fPagmnd # fCodmnd
         &fPagaux:= nRound(If(fPagmnd == "D",&fPagimp*nCambio,&fPagimp/nCambio),12,2)
      EndIf
   Else
      &fPagimp:= &fPagaux:= 0
   EndIf
   nTotCan:= If(xCanief>0,xCanief,fCanief)
   nToTCan+= If(xCanic1>0,xCanic1,fCanic1)
   nToTCan+= If(xCanic2>0,xCanic2,fCanic2)
   nToTCan+= If(xCaninc>0,xCaninc,fCaninc)

   If nRound(nTotCan,12,2) > nRound(nTotFac,12,2)
      Error("Monto Cancelado no puede ser mayor al Facturado, verifique")
      nTotCan-= If(&fPagaux>0,&fPagaux,&fPagimp); &fPagaux:= 0
      lReturn:= .F.
   EndIf
   @nF,56 Say If(&fPagaux>0,Tran(&fPagaux,'@R 9,999,999.99'),Spac(12)) Color C_INTENSO
   @18,56 Say Tran(nTotCan,'@R 9,999,999.99') Color C_INTENSO

Return(lReturn)
