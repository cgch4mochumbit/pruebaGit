*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : AL42                                                      *
* DESCRIPCION : Relaci¢n Detallada de Mercancia                           *
* AUTOR(ES)   : Alfredo Cordova Arandia, Ra£l Nievez Rodr¡guez            *
* MODIFICADO  : Carlos Chamochumbi Tejada
* DURACION    : 09.07.96 al 09.07.96                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta42
   Local lSeguir:= TRUE
   Priva fSernum, fContrt, fReptpo, nLon:= 102, fSendto:= "2"
   Priva fSernav, fServje, fSerflg, fSerori, fSernma, fNave, fOrides
   Priva aFiles := { M_SERVICIOS, M_TRATOS, M_CONOCIMIENTO, M_MERCADERIA,;
                     M_CONTENEDOR, M_VEHICULOS, T_PUERTOS, TAB_GENERAL }

   If !Aopen(aFiles)
      Aclose(aFiles)  ;  Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(09,16,15,64, " Relaci¢n Detallada de Mercanc¡a ")
   While lSeguir
      @11, 18 Say "Enviar a         ¯" Get fSendto In Sendto Show 20
      @12, 18 Say "Nro. de Servicio ¯" Get fSernum In Sernum  View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg)  Ret Sernum  ;
              Alias M_SERVICIOS  Valid PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO, 1,fSernum )
      @13, 18 Say "Tipo de Relaci¢n ¯" Get fReptpo In Tporel Show 20
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         cChr:= If(fSendto == "2"," ",";")
         If fReptpo == "C"
            PrnTa421()
         ElseIf fReptpo == "M"
            PrnTa422()
         Else
            PrnTa423()
         Endif
      Else
         lSeguir := FALSE
      EndIf
   Enddo
   Window()  ;  ShowTecla()
   Aclose(aFiles)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa421()
    Local cFileTxt := FileTmp(), nCnt := 0, nT20 := 0, nTp20 := 0
    Priva nPag:= 1, nLine:= 8, nTpeso := 0, nT40 := 0, nTp40 := 0

    Mensaje("Generando Reporte", " Procesando ", C_Accion)

    GetInfoServ()

    DbSelect( M_CONTENEDOR, 5)
    DbSeek( fSernum )
    Print_On( cFileTxt )
    If fSendto == "2"
       ?? TypeLet(L_12_CPP)
    EndIf
    CabRep421()
    While fSernum == Sernum .And. !Eof()
        fCntnum := If(!Empty(Cntnur),Cntnur,Cntnum)
        fCnttam := Cnttam; fCntclb := Cntclb; fCnttpo := Cnttpo
        fCntscn := Cntscn; fCnttma := Cnttma
        fCntsll := If(!Empty(Cntsll_2),Cntsll_2,Cntsll)
        fConite := Conite   ;  fContrt := Contrt
        fCntcne := If(Cntclb == "RF ",Cntcne, " ")
        fConcon := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Concon')
        fContpo := (M_CONOCIMIENTO)->Contpo
        fConenv := (M_CONOCIMIENTO)->Conenv
        fCntimo := If(!Empty(Cntimo),"S"," ")

        If fSendto == "1"
           fContpo := fContpo+"-"+DarItem(TAB_GENERAL,1,"62"+fContpo,"allTrim(Upper(Grlids))")
           fContpo += If(!Empty(fConenv),'-'+DarItem(TAB_GENERAL,1,"75"+fConenv,"allTrim(Upper(Grlids))"),"")
           fCnttpo := DarItem(TAB_GENERAL,1,"06"+fCnttpo,"allTrim(Upper(Grlids))")
        Else
           fContpo += "-"+fConenv
        EndIf

        nPeso   := 0
        DbEval({|| nPeso += Cntpbm},,{|| fCntnum == Cntnum },,,.T.)
        nAuxPes := Round((nPeso+fCnttma)/1000, 2)

        If fCnttam == '20'
           nTp20 += nAuxPes   ;   nT20++
        Else
           nTp40 += nAuxPes   ;   nT40++
        EndIf

        ?  If(fSendto == "2",' ',"")+Padl(++nCnt,4)+cChr+If(fSendto == "2",Left(fConcon,21),allTrim(fConcon))+cChr
        ?? fContpo+cChr+fCntnum+If(fSendto == "2"," ","")+cChr+If(fSendto== "2",Left(fCntsll,20),allTrim(fCntsll))+cChr
        ?? fContrt+cChr+Tran(nAuxPes, '@R 999.99')+cChr+fCnttam+cChr+fCnttpo+cChr+fCntclb+cChr+fCntcne+cChr
        ?? If(fSendto == "2"," "+fCntimo+" ",fCntimo)+cChr+If(fCntscn=="S","SCANNER",Spac(7))

        nLine ++    ;   nTpeso += nAuxPes
        If fSendto == "2" .and. nLine > 48
           ? Repl("-", nLon)
           ? Padc("***** Continua *****", nLon)
           Eject  ;  nLine:=0  ;  nPag ++  ;  CabRep421()
        EndIf

    Enddo

    If fSendto == "2"
       ? Repl('-', nLon)
       ? "  CONT. 20' : " + Tran(nT20,"9,999") + Space(5) +;
         "TON. : " + Tran(nTp20, "99,999.99") + Space(14) +;
         "TOTAL : " + Tran(nTpeso, "99,999,999.99")
       ? "  CONT. 40' : " + Tran(nT40,"9,999") + Space(5) +;
         "TON. : " + Tran(nTp40, "99,999.99")
       ? Repl('-', nLon)
       ? Padc("***** Fin del Reporte *****", nLon)
       Eject
       ?? TypeLet(L_RESET)
    Else
       ?
       ? "CONT. 20';"+Tran(nT20,"9,999")+";TON. ;"+Tran(nTp20, "99,999.99")+";;"
       ?? "TOTAL;" + Tran(nTpeso, "99,999,999.99")
       ? "CONT. 40';"+Tran(nT40,"9,999")+";TON. ;"+Tran(nTp40, "99,999.99")
    EndIf
    Print_Off()  ;  Mensaje()

    If fSendto == "1"
       CreaXls(PATH_XLS,cFileTxt,nLon+20)
    Else
       ViewFile(cFileTxt,nLon+20,05,01,22,80)
    EndIf
    Ferase(cFileTxt)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabRep421()

   If fSendto == "2"
      ? Padr(Upper(DS_EMPRESA), 40) + Space(43) + "PAGINA : " + Str(nPag,8)
      ? Space(29) + "RELACION DE CONTENEDORES" +Space(30)+ "FECHA  : " + Dtoc(Date())
      ? "SERVICIO: " +fSernum+"   MFTO: "+fSernma
      ? 'NAVE : ' + fNave +'    '+'VIAJE : '+ fServje +'   '+'ETA : '+ Dtoc(fSerflg)
      ? 'ORIGEN : '+ fOrides
      ? '+----+---------------------+----+------------+--------------------+---+------+--+--+--+--+---+-------+'
      ? '| Nro|    Consignatario    |TD-C| Contenedor |     Sello(s)       |Trt|Ton.  |Tm|Tp|Cb|CE|IMO| SINI  |'
      ? '|    |                     |    |            |                    |   |Manif.|  |  |  |  |   |       |'
      ? '+----+---------------------+----+------------+--------------------+---+------+--+--+--+--+---+-------+'
   Else
      ? "RELACION DE CONTENEDORES - SERVICIO : "+fSernum+"   MFTO: "+fSernma
      ? 'NAVE;'+fNave+';VIAJE;'+fServje+';ETA;'+Dtoc(fSerflg)
      ? 'ORIGEN:;'+fOrides
      ? 'Nro;Consignatario;Tipo Desp;Contenedor;Sello(s);Trato;Ton.Manif;Tam;Tipo Carga;Cb;CE;IMO;SINI'
   EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa422()
   Local cFileTxt := FileTmp(), cFilter
   Priva nTotBul  := nTotPes := 0, nLine := 8
   Priva nPag := nItem := 01, lOpc := TRUE, fContrt := "STO"

   Mensaje( "Generando Reporte", " Procesando ", C_ACCION )

   GetInfoServ()

   DbSelect(M_TRATOS, 2)
   DbSeek( fSernum + fContrt )
   Print_On( cFileTxt )
   ?? Typelet(L_CONDENSADO)
   CabRep422()
   While fSernum == Sernum .And. fContrt == Contrt .And. !Eof()
      fConite := Conite ;  fContbm := Contbm
      fConmdr := DARITEM(M_CONOCIMIENTO,1,fSernum+fConite, "Conmdr")
      fPuecod := (M_CONOCIMIENTO)->Puecod
      fPuecod := DARITEM(T_PUERTOS, 1, fPuecod, 'Padl(Puedes,15)')

      DbSelect( M_MERCADERIA, 1 )
      If DbSeek( fSernum+fConite+fContrt ) == FALSE
         Select( M_TRATOS )
         DbSkip()        ;        Loop
      EndIf
      While Sernum == fSernum .And. Conite == fConite .And. !Eof()
         fMerclb := DARITEM(TAB_GENERAL,1,"07" + Merclb, 'Grlids')
         ? If( lOpc == .T., Padl(nItem, 3), Space(3) )  + '  ' + ;
           If( lOpc == .T., fPuecod, Space(15) )        + '  ' + ;
           If( lOpc == .T., fConmdr, Space(25) )        + '  ' + ;
           If( lOpc == .T., Tran(fContbm, '999,999'),Space(7) ) + '  ' + ;
           Tran(Merblt,'99,999') + '  ' + Left(fMerclb, 10)     + '  '  + ;
           Padl(Merdes,38)       + ' '  + Tran(Merpes,'99,999,999.99')
         nLine++
         nTotBul += Merblt    ;    nTotPes += Merpes
         If nLine > 48
            ? Repl("-", 130) ; ? Padc("***** Continua *****", 130)
            Eject   ;   nLine := 0   ;   nPag ++   ;   CabRep422()
         EndIf
         lOpc := FALSE ; DbSkip()
      EndDo

      ? Space(49) + Repl("-", 81)
      ? Space(49) + Tran(fContbm,'999,999') + ;
        Space(02) + Tran(nTotBul, '99,999') + ;
        Space(53) + Tran(nTotPes, '99,999,999.99')
      ? ;  nTotBul := nTotPes := 0 ; nLine += 3
      If nLine > 48
         ? Repl("-", 130)  ;  ? Padc("***** Continua *****", 130)
         Eject   ;   nLine := 0    ;    nPag ++   ;   CabRep422()
      EndIf
      nItem++     ;    lOpc := TRUE
      Select( M_TRATOS )
      DbSkip()
   EndDo
   ? Repl('-', 130)
   ? Padc("***** Fin del Reporte *****", 130)
   Eject
   ?? Typelet(L_CONDENSADO, FALSE)
   Print_Off()  ;  Mensaje()
   ViewFile(cFileTxt,145,5,1,22,78)
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep422()
   ? Padr(Upper(NL_EMPRESA), 40) + Space(73) + "PAGINA : " + Padl(nPag,8)
   ? Space(47) + "RELACION DETALLADA DE CARGA SUELTA "+Space(31) + "FECHA  : " + Dtoc(Date())
   ? "SERVICIO: " +fSernum+"   MFTO: "+fSernma
   ? 'NAVE : ' + fNave + Space(3) + 'VIAJE : '+ fServje + Space(5) + 'ETA : ' + Dtoc(fSerflg) + Space(36) + "HORA   : " + Time()
   ? '----------------------------------------------------------------------------------------------------------------------------------'
   ? 'Nro     Puerto              Conocimiento         Tot.Bl.  Subtot  Tip. Bult.                 Contenido                     Peso   '
   ? '----------------------------------------------------------------------------------------------------------------------------------'
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa423()
   Local cFileTxt := FileTmp()
   Priva nTotBul  := nTotPes := 0, nLine := 8
   Priva nPag := nItem := 1, fContrt := "VEI"

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )

   GetInfoServ()

   DbSelect(M_TRATOS, 2)
   DbSeek( fSernum+fContrt )
   Print_On( cFileTxt )
   ?? Typelet(L_CONDENSADO)
   CabRep423()
   While fSernum == Sernum .And. fContrt == Contrt .And. !Eof()
      fConite := Conite
      fConmdr := DARITEM(M_CONOCIMIENTO,1,fSernum+fConite, "Conmdr")
      fPuecod := (M_CONOCIMIENTO)->Puecod
      fPuedes := DARITEM(T_PUERTOS,1,fPuecod,'Padl(Puedes,16)')

      DbSelect(M_VEHICULOS, 1)
      If DbSeek( fSernum+fConite+fContrt ) == FALSE
         Select( M_TRATOS )
         DbSkip()        ;        Loop
      EndIf
      While Sernum == fSernum .And. Conite == fConite .And. !Eof()
         fVeiclb := DARITEM(TAB_GENERAL,1,"07" + Veiclb, 'Grlids')
         ? Padl(nItem, 3) + '  ' + fPuedes + '  ' + fConmdr + '  ' + ;
           Veiite + '  ' + Veichm +'  '+ Veilla +'  '+ Padl(1, 2) + ' ' + ;
           Padr(Veides,33) + '  ' + Tran(Veipbm, '999,999.99')
         nLine ++
         nTotBul ++     ;     nTotPes += Veipbm
         If nLine > 50
            ? Repl("-", 130) ; ? Padc("***** Continua *****", 130)
            Eject   ;   nLine := 0   ;   nPag ++   ;   CabRep423()
         EndIf
         DbSkip()
      EndDo
      nItem++     ;    lOpc := TRUE
      Select(M_TRATOS)
      DbSkip()
   EndDo
   ? Space(49) + Repl("-", 81)
   ? Space(78) + Tran(nTotBul, '99,999') + ;
     Space(36) + Tran(nTotPes, '999,999.99')
   ?
   ? Repl('-', 130)
   ? Padc("***** Fin del Reporte *****", 130)
   Eject
   ?? Typelet(L_CONDENSADO, FALSE)
   Print_Off()  ;  Mensaje()
   ViewFile(cFileTxt,190,05,01,22,130)
   Ferase(cFileTxt)

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep423()
   ? Padr(Upper(NL_EMPRESA), 40) + Space(73) + "PAGINA : " + Padl(nPag,8)
   ? Space(48) + "RELACION DETALLADA DE VEHICULOS "+Space(33) + "FECHA  : " + Dtoc(Date())
   ? "SERVICIO: " +fSernum+"   MFTO: "+fSernma
   ? 'NAVE : ' + fNave + Space(2) + 'VIAJE : '+ fServje + Space(6) + 'ETA : ' + Dtoc(fSerflg) + Space(36) + "HORA   : " + Time()
   ?'----------------------------------------------------------------------------------------------------------------------------------'
   ?'Nro       Puerto             Conocimiento         Indice      Chasis       Llave                  Unidad                   Peso   '
   ?'----------------------------------------------------------------------------------------------------------------------------------'
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GetInfoServ()
   Select( M_SERVICIOS )
   DbSeek( fSernum )
   fSernav := Sernav; fServje := Servje; fSerflg := Serflg; fSerori:= Serori; fSernma:= Sernma
   fNave   := DarItem(TAB_GENERAL, 1,'03'+fSernav, 'Grlids')
   fOrides := StrTran(DarItem(TAB_GENERAL,1,"70"+fSerori,"Grlids"),";","-")
Return
