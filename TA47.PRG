*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Reportes                                                     *
* PROGRAMA    ¯ TA47                                                         *
* DESCRIPCION ¯ Reporte de tarjas ingresadas                                 *
* AUTOR(ES)   ¯ R.E.N.R.                                                     *
* DURACION    ¯ Del 99.99.99 al 99.99.99                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta47
   Priva fSernum, fFecini := fFecfin := Date(), lSeguir := TRUE
   Priva aFiles := { M_SERVICIO, M_CONTENEDOR, M_VEHICULOS, ;
                     M_TARJAS, TAB_GENERAL }

   If !Aopen(aFiles)
      AClose(aFiles) ; Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"}) ; Window(10,18,15,59," Tarjas Ingresadas ")
   While lSeguir
      @12,20 Say "Servicio ¯" Get fSernum In Sernum View Sernum + ' ' +  ;
             DarItem(TAB_GENERAL,1, '03' + Sernav, 'Left(Grlids,20)') +  ;
             ' V: ' + Servje + ' ' + Dtoc( Serflg ) Ret Sernum Alias     ;
             M_SERVICIO Valid Empty( fSernum ) .Or.;
             ( PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO, 1,fSernum ) )
      @13,20 Say "Del      ¯" Get fFecini
      @13,44 Say "Al   "      Get fFecfin Valid fFecfin >= fFecini .And. ;
             !Empty(fFecfin) .And. fFecfin <= Date() .Or. Lastkey() == ARROW_UPP

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC  ;   lSeguir := FALSE
      Else    ;   Rep47()
      EndIf
   EndDo
   Window()  ;  ShowTecla()
   Aclose(aFiles)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep47
   Local cFileTxt := FileTmp()
   Priva nLine := 0, nPag := nIte := 1, cFilter, fTarnum, fNumcnt

   Mensaje( "  Generando Reporte  ", " Procesando ", C_ACCION )

   cFilter := "Tarfta <= fFecfin" + ;
              If(!Empty(fSernum), " .And. fSernum == Sernum", "")

   Print_On( cFileTxt )    ;    DbSelect(M_SERVICIO, 1)

   If DbSeek( fSernum )
      fNomnav := Sernav + Space(01) + DARITEM(TAB_GENERAL,1,"03"  +  ;
                 Sernav, 'Left(Grlids,30)') + Space(01) + Dtoc(Serflg)
   Else     ;    fNomnav := Space(43)
   EndIf

   CabRep47()  ;  DbSelect(M_TARJAS, 3)

   DbSeek(Dtos(fFecini), TRUE)
   While Tarfta <= fFecfin .And. !Eof()
      fTarnum := Tarnum 
      If &cFilter
         If nIte > 1   ;     ?    ;    nLine++    ;    Control47()    ;   EndIf
         If Contrt  != 'FCL' .And. Contrt != 'VEI' .And. Contrt != 'STO'
            fNumcnt := DARITEM(M_CONTENEDOR,1,Sernum+Conite+Contrt+Tarite,'Cntnum')
         Else  ;  fNumcnt := Space(0)
         EndIf
         ? Tarnum + ' ' + Dtoc(Tarfta) + ' ' + Tarpvt + '   ' + Sernum + '   ' + ;
           Contrt + ' ' + Tran(fNumcnt,"@R 9999 999999-9")
         nLine += 1     ;      nIte++      ;     Control47()
         If     Contrt == 'STO' .Or. Contrt == 'FL ' .Or. Contrt == 'LCL'
            ? '  Tar.Det  Fecha               Marcas              Bultos' + ;
              ' Cls    Peso    Zona'
            nLine++  ;   Control47()   ;  Mercaderia()
         ElseIf Contrt == 'FCL'
            ? '    Contenedor   Tm  Tara   Peso'
            nLine++  ;   Control47()   ;  Contenedor()
         ElseIf Contrt == 'VEI'
            ? '  Chasis               Peso    Llave'
            nLine++  ;   Control47()   ;   Vehiculos()
         EndIf
      EndIf
      DbSkip()
   EndDo
   ? Repl('-', 78)
   ? Padc("***** Fin del Reporte *****", 78)
   Eject  ;  Print_Off() ;  Mensaje()
   ViewFile(cFileTxt,100,5,1,22,78)
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure MERCADERIA
   While Tarnum == fTarnum
      ? '  ' + Tarntd + ' ' + Dtoc(Tarftd) + ' ' + Left(Tardma, 30) + ' ' + ;
        Tran(Tarblt,'999,999') + ' ' + Tarclb + ' ' + Tran(Tarpes,'999,999.99') + ;
        ' '  + Tarubi
      nLine++  ;  Control47()
      DbSkip()
   EndDo
   DbSkip(-1)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CONTENEDOR
   Priva fCntnum, Cntnum1, Cntnum2, fCnttam, fCnttre, Sernum1
   fCntnum := DARITEM(M_CONTENEDOR,1, Sernum+Conite+Contrt+Merite, 'Cntnum')
   Cntnum1 := SubStr(fCntnum, 5, 7)    ;    Cntnum2 := SubStr(fCntnum, 1, 4)
   fCnttam := (M_CONTENEDOR)->Cnttam ; Sernum1 := Sernum ; fCnttre := Tara()
   ? '  ' + Tran(fCntnum, "@R 9999 999999-9") + '  ' + fCnttam + ' ' + ;
     Tran(fCnttre, '99,999') + ' ' + Tran(Tarpes,'999,999')
   nLine++  ;  Control47()
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure VEHICULOS
   fVeichr := DARITEM(M_VEHICULOS,1,Sernum+Conite+Contrt+Merite,'Veichr')
   If Empty( fVeichr )   ;   fVeichr := (M_VEHICULOS)->Veichm   ;   EndIf
   fVeilla := (M_VEHICULOS)->Veilla
   ? '  ' + fVeichr + ' ' + Tran(Tarpes,'999,999') + '   ' + fVeilla
   nLine++  ;  Control47()
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TARA
   Priva fTara := 0
   DbSelect(M_CONTENEDOR, 2) 
   DbSeek(Sernum1 + Cntnum1 + Cntnum2)
   While Sernum == Sernum1 .And. SubStr(Cntnum,5,7) == Cntnum1 .And. SubStr(Cntnum,1,4) == Cntnum2
      fTara := fTara + Cnttre
      DbSkip()
   EndDo
   Select( M_TARJAS )
Return( fTara )
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep47()
   ? Padr(Upper(NL_EMPRESA),40) + Space(21) + "PAGINA : " + Padl(nPag, 8)
   ? Space(30) + "TARJAS INGRESADAS" + Space(14) + "FECHA  : " + Dtoc(Date())
   ? If(Empty(fSernum),Space(11),"Servicio : ") + fNomnav + Space(07) + "HORA   : " + Time()
   ?'------------------------------------------------------------------------------'
   ?'Tar.Gen  Fecha   Vehiculo  Servicio Trato                                     '
   ?'------------------------------------------------------------------------------'
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Control47()
   If nLine > 50
      ? Repl("-", 78) ; ? Padc("***** Contin£a *****", 78)
      Eject   ;   nLine := 0   ;   nPag++   ;   CabRep47()
   EndIf
Return