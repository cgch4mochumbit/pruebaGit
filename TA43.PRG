*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : AL43                                                        *
* DESCRIPCION : Relaci¢n de volantes emitidos                                *
* AUTOR(ES)   : Raul Nieves Rodriguez                                        *
* DURACION    : Del 99.99.99 al 99.99.99                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta43()
   Priva fSernum, fFecini, fFecfin, fFecaux, lSeguir := TRUE, cFecha:= "19900101", fSernav
   Priva aFile := { M_SERVICIO, M_CONOCIMIENTO, M_TRATOS, M_VOLANTES,;
                    T_AGENCIAS, TAB_GENERAL }

   If !Aopen( aFile )
      Aclose( aFile )  ;  Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"}) ; Window(10,18,15,59, " Volantes Emitidos ")
   While lSeguir
      fFecini:= fFecfin:= Ctod(""); fSernum:= Spac( 6); fSernav:= Spac( 3)
      @12,20 Say "Servicio ¯" Get fSernum In Sernum View Sernum + ' ' +  ;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +     ;
             ' V: ' + Servje + ' ' + Dtoc( Serflg ) Ret Sernum Alias     ;
             M_SERVICIO Valid Empty(fSernum) .Or.;
             ( PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO, 1,fSernum ) )
      @12,44 Say "Nave¯" Get fSernav In Sernav Show 0 When Empty(fSernum) Valid Existe(TAB_GENERAL,1,"03"+fSernav) .Or. Empty(fSernav)
      @13,20 Say "Del      ¯" Get fFecini When Empty(fSernum+fSernav)
      @13,44 Say "Al   "      Get fFecfin When !Empty(fFecini) Valid fFecfin >= fFecini .And. ;
             !Empty(fFecfin) .And. fFecfin <= Date() .Or. Lastkey() == ARROW_UPP

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC  ;   lSeguir := FALSE
      Else ; Ta431()
      EndIf
   EndDo
   Window()        ;       ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TA431
   Local cFileTxt := FileTmp()
   Priva nLine := 0, nPag := Ite := 1, cFilter, nLon:= 98

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )

   fFecaux:= fFecini
   If Empty(fFecini)
      fFecini:= Stod(cFecha)
      fFecfin:= Date()
   EndIf

   cFilter := "Volfre <= fFecfin" + ;
              If(!Empty(fSernum)," .And. fSernum == Sernum1","") +;
              If(!Empty(fSernav)," .And. fSernav == fSernav1","")

   Print_On( cFileTxt )
   ?? TypeLet(L_12_CPP)
   CabRep43()

   DbSelect( M_VOLANTES, 2 )
   DbSeek(Dtos(fFecini), TRUE)
   While Volfre <= fFecfin .And. !Eof()
      Sernum1 := DARITEM(M_TRATOS,3,Volnum,'Sernum')
      Conite1 := DARITEM(M_TRATOS,3,Volnum,'Conite')
      fSernav1:= DarItem(M_SERVICIO,1,Sernum1,"Sernav")
      If &cFilter
         ? Padl(Ite, 3) + " " + Volnum + If(Empty(Volite),"    ","-"+Volite) + " " + ;
           Dtoc(Volfre) + " " + If(Volsit == "A", Padc("*** ANULADO ***",20), ;
           DARITEM(T_AGENCIAS,1,Agecod,'Left(Agedes,20)')) + " " + Sernum1 + " " + ;
           DarItem(TAB_GENERAL,1,"03"+fSernav1,'Left(Grlids,15)') + " " + ;
           DARITEM(M_CONOCIMIENTO, 1, Sernum1+Conite1, 'Conlin') + " " + ;
           DARITEM(M_CONOCIMIENTO, 1, Sernum1+Conite1, 'Puecod') + " " + ;
           DARITEM(M_CONOCIMIENTO, 1, Sernum1+Conite1, 'Left(Conhjo, 20)')
         nLine++
         If nLine > 48
            ? Repl("-", nLon) ; ? Padc("***** Contin£a *****", nLon)
            Eject   ;   nLine := 0   ;   nPag++   ;  CabRep43()
         EndIf
         Ite++
      EndIf
      DbSkip()
   EndDo
   ? Repl('-', nLon)
   ? Padc("***** Fin del Reporte *****", nLon)
   Eject
   ?? TypeLet(L_RESET)
   Print_Off() ;  Mensaje()
   ViewFile(cFileTxt,nLon+20,5,1,22,78)
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep43()
   ? Padr(Upper(NL_EMPRESA),40) + Space(25) + "PAGINA : " + Padl(nPag, 3)
   ? Space(32) + "VOLANTES EMITIDOS" + Space(16) + "FECHA  : " + Dtoc(Date())
   ? "Servicio : " + fSernum + Space(11) + "Del " + ShortDate(fFecaux) + " al " + ;
     ShortDate(fFecfin) + Space(11) + "HORA   : " + Time()
   ?'--------------------------------------------------------------------------------------------------'
   ?'Ite   Volante     Fecha        Agencia         Servc.      Nave       Lin Pto      Conocimiento   '
   ?'--------------------------------------------------------------------------------------------------'
Return
