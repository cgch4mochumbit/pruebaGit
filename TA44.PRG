*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : TA44                                                         *
* DESCRIPCION : Listado de Tarjas Pendientes                                 *
* AUTOR(ES)   : Raul Nieves Rodriguez                                        *
* DURACION    : Del 99.99.99 al 99.99.99                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta44
   Priva fSernum, lSeguir := TRUE
   Priva aFile := { M_SERVICIO, M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA,;
                    M_CONTENEDOR, M_VEHICULOS, TAB_GENERAL }

   If !Aopen( aFile )
      Aclose( aFile )  ;  Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"}) ; Window(11,19,15,60, " Control de Tarjas ")
   While lSeguir
      @13,31 Say "Servicio ¯" Get fSernum In Sernum View Sernum + ' ' +  ;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +     ;
             ' V: ' + Servje + ' ' + Dtoc( Serflg ) Ret Sernum Alias     ;
             M_SERVICIO Valid !Empty( fSernum ) .And. Vis_Ok( @fSernum )

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC  ;   lSeguir := FALSE
      Else ; Rep44()
      EndIf
   EndDo
   Window()      ;       ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure REP44
   Local cFileTxt := FileTmp()
   Priva nLine := 0, nPag := 1

   Mensaje(" Generando Reporte ", " Procesando ", C_ACCION)

   DbSelect(M_TRATOS, 2)  ;   DbGotop()
   Print_On( cFileTxt )   ;  CabRep44()
   While !Eof()
      If fSernum == Sernum .And. If(Contrt == 'FCL' .Or. Contrt == 'VEI', + ;
         Contcn - Contcr != 0, Contbm - Contbr != 0)
         fConite := Conite    ;    fContrt := Contrt
         fFalsob := If(Contrt == 'FCL'.Or.Contrt == 'VEI',Contcn-Contcr, Contbm-Contbr )
         fCondma := DARITEM(M_CONOCIMIENTO,1,Sernum+Conite,'Left(Condma,30)')
         ? Conite + Space(02) + Contrt + Space(02) + fCondma + Space(02)  + ;
           If(Contrt == 'FCL' .Or. Contrt == 'VEI', Tran(Contcn,' 999,999'),+;
           Tran(Contbm,' 999,999')) + Space(04) + ;
           If(Contrt == 'FCL' .Or. Contrt == 'VEI', Tran(Contcr,' 999,999'),+;
           Tran(Contbr,' 999,999')) + Space(02) + Tran(fFalsob,' 999,999')
         Control()
         If     Contrt == "FCL"
            ProFcls()
         ElseIf Contrt == "STO" .Or. Contrt == "LCL" .Or. Contrt == "FL "
            ProStos()
         ElseIf Contrt == "VEI"
            ProVeis()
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
Procedure PROFCLS
   DbSelect(M_CONTENEDOR, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum == fSernum .And. Conite == fConite .And. Contrt == fContrt
      If Cntpre == 0
         ? Space(10) + Tran(Cntnum, "@R 9999 999999-9") + Space(02) + ;
           Cnttam + Space(02) + Cnttpo
         Control()
      EndIf
      DbSkip()
   EndDo
   ? ; Control() ; Select(M_TRATOS)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PROSTOS
   DbSelect(M_MERCADERIA, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum == fSernum .And. Conite == fConite .And. Contrt == fContrt
      If Merblt - Merbre != 0
         ? Space(10) + Tran(Merblt, ' 999,999') + Space(01) + Merclb + ;
           Space(01) + If(fContrt != "STO",Space(8),Tran(Merbre,' 999,999')) +;
           Space(01) + Merdes
         Control()
      EndIf
      DbSkip()
   EndDo
   ? ; Control() ; Select(M_TRATOS)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PROVEIS
   DbSelect(M_VEHICULOS, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum == fSernum .And. Conite == fConite .And. Contrt == fContrt
      If Veipre == 0
         ? Space(10) + Veichm + Space(4) + Veiclb
         Control()
      EndIf
      DbSkip()
   EndDo
   ? ; Control() ; Select(M_TRATOS)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep44
   ? Padr(Upper(NL_EMPRESA), 40) + Space(21) + "PAGINA : " + Padl(nPag, 8)
   ? Space(30) + "CONTROL DE TARJAS"
   ? Space(29) + "( Servicio "+ fSernum + " )" + Space(13) + "FECHA  : " + Dtoc(Date())
   ?'------------------------------------------------------------------------------'
   ?'Ord Trato             Marcas             Bul.Manif.  Bul.Recib.  Fal/Sob      '
   ?'------------------------------------------------------------------------------'
Return
*------------------------------------------------------------------------------*
*                                                                              *
*                                                                              *
*------------------------------------------------------------------------------*
Function CONTROL()
   nLine++
   If nLine > 48
      ? Repl("-", 78) ; ? Padc("***** Continua *****", 78)
      ?  ;  Eject  ;  nLine := 0  ;  nPag++  ;  CabRep44()
   EndIf
Return
