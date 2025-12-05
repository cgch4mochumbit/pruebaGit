*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA46b                                                     *
* DESCRIPCION : Listados de Facturas Canceladas por Cliente ( Tracci¢m ). *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 09.10.96 al 09.10.96                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA46b
  Priv lContinue := TRUE , nCol := 19 , nFil := 10
  Priv cCondi := "LastKey() != 27.And.fTiprep == 'R'"
  Priv fFecini := fFecfin := Date(), fTiprep, fAgecod
  Priv aClientes := {}, aTraccion := {}, nPag, nLin, nLong, cAgedes, cFiletxt
  Priv aFile := { M_CONOCIMIENTO, M_FACTURAS, T_AGENCIAS, TAB_GENERAL, M_SERVICIO,;
                  T_CAMBIO, M_CLIENTES }
  Priva _Trfcod, _Factor, _Facttr, _Factse

  If !Aopen( aFile )
     Aclose( aFile )  ;  Return
  EndIf

  (M_CLIENTES)->( DbSetFilter( {|| Clisit == ACTIVO } ) )
  (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO } ) )
  Window(nFil,nCol,nFil+06,nCol+41, " Facturas Canceladas X Cliente")
  ShowTecla({"Esc "}, {"Salir"})

  While lContinue
    fTiprep := " " ; fAgecod := Space(4) ; aClientes := {} ; aTraccion := {}
    @nFil+02,nCol+02 Say "Reporte    ¯" Get fTiprep In Tiprep Show 12
    @nFil+03,nCol+02 Say "Ag. Aduana ¯" Get fAgeCod In AgeCod Show 20 Alias T_AGENCIAS;
                           Valid Empty(fAgeCod).Or.Existe(T_AGENCIAS,1,fAgeCod)
    @nFil+04,nCol+02 Say "Del        ¯" Get fFecIni
    @nFil+04,nCol+25 Say "Al ¯" Get fFecFin Valid fFecFin >= fFecIni .And.  ;
                          fFecFin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor( ON ) ; Read ; SetCursor( OFF)
    If LastKey() == ESC ; lContinue := FALSE
    ElseIf  &cCondi     ; TraresXcliente()
    ElseIf !&cCondi     ; TradetXcliente()
    EndIf
  End
  Window() ; ShowTecla()
  Aclose( aFile )

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure TradetXcliente()
   Loca nI := 0
   Priv fTfactde  := fTfactal := fTfactse  := fTfactdc := 0
   Priv fTfactce  := fTfactig := fTfactsol := fTfacttr := 0
   Priv fTfactdol := fTfactga := 0

   cFileTxt := FileTmp() ; nPag := 1 ; nLin := 0 ; nLong := 206
   cAgedes := IIf(!Empty(fAgeCod),DarItem(T_AGENCIAS,1,fAgeCod,"PadL(Upper(AgeDes),23)"),Space(23))

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   Print_On( cFileTxt )
   ?? TypeLet( L_CONDENSADO) ; CabRep46B()
   Saveclientes()
   For nI = 1 To Len( aClientes )
       ShowValores( aClientes[nI] )
       DbGoTop()
   Next
   ? Repl('=', nLong)
   ? 'TOTALES ACUMULADOS ¯ '+Space(46)+Tran(fTfactde,'9,999,999.99')+' '+Tran(fTfactal,'9,999,999.99');
     +'        '+Tran(fTfactdc,'9,999,999.99')+' '+Tran(fTfacttr,'9,999,999.99')+'  '+;
     Tran(fTfactce,'9,999,999.99')+' '+Tran(fTfactse,'9,999,999.99')+' '+;
     Tran(fTfactga,'9,999,999.99')+' '+;
     Tran(fTfactig,'9,999,999.99')+' '+Tran(fTfactsol,'99,999,999.99')+' '+;
     Tran(fTfactdol,'99,999,999.99')
   ? Repl('-', nLong)
   ? PadC("***** Fin del Reporte ****", nLong)
   ?? TypeLet( L_CONDENSADO, FALSE)
   Eject
   Print_Off()  ;  Mensaje()
   ViewFile(cFileTxt,215,05,01,22,78)
   Ferase(cFileTxt)
 Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure Saveclientes
   Loca nLastArea := Select()
   DbSelect( M_CLIENTES,1 ) ; DbGoTop()
   While !Eof()
*-   If Clicod != '99999 '
        AADD(aClientes,Clicod)
        AADD(aTraccion,0.00)
*-   EndIf
     DbSkip()
   End
   Select( nLastArea )
 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
  Procedure ShowValores( aArray )

   Loca fFactde  := fFactal   := fFactse  := fFactdc := 0
   Loca fFactce  := fFactig   := fFactsol := fFacttr := 0
   Loca fFactdol := ffFactdol := fFactga  := 0
 *-Loca cFiltro  := "Facfca <= fFecfin" +;
 *-                  If(!Empty(fAgeCod),".And. fAgeCod == AgeCod",".And.Agecod == '2846'")+;
 *-                  ".And.fClicod == Clicod"
   Loca cFiltro  := "Facfca <= fFecfin" +;
                     If(!Empty(fAgeCod),".And. fAgeCod == AgeCod","")

   Priv fClicod  := aArray

   ? ' '+fClicod+' - '+DARITEM(M_CLIENTES,1,fClicod,'Left(Clides,40)')

   DbSelect( M_FACTURAS,3 )
   ( M_FACTURAS ) -> ( DbSeek( Dtos( fFecIni ),TRUE ) )
   While Facfca <= fFecFin .And. !Eof()
     If &cFiltro
        nTcavve := DARITEM(T_CAMBIO,1,Facfca,'Tcavve')
        fFactdol := FacTot / nTcavve
        fAgeDes := DarItem(T_AGENCIAS,1,AgeCod,"PadL(Upper(AgeDes),23)")

      * _Buscar := Volnum+Volite
      * DbSelect(M_VOLANTES,1)
        _Buscar := SerNum+ConIte
        DbSelect(M_CONOCIMIENTO,1)
        DbSeek(_Buscar)
        If Left(Trfcod,1) == "F"
           _Trfcod:= Trfcod
           _Factor:= Daritem(TAB_GENERAL,1,_Trfcod+"T","Val(Grlids)")
           _Facttr:= Round((M_FACTURAS)->Facttr*_Factor,2)
           _Factse:= (M_FACTURAS)->Facttr-_Facttr
        Else
           _Facttr:= (M_FACTURAS)->Facttr
           _Factse:= (M_FACTURAS)->Factse
        EndIf
        Select(M_FACTURAS)

        ? ' '+Facnum+' '+FacTip+' '+Dtoc(Facfca)+' '+fAgeDes+' '+;
        Sernum+' '+Conite+'  '+Volnum+'  '+Tran(Factde,'9,999,999.99')+' '+;
        Tran(Factal,'9,999,999.99')+' '+Tran(Factpd,'999.99')+'    '+;
        Tran(Factdc,'99,999.99')+' '+Tran(_Facttr,'9,999,999.99')+'  '+Tran(Factce,'9,999,999.99')+' '+;
        Tran(_Factse,'9,999,999.99')+' '+Tran(Factga,'9,999,999.99')+' '+;
        Tran(Factig,'9,999,999.99')+' '+;
        Tran(Factot,'99,999,999.99')+' '+Tran(fFactdol,'99,999,999.99')
        fFactde += Factde ; fFactal += Factal ; fFactce   += Factce
        fFactse += _Factse; fFactig += Factig ; fFactsol  += Factot
        fFactdc += Factdc ; fFacttr += _Facttr; ffFactdol += fFactdol
        fFactga += Factga
        nLin += 1
        SaltoPagina()
     EndIf
     DbSkip()
   End
   ? Space(67)+Repl('-', 12)+' '+Repl('-', 12)+' '+Repl('-', 6)+' '+Repl('-', 12)+' '+;
     Repl('-', 12)+' '+Repl('-', 13)+' '+Repl('-', 12)+' '+Repl('-', 12)+' '+;
     Repl('-', 12)+' '+Repl('-',13)+' '+Repl('-', 13)
   ? Space(67)+Tran(fFactde,'9,999,999.99')+' '+Tran(fFactal,'9,999,999.99');
     +'        '+Tran(fFactdc,'9,999,999.99')+' '+Tran(fFacttr,'9,999,999.99')+'  '+;
     Tran(fFactce,'9,999,999.99')+' '+ Tran(fFactse,'9,999,999.99')+' '+;
     Tran(fFactga,'9,999,999.99')+' '+ Tran(fFactig,'9,999,999.99')+' '+;
     Tran(fFactsol,'99,999,999.99')+' '+Tran(ffFactdol,'99,999,999.99')
   ? ''
     fTfactde  += fFactde  ; fTfactal += fFactal ; fTfactdc  += fFactdc
     fTfactce  += fFactce  ; fTfactse += fFactse ; fTfactig  += fFactig
     fTfactsol += fFactsol ; fTfacttr += fFacttr ; fTfactdol += ffFactdol
     fTfactga += fFactga
     nLin += 3
     SaltoPagina()
  Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure TraresXcliente()
   Loca nI := 0
   Loca fFactde  := fFactal   := fFactse   := fFactdc := 0
   Loca fFactce  := fFactig   := fFactsol  := fFacttr := 0
   Loca fFactdol := ffFactdol := fTraccion := fFactga := 0
 *-Loca cFiltro  := "Facfca <= fFecfin" +;
 *-                  If(!Empty(fAgeCod),".And. fAgeCod == AgeCod",".And.Agecod == '2846'")
   Loca cFiltro  := "Facfca <= fFecfin" +;
                     If(!Empty(fAgeCod),".And. fAgeCod == AgeCod","")

   cFileTxt := FileTmp() ; nPag := 1 ; nLin := 0 ; nLong := 67

   Saveclientes()
   DbSelect( M_FACTURAS,3 )
   ( M_FACTURAS ) -> ( DbSeek( Dtos( fFecIni ),TRUE ) )

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   Print_On( cFileTxt ) ; CabRep46B( FALSE )
   While Facfca <= fFecFin .And. !Eof()
     If &cFiltro
      * _Buscar := Volnum+Volite
      * DbSelect(M_VOLANTES,1)
        _Buscar := SerNum+ConIte
        DbSelect(M_CONOCIMIENTO,1)
        DbSeek(_Buscar)
        If Left(Trfcod,1) == "F"
           _Trfcod:= Trfcod
           _Factor:= Daritem(TAB_GENERAL,1,_Trfcod+"T","Val(Grlids)")
           _Facttr:= Round((M_FACTURAS)->Facttr*_Factor,2)
           _Factse:= (M_FACTURAS)->Facttr-_Facttr
        Else
           _Facttr:= (M_FACTURAS)->Facttr
           _Factse:= (M_FACTURAS)->Factse
        EndIf
        Select(M_FACTURAS)
        SumtracXcliente()
        fFactde += Factde ; fFactal += Factal ; fFactce   += Factce
        fFactse += _Factse; fFactig += Factig ; fFactsol  += Factot
        fFactdc += Factdc ; fFacttr += _Facttr; ffFactdol += fFactdol
        fFactga += Factga
     EndIf
     DbSkip()
   End
   For nI =  1 To Len(aClientes)
       If aTraccion[nI] > 0.00
          ? ' '+aClientes[nI]+' '+Daritem(M_CLIENTES,1,aClientes[nI],'Left(Clides,40)')+;
            Space(5)+Tran(aTraccion[nI],'99,999,999.99')
            fTraccion += aTraccion[nI]
            nLin += 1
            SaltoPagina( FALSE )
       EndIf
   Next
   ? Space(53)+Repli('-',13)
   ? Space(20)+'TOTAL EN SOLES        ->'+Space(9)+Tran(fTraccion,'99,999,999.99')
   ? Space(53)+Repli('=',13)
   ? Repl('-', nLong)
   ? PadC("***** Fin del Reporte ****", nLong)
   Eject
   Print_Off()  ;  Mensaje()
   ViewFile(cFileTxt,85,05,01,22,78)
   Ferase(cFileTxt)
 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
  Procedure SumtracXcliente
    Loca nI := 0
  *-For nI = 1 To Len(aClientes)
      *-If aClientes[nI] == Clicod
        If (nI:= Ascan(aClientes,Clicod)) >0
           aTraccion[nI] += _Facttr
        EndIf
  *-Next
  Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabRep46B( lValor )
   Loca cAgencia := Space(43) , cHead := Space(84)+Space(16)+"FACTURAS CANCELADAS"+Space(72)
   IIf( !Empty(cAgedes), cAgencia := "Agencia : "+cAgedes+Space(10),"")
   fRange := '   '+"Del "+ShortDate(fFecini)+" Al "+ShortDate(fFecfin)+'  '

   If lValor == NIL .Or. lValor == TRUE
      ? "ALMUSA - TERMINAL DE ALMACENAMIENTO"+Space(156)+"PAGINA: "+PadL(nPag,8)
      ? cHead+"FECHA : "+Dtoc(Date())
      ? cAgencia+Space(51)+fRange+Space(66)+"HORA  : "+Time()
      ? "+--------+-+--------+-----------------------+------+----+---------+------------+------------+------+------------+------------+-------------+------------+------------+------------+-------------+-------------+"
      ? "|Factura |T| Fecha  |        Agencia        | Serv |Item| Volante |  Descarga  | Almacenaje | Dcto | Tot.Dcto.  |  Tracci¢n  | Cons.Elect. | Ord.Trab   | Gasto.Adm. |   I.G.V.   |  Total S/.  |  Total US$  |"
      ? "+--------+-+--------+-----------------------+------+----+---------+------------+------------+------+------------+------------+-------------+------------+------------+------------+-------------+-------------+"
   Else
      ? 'ALMUSA - TERMINAL DE ALMACENAMIENTO'+Space(16)+'PAGINA:'+PadL(nPag,9)
      ? Space(17)+'RESUMEN DE TRACCION POR CLIENTE'+Space(3)+'FECHA : '+Dtoc(Date())
      ? Space(17)+fRange+Space(3)+'HORA  : '+Time()
      ?'+------+--------------------------------------------+-------------+'
      ?'|C¢digo|                Cliente                     |     S/.     |'
      ?'+------+--------------------------------------------+-------------+'
   EndIf
 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
  Procedure SaltoPagina(lPage)
    Local nPage := If( lPage != NIL, 44, 40)
    If nLin >= nPage
       ? Repl('-', nLong)
       ? PadC("***** Continua *****",nLong)
       ? ; Eject ; nPag++ ; nLin := 0 ;  CabRep46B(lPage)
    EndIf
  Return
