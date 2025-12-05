*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : AL4E                                                         *
* DESCRIPCION : Ingresos x Facturar x Servicio                               *
* AUTOR(ES)   : Alfredo Cordova Arandia                                      *
* DURACION    : Del 23.12.96 al 23.12.96                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 20.10.23 al 20.10.23                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta4E()
   Priva fSernum, lSeguir := TRUE, fSendto:= "2"
   Priva aFile := { M_SERVICIO, M_CONOCIMIENTO, M_TRATOS, M_TARJAS,;
                    TAB_GENERAL, M_FACTURAS, T_TARIFA_DESC, T_TARIFA_ALMA,;
                    T_TARIFA_SERV, M_CONTENEDOR, M_MERCADERIA, T_CAMBIO,;
                    M_ORDEN_TRAB, M_VOLANTES, M_CLIENTES, M_CON_VACIOS,;
                    M_PERIODOS,M_CNT_VACIOS, T2_TARIFAS }

   If !Aopen( aFile )
      Aclose( aFile )  ;  Return
   EndIf

   (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO  }) )

   TRF_MND:= "D"; fClicod:= ""
   nCambio      := DarItem(T_CAMBIO, 1, Date(), "Tcavve")
   Min_DESCARGA := CmbImp(T_TARIFA_SERV,1,'2'+'01',"Tseimp","Tsemnd")
   Min_ALMACENA := CmbImp(T_TARIFA_SERV,1,'2'+'02',"Tseimp","Tsemnd")
   Tar_ELECTRIC := CmbImp(T_TARIFA_SERV,1,'2'+'03',"Tseimp","Tsemnd")
   nGAFact      := DarItem(T_TARIFA_SERV, 1, '205', 'Tseimp')

   ShowTecla({"Esc"}, {"Salir"})
   Window(09,18,14,59, " Ingresos por Facturar Aprox ")
   While lSeguir
      @11,20 Say "Enviar a ¯" Get fSendto In Sendto Show 15
      @12,20 Say "Servicio ¯" Get fSernum In Sernum View Sernum + ' ' +  ;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +     ;
             ' V: ' + Servje + ' ' + Dtoc( Serflg ) Ret Sernum Alias     ;
             M_SERVICIO Valid Empty(fSernum) .Or. ;
             ( PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO,1,fSernum ) )

      SetCursor( ON )
      Read
      SetCursor( OFF )
      If Lastkey() != ESC
         ProTa4E()
      Else
         lSeguir := FALSE
      EndIf
   EndDo
   Window()        ;       ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProTa4E()
   Local cFileTxt := FileTmp(), nLine, cFilter, fTarfst := "P"
   Local aTdes, aTalm, aTser, aTtra, aTcel, aTigv, aTtol, aTgad
   Priva cChr:= If(fSendto == "2"," ",";"), cChr_2:= If(fSendto == "2"," ","")

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
   cCondicion := "'P' == Tarfst" + If(Empty(fSernum), "",;
                 ".And. fSernum == Sernum" ) + ".And. !Eof()"

 *-nCambio := DarItem(T_CAMBIO,1,Date(), "Tcavve")
   Select( M_SERVICIOS )
   DbSeek( fSernum )
   fNavdes := DarItem(TAB_GENERAL,1, '03'+Sernav, 'Grlids')
   fNavdes := If(Empty(fSernum), Space(60),;
              Padr(Rtrim(fNavdes) +' V.'+ Rtrim(Servje) +' del '+ Dtoc(Serflg), 60))

   Print_On( cFileTxt )
   If fSendto == "2"
      ?? Typelet(L_CONDENSADO)
   EndIf
   nPag  := 1   ;  fFacrgp := "10"  ;  CabRep4E()
   nLine := aTsol := aTdes := aTalm := 0
   aTser := aTtra := aTcel := aTigv := aTtol := aTgad:= 0

   *----------------------- X Factuar Importaci¢n -----------------------*
   DbSelect(M_TARJAS, 4)
   DbSeek( fTarfst + If(Empty(fSernum), "", fSernum) )
   While &cCondicion
       xSernum := Sernum

       (M_SERVICIOS)->( DbSeek(xSernum) )
       fSerfud:= (M_SERVICIOS)->Serfud
       fSerori:= (M_SERVICIOS)->Serori

     *-fFactdf := Date()-fSerfud
       While fTarfst+xSernum == Tarfst+Sernum .And. !Eof()
          fConite := Conite
          ( M_CONOCIMIENTO )->( DbSeek(xSernum+fConite) )
          fConhjo := ( M_CONOCIMIENTO )->Conhjo
          fCondma := ( M_CONOCIMIENTO )->(Left(Condma, 27))
          fConcon := ( M_CONOCIMIENTO )->(Left(Concon, 30))
          fComcod := ( M_CONOCIMIENTO )->Comcod

          fTracod := fTrdcod := fTrfs_t:= "00"; fTracud:= "S"; fTrfs_p:= 0
          If Empty(fComcod)
             fComcod:= "00"
          EndIf
          fFactdf := Date()-fSerfud

          fTrfCod := ( M_CONOCIMIENTO )->(TrfCod)
          If !Empty( fTrfCod )
             fTracod := DarItem(T2_TARIFAS, 1, fTrfCod,"TraCod")
             fTrdcod := (T2_TARIFAS)->Trfs_d
             fTrfs_t := (T2_TARIFAS)->Trfs_t
             fTracud := (T2_TARIFAS)->Tracud
             fTrfs_p := (T2_TARIFAS)->(Val(Trfs_p))
          EndIf
          fFactdf := Date()-fSerfud + If(fTracud == 'S', 1, 0)
          fMinDes := (T2_TARIFAS)->MinDes
          fMinAlm := (T2_TARIFAS)->MinAlm

          While fTarfst+xSernum+fConite == Tarfst+Sernum+Conite .And. !Eof()
             fContrt := Contrt
             fContvm := DarItem(M_TRATOS, 1, xSernum+fConite+fContrt,"Contvm")
             fContpr := (M_TRATOS)->Contpr
             fVolnum := (M_TRATOS)->Volnum
             fConcbr := (M_TRATOS)->Concbr
             fClicod := DarItem(M_VOLANTES, 1, fVolnum,"Clicod")

             nMaxVol := Max(fContvm, Round(fContpr/1000,3)) ; lDias:=.F.
             fFactde := fFactal := fFactse := fFacttr := 0
             fFactce := fFactig := fFactot := nItems  := 0

             While fTarfst+xSernum+fConite+fContrt == Tarfst+Sernum+Conite+Contrt .And. !Eof()
                If Tarblt-Tarcfr > 0
                   CalXfacturar()
                EndIf
                DbSkip()
             Enddo

             fFactse := LeeTrabajos( fVolnum )
             fFactga := nRound(nGAFact * (fFactde+fFactal+fFactse+fFacttr+fFactce),11,2)
             fFactig := nRound(IMP_IGV * (fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga),11,2)
             fFactot := fFactde+fFactal+fFactse+fFacttr+fFactce+fFactga+fFactig
             fFacSol := nRound(fFactot*nCambio,11,2)

             ? If(fSendto == "2"," ","")+ xSernum +cChr+ fConite +cChr+cChr_2+ fConhjo +cChr+cChr_2+ fCondma +cChr+;
               fContrt +cChr+cChr_2+ fConcon +cChr+cChr_2+ Tran(fFactde, '999,999,999.99') +cChr+cChr_2+;
               Tran(fFactal,'999,999,999.99') +cChr+cChr_2+ Tran(fFactse,'999,999,999.99') +cChr+cChr_2+;
               Tran(fFacttr,'999,999,999.99') +cChr+cChr_2+ Tran(fFactce,'999,999,999.99') +cChr+cChr_2+Tran(fFactga,'999,999,999.99') +cChr+cChr_2+;
               Tran(fFactig,'999,999,999.99') +cChr+cChr_2+ Tran(fFactot,'999,999,999.99') +cChr+cChr_2+;
               Tran(fFacSol,'999,999,999.99')

               aTdes += fFactde  ;  aTalm += fFactal  ;  aTser += fFactse
               aTcel += fFactce  ;  aTigv += fFactig  ;  aTtra += fFacttr
               aTtol += fFactot  ;  aTsol += fFacSol  ;  aTgad += fFactga; nLine ++

             If fSendto == "2" .and. nLine > 48
                ? Repl("-", 232) ; ? Padc("***** Contin£a *****", 232)
                Eject   ;   nLine := 0   ;   nPag++   ;  CabRep4E()
             EndIf
          Enddo
       Enddo
   Enddo

 *  *----------------------- X Factuar CNTS Vacios -----------------------*
 *  For I:=1 To 2
 *     cCondicion := "fTarfst == "+If(I=1,"Cntcpl", "Cntcpa") + ".And. !Eof()"
 *     DbSelect(M_CNT_VACIOS, 2+I)
 *     DbSeek( fTarfst )
 *     While &cCondicion
 *
 *        DbSkip()
 *     Enddo
 *  Next

   If fSendto == "2"
      ? Repl('-', 246)
      ? " T O T A L E S    : " + Space(85) +;
        Tran(aTdes, '999,999,999.99') +'  '+ Tran(aTalm,'999,999,999.99') +'  '+;
        Tran(aTser, '999,999,999.99') +'  '+ Tran(aTtra,'999,999,999.99') +'  '+;
        Tran(aTcel, '999,999,999.99') +'  '+ Tran(aTgad,'999,999,999.99') +'  '+Tran(aTigv,'999,999,999.99') +'  '+;
        Tran(aTtol, '999,999,999.99') +'  '+ Tran(aTsol,'999,999,999.99')
      ? Repl('-', 246)
      ? Padc("***** Fin del Reporte *****", 246)
      Eject
      ?? Typelet(L_CONDENSADO, FALSE)
   Else
      ? ";;;;;;"+Tran(aTdes, '999,999,999.99') +cChr+ Tran(aTalm,'999,999,999.99') +cChr+;
        Tran(aTser, '999,999,999.99') +cChr+ Tran(aTtra,'999,999,999.99') +cChr+;
        Tran(aTcel, '999,999,999.99') +cChr+ Tran(aTgad,'999,999,999.99') +cChr+Tran(aTigv,'999,999,999.99') +cChr+;
        Tran(aTtol, '999,999,999.99') +cChr+ Tran(aTsol,'999,999,999.99')
   EndIf
   Print_Off(); Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,300)
   Else
      ViewFile(cFileTxt,260,05,01,22,80,.F.,.T.)
   EndIf
   Ferase(cFileTxt)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep4E()
   Local cTitle:= "INGRESOS X FACTURAR APROXIMADOS" + If(Empty(fSernum),"",;
                  " - SERVICIO "+fSernum)

   If fSendto == "2"
      ? Padr(DS_EMPRESA, 40) + Space(175) + "PAGINA : " + Padl(nPag, 8)
      ? Space(84) + Padc(cTitle, 53) +Space(78)+ "FECHA  : " + Dtoc(Date())
      ?'NAVE : ' + fNavdes + Space(148) + "HORA   : " + Time()
      ?'+------+----+--------------------------+---------------------------+---+--------------------------------+--------------+---------------+---------------+---------------+---------------+---------------+---------------+---------------+---------------+'
      ?'|Servi.|Nro.|       Conocimiento       |   Marcas y Contramarcas   |Tra|         Consignatario          |   Descarga   |  Almacenaje   |   Servicios   |   Tracci¢n    |  C.Electrico  |     G.Adm.    |     I.G.V.    |     Total     |     Total     |'
      ?'|      |    |                          |                           |   |                                |              |               |               |               |               |               |               |      US$      |      S/.      |'
      ?'+------+----+--------------------------+---------------------------+---+--------------------------------+--------------+---------------+---------------+---------------+---------------+---------------+---------------+---------------+---------------+'
      *  999999 999  9999999999999999999999999  .........!.........!....... !!!  .........!.........!.........!  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99  999,999,999.99
   Else
      ? DS_EMPRESA
      ? cTitle
      ?'NAVE ;'+fNavdes
      ?'Servi.;Nro.;Conocimiento;Marcas y Contramarcas;Tra;Consignatario;Descarga;Almacenaje;Servicios;Tracci¢n;C.Electrico;G.Adm;I.G.V.;Total US$;Total S/'

   EndIf

Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CalXfacturar()
    Local nArea := Select(), fAuxtdf, fTradco, fAuxtdc, nVolfac, I, cKeySeek

    cKeySeek:= xSernum+fConite+fContrt
    If fContrt == "FCL"
       fTratcn := DarItem(M_CONTENEDOR, 1, cKeySeek+Merite, 'Cnttam')
       fCntclb := Left((M_CONTENEDOR)->Cntclb, 2)
       fCntcne := (M_CONTENEDOR)->Cntcne
       fTratpm := (M_CONTENEDOR)->(Rtrim(Cnttpo))
       fCntnum_2:= (M_CONTENEDOR)->Cntnum_2
       fTratpc := 'CNT'
       fTrdclm := "C" + If(fTratcn == "40","40","20")
       fTrdclb := fTratcn+'P'
       fTraccn := If(fCntclb == 'RF', 'R', ' ')
    Else
       fCntnum_2:= ""
       fTratcn := fCntclb := Space(2)
       fTrdclb := Tarclb  ;  fTraccn := fCntcne := Space(1)
       If fContrt=="VEI"
          fTratpm := "N"  ;  fTrdclm := "VEI"  ;   fTratpc := "VEI"
       Else
          fTrdclm := DarItem(M_MERCADERIA,1, cKeySeek+Merite, 'Merclm')
          fTrdclm := iif( fTrdclm == "VEI","VEI","STO" )
          fTratpm := (M_MERCADERIA)->Mertpo    ;   fTratpc := "MER"
       EndIf
    EndIf

    *--------------------- Calculando la Descarga -------------------*
    If Empty( Tarfcd )
       lCntnum_2:= !Empty(fCntnum_2)

       If fContrt == "FCL" .Or. lCntnum_2
          fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'TrdC'+fTratcn+If(fTratpm <> "P","",fTratpm),"Trdmnd")
          fFactde += fTrdimp
         _qCnttpo := allTrim((M_CONTENEDOR)->Cnttpo)
         _qCntimo := (M_CONTENEDOR)->Cntimo
          fTseimp := CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+fTratcn, 'Tseimp',"Tsemnd")
          fFacttr += fTseimp
       Else
          fTrdimp := CmbImp(T_TARIFA_DESC, 1, fTrdcod+fSerori, 'Trd'+fTrdclm,"Trdmnd",If(fTrdclm == "STO",15,11),If(fTrdclm == "STO",10,2))
          fFactde += Round(fTrdimp*(Tarpes/1000), 2)
          If fContrt # "VEI" // Traccion
             fTseimp := CmbImp(T_TARIFA_SERV, 1, 'T'+fTrfs_t+'MS', 'Tseimp',"Tsemnd")
             fTsefrm := strTran(allTrim((T_TARIFA_SERV)->Tsefrm),CRLF,"")
             If Empty(fTsefrm)
                fTseabs := (T_TARIFA_SERV)->Tseabs
                fFacttr += nRound(fTseimp*If(fTseabs == "S",1,(Tarpes/1000)), 11,2)
             Else
                fFacttr += &fTsefrm
             EndIf
          EndIf
       EndIf
       nItems ++
    EndIf

    If fMinDes == 'S'
       fFactde := If(fFactde<MIN_DESCARGA .And. nItems>0, MIN_DESCARGA, fFactde)
    EndIf

    *--------------------- Calculando el Almacenaje -----------------*

    If fContrt != "FCL"
       fTarpes := Tarpes * (Tarblt-Tarcfr) / Tarblt
       nVolfac := nMaxVol*fTarpes/fContpr
    EndIf

    fAuxtdf := fFactdf; fAuxtdc:= 0
    Select( T_TARIFA_ALMA )
    DbSeek( fTracod+fTratpc+fTratpm+fTratcn+fTraccn )
    uTradls:= Tradls; uTramnd:= Tramnd

    If Val(fConcbr) > 0
       uTradls:= Val(fConcbr)
    ElseIf !(fComcod $ COM_EXO_DL) .and. (fContrt == "FCL" .Or. !Empty(fTratcn)) .and. fTratpm <> "P" .and. ;
            fSernum >= SERNUM_DL .and. Str(uTradls,2) <= Str(TRADLS_MAX,2)
       uTradls:= DLtoCom(uTradls)
    EndIf

    fAuxtdf := If(fAuxtdf+fAuxtdc>uTradls, fAuxtdf,;
               If(fAuxtdf>uTradls, fAuxtdf-Tradls, 0))
    fTradls := If( fTracod='00', 0, uTradls)

    If fAuxtdf+fAuxtdc > uTradls
       If fAuxtdc>uTradls
          fAuxtdc := fAuxtdc-uTradls
       Else
          fAuxtdf := fAuxtdf+fAuxtdc - uTradls   ;   fAuxtdc := 0
       EndIf
    EndIf

    I:= 0; lDias:= If(fAuxtdf > 0, .T., .F.)
    While I<4 .And. fAuxtdf > 0
       cPad := Str(++I,1)

       If fAuxtdc > Tradc&cPad
          fTradco := 0   ;   fAuxtdc -= Tradc&cPad
       Else
          fTradco := Tradc&cPad-fAuxtdc  ; fAuxtdc := 0
          fTradco := If(fAuxtdf>fTradco, fTradco, fAuxtdf)
          fAuxtdf := If(fAuxtdf>fTradco, fAuxtdf-fTradco, 0)
       EndIf

       cFrm:= "Traic"+cPad
       If uTramnd <> TRF_MND
          cFrm += If(uTramnd == "D","*","/")+"nCambio"
       EndIf
       uTraicPad:= nRound(&cFrm,10,4)

       If fContrt == "FCL" .Or. !Empty(fTratcn)
          fFactal+= nRound(uTraicPad * fTradco, 11,2)
       Else
          nMaxPes:= nRound(fTarpes/1000,12,3)
          If fContrt == "STO"
             nMaxPes:= Max(nVolFac,nMaxPes)
          EndIf
          If fTrfs_p > 0 .and. fContrt == "STO"       // Cobro x Rango
             If Date() > DarLastItem(M_PERIODOS,1,fVolnum,"Facfff")
                fFactal := NuevoPrdo(fVolnum,nMaxPes); I:= 5
             EndIf
          Else
             fFactal += nRound(uTraicPad * fTradco * nMaxPes, 11,2)
          EndIf
       EndIf
    Enddo

    *--------------------- Calculando Consumo Elect.-----------------*
    Select( nArea )
    If fCntclb+fCntcne == 'RFS' .And. Empty(Tarfce)
       fFactce += Tar_ELECTRIC * fFactdf
    EndIf

    If fMinAlm == 'S'
      fFactal := If(fFactal<Min_ALMACENA, Min_ALMACENA, fFactal)
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function LeeTrabajos( Volnum1 )
   Local nArea := Select(), nAux := 0

   DbSelect(M_ORDEN_TRAB,2)
   DbSeek('P'+Volnum1)
   While "P"+Volnum1 == Ordsit+Volnum .and. !eof()
      cFrm:= allTrim(Str(Ordimp,10,2))
      If Ordmnd <> TRF_MND
         cFrm += If(Ordmnd == "D","*","/")+"nCambio"
      EndIf
      nAux+= nRound(&cFrm,11,2)
      DbSkip()
   End

 *-DbEval({|| nAux += Ordimp },,{|| 'P'+Volnum1 == Ordsit+Volnum },,,.T.)
   Select( nArea )

Return( nAux )
