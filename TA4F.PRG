*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : TA4f                                                         *
* DESCRIPCION : Listado de Ingreso de Mercaderia.                            *
* AUTOR(ES)   : Alfredo Cordoba Arandia                                      *
* DURACION    : Del 10.09.96 al 10.09.96                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 22.08.06 al 22.08.06                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA4f
   Priva fSernum, fConlin, fTpoMer, cFileTxt, nPag, lSeguir := TRUE, fSendto, cTarifas, FEC_INI:= Ctod("01/01/90"), nCambio
   Priva aFiles := { D_FACTURAS  ,M_MERCADERIA,M_FACTURAS ,M_INGRESOS ,M_SERVICIO ,M_CONOCIMIENTO, M_TRATOS,;
                     M_CONTENEDOR,M_VEHICULOS,M_TARJAS   ,T_BREVETES,;
                     T2_TARIFAS  ,T2_COMISIONES,T_TARIFA_SERV,;
                     M_VOLANTES  ,M_CLIENTES ,T_TARIFAS  ,TAB_GENERAL,M_MERCADERIA }

   nCambio:= DarItem2(T_CAMBIO, 1, Date(), "Tcavve")

   If !Aopen(aFiles)
      Return
   EndIf
   (M_CLIENTES)->( DbSetFilter( {|| Clisit == ACTIVO } ) )
   (M_INGRESOS)->( DbSetFilter( {|| Ingsit <> "A" } ) )

   ShowTecla({"Esc"},{"Salir"}) ; Window(07,16,21,63," Ingreso de Mercader¡a ")
   While lSeguir
      fSernum := Space(06) ; fClicod := Space(6)  ; ffTrfcod := fTrfco2:= fComco2:= Space(02)
      fTpoMer := Space(01) ; fDiaAlm := 0         ; fSerAgm := Space(04)
      fConLin := Space(03) ; fSendto := "2"       ; fMerclm := Spac( 3)
      fIngIni := Ctod("  /  /  ")  ; fIngFin := Date()
      @09,18 Say "Enviar a           ¯" Get fSendto In Sendto Show 20
      @10,18 Say "N£mero de Servicio ¯" Get fSernum In Sernum ;
             View Sernum + ' ' + ;
                  DarItem(TAB_GENERAL,1, "03" + Sernav, 'Left(Grlids,20)') + ;
                  ' V: ' + Servje + ' ' + Dtoc( Serflg ) ;
             Ret Sernum Alias M_SERVICIO ;
             Valid Empty( fSernum ) .Or. Vis_Ok( @fSernum )
      @11,18 Say "Cliente            ¯" Get fClicod In CliCod Show 16;
             When Empty(fSerAgm+fConLin) ;
             Valid Existe(M_CLIENTES,1,fCliCod) .Or. Empty(fCliCod)
      @12,18 Say "Socio de Negocio   ¯" Get ffTrfcod In TrfCod Show 13 ;
             When Empty(fTrfco2+fComco2);
             Valid EXISTE(T_TARIFAS,1,ffTrfcod) .Or. Empty(ffTrfcod)
      @13,18 Say "Nueva Tarifa       ¯" Get fTrfCo2 In TrfCo2 Show 13 Ret Trfcod;
             When Empty(ffTrfcod);
             Valid EXISTE(T2_TARIFAS,1,fTrfCo2) .Or. Empty(fTrfCo2)
    *-@14,18 Say "Comisionista       ¯" Get fComco2 In Comco2 Show 13 Key "1"+fTrfco2 Ret Comcod;
      @14,18 Say "Comisionista       ¯" Get fComco2 In Comco2 Show 13 Key "1" Ret Comcod;
             When Empty(ffTrfcod);
             Valid EXISTE(T2_COMISIONES,1,"1"+fComco2) .Or. Empty(fComco2)
      @15,18 Say "Agente Maritimo    ¯" Get fSerAgm In SerAgm Show 12 ;
             When Empty(fClicod+fConLin);
             Valid Empty(fSerAgm) .Or. EXISTE(TAB_GENERAL,1,"25"+fSerAgm)
      @16,18 Say "Linea              ¯" Get fConLin In ConLin Show 13 ;
             When Empty(fClicod+fSerAgm);
             Valid Empty(fConLin) .Or. EXISTE(TAB_GENERAL,1,"02"+fConLin)
      @17,18 Say "Tipo de Mercader¡a ¯" Get fTpoMer In Tporel Show 15 ;
             Valid Empty(fTpoMer) .Or. EXISTE(TAB_GENERAL,1,"10" + fTpoMer)
      @18,18 Say "Clase Mercaderia   ¯" Get fMerclm In Merclm When !(fTpoMer $ "C.V");
             Valid Empty(fMerclm) .Or. Existe(TAB_GENERAL,1,"01"+fMerclm)
    *-@19,18 Say "De                 ¯" Get fIngIni Valid !Empty(fIngIni)
      @19,18 Say "De                 ¯" Get fIngIni Pict "@D"
      @19,49 Say "Al  " Get fIngFin Pict "@D" Valid fIngFin >= fIngIni .and. fIngFin <= Date()

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC   ;  lSeguir := FALSE
      Else
         Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )

         fIngIni:= If(!Empty(fIngIni),fIngIni,FEC_INI)

         If !Empty(ffTrfcod)
            cTarifas:= T_TARIFAS
         Else
            cTarifas:= T2_TARIFAS
            ffTrfcod := fTrfco2
         EndIf

         cFileTxt := FileTmp()
         Print_On( cFileTxt )
         If fSendto == "2"; ?? TypeLet(L_CONDENSADO); EndIf
         nPag := 1; Task4f()
         If fSendto == "2"; ?? TypeLet(L_CONDENSADO,.F.); EndIf
         Print_Off()
         Mensaje()

         If fSendto == "1"
            CreaXls(PATH_XLS,cFileTxt,300)
         Else
            ViewFile(cFileTxt,260,05,01,22,80,.F.,.T.)
         EndIf

         Ferase(cFileTxt)
      EndIf
   EndDo
   Window()       ;       ShowTecla()
   Aclose(aFiles)
Return

*----------------------------------------------------------------------------*
* Reporte de Contenedores en Existencia.                                     *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Task4f()
   Local lEsdeTSR
   Priva cTitulo1, cTitulo2
   Priva cFiltro, fTarfst := 'P'
   Priva nLin := 99, nPag := 1
   Priva nCnt2 := nCnt4 := nSto := nVei:= nCntTSR:= 0

   cChr:= If(Empty(DL(1))," ",DL(1))

   If !Empty(fClicod)
      cTitulo1 := DARITEM(M_CLIENTES,1,fClicod,'Left(Clides,40)')
   Elseif !Empty(ffTrfcod)
      cTitulo1 := DARITEM(cTarifas,1,ffTrfcod,'AllTrim(Trfdes)')
   Elseif !Empty(fSerAgm)
      cTitulo1 := Left(DarItem(TAB_GENERAL,1,"25"+fSerAgm, 'GrlIds'),25)
   Else
      cTitulo1 := ''
   Endif

   cTitulo3 := If(fIngini <> FEC_INI,dtoc(fIngIni),Spac( 8)) + cChr+"al"+cChr+ dtoc(fIngFin)

   If !Empty(fComco2)
      cTitulo1+= " - "+Daritem(T2_COMISIONES,1,"1"+fComco2,"Comdes")
   EndIf

   If fTpoMer = 'C'
      fTrato := "Contrt $ 'FCL,LCL'"
      cTitulo2 := "Contenedor"
   ElseIF fTpomer = 'M'
      fTrato := "Contrt == 'STO'"
      cTitulo2 := "Mercaderia Suelta"
   ElseIF fTpomer = 'V'
      fTrato := "Contrt == 'VEI'"
      cTitulo2 := "Vehiculos"
   ELSE
      fTrato := ".T."
      cTitulo2 :="Mercaderia en General"
   ENDIF

   cFiltro := fTrato + If(Empty(fSernum),"", " .And. fSernum == Sernum")
   cFiltro += If(Empty(fSerAgm),"", " .And. fSerAgm == DarItem(M_SERVICIO,1, Sernum, 'SerAgm')")
   cFiltro += If(Empty(fConLin),"", " .And. fConLin == DarItem(M_CONOCIMIENTO,1, Sernum+ConIte, 'ConLin')")
   cFiltro += If(Empty(fMerclm),"", " .And. fMerclm == DarItem(M_MERCADERIA,1, Sernum+ConIte+Contrt+If(Contrt $ 'FCL,LCL','  1',Merite), 'Merclm')")
   cAbandono := If(Empty(fDiaAlm),".F.", " Date()-fSerflg <= fDiaAlm")
   aTarclb := {}; nTseimp:= 0; nTseMN:= 0; aTarcl2:= {}


   DbSelect(M_TARJAS, 3)   ;  DbGotop()
   DbSeek( fIngIni, .T. )
   While Tarfta <= fIngFin .And. !Eof()
      If &cFiltro

         If Contrt == 'FL '
           DbSkip()   ;  Loop
         EndIf

         *--
         fInggui:= Spac(15); dTseimp:= 0
         fVolnum:= DARITEM(M_TRATOS,1,Sernum+Conite+Contrt,'Volnum')
         _Clicod:= DARITEM(M_VOLANTES,1,fVolnum,'Clicod')

         If !Empty( fCliCod )
            _Clicod = If(Empty(fVolnum), '',DARITEM(M_VOLANTES,1,fVolnum,'Clicod'))
            If _Clicod != fClicod
              DbSkip()   ;  Loop
            EndIf
         EndIf

         If !Empty( ffTrfcod )
            _Trfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Trfcod')
            If _Trfcod <> ffTrfcod
               DbSkip()   ;  Loop
            EndIf
         EndIf

         If !Empty(fComco2)
            _Comco2:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Comcod')
            If _Comco2 <> fComco2
               DbSkip()   ;  Loop
            EndIf
         EndIf

       *-lExisteLCL:= lEsdeTSR:= .F.; fCnttam:= "  "; fTarcl2:= ""; lTrf_MN:= .F.
         lExisteLCL:= lEsdeTSR:= .F.; fCnttam:= "  "; fTarcl2:= ""; _qCnttpo:= _qCntimo:= _qCntcne:= _qCntscn:= _qCntclb:= fSerori:= ""

         If !Empty(_Clicod)
            fConcon:= DarItem(M_CLIENTES,1,_Clicod,"Left(Clides,25)")
          *-lTrf_MN:= (M_CLIENTES)->Climnd == "S"
         Else
            fConcon := DARITEM(M_CONOCIMIENTO,1,Sernum+Conite,'Left(Concon,25)')
         EndIf

         TRF_MND:= (M_CLIENTES)->Climnd                                                         // 19/07/16

         If Contrt == 'FCL'
            fTarclb := DARITEM(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'If(Empty(Cntnur),Cntnum,Cntnur)')
            fMerdes := DarItem(M_MERCADERIA,1,Sernum+Conite+Contrt+Merite,"Merdes+Merdes_2")
            If Empty(fMerdes)
               fMerdes := DarItem(M_MERCADERIA,1,Sernum+Conite+Contrt,"Merdes+Merdes_2")
            EndIf

            fCnttam := (M_CONTENEDOR)->CntTam; lNoAddTSR:= .T.
           _qCnttpo := allTrim((M_CONTENEDOR)->Cnttpo)
           _qCntcne := (M_CONTENEDOR)->Cntcne
           _qCntclb := (M_CONTENEDOR)->Cntclb
           _qCntscn := (M_CONTENEDOR)->Cntscn
           _qCntimo := (M_CONTENEDOR)->Cntimo
            fSerori := DarItem(M_SERVICIO,1,Sernum,"Serori")

          *-fTarclb := fTarclb + ' ' + fCntTam
            If !(Ascan(aTarcl2,fTarclb) > 0)
               aadd(aTarcl2,fTarclb); lNoAddTSR:= .F.
               If fCntTam == '20';nCnt2++; EndIf
               If fCntTam == '40';nCnt4++; EndIf
            EndIf
            fTarfta := Tarfta; fTarblt:= Tarblt; fTarpes:= Tarpes; fMerobs:= Left(Merobs,20)
            fTarsld := Tarblt-Tarcrf; fSernum:= Sernum
            fConite := Conite; dTsemnd:= " "
            lEsdeTSR:= Existe(T_BREVETES,3,"C"+DarItem(M_INGRESOS,6,fSernum+fTarclb,"Rtrim(Ingpla)"))
            If lEsdeTSR
               fInggui:= (M_INGRESOS)->Inggui
               tTmp   := GetFacnum(fVolnum)

               If !lNoAddTSR
                  If !Empty(tTmp[1])  // Factura por traccion
                     dTsemnd:= tTmp[3]
                     tIte:= DarLastItem(D_FACTURAS,1,tTmp[1],"Facite")
                     dTseimp:= nRound(Val(tTmp[4])/Val(tIte),12,2)
                  Else
                     fTrfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Trfcod')
                     dTrfs_t:= DarItem(T2_TARIFAS,1,fTrfcod,"Trfs_t")
                     dTseimp:= CmbImp(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,'Tseimp',"Tsemnd")
                   *-dTsemnd:= DarItem(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,"Tsemnd")            // 19/07/16
                     dTsemnd:= TRF_MND                                                          // 19/07/16
                  EndIf

                  If dTsemnd == "S"
                     nTseMN+= dTseimp
                  Else
                     nTseimp+= dTseimp
                  EndIf

                  nCntTSR+= 1
               EndIf

            EndIf
         ElseIf Contrt == "LCL"
            fTarcl2 := fTarclb := DARITEM(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'If(Empty(Cntnur),Cntnum,Cntnur)')
            fMerdes := DarItem(M_MERCADERIA,1,Sernum+Conite+Contrt+Merite,"Merdes+Merdes_2")
            fCnttam := (M_CONTENEDOR)->CntTam
           _qCnttpo := allTrim((M_CONTENEDOR)->Cnttpo)
           _qCntcne := (M_CONTENEDOR)->Cntcne
           _qCntclb := (M_CONTENEDOR)->Cntclb
           _qCntscn := (M_CONTENEDOR)->Cntscn
           _qCntimo := (M_CONTENEDOR)->Cntimo
            fSerori := DarItem(M_SERVICIO,1,Sernum,"Serori")
            fTarclb := fTarclb + ' ' + fCntTam
            If Ascan(aTarclb,fTarclb) > 0
               lExisteLCL:= .T.
            Else
               Aadd(aTarclb,fTarclb); nRecno:= Recno(); nHead:= 0
               If fCntTam == '20';nCnt2++; EndIf
               If fCntTam == '40';nCnt4++; EndIf
               fTarblt:= fTarpes:= fTarsld:= 0; fMerobs:= ""
               While Tarfta <= fIngfin .And. !Eof()
                  fAuxclb:= DARITEM(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'If(Empty(Cntnur),Cntnum,Cntnur)')
                  fAuxclb := fAuxclb + ' ' + (M_CONTENEDOR)->(CntTam)
                  If Contrt == "LCL" .And. Ascan(aTarclb,fAuxclb) > 0
                     If nHead < 1
                        fTarfta := Tarfta; fSernum:= Sernum; fConite := Conite; dTsemnd:= " "
                        lEsdeTSR:= Existe(T_BREVETES,3,"C"+DarItem(M_INGRESOS,6,fSernum+fTarclb,"Rtrim(Ingpla)"))
                        If lEsdeTSR
                           nCntTSR++; fInggui:= (M_INGRESOS)->Inggui
                           tTmp   := GetFacnum(fVolnum)

                           If !Empty(tTmp[1])  // Factura por traccion
                              dTsemnd:= tTmp[3]
                              tIte:= DarLastItem(D_FACTURAS,1,tTmp[1],"Facite")
                              dTseimp:= nRound(Val(tTmp[4])/Val(tIte),12,2)
                           Else
                              fTrfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Trfcod')
                              dTrfs_t:= DarItem(T2_TARIFAS,1,fTrfcod,"Trfs_t")
                              dTseimp:= CmbImp(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,'Tseimp',"Tsemnd")
                            *-dTsemnd:= DarItem(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,"Tsemnd")            // 19/07/16
                              dTsemnd:= TRF_MND                                                          // 19/07/16
                           EndIf

                         *-fTrfcod:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Trfcod')
                         *-dTrfs_t:= DarItem(T2_TARIFAS,1,fTrfcod,"Trfs_t")
                         *-dTseimp:= CmbImp(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,'Tseimp',"Tsemnd")
                         *-dTsemnd:= DarItem(T_TARIFA_SERV,1,'T'+dTrfs_t+fCnttam,"Tsemnd")

                           If dTsemnd == "S"
                              nTseMN+= dTseimp
                           Else
                              nTseimp+= dTseimp
                           EndIf

                        EndIf
                        nHead+= 1
                     EndIf
                     fTarblt+= Tarblt; fTarpes+= Tarpes; fTarsld+= (Tarblt-Tarcrf)
                     fMerobs:= Left(Merobs,20)
                  EndIf
                  DbSkip()
               End
               DbGoTo(nRecno)
            EndIf
         ElseIF Contrt $ 'STO'
            fTarclb := DARITEM(TAB_GENERAL,1,'07'+TarClb, 'Grlids')
            fMerdes := DarItem(M_MERCADERIA,1,Sernum+Conite+Contrt+Merite,"Merdes+Merdes_2")
           _qMertpo := (M_MERCADERIA)->Mertpo
           _qMerclb := (M_MERCADERIA)->Merclb
            fTarfta := Tarfta; fTarblt:= Tarblt; fTarpes:= Tarpes; fMerobs:= Left(Merobs,20)
            fTarsld := Tarblt-Tarcrf; fSernum:= Sernum
            fConite := Conite; dTsemnd:= " "
            nSto += Tarpes
         ElseIF Contrt == 'VEI'
            fTarclb := DARITEM(M_VEHICULOS,1,Sernum+Conite+Contrt+Merite,'If(Empty(Veichr),Veichm,Veichr)')
            fMerdes := (M_VEHICULOS)->Veides
           _qMertpo := ""
           _qMerclb := ""
            fTarfta := Tarfta; fTarblt:= Tarblt; fTarpes:= Tarpes; fMerobs:= Left(Merobs,20)
            fTarsld := Tarblt-Tarcrf; fSernum:= Sernum
            fConite := Conite; dTsemnd:= " "
            nVei += Tarblt
         ENDIF
         *--

         If !lExisteLCL
            If nLin > 56
              Head4f()
            EndIf
            cTmp = DarItem(M_SERVICIO,1,fSernum, 'SerNav')
            cVia = iif(cTmp="VTE","T ","M ")
            cSerNma = (M_SERVICIO)->(SerNma)
            cTmp = DarItem(TAB_GENERAL,1,'03'+cTmp, 'Left(Grlids,17)')
            fTarclb:= If(!Empty(fTarcl2),fTarcl2,fTarclb)
            ?  Dtoc(fTarfta)+cChr+Tran(fTarblt,"999999")+cChr+PadR(fTarclb,20)+cChr+fCnttam+cChr
            ?? If(Empty(cChr),Left(fMerdes,30),fMerdes)+cChr+Trans(fTarpes,"9,999,999.99")+cChr+Tran(fTarsld,"999999")+cChr
            ?? fConcon+cChr+fSernum+'-'+Padl(AllTrim(fConIte),3,'0')+cChr+cVia+cChr+cSerNma+cChr+fVolNum+cChr
              If lEsdeTSR .and. !Empty(fVolnum)
                 ?? tTmp[1]+cChr+tTmp[2]
              Else
                 ?? Spac( 8)+cChr+Spac( 8)
              EndIf
              ?? cChr+cTmp+cChr+If(lEsdeTSR,"*"," ")+cChr+fInggui+cChr+Tran(dTseimp,'@R 9,999.99')+cChr+dTsemnd+cChr
              If !(Contrt $ "STO.VEI")
                 If fSendto == "2"
                    ?? PadR(_qCnttpo,3)+cChr+PadR(_qCntclb,3)+cChr
                    ?? PadR(_qCntcne,3)+cChr+PadR(_qCntscn,3)
                 Else
                    ?? _qCnttpo+cChr+_qCntclb+cChr+_qCntcne+cChr+_qCntscn
                 EndIf
              Else
                 _nS:= If(fSendto == "2",3,0)
                 ?? PadR(_qMertpo,3)+cChr+PadR(_qMerclb,3)+cChr+Spac(_nS)+cChr+Spac(_nS)
              EndIf
              ?? cChr+fMerobs
            nLin++
         EndIf

      Endif
      dbSkip()
   Enddo
   If fSendto == "2"
      ? Repli("-",240)
   EndIf
   ? "Cnt '20  "+cChr+"==>"+cChr+Tran(nCnt2,"9,999")
   ? "Cnt '40  "+cChr+"==>"+cChr+Tran(nCnt4,"9,999")
   ? "Suelta   "+cChr+"==>"+cChr+Tran(nSto/1000,"9,999,999.999")
   ? "Vehiculos"+cChr+"==>"+cChr+Tran(nVei,"9,999")
   ? "Cnt TSR  "+cChr+"==>"+cChr+Tran(nCntTSR,"9,999")
   ? "Traccion US$"+cChr+"==>"+cChr+Tran(nTseimp,"99,999,999.999")
   ? "Traccion S/."+cChr+"==>"+cChr+Tran(nTseMN,"99,999,999.999")
 *-? "Traccion S/."+cChr+"==>"+cChr+Tran(nTseimp,"99,999,999.999")  // 01/05/08
   If fSendto == "2"
      Foot4f()
   EndIf
Return


Procedure Head4f()
   If nPag >1 .and. fSendto == "2"
      Foot4f()
   EndIf

   If fSendto == "2"
      ? "TERMINAL DE ALMACENAMIENTO ALMUSA"+Space(156)+"FECHA : "+Dtoc(Date())
      ? PadC("INGRESO DE MERCADERIAS",205)
      ? PadC(cTitulo2,205,' ')
      ? PadC(cTitulo3,205,' ')
      ? cTitulo1
      If !Empty(fMerclm)
         ? TypeLet(L_NEGRITA)+"CLASE MER: "+DarItem(TAB_GENERAL,1,"01"+fMerclm,"Upper(Grlids)")+TypeLet(L_NEGRITA,.F.)
      EndIf
      ? Space(189)+"PAGINA:     "+Trans(nPag++,"9999")
      ? Repli("-",240)
      ? "Ingreso  Bultos             Clase                 Descripcion               Peso    Saldo        Consignatario       Servic Ite V Manifiesto  Volante  Factura   Fecha        Nave         T      Guia #     Traccion M Tpo Clb Cne Scn "+PadC("Observaciones",15)
      ? Repli("-",240)
   ElseIf fSendto == "1" .and. nLin == 99
      ? "TERMINAL DE ALMACENAMIENTO ALMUSA"
      ? "INGRESO DE MERCADERIAS"
      ? cTitulo2
      ? cTitulo3
      ? cTitulo1
      If !Empty(fMerclm)
         ? DarItem(TAB_GENERAL,1,"01"+fMerclm,"Upper(Grlids)")
      EndIf
      ? "Ingreso;Bultos;Clase;Tm;Descripcion;Peso;Saldo;Consignatar;Servicio;Via;Manifiesto;Volante;Factura;Fecha;Nave;T;Guia #;Traccion;M;Tpo;Clb;Cne;Scn;Observaciones"
   EndIf
   nLin=8
Return

Procedure Foot4f()
   ? Repli("-",240)
   Eject
   nLin=0
Return

Procedure GetFacnum(fVolnum)
   Local nSele:= Select()
   Local cReturn:= Spac(8)+";"+Spac(8)

   DbSelect(M_FACTURAS,1)
 *-DbGobottom()
 *-If !Empty(fVolnum)
 *-   DbSeek(fVolnum)
 *-EndIf
   If !Empty(fVolnum) .and. DbSeek(fVolnum)
      While fVolnum == Volnum .and. !eof()
         If Facsit <> "0" .and. Facttr > 0
            cReturn:= &("Facnum+';'+Dtoc(Facfre)+';'+Facmnd+';'+Str(Facttr,12,2)")
            Exit
         EndIf
         DbSkip()
      End
   EndIf
   Select(nSele)

Return(Split(cReturn,";"))
