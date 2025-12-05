*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : TA45                                                         *
* DESCRIPCION : Listado de Mercader¡a en Existencia.                         *
* AUTOR(ES)   :
* DURACION    : Del 10.09.96 al 10.09.96                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA45
   Priva cFileTmp := FileTmp("Dbf"), fSerini:= "007861"
   Priva fSernum, fConlin, fTpoMer, cFileTxt, nPag, lSeguir := TRUE
   Priva fTpoDia, fSendto, lExt, nExt, cTarifas, __nLen:= 316, fCntclb

   Priva aFiles := { T_DUASXMERC, M_INGRESOS, M_SERVICIO, M_CONOCIMIENTO, M_TRATOS,M_FACTURAS,;
                     T_LIGADOS,M_CONTENEDOR, M_VEHICULOS, M_TARJAS,T_FERIADOS,;
                     M_DESGLOSE,M_VOLANTES, M_CLIENTES, T_TARIFAS,T2_TARIFAS,TAB_GENERAL,;
                     T2_COMISIONES,D_FACTURAS, M_MERCADERIA, T_CHASIS }

   Priva aStruct := { {"SerNum", "C", 6, 0}, {"ConIte", "C", 3, 0}, ;
                      {"Sernma", "C",10, 0}, {"Cnttam", "C", 2, 0}, ;
                      {"ConTrt", "C", 3, 0}, {"DesNav", "C",13, 0}, ;
                      {"SerFud", "D", 8, 0}, {"ConHjo", "C",20, 0}, ;
                      {"TarBlt", "N", 6, 0}, {"TarClb", "C",18, 0}, ;
                      {"TarPes", "N",11, 2}, {"TarCrf", "N", 6, 0}, ;
                      {"TarPer", "N", 9, 2}, {"ConCon", "C",21, 0}, ;
                      {"Actnum", "C",16, 0}, {"Acttpo", "C", 2, 0}, ;
                      {"ConCan", "L", 1, 0}, {"MerIte", "C", 3, 0}, ;
                      {"ConCra", "C", 5, 0}, {"Merobs", "C",88, 0}, ;
                      {"MerDes", "C",60, 0}, {"Tarclb_2","C", 6, 0},;
                      {"Merobs_2","C",30,0}, {"Volnum","C", 8,0},;
                      {"Fecabd", "D", 8, 0}, {"Damnum","C",17,0},;
                      {"Damfnm", "D", 8, 0}, {"Damflv","D", 8, 0},;
                      {"Damcnl", "C", 1, 0}, {"Damtpd","C", 2, 0}}

   DbCreate(cFileTmp, aStruct);    cFileTmp:=Left(cFileTmp,8)

   If !Aopen(aFiles) .Or. !Netuse(cFileTmp,,FALSE)
      Aclose(aFiles)  ;  Return
   EndIf

   Index On SerNum+ConIte To &cFileTmp
   (M_CLIENTES)->( DbSetFilter( {|| Clisit == ACTIVO } ) )
   (M_INGRESOS)->( DbSetFilter( {|| Ingsit <> "A" } ) )

   ShowTecla({"Esc"},{"Salir"}) ; Window(06,16,23,63," Mercaderia en Existencia ")
   While lSeguir
      fSernum := Space(06) ; fClicod := Space(6)  ; fTrfCod := fTrfco2:= fComco2:= Space(02)
      fTpoMer := Space(01) ; fDiaAlm := 0         ; fTpodia := "C"
      fSendto := "2"       ; fShwtpo := "00"      ; fMerclm := Spac( 3)
      fCntclb:= "  "       ; fAbdper := Spac( 4)

      @08,18 Say "Enviar a           ¯" Get fSendto In Sendto Show 20
      @09,18 Say "N£mero de Servicio ¯" Get fSernum In Sernum ;
             View Sernum + ' ' + ;
                  DarItem(TAB_GENERAL,1, "03" + Sernav, 'Left(Grlids,20)') + ;
                  ' V: ' + Servje + ' ' + Dtoc( Serfud ) ;
             Ret Sernum Alias M_SERVICIO ;
             Valid Empty( fSernum ) .Or. Vis_Ok( @fSernum )
      @10,18 Say "Cliente            ¯" Get fClicod In CliCod Show 16 ;
             When Empty(fConLin) ;
             Valid Existe(M_CLIENTES,1,fCliCod) .Or. Empty(fCliCod)
      @11,18 Say "Socio de Negocio   ¯" Get fTrfCod In TrfCod Show 13 ;
             When Empty(fTrfco2+fComco2);
             Valid EXISTE(T_TARIFAS,1,fTrfCod) .Or. Empty(fTrfCod)
      @12,18 Say "Nueva Tarifa       ¯" Get fTrfCo2 In TrfCo2 Show 13 Ret Trfcod;
             When Empty(fTrfcod);
             Valid EXISTE(T2_TARIFAS,1,fTrfCo2) .Or. Empty(fTrfCo2)
      @13,18 Say "Comisionista       ¯" Get fComco2 In Comco2 Show 13 Key "1" Ret Comcod;
             When Empty(fTrfcod);
             Valid EXISTE(T2_COMISIONES,1,"1"+fComco2) .Or. Empty(fComco2)
      @14,18 Say "Linea              ¯" Get fConLin In ConLin Show 13 ;
             When Empty(fClicod);
             Valid EXISTE(TAB_GENERAL,1,"02"+fConlin) .Or. Empty(fConlin)
      @15,18 Say "Tipo de Mercader¡a ¯" Get fTpoMer In Tporel Show 15 ;
             Valid Empty(fTpoMer) .Or. EXISTE(TAB_GENERAL,1,"10" + fTpoMer)
      @16,18 Say "Clase Contenedor   ¯" Get fCntclb In Cntclb When fTpoMer == "C";
             Valid Empty(fCntclb) .Or. Existe(TAB_GENERAL,1,"09"+fCntclb)
      @17,18 Say "Clase Mercaderia   ¯" Get fMerclm In Merclm When fTpoMer <> "V";
             Valid Empty(fMerclm) .Or. Existe(TAB_GENERAL,1,"01"+fMerclm)
      @18,18 Say "Mostrar            ¯" Get fShwtpo In Shwtpo Show 20
      @19,18 Say "Conteo de Dias     ¯" Get fTpoDia In TpoDia Show 15 When !(fShwtpo $ "00.61");
             Valid !Empty(fTpoDia)
      @20,18 Say "Dias Almacenaje    ¯" Get fDiaAlm Picture "9,999" When !(fShwtpo $ "00.61");
             Valid fDiaAlm >= 0
      @21,18 Say "Periodo a Informar ¯" Get fAbdper Pict('@R 99/99') When fShwtpo == "61" Valid ValFecha(@fAbdper) .Or. Lastkey() == ARROW_UPP
      @21,45 Say "(aa/mm)"
      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC   ;  lSeguir := FALSE
      Else
         Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )

         If !Empty(fTrfcod)
            cTarifas:= T_TARIFAS
         ElseIf !Empty(fTrfco2)
            cTarifas:= T2_TARIFAS
            fTrfcod := fTrfco2
         EndIf

       *-cTarifas := If(!Empty(fTrfcod),T_TARIFAS,If(!Empty(fTrfco2),T2_TARIFAS,""))
       *-fTrfcod  := If(!Empty(fTrfco2),fTrfco2,fTrfcod)

         cFileTxt := FileTmp() ;  Print_On( cFileTxt )  ; nPag := 1
         lExt = (fCliCod = "201600")
         nExt = If(lExt,11,0)
         If fSendto == "2"; ?? TypeLet(L_12_CPP)+TypeLet(L_CONDENSADO); EndIf
         Task45()
         If fSendto == "2"; ?? TypeLet(L_RESET) ; EndIf
         Print_Off()       ;      Mensaje()

         If fSendto == "1"
            CreaXls(PATH_XLS,cFileTxt,__nLen+120)
         Else
            ViewFile(cFileTxt,__nLen+20,05,01,22,80,.F.,.T.)
         EndIf

         Ferase(cFileTxt)
         ( cFileTmp )->( __DbZap() )
      EndIf
   EndDo
   Window()       ;       ShowTecla()
   Aclose(aFiles)
   ( cFileTmp )->( DbCloseArea() )
   Ferase(cFileTmp+".dbf") ; Ferase(cFileTmp + ".ntx")
Return

*----------------------------------------------------------------------------*
* Reporte de Mercaderia en Existencia.                                       *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Task45()
   Local nTotC20:= nTotC40:= nTotVei:= nTotSto:= 0, nRes:= 88-If(fSendto == "2",46,0)
   Priva dAbandono:= Ctod(''), lCancelado
   Priva cTitulo1, cTitulo2, cFiltro, fTarfst := 'P', nLin := 99, nPag := 1
   If !Empty(fClicod)
      cTitulo1 := DARITEM(M_CLIENTES,1,fClicod,'Left(Clides,40)')
   ElseIf !Empty(fTrfcod)
      cTitulo1 := DARITEM(cTarifas,1,fTrfcod,'AllTrim(Trfdes)')
   Else
      cTitulo1 := ''
   Endif

   If !Empty(fComco2)
      cTitulo1+= " - "+Daritem(T2_COMISIONES,1,"1"+fComco2,"Comdes")
   EndIf

   If fTpoMer = 'C'
      fTrato := "Contrt == 'FCL'"
      fTrato += If(!Empty(fCntclb)," .and. fCntclb == DarItem(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'Rtrim(Cntclb)')","")
      cTitulo2 := PadC("Contenedor",21)
   ElseIF fTpomer = 'M'
      fTrato := "Contrt $ 'STO,LCL'"
      cTitulo2 := PadC("Mercaderia Suelta",21)
   ElseIF fTpomer = 'V'
      fTrato := "Contrt == 'VEI'"
      cTitulo2 := PadC("Vehiculos",21)
   ELSE
      fTrato := ".T."
      cTitulo2 :="Mercaderia en General"
   ENDIF

   cFiltro := fTrato + If(Empty(fSernum),"", " .And. fSernum == Sernum")
   cFiltro += If(fShwtpo $ "00.05.61",If(fShwtpo == "61"," .and. .T.","")," .and. "+;
              If(fShwtpo == "04","!Empty(Actnum+Acttpo)","fShwtpo == Acttpo"))
   cFiltro += If(Empty(fMerclm),"", " .And. fMerclm == DarItem(M_MERCADERIA,1, Sernum+ConIte+Contrt+If(Contrt $ 'FCL,LCL','  1',Merite), 'Merclm')")

 *-if fTpodia = "U"
 *-  cAbandono := If(Empty(fDiaAlm),".F.", "DiasUtiles(fSerfud,@dAbandono) <= fDiaAlm")
 *-else
 *-  cAbandono := If(Empty(fDiaAlm),".F.", "(Date()-fSerfud) <= fDiaAlm")
 *-endif

   DbSelect(M_TARJAS, 2)   ;  DbGotop()
   DbSeek( fTarfst )
   While Tarfst == fTarfst .And. !Eof()
      If &cFiltro

         *--
         If !Empty( fCliCod )
            fVolnum = DarItem(M_TRATOS,1,Sernum+Conite+Contrt,'Volnum')
            _Clicod = If(Empty(fVolnum), '',DARITEM(M_VOLANTES,1,fVolnum,'Clicod'))
            If _Clicod != fClicod
              DbSkip()   ;  Loop
            EndIf
         EndIf

         If !Empty( fTrfcod )
            _Trfcod = DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'TrfCod')
            If _Trfcod <> fTrfcod
               DbSkip()   ;  Loop
            EndIf
         EndIf

         If !Empty(fComco2)
            _Comco2:= DarItem(M_CONOCIMIENTO,1,Sernum+Conite,'Comcod')
            If _Comco2 <> fComco2
               DbSkip()   ;  Loop
            EndIf
         EndIf

         If !Empty( fConLin )
            _ConLin = Daritem(M_CONOCIMIENTO,1,Sernum+Conite,'ConLin')
            If _ConLin <> fConLin
               DbSkip()   ;  Loop
            EndIf
         EndIf

         fSernav := DARITEM(M_SERVICIO,1,Sernum,'Sernav')
         fSerfud := (M_SERVICIO)->(If(!Empty(Serfud), Serfud,;
                                If(!Empty(Serflg), Serflg, Date())) )
       *-lCancelado = iIf( Str(TarBlt,6) == Str(TarCfr,6), .T., .F.)    &&  Actualizacion 19/03/04
         lCancelado = .F.                                               //  No muestra glosa de Facturado - 25/11/10


       *-If &cAbandono .Or. !(&cAbandono) .and. !(Tarblt-Tarcrf > 0) .and. Tarblt <> 0
       *-   DbSkip()   ;  Loop
       *-Endif

         If !(Tarblt-Tarcrf > 0) .and. Tarblt <> 0
            DbSkip(); Loop
         EndIf

         oActnum_2:= ""; oActfem_2:= Ctod(""); oFecabd:= Ctod("")
         oDamnum:= DarItem(T_DUASXMERC,1,Sernum+Conite+Contrt+Merite,"Damnum")
         oDamcnl:= (T_DUASXMERC)->Damcnl
         oDamtpd:= (T_DUASXMERC)->Damtpd
         oDamfnm:= (T_DUASXMERC)->Damfnm
         oDamflv:= (T_DUASXMERC)->Damflv

         If fShwtpo == "61"
            oFecfin:= Stod("20"+fAbdper+PadL(LastDayOM(Stod("20"+fAbdper+"01")),2,"0"))

          *-If !(Tarblt-Tarcrf > 0) .and. Tarblt <> 0
          *-   DbSkip(); Loop
          *-EndIf

          *-oDamnum:= DarItem(T_DUASXMERC,1,Sernum+Conite+Contrt+Merite,"Damnum")
          *-oDamcnl:= (T_DUASXMERC)->Damcnl
          *-oDamtpd:= (T_DUASXMERC)->Damtpd
          *-oDamfnm:= (T_DUASXMERC)->Damfnm
          *-oDamflv:= (T_DUASXMERC)->Damflv
            oActnum_2:= Actnum_2
            oActfem_2:= Actfem_2

            If !Empty(oDamflv)
               DbSkip(); Loop
            EndIf

            If !Empty(Actnum+Acttpo)
               If Empty(oActnum_2+oDamnum)
                  DbSkip(); Loop
               EndIf

               If !Empty(oDamnum)
                  oDias:= DarItem(TAB_GENERAL,1,"SS"+oDamtpd,"Val(Grlids)")
                  If oDamtpd == "00"  // Normal
                   *-oFecabd:= oDamfnm+oDias        // Indicado por Rvallejos
                     oFecabd:= (oDamfnm+1)+oDias    // Indicado por Rchavez
                  Else
                   *-oFecabd:= fSerfud+oDias        // Indicado por Rvallejos
                     oFecabd:= (fSerfud+1)+oDias    // Indicado por Rchavez
                  EndIf
               Else
                  *- Considerar dias utiles desde la fecha de emision de la Resol Final Devolucion
                  oDias:= DarItem(TAB_GENERAL,1,"SSRFDV","Val(Grlids)")
                *-oFecabd:= oDiasUtil(oActfem_2,oDias)     // Indicado por Rvallejos
                  oFecabd:= oDiasUtil(oActfem_2+1,oDias)   // Indicado por Rchavez
               EndIf
            Else
               If Empty(oDamnum)
                  oDias:= DarItem(TAB_GENERAL,1,"SSXX","Val(Grlids)")
                *-oFecabd:= fSerfud+oDias           // Indicado por Rvallejos
                  oFecabd:= (fSerfud+1)+oDias       // Indicado por Rchavez
               Else
                  oDias:= DarItem(TAB_GENERAL,1,"SS"+oDamtpd,"Val(Grlids)")
                  If oDamtpd == "00"  // Normal
                   *-oFecabd:= oDamfnm+oDias        // Indicado por Rvallejos
                     oFecabd:= (oDamfnm+1)+oDias    // Indicado por Rchavez
                  Else
                   *-oFecabd:= fSerfud+oDias        // Indicado por Rvallejos
                     oFecabd:= (fSerfud+1)+oDias    // Indicado por Rchavez
                  EndIf
               EndIf
            EndIf

            If oFecabd > oFecfin
               DbSkip(); Loop
            EndIf
         EndIf

         fDesnav := DARITEM(TAB_GENERAL,1,"03"+fSernav,'Left(Grlids,26)')
         fConhjo := DARITEM(M_CONOCIMIENTO,1,Sernum+Conite,'Conhjo')
         fAuxite := If(Empty((M_CONOCIMIENTO)->Conite_2),(M_CONOCIMIENTO)->Conite,(M_CONOCIMIENTO)->Conite_2)

         nRetirado := 0
         fTarclb_2:= ""
         If Contrt == 'FCL'
            fMercod:= DARITEM(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'If(Empty(Cntnur),Cntnum,Cntnur)')
            fTarclb:= fMercod+'-'+(M_CONTENEDOR)->Cnttam
            fTarclb_2:= Left((M_CONTENEDOR)->Cnttpo,1)
            fTarclb_2+= "-"+Left((M_CONTENEDOR)->Cntclb,2)+"-"+(M_CONTENEDOR)->Cntcne
         ElseIf Contrt $ 'STO,LCL,FL '
            fTarclb:= DARITEM(TAB_GENERAL,1,'07'+TarClb, 'Left(Grlids,11)')
            fMercod:= If(Contrt == "LCL",DarItem(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,'If(Empty(Cntnur),Cntnum,Cntnur)'),"")
            nRetirado := Retirado((M_TARJAS)->SerNum+(M_TARJAS)->ConIte+(M_TARJAS)->ConTrt,(M_TARJAS)->MerIte)
         ElseIf Contrt == 'VEI'
            fMercod:= fTarclb:= DARITEM(M_VEHICULOS,1,Sernum+Conite+Contrt+Merite,'If(Empty(Veichr),Veichm,Veichr)')
         EndIf

         If fShwtpo == "00"
            fSerfud:= GetFUI(Sernum,fAuxite,Merite,Contrt,Rtrim(fMercod))
         EndIf

         Select(cFileTmp)  ;  DbAppend()
         Replace SerNum With (M_TARJAS)->SerNum
         Replace ConIte With (M_TARJAS)->ConIte
         Replace ConTrt With (M_TARJAS)->ConTrt
         Replace Cnttam With DarItem(M_CONTENEDOR,1,Sernum+Conite+Contrt+(M_TARJAS)->Merite,"Cnttam")
         Replace Sernma With DarItem(M_SERVICIO,1,(M_TARJAS)->SerNum,"Sernma")
         Replace DesNav With fDesnav
         Replace Serfud With fSerfud
         Replace Conhjo With fConhjo
         Replace Tarblt With (M_TARJAS)->Tarblt
         Replace Tarclb With fTarclb
         Replace Tarclb_2 With fTarclb_2

         If Contrt == "FCL"
            Replace Tarpes With ((M_TARJAS)->Tarpes-(M_CONTENEDOR)->Cnttre)-nRetirado
         Else
            Replace Tarpes With (M_TARJAS)->Tarpes-nRetirado
         EndIf

         Replace Tarcrf With (M_TARJAS)->(Tarblt-Tarcrf)
         Replace Tarper With 0
         Replace Concon With (M_CONOCIMIENTO)->(Concon)
         Replace Concan With lCancelado
         Replace Actnum With (M_TARJAS)->Actnum
         Replace Acttpo With (M_TARJAS)->Acttpo
         Replace MerIte With (M_TARJAS)->MerIte
         Replace ConCra With (M_CONOCIMIENTO)->ConCra
         Replace Merobs With (M_TARJAS)->Merobs
         Replace MerDes With DarItem(M_MERCADERIA,1,Sernum+Conite+Contrt+(M_TARJAS)->Merite,"MerDes+Merdes_2")
         Replace Merobs_2 With (M_TARJAS)->Merobs_2
         Replace Volnum With DarItem(M_TRATOS,1,Sernum+Conite+Contrt,'Volnum')

         Repl Fecabd With oFecabd
         Repl Damnum With oDamnum, Damcnl With oDamcnl
         Repl Damtpd With oDamtpd, Damfnm With oDamfnm
         Repl Damflv With oDamflv

         DbCommit()

         Select(M_TARJAS)
      Endif
      dbSkip()
   Enddo

   cChr:= If(Empty(DL(1))," ",DL(1))
   Select(cFileTmp)  ;  dbGotop(); __nI:= 0
   While !Eof()
     If nLin > 56 - If(fShwtpo == "61",8,0)
       Head45()
     EndIf

*    ** Service Pack #1 : Begin
*    If Contrt $ 'STO,LCL'
*      cKey = SerNum+ConIte+Contrt;  NuePes=0
*      If Existe(M_MERCADERIA,1,cKey+"  2")
*        dbSelect(M_TARJAS, 1);  DbGotop();  dbSeek(cKey)
*        Do While SerNum+ConIte+Contrt = cKey .And. !Eof()
*          NuePes += TarPes
*          dbSkip()
*        End
*        Select(cFileTmp)
*        Replace TarPes With NuePes - Retirado(cKey)
*      Endif
*    Endif
*    ** Service Pack #1 : End

  *- dAbandono:= Ctod('')
  *- dAbandono:= If(fTpodia == "U",Ctod(''),Serfud+fDiaAlm+1)  // 29.08.23
     cExtra = ""
     If lExt .And. ConTrt="VEI"
       cExtra= cChr + DarItem(T_CHASIS,1,Trim(Tarclb),"ChaMod")
     EndIf

     If fSendto # "2" .and. (fClicod $ PLAINTEXT)
        ? SerNum+'-'+Padl(AllTrim(ConIte),3,'0')+cChr+Dtoc(Serfud)+cChr+Tarclb+cChr+SubS(cExtra,2)+cChr+Str(Tarpes,13,2)+cChr+Desnav
     Else
        __Facpol:= ""; __Facfnp:= Ctod('')
        __Facpol:= DarItem(M_FACTURAS, 5, Sernum+ConIte+ConTrt, 'FacPol')
        __Facfnp:= (M_FACTURAS)->Facfnp

        If Empty(__Facpol)
           __Facpol:= DarItem(T_DUASXMERC, 1, Sernum+ConIte+ConTrt, 'FacPol')
           __Facfnp:= (T_DUASXMERC)->Facfnp
        EndIf

        If fShwtpo <> "61"
         *-? Str(++__nI,3)+cChr+If(!Empty(Damnum),SubS(Damnum,8),__Facpol)+cChr+Dtoc(If(!Empty(Damfnm),Damfnm,__Facfnp))+cChr+SerNum+'-'+Padl(allTrim(ConIte),3,'0')+'-'+Padl(allTrim(MerIte),3,'0')+cChr+ConTrt+cChr+Volnum+cChr
           ? Str(++__nI,3)+cChr+SubS(Damnum,6,2)+SubS(Damnum,10)+cChr+Dtoc(Damfnm)+cChr+Dtoc(Damflv)+cChr+SerNum+'-'+Padl(allTrim(ConIte),3,'0')+'-'+Padl(allTrim(MerIte),3,'0')+cChr+ConTrt+cChr+Volnum+cChr
           ?? Tran( Left(Sernma,9), "@R 999999999")+cChr+ConCra+cChr+Conhjo+cChr+Dtoc(Serfud)+cChr
           ?? Tran( iif(ftpodia="U", DiasUtiles(Serfud,@dAbandono), (Date()-Serfud)),"@R 9,999")+cChr+iif(ConCan, "Facturado", Dtoc(dAbandono)+" ")+cChr
           ?? Concon+cChr+If(Empty(cChr),Left(MerDes,20),Merdes)+cChr+Tran(Tarblt,"99999")+cChr+Tarclb+cChr+Tarclb_2+cChr+Trans(Tarpes,"9,999,999.999")+cChr
           ?? Tran(TarCrf,"99999")+cChr+DesNav+cChr
           If fSendto == "2"
              ?? Actnum
           Else
              ?? Tran(Actnum,'@R 999-9999-9999-99999')
           EndIf
           ?? cChr+DarItem(TAB_GENERAL,1,"53"+Acttpo,"Upper(Left(Grlids,5))")+cChr+Left(Merobs,nRes)+cChr+cExtra
           If fShwtpo == "05"
              ?? cChr+allTrim(Merobs_2)
           EndIf
        Else
         *-? If(fSendto=="2"," ","")+Str(++__nI,3)+cChr+__Facpol+cChr+Dtoc(__Facfnp)+cChr+Left(Sernma,4)+cChr+SubS(Sernma,5)+cChr
         *-?? Concra+cChr+Conhjo+cChr+Dtoc(Serfud)+cChr+iif(ConCan, "Facturado", Dtoc(dAbandono))+cChr

           ? If(fSendto=="2"," ","")+Str(++__nI,3)+cChr+SubS(Damnum,6,2)+SubS(Damnum,10)+cChr+Dtoc(Damfnm)+cChr+Left(Sernma,4)+cChr+SubS(Sernma,5)+cChr
           ?? Concra+cChr+Conhjo+cChr+COD_TER+cChr+Dtoc(Serfud)+cChr+iif(ConCan, "Facturado", Dtoc(Fecabd))+cChr
           ?? Concon+cChr+If(Contrt == 'VEI',PadR(Tarclb,80),If(Contrt == 'FCL',Tarclb+'  '+Merdes,PadR(MerDes,80)))+cChr
           ?? Tran(TarCrf,"99,999")+cChr+Trans(Tarpes,"9,999,999.999")+cChr+allTrim(Merobs_2)+cChr+SerNum+'-'+Padl(allTrim(ConIte),3,'0')+'-'+Padl(allTrim(MerIte),3,'0')+cChr+ConTrt
        EndIf

        nTotC20+= If(Contrt == "FCL",If(Cnttam == "20",1,0),0)
        nTotC40+= If(Contrt == "FCL",If(Cnttam == "40",1,0),0)
        nTotVei+= If(Contrt == "VEI",1,0)
        nTotSto+= If(Contrt $  "STO.LCL",Tarpes,0)
     EndIf
     dbSkip();    nLin++
   Enddo
   If fSendto == "2"
      ? Repli("-",If(fShwtpo <> "61",__nLen+nExt,__nLen-65))
   EndIf

   If !(fSendto # "2" .and. (fClicod $ PLAINTEXT))
      ? "Total CNT 20':"+cChr+Tran(nTotC20,'@R 9,999,999,999')
      ? "Total CNT 40':"+cChr+Tran(nTotC40,'@R 9,999,999,999')
      ? "Total STO TN :"+cChr+Tran(nTotSto/1000,'@R 9,999,999.999')
      ? "Total VEI    :"+cChr+Tran(nTotVei,'@R 9,999,999,999')
   EndIf

   If fSendto == "2"
      Foot45()
   EndIf
Return

Procedure GetFUI(fSernum,fAuxite,fMerite,fContrt,fMercod)
   Local nSele:= Select(), fIngfui:= Spac( 8)
   Local cFiltro:= If(fContrt == "VEI","allTrim(fMercod) == allTrim(Veichr) .and. ","")+;
                   If(fContrt $ "FCL.LCL","allTrim(fMercod) == allTrim(Cntnur) .and. ","Empty(Cntnur+Veichr) .and. ")+"!eof()"

   If fSernum > fSerini
      DbSelect(M_INGRESOS,11)
      DbSeek(fSernum+fAuxite)
      While fSernum+fAuxite == Sernum+Conite .and. !eof()
         If &cFiltro .and. Dtos(Ingfre) > fIngfui
            fIngfui:= Dtos(Ingfre)
         EndIf
         DbSkip()
      End

      If Empty(fMercod)
         If Existe(M_DESGLOSE,3,fSernum+fAuxite) // Separaciones
            fIngnum:= DarItem(M_DESGLOSE,3,fSernum+fAuxite,"Sernum+Conite+'FCL'+Cntite")
            fIngnum:= DarItem(M_CONTENEDOR,1,fIngnum,"Sernum+Cntnur")
            DbSelect(M_INGRESOS,6)
            If DbSeek(fIngnum)
               fIngfui:= Dtos(Ingfre)
            EndIf
         Else                                    // Devolucion a Naviera
            DbSelect(M_DESGLOSE,1)
            DbSeek(fSernum+fAuxite+fMerite)
            While fSernum+fAuxite+fMerite == Sernum+Conite+Merite .and. !eof()
               fCntnur:= DarItem(M_CONTENEDOR,1,Sernum+Conite+"FCL"+Cntite,"Cntnur")
               If DarItem(M_INGRESOS,6,Sernum+fCntnur,"Dtos(Ingfre)") > fIngfui
                  fIngfui:= Dtos((M_INGRESOS)->Ingfre)
               EndIf
               DbSkip()
            End
         EndIf
      Else
         If !Empty(fIngnum:= DarItem(T_LIGADOS,2,fSernum+fAuxite,"Ingnum"))
            DbSelect(M_INGRESOS,1)
            If DbSeek(fIngnum)
               fIngfui:= Dtos(Ingfre)
            EndIf
         EndIf
      EndIf
   Else
      DbSelect(M_INGRESOS,10)
      DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If &cFiltro .and. Dtos(Ingfre) > fIngfui
            fIngfui:= Dtos(Ingfre)
         EndIf
         DbSkip()
      End
   EndIf

   If Empty(fIngfui)
      fIngfui:= Dtos(fSerfud)
   EndIf
   Select(nSele)

Return(Stod(fIngfui))

Procedure Head45()
   Local cFecha:= If(fShwtpo == "00","Ingreso ","Descarga")


   If nPag >1 .and. fSendto == "2"
      Foot45()
   EndIf

   If fSendto == "2"
      If fShwtpo == "61"
         ? PadL("PAGINA: "+Trans(nPag++,"9999"),240)
         ? PadC("ANEXO XI",240)
         ? PadC("MERCANCIAS EN SITUACION DE ABANDONO LEGAL",240)
         ?
         ? DS_EMPRESA+" - "+COD_TER
         ?"+---+-------------------+-----------+-----+--------------------+----+--------+--------+---------------------+--------------------------------------------------------------------------------+------+-------------+------------------------------+"
         ?"|   |    DECLARACION    |MANIFIESTO |     |         N§         |    |FECHA DE|FECHA DE|                     |                                  DESCRIPCION                                   |CANTID|    PESO     |          ESTADO DE           |"
         ?"|   |     DAM / DS      |           |     |     DOCUMENTO      |ALMA|TERMINO |ABANDONO|    CONSIGNATARIO    |                                     DE LA                                      |  DE  |    BRUTO    |          MERCANCIA           |"
         ?"|   |----------+--------+----+------+     |    DE EMBARQUE     |CEN |DESCARGA| LEGAL  |                     |                                   MERCADERIA                                   |BULTOS|    KILOS    |                              |"
         ?"|Ite|  Numero  | Fecha  |A¤o |Numero|Det. |                    |    |        |        |                     |                                                                                |      |             |                              |"
         ?"+---+----------+--------+----+------+-----+--------------------+----+--------+--------+---------------------+--------------------------------------------------------------------------------+------+-------------+------------------------------+"
      Else
         ? TypeLet(L_CONDENSADO)+PadR(DS_EMPRESA,33)+Space(168+nExt)+"FECHA : "+Dtoc(Date())
         ? PadC("MERCADERIA EN EXISTENCIAS",__nLen+nExt)
         ? PadC(cTitulo2,__nLen+nExt)
         ? PadR(cTitulo1,40)+Space(163+nExt)+"PAGINA:     "+Trans(nPag++,"9999")
         If fShwtpo # "00"
            ? TypeLet(L_NEGRITA)+"SITUACION: "+DarItem(TAB_GENERAL,1,"54"+fShwtpo,"Upper(Grlids)")+TypeLet(L_NEGRITA,.F.)
         EndIf
         If !Empty(fMerclm)
            ? TypeLet(L_NEGRITA)+"CLASE MER: "+DarItem(TAB_GENERAL,1,"01"+fMerclm,"Upper(Grlids)")+TypeLet(L_NEGRITA,.F.)
         EndIf
         ? Repli("-",__nLen+nExt)
         ? "Ite    DUA     Numerac. Levante  Servicio       Trt Volante  Manifiest Det         B/L          "+cFecha+" D."+iif(ftpodia="C","Ca","Ut")+"  Abandono      Consignatario          Mercaderia      Bulto       Clase       T-C-CE      Peso      Saldo     Nave           Acta #      Tipo                  Observaciones                "+ if(lExt,"  MODELO","")
         ? Repli("-",__nLen+nExt)
      EndIf
   ElseIf fSendto == "1" .and. nLin == 99
      If fShwtpo == "61"
         ? "ANEXO XI"
         ? "MERCANCIAS EN SITUACION DE ABANDONO LEGAL"
         ? "RELACION ACUMULADA AL MES DE"
         ? DS_EMPRESA+" - "+COD_TER
         ?";DECLARACION;;MANIFIESTO;;;N§;ALMACEN;FECHA DE;FECHA DE;;DESCRIPCION;CANTID;PESO;ESTADO DE"
         ?";DAM / DS;;;;;DOCUMENTO;;TERMINO;ABANDONO;CONSIGNATARIO;DE LA;DE;BRUTO;MERCANCIA"
         ?";;;;;;DE EMBARQUE;;DESCARGA;LEGAL;;MERCADERIA;BULTOS;KILOS;"
         ?"Ite;Numero;Fecha;A¤o;Numero;Det"
      Else
         ? DS_EMPRESA
         ? "MERCADERIA EN EXISTENCIAS"
         ? cTitulo2
         ? cTitulo1
         If fShwtpo # "00"
            ? DarItem(TAB_GENERAL,1,"54"+fShwtpo,"Upper(Grlids)")
         EndIf
         If !Empty(fMerclm)
            ? DarItem(TAB_GENERAL,1,"01"+fMerclm,"Upper(Grlids)")
         EndIf
         If !(fClicod $ PLAINTEXT)
            ? "Ite;DUA;Numerac.;Levante;Servicio;Trt;Volante;Manifiest;Det;B/L;"+cFecha+";D."+iif(ftpodia="C","Ca","Ut")+";Abandono;Consignatario;Mercaderia;Bulto;Clase;T-C-CE;Peso;Saldo;Nave;Acta #;Tipo;Observaciones"+ if(lExt,";MODELO","")
         Else
            ? "Servicio;Ingreso;VIN;Modelo;Peso;Nave"
         EndIf
      EndIf
   EndIf
   nLin=8
Return

Procedure Foot45()
   ? Repli("-",If(fShwtpo <> "61",__nLen+nExt,__nLen-65))+TypeLet(L_CONDENSADO, FALSE)
   Eject
   nLin=0
Return

*-----------------------------------------------------------------------------*
*- Devuelve cuantos dias de almacenaje se tienes hasta hoy                   -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure DiasUtiles(dLlegada,dAbandono)
   Local nDias:= 0, dHoy:= Date()

   While dLlegada <= dHoy
    *-If !(Str(Dow(dLlegada),1) $ "1.7") .And. !Existe(T_FERIADOS,1,Dtos(dLlegada))
       *-If ++nDias == 31
      If !(Str(Dow(dLlegada),1) $ "1.7") .And. !Existe(T_FERIADOS,1,dLlegada)
         If ++nDias == fDiaAlm+1
            dAbandono:= dLlegada
         EndIf
      EndIf
      dLlegada++
   End

Return(nDias)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure DL(n)
   Local i:= 0, cReturn:= ""

   If fSendto == "1"
      For i:= 1 To n
          cReturn+= ";"
      Next
   EndIf

Return(cReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Function SaveFile(cFile,cName)
    Local lReturn:= .F., nOp:= 0
    Local Getlist:= {}, lWhile:= .T.
    Local cPSave:= ""

    cPSave+= Rtrim(cName)+".TXT"
    cPSave+= Spac(40-Len(cPSave))

    Window(10,20,14,60," Guardar Archivo ")
    Showtecla({"Esc"},{"Salir"})
    @12,22 Say "Ruta ¯" Get cPSave Pict "@!KS30" Valid !Empty(cPSave)
    SetCursor(ON); Read; SetCursor(OFF)
    If LastKey() # ESC
       If File(cPSave)
          While nOp <= 0
             nOp:= MultiBox("Archivo ya existe ¨ Desea sobreescribirlo ?",;
                            " Mensaje ", {" Si "," No "}, C_Tabla)
          End
          If nOp == 1
             If !(FileCopy(cFile,Rtrim(cPsave)) > 0)
                Error(" Archivo No pudo ser grabado, Verifique")
             Else
                Multibox("Archivo grabado en "+Rtrim(cPSave)," Mensaje ",,C_TABLA)
                lReturn:= .T.
             EndIf
          EndIf
       ElseIf !( FileCopy(cFile, Rtrim(cPSave)) > 0 )
          Error(" Archivo No pudo ser grabado, Verifique")
       Else
          Multibox("Archivo grabado en "+Rtrim(cPSave)," Mensaje ",,C_TABLA)
          lReturn:= .T.
       EndIf
    EndIf
    Window(); Showtecla()

Return(lReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure Retirado(cBuscar, cMerIte)
  Local nSele:= Sele()
  Local nConttr:= DarItem(M_TRATOS,1,cBuscar,"Conttr"), nFactpr:= 0

  DbSelect(M_FACTURAS,5)
  DbSeek(cBuscar)
  While cBuscar == Sernum+Conite+Contrt .and. !eof()
    If FacSit # "0"
      If DarItem(D_FACTURAS,1,FacNum,"MerIte") = cMerIte
        nFactpr+=Factpr
      Endif
    EndIf
*   nFactpr+= If(Facsit # "0",Factpr,0)
    DbSkip()
  End
  Select(nSele)

Return(nConttr+nFactpr)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
*-Function Vis_Ok( fSernum )
*-   Priva lOkey := TRUE
*-   fSernum := Padl(Val(fSernum), 6,"0")
*-   If !Existe( M_SERVICIO, 1,fSernum )
*-      lOkey := FALSE
*-   EndIf
*-Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ValFecha(cFecha)
  Local cAno:= Padl(Val( Left(cFecha,2)),2,"0")
  Local cMes:= Padl(Val(Right(cFecha,2)),2,"0")
  cFecha:= cAno+cMes
Return( If((cMes>="01".And.cMes<="12"), .T., .F.))

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure oDiasUtil(fFecha,nDU)
   Local nD:= 0

   While nD < nDU
      If !(Str(Dow(fFecha),1) $ "1.7.") .and. !Existe(T_FERIADOS,1,fFecha)
         nD+= 1
      EndIf
      fFecha+= 1
   End

Return(fFecha)
