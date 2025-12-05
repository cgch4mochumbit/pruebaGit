*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : TA4d                                                         *
* DESCRIPCION : Listado de Ingresos y Salidas.                               *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* DURACION    : Del 28.11.96 al 28.11.96                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA4d
   Priva fTiptic, fSernum, fFecini, fFecfin, lSeguir := TRUE, fPlaca
   Priva cPlaca, uConite, fSendto, cChr, fSrvext

   Priva aFiles := { T_BREVETES, M_MERCADERIA  ,M_CLIENTES ,M_SERVICIO, M_CONTENEDOR, M_RETIROS, D_RETIROS,;
                     M_CONOCIMIENTO,M_VEHICULOS,M_INGRESOS, M_FACTURAS, D_FACTURAS, TAB_GENERAL }

   If !Aopen(aFiles)
      Aclose(aFiles)  ;  Return
   EndIf

   ShowTecla({"Esc"},{"Salir"}) ; Window(09,19,17,60," Ingresos y Salidas ")
   While lSeguir
      fTiptic:= " "; fSernum:= Spac( 6); fPlaca:= Spac( 8); uConite:= "   "
      fFecini:= fFecfin:= Date(); fSendto:= "2"; fSrvext:= "N"
      @11,21 Say "Enviar a  ¯" Get fSendto In Sendto Show 18
      @12,21 Say "Tipo      ¯" Get fTiptic In Tiptic Show  9
      @12,45 Say "Ser.Ext ¯" Get fSrvext In Cntcne Show 2 When fTiptic == "S"
      @13,21 Say "Servicio  ¯" Get fSernum In Sernum View Sernum + ' ' + ;
             DarItem(TAB_GENERAL,1, "03" + Sernav, 'Left(Grlids,20)') + ;
             ' V: ' + Servje + ' ' + Dtoc( Serflg ) Ret Sernum Alias    ;
             M_SERVICIO Valid Empty( fSernum ) .Or. Vis_Ok( @fSernum )
      @13,40 Get uConite In Conite Key fSernum View Conhjo+' '+DarItem(M_MERCADERIA,1,fSernum+Conite,'Merdes') Ret Conite;
             When !Empty(fSernum) Valid Empty(uConite) .Or. ChkConite(@uConite)
      @14,21 Say "Placa     ¯" Get fPlaca Pict "@!"
      @15,21 Say "Del       ¯" Get fFecini When Empty(fSernum)
      @15,45 Say "al  ¯"       Get fFecfin When Empty(fSernum) Valid fFecfin >= fFecini .And.  ;
                               !Empty(fFecfin) .And. fFecfin <= Date() .Or.;
                               Lastkey() == ARROW_UPP

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC   ;  lSeguir := FALSE
      Else
         cChr  := If(fSendto == "2"," ",";")
         cPlaca:= If(!Empty(fPlaca)," PLACA :"+cChr+ fPlaca,"")
         If     fTiptic == "I"  ;  Rep4dA()
         ElseIf fTiptic == "S"  ;  Rep4dB()
         EndIf
      EndIf
   EndDo
   Window()       ;       ShowTecla()
   Aclose(aFiles)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep4dA
   Local cFileTxt := FileTmp(), nLon:= 242, nTik:= 0
   Priva C20  := C40 := STO := VEI := nBUL:= 0
   Priva nLine := 0, nPag := 1

   nIndi  := 3; cBuscar:= Dtos(fFecini)
   cWhile := "Ingfre <= fFecfin"
   cFiltro:= "!Eof()"+If(!Empty(fPlaca)," .and. Ingpla == fPlaca","")
   cFiltro+= If(!Empty(uConite)," .and. Conite == uConite","")

   If !Empty(fSernum)
      nIndi:= 10; cBuscar:= fSernum
      cWhile:= "fSernum == Sernum"
   EndIf

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
   Print_On( cFileTxt )
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)+TypeLet(L_CONDENSADO)
   EndIf

   DbSelect(M_INGRESOS, nIndi)
   DbSeek(cBuscar, TRUE)
   fFecini:= If(!Empty(fSernum),Ingfre,fFecini); CabRep4dA()
   While &(cWhile) .And. !Eof()
      If &(cFiltro)
         If Empty(Merblt)
            If Empty(Cntnum+Cntnur)
               fMerblt := Space(6)
               fMerdes := PadR(If(Empty(Veichr),Veichm,Veichr),34)
               If Ingsit <> "A"
                *-VEI += (IngTpn/1000)
                  VEI += IngTpn
               EndIf
            Else
               fMerblt := Space(6)
             *-fMerdes := If(Empty(Cntnur),Cntnum,Cntnur) + Space(9)
               fMerdes := Cntnur+" - "
               fMerdes += DarItem(M_MERCADERIA,1,Sernum+Conite,"Merdes+Merdes_2")

               If Ingsit <> "A"
                *-If( Daritem(M_CONTENEDOR,2,SerNum+SubStr(CntNum,5,7)+SubStr(CntNum,1,4),'CntTam')='20',C20++,C40++)
                  If( DarItem(M_CONTENEDOR,5,Sernum+Cntnur,'Cnttam')=='20',C20++,C40++)
               EndIf
            EndIf
         Else
            fMerclb := DarItem(M_MERCADERIA,1,Sernum+Conite,"Merclb")
            fMerblt := Tran(Merblt,'999999')   ;   fMerdes := AllTrim(fMerclb)+' '+Merdes
            If Ingsit <> "A"
             *-STO += (IngTpn/1000)
               STO += IngTpn
            EndIf
         EndIf
         If Ingsit <> "A"
            nBUL+= Merblt; nTik++
         EndIf
         If     Ingsit == "S"  ;  fIngsit := " "
         ElseIf Ingsit == "I"  ;  fIngsit := "P"
         Else                  ;  fIngsit := "A"
         EndIf
         fInghin := Substr(Inghin, 1, 2) + ":" + Substr(Inghin, 3, 4)
         fInghsa := Substr(Inghsa, 1, 2) + ":" + Substr(Inghsa, 3, 4)
         ? If(fSendto=="2",' ','') + Ingnum + cChr + If(!Empty(Ordnum),"Ok","  ")+"  "+cChr+Dtoc(Ingfre) + cChr+If(fSendto=="2",' ','') + fInghin + cChr+If(fSendto=="2",' ','') + ;
           fInghsa + cChr+If(fSendto=="2",' ','') + Sernum+'-'+Conite+cChr
         ?? DarItem(M_SERVICIO,1,Sernum,"Sernma")+cChr
         ?? DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conhjo")+cChr
         ?? DarItem(T_BREVETES,1,"1"+Ingpla,"Emplic")+cChr

         If fSendto == "2"
            ?? Left((T_BREVETES)->Empdes,25)
         Else
            ?? allTrim((T_BREVETES)->Empdes)
         EndIf

         ?? cChr + Ingpla + cChr + Ingbre + cChr+If(fSendto=="2",' ','') + ;
           fMerblt + ' ' + If(fSendto == "2",Left(fMerdes,34),fMerdes) + cChr + Tarnum + cChr + ;
           Tran(IngTpb, '9,999,999.999') + cChr+If(fSendto=="2",' ','') + Tran(Cnttre,'9999') + cChr+If(fSendto=="2",' ','') + ;
           Tran(Ingtar,'999999') + cChr + Tran(Ingtpn,'9,999,999.999') + cChr +  ;
           fIngsit + cChr + IngGui
         nLine++
         If nLine > 48 .and. fSendto == "2"
            ? Repl("-", nLon) ; ? Padc("***** Contin£a *****", nLon)
            Eject   ;   nLine := 0   ;   nPag++    ;   CabRep4dA()
         EndIf
      EndIf
      DbSkip()
   EndDo
   STO:= nRound(STO/1000,11,3)
   VEI:= nRound(VEI/1000,11,3)

   If fSendto == "2"
      ? Repl('-', nLon)
      ? " # Tickets  =", Trans(nTik,"9,999")
      ? " Cnt'20     =", Trans(C20,"9,999")
      ? " Cnt'40     =", Trans(C40,"9,999")
      ? " TM Suelta  =", Trans(STO,"999,999.999")+' Bultos = '+Trans(nBUL,"99,999,999")
      ? " TM Rodante =", Trans(VEI,"999,999.999")
      ? Repl('-', nLon)
      ? Padc("***** Fin del Reporte *****", nLon)
      ?? TypeLet(L_CONDENSADO, FALSE)
      Eject
      ?? Chr(ESC)+"@"
   Else
      ? "# Tickets  ;"+Str(nTik,5)
      ? "Cnt'20     ;"+Str(C20,5)
      ? "Cnt'40     ;"+Str(C40,5)
      ? "TN Suelta  ;"+Str(STO,11,3)+';Bultos;'+Str(nBUL,9)
      ? "TN Rodante ;"+Str(VEI,11,3)
   EndIf
   Print_Off() ;  Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+120)
   Else
      ViewFile(cFiletxt,nLon+20,05,01,22,80,.F.,.T.)
   EndIf
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep4dB
   Local cFileTxt := FileTmp(), nTik:= 0, nLon:= 253
   Priva nLine := 0, nPag := 1, aCnt := {}
   Priva STO := nBUL:= 0
   Priva Retnum1, Pernum1

   H_INI := DarItem(TAB_GENERAL, 1, "SEINI", "AllTrim(Grlids)")
   H_FIN := DarItem(TAB_GENERAL, 1, "SEFIN", "AllTrim(Grlids)")

   If !Empty(fSernum)
      fFecini:= DarItem(M_INGRESOS,10,fSernum,"Ingfre")
   EndIf

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )

   cWhile :=  "Dtos(Retfre) <= Dtos(fFecfin)"
   cFiltro:= "!Eof()"+If(!Empty(fSernum)," .and. fSernum == ffSernum","")
   cFiltro+= If(!Empty(uConite)," .and. uConite == uuConite","")
   cFiltro+= If(!Empty(fPlaca )," .and. Retpla == fPlaca","")
   cFiltro+= If(fSrvext == "S" ," .and. (Rethin < H_INI .Or. Rethin > H_FIN)","")

   Print_On( cFileTxt )
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)+TypeLet(L_CONDENSADO)
   EndIf
   CabRep4dB()

   DbSelect(M_RETIROS, 4)
   DbSeek(Dtos(fFecini), TRUE)
   While &(cWhile) .And. !Eof()
      Retnum1 := Retnum  ; Pernum1 := Pernum; ffSernum:= Spac( 6); uuConite:= Spac( 3)
      uBuscar:= Spac(12)+cChr+Spac(10)+cChr+Spac(25)+cChr+Spac(20)+cChr+"  "
      uBuscar+= Spac( 9)+cChr+Spac( 4)+cChr+Spac( 7)
      If !Empty(Pernum1)
         uBuscar:= DarItem(M_FACTURAS,4,Pernum1,"Volnum+'-'+Volite")
         ffSernum:= (M_FACTURAS)->Sernum
         uuConite:= (M_FACTURAS)->Conite
         uBuscar+= cChr+ffSernum+'-'+uuConite
         uBuscar+= cChr+DarItem(M_CONOCIMIENTO,1,ffSernum+uuConite,"Conhjo")
         uBuscar+= cChr+DarItem(M_CLIENTES,1,(M_FACTURAS)->Clicod,"Left(Clides,20)")
         uBuscar+= cChr+(M_FACTURAS)->Facrgp
         uBuscar+= cChr+Tran(Left((M_FACTURAS)->Facpol,8),'@R 99-999999')
         uBuscar+= cChr+(M_FACTURAS)->Agecod+cChr+(M_FACTURAS)->Facdsp
      EndIf
      If &(cFiltro)
       *-SeekCnt()
         If     Retsit == "I"   ;  fRetsit := "P"
         ElseIf Retsit == "S"   ;  fRetsit := " "
         Else                   ;  fRetsit := "A"
         EndIf
         fRethin := Substr(Rethin, 1, 2) + ":" + Substr(Rethin, 3, 4)
         fRethsa := Substr(Rethsa, 1, 2) + ":" + Substr(Rethsa, 3, 4)
         ?  If(fSendto=="2",' ','') + fRetsit+ cChr + Retnum + cChr + Dtoc(Retfre) + cChr+ fRethin + cChr
         ?? fRethsa + cChr + Pernum + cChr + uBuscar + cChr
         ?? DarItem(T_BREVETES,1,"1"+Retpla,"Emplic")+cChr
         ?? Retpla + cChr
         ?? Retbre + cChr
         ?? Tran(Rettar,'99999') + cChr+ Tran(Rettpn,'@R 9999,999.999') + cChr
         ?? Tran(Rettbr,'99999') + cChr+ Tran(Retcif,'@R 9999,999.999') + cChr
         ?? GetMerdes()
         If Retsit <> "A"
            STO += Rettpn
            nBUL+= Rettbr; nTik++
         EndIf
         nLine++   ;   aCnt := {}
         If nLine > 48 .and. fSendto == "2"
            ? Repl("-", nLon) ; ? Padc("***** Contin£a *****", nLon)
            Eject   ;   nLine := 0   ;   nPag++    ;   CabRep4dB()
         EndIf
      EndIf
      DbSkip()
   EndDo
   STO:= nRound(STO/1000,9,2)

   If fSendto == "2"
      ? Repl('-', nLon)
      ? " # Tickets   =", Trans(nTik,"9,999")
      ? " TN Retirado =", Trans(STO,"9,999,999.999")+' Bultos = '+Trans(nBUL,"99,999,999")
      ? Repl('-', nLon)
      ? Padc("***** Fin del Reporte *****", nLon)
      ?? TypeLet(L_CONDENSADO, FALSE)
      Eject
      ?? Chr(ESC)+"@"
   Else
      ? "# Tickets;"+Str(nTik,5)
      ? "TN Retirado;"+ Str(STO,11,2)+';Bultos;'+Str(nBUL,9)
   EndIf

   Print_Off() ;  Mensaje()
   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+120)
   Else
      ViewFile(cFiletxt,nLon+20,05,01,22,80,.F.,.T.)
   EndIf
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep4dA
   If fSendto == "2"
      ?Padr(Upper(NL_EMPRESA),40) + Space(89) + "PAGINA : " + Padl(nPag, 8)
      ?Space(59) + "LISTADO DE TICKETS DE INGRESO" + Space(41) + "FECHA  : " + Dtoc(Date())
      ?PadR(cPlaca,61) + "Del " + ShortDate(fFecini) + " al " + ShortDate(fFecfin) + Space(42) + "HORA   : " + Time()

      If !Empty(uConite)
         ? "BL :"+DarItem(M_CONOCIMIENTO,1,fSernum+uConite,"allTrim(Conhjo)")+" - "
         ?? DarItem(M_MERCADERIA,1,fSernum+uConite,'Merdes')
      EndIf

      ?"+--------+----+--------+------+------+-----------+----------+-------------------------+-----------+-------------------------+--------+----------+------------------------------------------+-------+-------------+------+------+-------------+-+---------------+"
      ?"| Ticket |Env.| Fecha  | Hora | Hora |   N§ de   |  N§ de   |    Conocimiento Hijo    |RUC Empresa|      Razon Social       | Placa  | Brevete  |         Contenedor   /   Chasis          | Tarja | Peso Bruto  | Tara | Tara | Peso Neto   |S|     Guia      |"
      ?"|        |FAST|        | Ing. | Sal. |  Servcio  |Manifiesto|                         |Transporte |                         |        |          |         Bultos      Descripci¢n          |       |             | Cnt. |Vehic.|             | |  Transporte   |"
      ?"+--------+----+--------+------+------+-----------+----------+-------------------------+-----------+-------------------------+--------+----------+------------------------------------------+-------+-------------+------+------+-------------+-+---------------+"
   Else
      ? Upper(NL_EMPRESA)
      ? "LISTADO DE TICKETS DE INGRESO"
      ? PadR(cPlaca,61) +cChr+"Del;" + ShortDate(fFecini) + ";al;" + ShortDate(fFecfin)

      If !Empty(uConite)
         ?  DarItem(M_CONOCIMIENTO,1,fSernum+uConite,"allTrim(Conhjo)")+" - "
         ?? DarItem(M_MERCADERIA,1,fSernum+uConite,'Merdes')
      EndIf

      ? "Ticket;Envio FAST;Fecha;Hora Ing;Hora Sal;Servicio;Manifiesto;Conocimiento Hijo;RUC Emp Transporte;Razon Social;Placa;Brevete;Contenedor/Chasis/Bultos;Tarja;Peso Bruto;Tara Cnt;Tara Vehic;Peso Neto;S;Guia Transp"
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep4dB
   If fSendto == "2"
      ?Padr(Upper(NL_EMPRESA),40) + Space(170) + "PAGINA : " + Padl(nPag, 8)
      ?Space(97) + "LISTADO DE TICKETS DE SALIDA" + Space(85) + "FECHA  : " + Dtoc(Date())
      If fSrvext == "S"
         ? DarItem(TAB_GENERAL,1,"12B","allTrim(Grlids)")
      EndIf
      ?PadR(cPlaca,98) + "Del " + ShortDate(fFecini) + " al " + ShortDate(fFecfin) + Space(86) + "HORA   : " + Time()
      ?"+-+--------+--------+-----+-----+--------+------------+----------+-------------------------+--------------------+--+---------+----+------+-----------+--------+----------+-----+------------+-----+------------+------------+--------------------------------+"
      ?"|S| Ticket | Fecha  |Hora |Hora |Permiso |  Volante   | Servicio |    Conocimiento Hijo    |   Consignatario    |Rg|  D.U.A  |Ag. |Cod.  |RUC Empresa| Placa  | Brevete  |Tara |   Peso     |Bulto|   C.I.F    |   Peso     |        CTN / VEI / STO         |"
      ?"| |        |        |Ing. |Sal. |        |            |          |                         |                    |  |         |    |Desp. |Transporte |        |          |Vehic|  Neto Sal  |Retir|            |  Neto Ing  |                                |"
      ?"+-+--------+--------+-----+-----+--------+------------+----------+-------------------------+--------------------+--+---------+----+------+-----------+--------+----------+-----+------------+-----+------------+------------+--------------------------------+"
   Else
      ? Upper(NL_EMPRESA)
      ? "LISTADO DE TICKETS DE SALIDA"
      If fSrvext == "S"
         ? DarItem(TAB_GENERAL,1,"12B","allTrim(Grlids)")
      EndIf
      ? PadR(cPlaca,67) +cChr+ "Del;" + ShortDate(fFecini) + ";al;" + ShortDate(fFecfin)
      ?"S;Ticket;Fecha;Hora Ing;Hora Sal;Permiso;Volante;Servicio;Conocimiento Hijo;Consignatario;Rg;DUA;Agente;Cod.Desp;RUC Emp Transporte;Placa;Brevete;Tara Vehic;Peso Neto Sal;Bultos Retir;C.I.F;Peso Neto Ing;CTN / VEI / STO"
   EndIf
Return

*------------------------------------------------------------------------------*
*                                                                              *
*                                                                              *
*------------------------------------------------------------------------------*
Procedure GetMerdes()
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local uBuscar:= DarItem(M_FACTURAS,4,Pernum1,"Sernum+Conite+Contrt")
   Local uFacnum:= (M_FACTURAS)->Facnum, uIngtpn:= 0
   Local uFacite:= DarItem(D_RETIROS,1,Retnum1,"Facite"), cReturn:= ""
   Local uMerite:= DarItem(D_FACTURAS,1,uFacnum+uFacite,"Merite")

   If Empty(cReturn:= DarItem(M_CONTENEDOR,1,uBuscar+uMerite,"If(Empty(Cntnur),Cntnum,Cntnur)"))
      If Empty(cReturn:= DarItem(M_VEHICULOS,1,uBuscar+uMerite,"If(Empty(Veichr),Veichm,Veichr)"))
         cReturn:= ""
         DbSelect(D_RETIROS,1)
         DbSeek(Retnum1)
         While Retnum1 == Retnum .and. !eof()
            uFacite:= Facite
            uMerite:= DarItem(D_FACTURAS,1,uFacnum+uFacite,"Merite")
            uMerblt:= DarItem(M_MERCADERIA,1,uBuscar+uMerite,"Merblt")
            uIngtpn+= nRound((Rettbr*(M_MERCADERIA)->Merpre)/uMerblt,11,3)

            If !Empty(cReturn)
               cReturn+= "//"
            EndIf
            cReturn+= DarItem(M_MERCADERIA,1,uBuscar+uMerite,"AllTrim(Merdes+Merdes_2)")
            DbSkip()
         End
      Else
         uIngtpn:= DarItem(M_INGRESOS,8,Left(uBuscar,6)+cReturn,"Ingtpn")
      EndIf
   Else
      uIngtpn:= DarItem(M_INGRESOS,6,Left(uBuscar,6)+cReturn,"Ingtpn")
      cReturn+= " - "+DarItem(M_MERCADERIA,1,uBuscar,"allTrim(Merdes+Merdes_2)")
   EndIf

   If fSendto == "2"
      cReturn:= Left(cReturn,32)
   EndIf

   cReturn:= Tran(uIngtpn,"@R 9999,999.999")+cChr+cReturn

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(cReturn)
