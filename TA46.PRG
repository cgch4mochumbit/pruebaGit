*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA46                                                      *
* DESCRIPCION : Listados de Documentos Cancelados / Emitidos              *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 09.10.96 al 09.10.96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
* DURACION    : 07.04.98 al 07.04.98                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA46
  Priva lContinue := .T., nCol:= 19, nFil:= 07
  Priva fSernum, fClicod, fClico2, fFactip, _Facsta:= "E", fFecini:= fFecfin:= Date(), fCliaux:= "Clicod", fLogico:= "N", fFacti3, fTpomer, fSendto, fVolnum
  Priva aFile := { T_FL4T, T_DOCUMENTOS,M_TARJAS  , M_CONOCIMIENTO, M_MERCADERIA, M_CONTENEDOR, M_VEHICULOS, M_FACTURAS, M_CLIENTES, T_AGENCIAS, TAB_GENERAL,;
                   M_CHEQUES   ,M_SERVICIO, T_CAMBIO      , M_INGRESOS  , M_ORDEN_TRAB }

  If !Aopen( aFile )
     Aclose( aFile )  ;  Return
  EndIf

  Window(nFil,nCol,nFil+12,nCol+41, " Documentos Emitidos/Cancelados ")
  ShowTecla({"Esc "}, {"Salir"})

  While lContinue
    fSendto:= "2"
    @nFil+02,nCol+02 Say "Enviar a   ¯" Get fSendto In Sendto Show 20
    @nFil+03,nCol+02 Say "Servicio   ¯" Get fSernum In Sernum View Sernum + ' ' + ;
                          DARITEM(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') + ;
                          ' V: ' + Servje + ' ' + Dtoc(Serflg) Ret Sernum Alias ;
                          M_SERVICIO Valid Empty(fSernum) .Or. CheckCod( @fSernum )
  *-@nFil+04,nCol+02 Say "Tipo       ¯" Get fFactip In Facti1 Show 12 Valid FacTipo(fFactip)
    @nFil+04,nCol+02 Say "Facturar a ¯" Get fClicod In &fCliaux Show 18;
                                        Valid Empty(fClicod).Or.!Empty(fClicod)
    @nFil+05,nCol+02 Say "Consignata.¯" Get fClico2 In Clicod Show 18;
                                        Valid Empty(fClico2).Or.!Empty(fClico2)
    @nFil+06,nCol+02 Say "Volante    ¯" Get fVolnum In Volnum;
                                        Valid Existe(M_FACTURAS,1,ChkCod(@fVolnum,8)) .Or. Empty(fVolnum)
    @nFil+07,nCol+02 Say "Tipo Doc.  ¯" Get fFacti3 In Facti3 Show 15;
                                        Valid Empty(fFacti3) .Or. Existe(TAB_GENERAL,1,"57"+fFacti3)
    @nFil+08,nCol+02 Say "Tipo Merc. ¯" Get fTpomer In Tporel Show 15;
                                        Valid Empty(fTpomer) .Or. EXISTE(TAB_GENERAL,1,"10"+fTpomer)
    @nFil+09,nCol+02 Say "Situacion  ¯" Get _Facsta In Facsta Show 12
    @nFil+09,nCol+30 Say "Guia ¯" Get fLogico In Logico Show 2
    @nFil+10,nCol+02 Say "Del        ¯" Get fFecIni When _Facsta <> "P"
    @nFil+10,nCol+25 Say "Al ¯" Get fFecFin When _Facsta <> "P" Valid fFecFin >= fFecIni .And.  ;
                          fFecFin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor( ON ); Read; SetCursor(OFF)
    IIf(LastKey()==ESC ,lContinue:= .F.,RepFac())
  End
  Window(); ShowTecla()
  Aclose( aFile )

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure RepFac
   Local cFileTxt:= FileTmp(), nLin:= 0
   Local nCambio, cFiltro:= ""
   Local _Trfcod, _Facttr, _Factor, _Factse, _Factse_1, SerO:= SerX:= 0
   Priva nPag:= 1, nLong:= 303
   Priva cFileTmp, nTcavve, cChr:= If(fSendto == "2"," ",";")
   Priva fFactdeS:= fFactalS:= fFactceS:= fFactseS:= fFactlsS:= fFactlqS:= fFactrtS:= fFactmaS:= 0
   Priva fFactigS:= fFacttrS:= fFactdcS:= fFactgaS:= fFactinS:= fFactotS:= fFactse_1S:= fSerOS:= fSerXS:= 0
   Priva fFactdeD:= fFactalD:= fFactceD:= fFactseD:= fFactlsD:= fFactlqD:= fFactrtD:= fFactmaD:= 0
   Priva fFactigD:= fFacttrD:= fFactdcD:= fFactgaD:= fFactinD:= fFactotD:= fFactse_1D:= fSerOD:= fSerXD:= 0
   Priva fFacticS:= fFacticD:= 0

   ** Incluye Guias de Transporte
   If fLogico="S"
      cFileTmp:=Left(FileTmp(),8)
      aStr := {{"INGGUI","C",15,0}}
      dbCreate(cFileTmp,aStr)
      NetUse(cFiletmp,,.F.)
      Index On IngGui To &cFileTmp
   Endif

   *** Adicionado
   If _Facsta = 'C'
      (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO } ) )
      _Orden=3; _Campo="Facfca"; _Titulo="DOCUMENTOS CANCELADAS"
   ElseIf _Facsta == "P"
      (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO } ) )
      _Orden:= 14; _Campo:= "If(Empty(Facfca),'P','C')"; _Titulo:= "DOCUMENTOS PENDIENTES"
   else
      _Orden=7; _Campo="Facfre"; _Titulo=" DOCUMENTOS EMITIDOS "
   endif

   DbSelect(M_FACTURAS,_Orden)
   If _Facsta == "P"
      DbSeek(_Facsta)
      cWhile:= _Campo+" == '"+_Facsta+"'"
      cFiltro:= "!eof()"
   Else
      DbSeek(Dtos(fFecIni),.T.)
      cWhile := "Dtos("+_Campo+") <= '"+Dtos(fFecfin)+"'"
      cFiltro+= "Dtos("+_Campo+") <= '"+Dtos(fFecfin)+"'"
   EndIf
   cFiltro+= If(!Empty(fSernum)," .and. fSernum == Sernum ","")
   cFiltro+= If(!Empty(fFactip) .and. Empty(fClicod)," .and. "+If(fFactip == "G","Agecod == ","Clicod == ")+"allTrim(Clifac)","")
 *-cFiltro+= If(!Empty(fClicod)," .and. allTrim(fClicod) == allTrim(Clifac)","")
   cFiltro+= If(!Empty(fClicod)," .and. allTrim(fClicod) == allTrim(Clicod_2)","")
   cFiltro+= If(!Empty(fClico2)," .and. fClico2 == Clicod","")
   cFiltro+= If(!Empty(fVolnum)," .and. fVolnum == Volnum","")
   cFiltro+= " .and. "+If(!Empty(fFacti3),"fFacti3 == Factip","Factip <> 'Z'")
   cFiltro+= If(!Empty(fTpomer)," .and. Contrt "+If(fTpomer == "C"," $ 'FCL.LCL'"," == '"+If(fTpomer == "M","STO","VEI")+"'"),"")

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   Print_On(cFileTxt)
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)+TypeLet( L_CONDENSADO)
   EndIf
   CabRep()
 *-While &_Campo <= fFecFin .And. !Eof()
   While &cWhile .And. !Eof()
     If &cFiltro
        _Trfcod:= ""; _Facttr:= _Factse:= _Factor:= _Factse_1:= 0; _x:= If(Factip == "C",-1,1); cCondes:= ""
        If (Conlin == alltrim(Clifac))
           __File  := TAB_GENERAL
           __Field := "02"+Conlin
           __Return:= "Padl(upper(Grlids),18)"
        ElseIf (Agecod == alltrim(Clifac))
           __File  := T_AGENCIAS
           __Field := Agecod
           __Return:= "Padl(upper(Agedes),18)"
        Else
           __File  := M_CLIENTES
           __Field := Clifac
           __Return:= "Padl(upper(Clides),18)"
        EndIf
        fAgedes:= Daritem(__File,1,__Field,__Return)

        If Tcavve > 0
           nTcavve:= Tcavve
        Else
           nTcavve := DARITEM(T_CAMBIO,1,Facfre,'Tcavve')
        EndIf

        ffFacmnd:= Facmnd
      *-nCambio := If(Facmnd == "D",nTcavve,1)
        nCambio := 1
        _Buscar := SerNum+ConIte

      *-If Clicod # allTrim(Clifac)
        If Clicod # Clicod_2
           cCondes:= DarItem(M_CLIENTES,1,Clicod,"Padl(upper(Clides),20)")
        EndIf

        DbSelect(M_CONOCIMIENTO,1)
        DbSeek(_Buscar)
        If Left(Trfcod,1) == "F"
           _Trfcod  := Trfcod
           _Factor  := Daritem(TAB_GENERAL,1,"TF","Val(Grlids)")*nCambio
           _Facttr  := (M_FACTURAS)->Facttr*nCambio
           _Facttr  := Round( If(_Facttr<_Factor, _Facttr, _Factor) ,2)
           _Factse  := (M_FACTURAS)->Factse*nCambio
           _Factse_1:= ((M_FACTURAS)->Facttr*nCambio)-_Facttr
        Else
           _Facttr  := (M_FACTURAS)->Facttr*nCambio
           If (M_FACTURAS)->FacTip $ 'O.C'
             _Factse:= 0;                             _Factse_1:= (M_FACTURAS)->Factse*nCambio
           Else
             _Factse:= (M_FACTURAS)->Factse*nCambio;  _Factse_1:= 0
           EndIf
        EndIf

        Select(M_FACTURAS)

        ffDoccod:= Left(Facnum,1); cDocser:= ""; cIDFE:= ""
        ffDoccod:= DarItem(TAB_GENERAL,1,"99"+If(ffDoccod == "0","1",ffDoccod),"SubS(Grlicd,2,1)")
        FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)
        ffFacnum:= cIDFE+cDocser+"-"+SubS(Facnum,2)

        If Facsit <> INACTIVO .and. !(Val(Sntcod) > 0)
          SerX:= SerO:= 0; oFactde:= oFacttr:= 0
          If !Empty(_Factse)
             _FacNum:= FacNum
             DbSelect(M_ORDEN_TRAB,4)
             DbSeek(_FacNum)
             While FacNum == _FacNum .And. !Eof()
               _Macro:= "Ordimp"

               If Ordmnd <> ffFacmnd
                  _Macro:= "Ordimp"+If(Ordmnd == "D","*","/")+"nTcavve"
               EndIf
               _Macro:= nRound(&_Macro,12,2)
               If(OrdSrv == "X", SerX+=_Macro, SerO+=_Macro)

               If !Empty(Osfzip)
                  oOsfzip:= Osfzip
                  aOrdxml:= Split(Ordxml,";")
                  oCant  := Val(aOrdxml[1])

                  *- Deglosar Descarga y Traccion

                  oMacro := DarItem(T_FL4T,1,oOsfzip+"01","Str(Osfimp,8,3)")
                  oOsfmnd:= (T_FL4T)->Osfmnd
                  If oOsfmnd <> ffFacmnd
                     oMacro:= oMacro+If(oOsfmnd == "D","*","/")+"nTcavve"
                  EndIf
                  oMacro:= nRound(&oMacro,12,2)*oCant
                  SerO-= oMacro; oFactde:= oMacro

                  oMacro := DarItem(T_FL4T,1,oOsfzip+"26","Str(Osfimp,8,3)")
                  oOsfmnd:= (T_FL4T)->Osfmnd
                  If oOsfmnd <> ffFacmnd
                     oMacro:= oMacro+If(oOsfmnd == "D","*","/")+"nTcavve"
                  EndIf
                  oMacro:= nRound(&oMacro,12,2)*oCant
                  SerO-= oMacro; oFacttr:= oMacro
               EndIf

               DbSkip()
             End
             Select(M_FACTURAS)
          EndIf

          ffFactde:= If(oFactde > 0,oFactde,Factde)
          ffFacttr:= If(oFacttr > 0,oFacttr,_Facttr)

          ? ' '+ffFacnum+cChr+Left(Sntcod,1)+cChr+FacTip+cChr+Dtoc(Facfre)+cChr+Dtoc(Facfca)
          ?? cChr+Str((If(!Empty(Facfca),Facfca,N_Date())-Facfre)+1,4)
          ?? cChr+fAgedes+cChr+;
             Sernum+cChr+Conite+cChr+Volnum+cChr+Facmnd+cChr+;
             Tran((ffFactde*nCambio)*_x, '9,999,999.99')+cChr+;
             Tran((Factal*nCambio)*_x, '999,999.99')+cChr+;
             Tran((Factdc*nCambio)*_x, '999,999.99')+cChr+;
             Tran((ffFacttr)*_x       , '999,999.99')+cChr+;
             Tran((Factce*nCambio)*_x, '999,999.99')+cChr+;
             Tran((Factga*nCambio)*_x,  '99,999.99')+cChr+;
             Tran((Factin*nCambio)*_x,  '99,999.99')+cChr+;
             Tran(SerO*_x , '999,999.99')+cChr+;
             Tran(SerX*_x , '999,999.99')+cChr+iif(Str((_FacTse)*_x,12,2)==Str((SerO+SerX)*_x,12,2),' ','?')+cChr+;
             Tran((_Factse_1)*_x     , '999,999.99')+cChr+;
             Tran((Factig*nCambio)*_x, '9,999,999.99')+cChr+;
             Tran((Factot*nCambio)*_x,'99,999,999.99')+cChr+;
             Tran(((Factot*nCambio)*_x) - ((Factic*nCambio)*_x),'99,999,999.99')+cChr+Agecod+cChr+;
             Daritem(T_AGENCIAS,1,Agecod,"Left(Agedes,18)")+cChr
          *-If _Facsta == "E" .and. ffFactde > 0
            If _Facsta == "E"
               ?? Getmca(Sernum+Conite+Contrt)
            Else
               If fSendto == "2"
                  ?? Spac(24)
               Else
                  ?? cChr+cChr+cChr
               EndIf
            EndIf
            ?? cChr+cCondes

            If fSendto == "1"
               If ffFacmnd <> "S"
                  ?? cChr+Str(DarItem(T_CAMBIO,1,Facfre,'Tcavve'),6,3)
               EndIf
               If ffFactde > 0
                  ?? cChr+DarItem(M_CHEQUES,1,DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Sgcdes"),"Sgcruc+'-'+Sgcdes")
               EndIf
            EndIf

        Else
          ? ' '+ffFacnum+cChr+Left(Sntcod,1)+cChr+FacTip+cChr+Dtoc(Facfre)+cChr+Dtoc(Facfca)
          ?? cChr+Str(0,4)+cChr+fAgedes+cChr+;
             Sernum+cChr+Conite+cChr+Volnum+cChr
          If Val(Sntcod) > 0
             ?? Repl(" ***** RECHAZADO POR SUNAT ***** ",5)
          Else
             ?? Repl("  * * * * A N U L A D A * * * *  ",5)
          EndIf
        Endif
          nLin += 1
          If FacSit='1'
            &("fFactde"+Facmnd) += (ffFactde*nCambio)*_x
            &("fFactal"+Facmnd) += (Factal*nCambio)*_x
            &("fFactce"+Facmnd) += (Factce*nCambio)*_x
            &("fFactse"+Facmnd) += (_Factse)*_x
            &("fFactls"+Facmnd) += (Factls*nCambio)*_x
            &("fFactlq"+Facmnd) += (Factlq*nCambio)*_x
            &("fFactrt"+Facmnd) += (Factrt*nCambio)*_x
            &("fFactma"+Facmnd) += (Factma*nCambio)*_x
            &("fFactig"+Facmnd) += (Factig*nCambio)*_x
            &("fFacttr"+Facmnd) += (ffFacttr)*_x
            &("fFactdc"+Facmnd) += (Factdc*nCambio)*_x
            &("fFactga"+Facmnd) += (Factga*nCambio)*_x
            &("fFactin"+Facmnd) += (Factin*nCambio)*_x
            &("fFactot"+Facmnd) += (Factot*nCambio)*_x
            &("fFactic"+Facmnd) += (Factot*nCambio)*_x-(Factic*nCambio)*_x
            &("fFactse_1"+Facmnd) +=  (_Factse_1)*_x
            &("fSerO"+Facmnd)  += SerO*_x
            &("fSerX"+Facmnd)  += SerX*_x
          Endif
     EndIf
     If fSendto == "2" .and. nLin > 48
        ? Repl('-', nLong)
        ? PadC("***** Continua *****",nLong)
        ? ; Eject; nPag++; nLin:= 0;  CabRep()
     EndIf
     DbSkip()
   End
   If fSendto == "2"
      ? Repl('-', nLong)
      ? PadR("TOTAL SOLES  :",82)
   Else
      ? "TOTAL SOLES  :"+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr
   EndIf
   ?? Tran(fFactdeS,'9,999,999.99')+cChr+Tran(fFactalS,'999,999.99')+cChr
   ?? Tran(fFactdcS,'999,999.99')+cChr+Tran(fFacttrS,'999,999.99')+cChr
   ?? Tran(fFactceS,'999,999.99')+cChr+Tran(fFactgaS,'99,999.99')+cChr
   ?? Tran(fFactinS,'99,999.99')+cChr+Tran(fSerOS,'999,999.99')+cChr
   ?? Tran(fSerXS,'999,999.99')+cChr+cChr+Tran(fFactse_1S,'9999,999.99')+cChr
   ?? Tran(fFactigS,'9,999,999.99')+cChr+Tran(fFactotS,'99,999,999.99')+cChr
   ?? Tran(fFacticS,'99,999,999.99')
   If fSendto == "2"
      ? PadR("TOTAL DOLARES:",82)
   Else
      ? "TOTAL DOLARES:"+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr+cChr
   EndIf
   ?? Tran(fFactdeD,'9,999,999.99')+cChr+Tran(fFactalD,'999,999.99')+cChr
   ?? Tran(fFactdcD,'999,999.99')+cChr+Tran(fFacttrD,'999,999.99')+cChr
   ?? Tran(fFactceD,'999,999.99')+cChr+Tran(fFactgaD,'99,999.99')+cChr
   ?? Tran(fFactinD,'99,999.99')+cChr+Tran(fSerOD,'999,999.99')+cChr
   ?? Tran(fSerXD,'999,999.99')+cChr+cChr+Tran(fFactse_1D,'9999,999.99')+cChr
   ?? Tran(fFactigD,'9,999,999.99')+cChr+Tran(fFactotD,'99,999,999.99')+cChr
   ?? Tran(fFacticD,'99,999,999.99')
   If fSendto == "2"
      ? Repl('-', nLong)
      ? PadC("***** Fin del Reporte ****", nLong)
      ?? TypeLet(L_CONDENSADO, .F.)
      Eject
   EndIf
   If fLogico="S"
     nPag=1
     CabRep2()
     dbSelect(cFileTmp,1);    dbGotop()
     l=0;    cLine=""
     While !Eof()
       cLine+=(IngGui+If(fSendto == "2",Space(4),";"));  l++
       If l=8
         ? cLine;    l=0;  cLine=""
       Endif
       dbSkip()
     End
     ? cLine
     If fSendto == "2"
        ? Repl('-', nLong)
        ? PadC("***** Fin del Reporte ****", nLong)
        Eject
     EndIf
     (cFileTmp)->(dbClosearea())
     fErase((cFileTmp+".dbf"));  fErase((cFileTmp+".ntx"));  fErase((cFileTmp+".txt"))
   EndIf
   If fSendto == "2"
      ?? TypeLet(L_RESET)
   EndIf
   Print_Off(); Mensaje()
   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLong+20)
   Else
      ViewFile(cFileTxt,nLong+20,05,01,22,78)
   EndIf
   Ferase(cFileTxt)

 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CheckCod(fSernum)
   Local lCheck:= .T.
   If !Empty(fSernum)
      fSernum:= PadL(Val(fSernum),6,"0")
      If !Existe(M_SERVICIO,1,fSernum)
         lCheck:= .F.
      EndIf
   EndIf
 Return(lCheck)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabRep
   Local n:= 0, cRango:= "(Del "+Dtoc(fFecini)+" al "+Dtoc(fFecfin)+")"

   _Titulo+= If(!Empty(fSernum)," - SERVICIO "+fSernum,"")
   n:= (nLong-Len(_Titulo))/2

   If fSendto == "2"
      ? PadR("ALMUSA - "+DS_EMPRESA,40)+Spac(229)+"PAGINA: "+PadL(nPag,8)
      ? Spac(n)+_Titulo+Spac(n-20)+"FECHA : "+Dtoc(Date())
      n:= (nLong-Len(cRango))/2
      ? "Tipo Doc : "+DarItem(TAB_GENERAL,1,"57"+fFacti3,"Grlids")
      ? "Tipo Merc: "
      If !Empty(fTpomer)
        ?? Daritem(TAB_GENERAL,1,"10"+fTpomer,"Grlids")
      Else
        ?? PadR("Mercaderia en General",30)
      EndIf
      ?? Spac(n-41)+cRango+Spac(n-21)+"HORA  : "+Time()
      ? "+------------+-+-+--------+--------+----+------------------+------+---+--------+-+------------+----------+----------+----------+----------+---------+---------+----------+----------+-+----------+------------+-------------+-------------+----+------------------+---+---+--------+-------+--------------------+"
      ? "| Documento  |S|T| F.Emis | F.Canc |Dias|     Cliente      | Serv |Ite|Volante |M|  Descarga  |Almacenaje|Tot.Dcto. | Tracci¢n |Cons.Elec.|Gasto.Adm|Int.Comp.|Ord.Tra(I)|Ord.Tra(E)| |Servicios |   I.G.V.   |    Total    |    Saldo    |C.Ag|      Agente      |C20|C40|STO Tn. |VEI Tn.|   Consignatario    |"
      ? "+------------+-+-+--------+--------+----+------------------+------+---+--------+-+------------+----------+----------+----------+----------+---------+---------+----------+----------+-+----------+------------+-------------+-------------+----+------------------+---+---+--------+-------+--------------------+"
   Else
      ? "ALMUSA - "+DS_EMPRESA
      ? _Titulo
      ? "Tipo Doc :"+cChr+DarItem(TAB_GENERAL,1,"57"+fFacti3,"Grlids")
      ? "Tipo Merc:"+CChr
      If !Empty(fTpomer)
        ?? Daritem(TAB_GENERAL,1,"10"+fTpomer,"Grlids")
      Else
        ?? "Mercaderia en General"
      EndIf
      ? cRango
      ? "Documento;S;T;F.Emision;F.Cancel;Dias;Cliente;Serv;Ite;Volante;M;Descarga;Almacenaje;Tot.Dcto.;Tracci¢n;Cons.Elec.;Gasto.Adm;Int.Comp.;Ord.Tra(I);Ord.Tra(E);;Servicios;I.G.V.;Total;Saldo;C.Ag;Agente;C20;C40;STO Tn. ;VEI Tn.;Consignatario"
   EndIf

 Return


*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabRep2
   fRange:= '   '+"Del "+ShortDate(fFecini)+" Al "+ShortDate(fFecfin)+'  '

   If fSendto == "2"
      ? "ALMUSA - TERMINAL DE ALMACENAMIENTO"+Space(29)+"PAGINA: "+PadL(nPag,8)
      ? Space(22) + "GUIAS DE TRANSPORTE (Ing.Mercaderia)" + Padl("FECHA : "+Dtoc(Date()),22 )
      ? Space(16) + Padc(fRange,48)+"HORA  : "+Time()
      ? "+---------------+---------------+---------------+---------------+---------------+"
      ? "|    Guia #     |    Guia #     |    Guia #     |    Guia #     |    Guia #     |"
      ? "+---------------+---------------+---------------+---------------+---------------+"
   Else
      ? "ALMUSA - TERMINAL DE ALMACENAMIENTO"
      ? "GUIAS DE TRANSPORTE (Ing.Mercaderia)"
      ? fRange
      ? "Guia;Guia;Guia;Guia;Guia;Guia;Guia;Guia"
   EndIf

 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
*-Procedure Factipo(fFactip)
*-  Local lReturn:= .T., n:= Len(allTrim(fClicod)), m:= 0
*-
*-  If !Empty(fFactip)
*-     lReturn:= Existe(TAB_GENERAL,1,"33"+fFactip)
*-     fCliaux:= If(fFactip == "C","Clicod","Agecod")
*-     m:= (M_FACTURAS)->(Len(&fCliaux))
*-     fClicod:= If(!(m-n <> 0),fClicod,Spac( 6))
*-     fClico2:= If(fFactip == "C",Spac( 6),fClico2)
*-  EndIf
*-
*-Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure Getmca(cBusca)
   Local dContrt:= SubS(cBusca,10,3), nSele:= Sele()
   Local nCnt20:= nCnt40:= nVeipes:= nMerpes:= 0, cFile:= ""

   DbSelect(M_TARJAS,1)
   If DbSeek(cBusca)
      While cBusca == Sernum+Conite+Contrt .and. !eof()
         If dContrt == "FCL"
            dCnttam:= Daritem(M_CONTENEDOR,1,cBusca+Merite,"Cnttam")
            If(dCnttam == "20",nCnt20++,nCnt40++)
         ElseIf dContrt $ "STO.LCL"
            nMerpes+= Tarpes
         ElseIf dContrt == "VEI"
            nVeipes+= Tarpes
         EndIf

         *-- Control de Guias
         If ConTrt$"FCL,LCL" .And. fLogico="S"
            fCntNum = Daritem(M_CONTENEDOR,1,cBusca+Merite,"CntNum")
            fIngGui = Daritem(M_INGRESOS,5,SerNum+fCntNum,"IngGui")
            dbSelect(cFiletmp,1)
            If !dbSeek(fIngGui)
              dbAppend();  Repl IngGui With fIngGui
            Endif
            Select(M_TARJAS)
         Endif
         *-- Control de Guias

         dbSkip()
      End
   EndIf
   Select(nSele)

 Return(Str(nCnt20,3)+cChr+Str(nCnt40,3)+cChr+Tran(nMerpes/1000,'@R 9999.999')+cChr+;
       Tran(nVeipes/1000,'@R 999.999'))

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure ChkCod(c,n)
   If !Empty(c)
      c:= PadL(Val(c),n,"0")
   EndIf
Return(c)
