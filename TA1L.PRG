*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1l                                                      *
* DESCRIPCION : Estadistica de CNT                                        *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 11.09.08 al 11.09.08                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "atlantis.ch"
Procedure Ta1l()
   Local aFiles:= {T2_TARIFAS,M_CLIENTES,H_CONTENEDOR,M_FACTURAS,TAB_GENERAL}
   Local lWhile:= .T.
   Priva fClicod, fFecini, fFecfin, aProm, fCliaux, fSendto, nLon:= 90

   If !aOpen(aFiles)
      aClose(aFiles)
      Return
   EndIf

   Window(09,19,15,60," Prom de Estancia de CNT(s) ")
   Showtecla({"Esc"},{"Salir"})
   @11,21 Say "Enviar a ¯"
   @12,21 Say "Del      ¯"
   @12,45 Say "al ¯"
   @13,21 Say "Cliente  ¯"
   While lWhile
      fClicod:= Spac( 6); fFecini:= fFecfin:= Ctod(''); fSendto:= "2"; aProm:= {}
      @11,32 Get fSendto In Sendto Show 20
      @12,32 Get fFecini In Canfca Valid !Empty(fFecini) .and. fFecini <= Date()
      @12,50 Get fFecfin In Canfca Valid (!Empty(fFecfin) .and. fFecfin >= fFecini) .Or. Lastkey() == ARROW_UPP
      @13,32 Get fClicod In Clicod Show 20 Valid Empty(fClicod) .Or. Existe(M_CLIENTES,1,fClicod)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         cChr := If(fSendto == "2"," ",";")
         CalcPromAlm()
      Else
         lWhile:= .F.
      EndIf
   End
   Window(); Showtecla()
   aClose(aFiles)

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CalcPromAlm()
   Local cArr:= "", cProm:= ""
   Local cCondi:= "!Empty(Impfst) .and. "+If(!Empty(fClicod),"fClicod == fCliaux","!eof()")

   Mensaje("Procesando informacion"," Mensaje ",C_ACCION)
   DbSelect(H_CONTENEDOR,4)
   DbSeek(Dtos(fFecini),.T.)
   While Dtos(Impfit) <= Dtos(fFecfin) .and. !eof()
      fCliaux:= DarItem(M_FACTURAS,5,Impser+Impite+"FCL","Clicod")
      If &cCondi
         If ( nPos := Ascan(aProm, {|x| x[1] == fCliaux}) ) > 0
            aProm[nPos,2]+= 1
            aProm[nPos,3]+= (Impfst-Impfit)+1
            aProm[nPos,4]:= aProm[nPos,3]/aProm[nPos,2]
         Else
            cProm:= allTrim(Str((Impfst-Impfit)+1))
            cArr := "{'"+fCliaux+"',"+Str(1,1)+","+cProm+","+cProm+"}"
            aadd(aProm,&cArr)
         EndIf
      EndIf
      DbSkip()
   End
   Mensaje()

   If Len(aProm) > 0
      RepTa1l()
   Else
      Error("Informacion solicitada, no existe")
   EndIf

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure RepTa1l()
   Local nPage:= 0, cFiletxt:= Filetmp(), i:= nLine:= 0

   Mensaje("Generando Reporte"," Mensaje ",C_ACCION)
   Print_On(cFiletxt)
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)
   EndIf
   CabRepTa1l(++nPage)

   For i:= 1 To Len(aProm)
       ? " "+DarItem(M_CLIENTES,1,aProm[i,1],"Left(Clides,30)")+cChr
      ?? DarItem(T2_TARIFAS,1,(M_CLIENTES)->Trfcod,"Trfdes")+cChr
      ?? Tran(aProm[i,2],'@R 99,999')+cChr+Tran(aProm[i,4],'@R 99,999.99')

      If fSendto == "2" .and. (nLine++ > 48)
         ? Repl('-', nLon)
         ? Padc("***** Continua ****",nLon)
         Eject; nLine:= 0; CabRepTa1l(++nPage)
      EndIf
   Next

   If fSendto == "2"
      ? Repl('-', nLon)
      ? Padc("***** Fin del Reporte ****",nLon)
      Eject
      ?? Chr(ESC) + "@"
   EndIf
   Print_Off(); Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFiletxt,nLon+20)
   Else
      ViewFile(cFiletxt,nLon+20,05,01,22,78,.F.,.T.)
   EndIf
   Ferase(cFiletxt)

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CabRepTa1l(nPage)

  If fSendto == "2"
     ?  PadR(DS_EMPRESA,30)+Spac(44)+"PAGINA: "+Str(nPage,8)
     ?  Spac(22)+"PROMEDIO DE ESTANCIA DE CONTENEDORES"+Spac(16)+"FECHA : "+Dtoc(Date())
     ?  Spac(24)+"( Desde "+Dtoc(fFecini)+" hasta "+Dtoc(fFecfin)+" )"+Spac(17)+"HORA  : "+Time()
     ?'+------------------------------+----------------------------------------+------+---------+'
     ?'|           Cliente            |             Tarifa - Glosa             |CNT(s)|Prom Dias|'
     ?'+------------------------------+----------------------------------------+------+---------+'
  Else
     ?  DS_EMPRESA
     ? "PROMEDIO DE ESTANCIA DE CONTENEDORES"
     ? Dtoc(fFecini)
     ? Dtoc(fFecfin)
     ? "Cliente;Tarifa-Glosa;CNT(s);Prom Dias"
  EndIf

Return
