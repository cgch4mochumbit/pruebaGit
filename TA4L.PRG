*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA4L                                                      *
* DESCRIPCION : Estadisticas                                              *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 28/04/06 al 28/04/06                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4l
   Local lWhile:= .T.
   Local aFiles:= {M_SERVICIO,M_CONOCIMIENTO,M_RETIROS,D_RETIROS,;
                   M_CONTENEDOR,M_VEHICULOS,T_TARIFAS,M_FACTURAS,TAB_GENERAL}
   Priva fEstcod, fTrfcod, fFecini, fFecfin, aCount, fSendto, cChr

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   Window(09,23,16,57," Estadisticas ")
   Showtecla({"Esc"},{"Salir"})
   @11,25 Say "Enviar ¯"
   @12,25 Say "Tipo   ¯"
   @13,25 Say "Tarifa ¯"
   @14,25 Say "Del    ¯"+Spac(10)+"Al ¯"

   While lWhile
      fEstcod:= fTrfcod:= "  "; fFecini:= Ctod(''); fFecfin:= Date()
      aCount:= {}; fSendto:= "2"
      @11,34 Get fSendto In Sendto Show 18
      @12,34 Get fEstcod In Estcod Show 18
      @13,34 Get fTrfcod In Trfcod Show 12 Valid Empty(fTrfcod) .Or. Existe(T_TARIFAS,1,fTrfcod)
      @14,34 Get fFecini Pict "@D"
      @14,48 Get fFecfin Pict "@D" Valid fFecfin >= fFecini .Or. Lastkey() == ARROW_UPP
      SetCursor(ON); Read; SetCursor(OFF)
      If LastKey() # ESC
         cChr:= If(fSendto == "2"," ",";")
         Do &("Ta4l"+fEstcod)
      Else
         lWhile:= .F.
      EndIf
   End

   Showtecla(); Window()
   aClose(aFiles)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*- Promedio de Almacenaje (CNT-VEI)                                          -*
*-----------------------------------------------------------------------------*
Procedure Ta4l01()
   Local aTrfcod:= {}
   Local cCondi:= "Consit # 'A' .and. "+If(Empty(fTrfcod),"!eof()","fTrfcod == Trfcod")
   Local aContrt:= {"FCL","VEI"}, i:= x:= 0, c:= cLine:= ""
   Local fRettbr:= fRettbr2:= nDiaAlm:= nDiaAlm2:= nC20:= nC40:= 0

   DbSelect(M_SERVICIO,4)
   DbSeek(If(Empty(fFecini),"19900101",Dtos(fFecini)),.T.)
   Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
   While Dtos(Serfud) <= Dtos(fFecfin) .and. !eof()
      fSernum:= Sernum; fSerfud:= Serfud
      DbSelect(M_CONOCIMIENTO,1)
      DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If &cCondi
            fTrfcod:= Trfcod; fConite:= Conite
            For i:= 1 To Len(aContrt)
                cBuscar:= fSernum+fConite+aContrt[i]
                DbSelect(M_FACTURAS,5)
                DbSeek(cBuscar)
                While cBuscar == Sernum+Conite+Contrt .and. !eof()
                   If !Empty(Pernum) .and. Facsit # "0"
                      fPernum:= Pernum
                      DbSelect(M_RETIROS,3)
                      If DbSeek(fPernum)
                         While fPernum == Pernum .and. !eof()
                            If Retsit # "A"
                               nDiaAlm:= (Retfre-fSerfud)+1
                               fRettbr:= DarItem(D_RETIROS,1,Retnum,"Rettbr")
                               If !((n:= Ascan(aTrfcod,fTrfcod)) > 0)
                                  nC20:= nC40:= 0
                                  If aContrt[i] == "FCL"
                                     fCnttam:= DarItem(M_CONTENEDOR,1,cBuscar+" "+(D_RETIROS)->Facite,"Cnttam")
                                     If(fCnttam == "20",nC20++,nC40++)
                                  EndIf
                                  nDiaAlm:= fRettbr*nDiaAlm
                                  cLine:= fTrfcod+If(aContrt[i] == "VEI",Repl(Str(0,5),5),Str(nC20,5)+Str(nC40,5))
                                  cLine+= Str(fRettbr,5)+Str(nDiaAlm,5)+Str(nDiaAlm/fRettbr,5)
                                  cLine+= If(aContrt[i] == "VEI","",Repl(Str(0,5),3))
                                  aadd(aTrfcod,fTrfcod); aadd(aCount,cLine)
                               Else
                                  nC20:= Val(SubS(aCount[n], 3,5))
                                  nC40:= Val(SubS(aCount[n], 8,5))
                                  If aContrt[i] == "FCL"
                                     fCnttam:= DarItem(M_CONTENEDOR,1,cBuscar+" "+(D_RETIROS)->Facite,"Cnttam")
                                     If(fCnttam == "20",nC20++,nC40++)
                                  EndIf
                                  x:= 1+If(aContrt[i] == "FCL",12,27)
                                  c:= If(aContrt[i] == "FCL",Right(aCount[n],15),SubS(aCount[n],3,25))
                                  fRettbr2:= Val(SubS(aCount[n],x,5))+fRettbr
                                  nDiaAlm2:= Val(SubS(aCount[n],x+5,5))+(fRettbr*nDiaAlm)
                                  cLine:= fTrfcod+If(aContrt[i] == "VEI",c,Str(nC20,5)+Str(nC40,5))
                                  cLine+= Str(fRettbr2,5)+Str(nDiaAlm2,5)+Str(nDiaAlm2/fRettbr2,5)
                                  cLine+= If(aContrt[i] == "VEI","",c)
                                  aCount[n]:= cLine
                               EndIf
                            EndIf
                            DbSkip()
                         End
                      EndIf
                   EndIf
                   Select(M_FACTURAS)
                   DbSkip()
                End
            Next
         EndIf
         Select(M_CONOCIMIENTO)
         DbSkip()
      End
      Select(M_SERVICIO)
      DbSkip()
   End
   Mensaje(); ViewInfo()
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ViewInfo()
   Local cFiletxt, nPag:= 0, nLon:= 66, i:= x:= nLin:= 0, n

   Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
   Print_On(cFiletxt:= Filetmp())
   Head(++nPag,nLon)
   aSort(aCount)
   For i:= 1 To Len(aCount)
       aCount[i]:= SubS(aCount[i],1,17)+SubS(aCount[i],23,10)+Right(aCount[i],5)
       ? " "+Left(aCount[i],2)+cChr+DarItem(T_TARIFAS,1,Left(aCount[i],2),"Left(Trfdes,25)")+cChr; n:= 3
       For x:= 1 To 6
           ?? SubS(aCount[i],n,5)+cChr; n+= 5
       Next
       If nLin > 48 .and. fSendto == "2"
          ? Repl('-', nLon)
          ? PadC("***** Continua *****",nLon)
          ? ; Eject; nLin:= 0; Head(++nPag,nLon)
       EndIf
   Next
   If fSendto == "2"
      ? Repl('-', nLon)
      ? PadC("***** Fin del Reporte *****", nLon); Eject
   EndIf
   Print_Off()
   Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+20)
   Else
      ViewFile(cFiletxt,nLon+20,05,01,22,80,.F.,.T.)
   EndIf
   Ferase(cFiletxt)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Head(nPag,nLon)
   Local cFecha:= "Del "+Dtoc(fFecini)+" al "+Dtoc(fFecfin)

   ? DS_EMPRESA
   If fSendto == "2"
      ? PadL("PAGINA : "+Str(nPag,8),nLon)
      ? Spac(19)+TypeLet(L_NEGRITA)+DarItem(TAB_GENERAL,1,"56"+fEstcod,"Rtrim(Grlids)")+TypeLet(L_NEGRITA,.F.)
      ?? Spac( 3)+"FECHA  : "+Dtoc(Date())
      ? Spac(21)+TypeLet(L_NEGRITA)+cFecha+TypeLet(L_NEGRITA,.F.)+Spac( 4)+"HORA   : "+Time()
      ?
      ?"+----------------------------+-----------------------+-----------+"
      ?"|         Tarifario          |     Contenedores      | Vehiculos |"
      ?"+--+-------------------------+-----+-----+-----+-----+-----+-----+"
      ?"|ID|       Descripcion       | C20 | C40 |Total|Prom.|Total|Prom.|"
      ?"+--+-------------------------+-----+-----+-----+-----+-----+-----+"
   Else
      ? DarItem(TAB_GENERAL,1,"56"+fEstcod,"Rtrim(Grlids)")
      ? Dtos(fFecini)+";"+Dtos(fFecfin)
      ? "Tarifario;;Contenedores;;;;Vehiculos;"
      ? "ID;Descripcion;C20;C40;Total;Prom.;Total;Prom."
   EndIf

Return
