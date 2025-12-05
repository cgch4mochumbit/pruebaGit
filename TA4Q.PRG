*----------------------------------------------------------------------------*
* SISTEMA     ¯ Deposito Temporal                                            *
* UBICACION   ¯ Reportes                                                     *
* PROGRAMA    ¯ Ta4q                                                         *
* DESCRIPCION ¯ Estado de Cuenta x Cliente                                   *
* AUTOR(ES)   ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 21.06.13 al 21.06.13                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Define ANULADA   "0"
#Include "Atlantis.Ch"
Procedure Ta4q()
   Local aSele, aFiles, aPaths, aStruc, lWhile:= .T., c, i
   Priva cFiletmp:= Left(Filetmp("dbf"),8)
   Priva fSendto, fClicod, fCliatt, fClitel, xFacmnd, fFecfin, fFrmpag, fAdjcta, fClicod_3

   If !(Daritem2(T_CAMBIO,1,Date(),"Tcavve") > 0)
      Error("No se ha ingresado el tipo de cambio, Verifique")
      Return
   EndIf

   aFiles:= {T_AGENCIAS,T_DOCUMENTOS ,M_FACTURAS,M_ABONOSCTA,T_CAMBIO,M_CLIENTES,;
             M_CANCELACION,D_CANCELACION,TAB_GENERAL}

   aStruc:= {{"dFacfre","D", 8, 0},{"dGrlids","C",15, 0},;
             {"dFacmnd","C", 1, 0},{"dFacnum","C",12, 0},;
             {"dFactot","N",12, 2},{"dFactic","N",12, 2},;
             {"dFacmpp","N",12, 2},{"dFacmpa","N",12, 2},;
             {"dFacppp","N", 6, 2},{"dOrdedc","C", 2, 0},;
             {"dFacfrc","D", 8, 0},{"dNumdia","N", 4, 0},;
             {"dFactip","C", 1, 0},{"dFacref","M",10, 0}}

 *-Dbcreate(cFiletmp,aStruc)
   Dbcreate(PATH_TMP+cFiletmp,aStruc)

 *-If !aOpen(aFiles) .Or. !NetUse(cFiletmp,,.F.)
 *-   aClose(aFiles); Ferase(cFiletmp+".dbf"); Return
   If !aOpen(aFiles) .Or. !NetUse(cFiletmp,,.F.,PATH_TMP)
      aClose(aFiles); Ferase(PATH_TMP+cFiletmp+".dbf"); Return
   EndIf

 *-DbCreateIndex(cFiletmp,"Dtos(dFacfre)",{|| Dtos(dFacfre)})
 *-DbSetIndex(cFiletmp)
   DbCreateIndex(PATH_TMP+cFiletmp,"Dtos(dFacfre)",{|| Dtos(dFacfre)})
   DbSetIndex(PATH_TMP+cFiletmp)

   (M_FACTURAS )->(DbSetFilter({|| Facsit # ANULADA .and. !(Factip $ "T.Z") .and. !(Val(Sntcod) > 0) }))
   (M_CLIENTES )->(DbSetFilter({|| Clisit # INACTIVO }))

   Window(08,13,17,66," Estado de Cuenta x Cliente ")
   Showtecla({"Esc"},{"Salir"})
   @10,15 Say "Enviar a  ¯"
   @11,15 Say "Cliente   ¯"
   @12,15 Say "Att.      ¯"
   @13,15 Say "Telefono  ¯"
   @14,15 Say "Al        ¯"
   @14,37 Say "Consig. ¯"
   @15,15 Say "Pago      ¯    Dias"
   @16,15 Say "Adj.Carta ¯"

   While lWhile
      fSendto:= "2"; fClicod:= Spac( 6); fCliatt:= Spac(35); fClitel:= Spac(20)
      xFacmnd:= " "; fFecfin:= Date(); fFrmpag:= 0; fAdjcta:= "N"; fClicod_3:= Spac( 6)
      @10,27 Get fSendto In Sendto Show 20
      @11,27 Get fClicod In Clicod Show 25 Valid Empty(fClicod) .Or.;
             Existe(M_CLIENTES,1,fClicod) Ret Clicod
      @12,27 Get fCliatt In Cliatt When !Empty(fClicod) .and. VerAtt()
      @13,27 Get fClitel In Clitel When !Empty(fClicod)
      @14,27 Get fFecfin Pict "@D" Valid !(fFecfin > Date())
      @14,47 Get fClicod_3 In Clicod Show 12 When !Empty(fClicod) .and. Existe(T_AGENCIAS,3,fClicod);
          Valid Empty(fClicod_3) .Or. Existe(M_CLIENTES,1,fClicod_3) Ret Clicod
      @15,27 Get fFrmpag Pict "@K 99" When !Empty(fClicod) Valid fFrmpag >= 0
      @16,27 Get fAdjcta In Ageapc Show 2 When !Empty(fClicod)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         cChr := If(fSendto == "2"," ",";")
         If !Empty(fClicod)
            nSele:= Sele(); aSele:= {M_CLIENTES}
            For i:= 1 to Len(aSele)
                DbSelect(aSele[i],1)
                If DbSeek(fClicod) .and. Recordlock()
                   Repl Cliatt With fCliatt
                   Repl Clitel With fClitel
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbUnlock()
                EndIf
            Next
            Select(nSele)
            GenxCliente()
         Else
            GenTodos()
         EndIf
      Else
         lWhile:= .F.
      EndIf
   End

   Window(); Showtecla()
   aClose(aFiles); (cFileTmp)->(DbClosearea())
 *-Ferase(cFileTmp+".dbf"); Ferase(cFiletmp+".ntx")
   Ferase(PATH_TMP+cFileTmp+".dbf"); Ferase(PATH_TMP+cFiletmp+".ntx")

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Veratt()
   fCliatt:= Daritem(M_CLIENTES,1,fClicod,'Cliatt')
   fClitel:= (M_CLIENTES)->Clitel
   Getlist[3]:Display()
   Getlist[4]:Display()
Return(.T.)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GenxCliente()
  Local cBuscar  := "P"+fClicod, cFileTxt:= Filetmp()
  Local dClimnd  := Daritem(M_CLIENTES,1,fClicod,"Climnd")
  Local nArea    := Select(), i:= nLine:= 0, nLon:= 145
  Local nTotPagoS:= nTotPagoD:= nTotApliS:= nTotApliD:= 0, fFeclim
  Local nTSiVencS:= nTSiVencD:= nTNoVencS:= nTNoVencD:= 0
  Local aFilesTmp:= {M_FACTURAS,M_ABONOSCTA}
  Local aIndicTmp:= {{14,15},{2,6}}, aIndi:= {}, aMnd:= {"S","D"}
  Local aCliTmp  := {"Clicod_2","Clicod"}
  Local aaCondi  := {"Clicod == fClicod_3","Clicod_3 == fClicod_3"}
  Priva nTcavve  := GetTCambio()
  Priva nPage    := 1, nTotSol := nTotDol:= nAuxtot:= 0

  If Empty(fClicod_3)
     aaCondi:= {".T.",".T."}
  EndIf

  Mensaje("Generando Reporte"," Mensaje ",C_ACCION)
  If fFecfin < Date()
     For i:= 1 To Len(aFilesTmp)
         Select(aFilesTmp[i])
       *-cFilesTmp:= Left(Filetmp('dbf'),8); Inkey(1)
         cFilesTmp:= Left(Filetmp('dbf'),8); Inkey(1)
         cCliTmp  := aCliTmp[i]
         ccCondi  := aaCondi[i]

         Copy to &(PATH_TMP+cFilesTmp) For &cCliTmp == fClicod .and. &ccCondi

       *-NetUse(cFilesTmp,,.F.)
         NetUse(cFilesTmp,,.F.,PATH_TMP)
         If Str(i,1) == "1"
          *-DbCreateIndex(cFilesNt1:= Left(Filetmp('ntx'),8),"If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)",{|| If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)}); Inkey(1)
          *-DbCreateIndex(cFilesNt2:= Left(Filetmp('ntx'),8),"Clicod_2+Factip+Facnum",{|| Clicod_2+Factip+Facnum}); Inkey(1)
            DbCreateIndex(cFilesNt1:= PATH_TMP+Left(Filetmp('ntx'),8),"If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)",{|| If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)}); Inkey(1)
            DbCreateIndex(cFilesNt2:= PATH_TMP+Left(Filetmp('ntx'),8),"Clicod_2+Factip+Facnum",{|| Clicod_2+Factip+Facnum}); Inkey(1)
         Else
          *-DbCreateIndex(cFilesNt1:= Left(Filetmp('ntx'),8),"Clicod+Doctip+Docnum",{|| Clicod+Doctip+Docnum}); Inkey(1)
          *-DbCreateIndex(cFilesNt2:= Left(Filetmp('ntx'),8),"Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)",{|| Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)}); Inkey(1)
            DbCreateIndex(cFilesNt1:= PATH_TMP+Left(Filetmp('ntx'),8),"Clicod+Doctip+Docnum",{|| Clicod+Doctip+Docnum}); Inkey(1)
            DbCreateIndex(cFilesNt2:= PATH_TMP+Left(Filetmp('ntx'),8),"Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)",{|| Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)}); Inkey(1)
         EndIf
         aadd(aIndi,cFilesNt1)
         aadd(aIndi,cFilesNt2)
         DbClearIndex()
         DbSetIndex(cFilesNt1)
         DbSetIndex(cFilesNt2)
         aFilesTmp[i]:= cFilesTmp
         aIndicTmp[i][1]:= 1; aIndicTmp[i][2]:= 2
     Next
     UndoPagos(aFilesTmp[1],aIndicTmp[1][2],aFilesTmp[2],aIndicTmp[2][1])
  EndIf

  (cFiletmp)->(__DbZap())
  For i:= 1 To 2-1
      ccCondi:= aaCondi[i]
      DbSelect(aFilesTmp[i],aIndicTmp[i][1])
      DbSeek(cBuscar)
      While If(Empty(Facfca),"P","C")+Clicod_2+Dtos(Facfre) <= cBuscar+Dtos(fFecfin) .and. !eof()
         If &ccCondi
            fFeclim:= If(!Empty(Cccfrc),Cccfrc,Facfre)+(fFrmpag-1)
            fFacfre:= Facfre
            fOrdedc:= ""
            fGrlids:= DarItem(TAB_GENERAL,1,"86"+Factip,"Rtrim(Grlids)")

            ffDoccod:= Left(Facnum,1); cDocser:= ""; cIDFE:= ""
            ffDoccod:= DarItem(TAB_GENERAL,1,"99"+If(ffDoccod == "0","1",ffDoccod),"SubS(Grlicd,2,1)")
            FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)

            fFacmnd:= Facmnd; fFacnum:= cIDFE+cDocser+"-"+SubS(Facnum,2)
            _Factot:= If(Factip #  "C",Factot,0)
            _Factic:= If(Factip #  "C",Factic,0)
            fFacmpp:= If(Factip #  "C",Factot-Factic,0)
            _Facppp:= If(Factip #  "C",nRound((fFacmpp*100)/_Factot,12,2),0)

            fFacmpa:= If(Factip == "C",Factot-Factic,0)
            fFacfrc:= Cccfrc; fFactip:= If(Factip == "C","H","D")
            fNumdia:= If(Factip #  "C" .and. (fFecfin-fFeclim) > 0,fFecfin-fFeclim,0)
            fFacref:= ""

            Select(cFiletmp)
            If Recordadd()
               Repl dFacfre With fFacfre, dFacmnd With fFacmnd, dFacmpp With fFacmpp
               Repl dFacfrc With fFacfrc, dOrdedc With fOrdedc
               Repl dGrlids With fGrlids, dFacnum With fFacnum, dFacmpa With fFacmpa
               Repl dNumdia With fNumdia, dFactip With fFactip
               Repl dFactot With _Factot, dFactic With _Factic, dFacppp With _Facppp
               Repl dFacref With fFacref
               DbCommit()
            EndIf
         EndIf
         Select(aFilesTmp[i])
         DbSkip()
      End

      ccCondi:= aaCondi[i+1]
      DbSelect(aFilesTmp[i+1],aIndicTmp[i+1][2])
      DbSeek(fClicod+"1")
      While Clicod+If(Docsld>0,"1","0")+Dtos(Docfre) <= fClicod+"1"+Dtos(fFecfin) .and. !eof()
         If &ccCondi
            fFacfre:= Docfre; fGrlids:= DarItem(TAB_GENERAL,1,"85"+Doctip,"Grlids")
            fFacmnd:= Docmnd; fFacnum:= Docnum; fFacmpa:= Docsld; fFactip:= "H"
            Select(cFiletmp)
            If Recordadd()
               Repl dFacfre With fFacfre, dFacmnd With fFacmnd
               Repl dGrlids With fGrlids, dFacnum With fFacnum
               Repl dFacmpa With fFacmpa, dFactip With fFactip
               DbCommit()
            EndIf
         EndIf
         Select(aFilesTmp[i+1])
         DbSkip()
      End
  Next

  If fFecfin < Date()
     aClose(aFilesTmp)
     For i:= 1 to Len(aFilesTmp)
         Ferase(aFilesTmp[i]+".dbf")
     Next
     For i:= 1 To Len(aIndi)
         Ferase(aIndi[i]+".ntx")
     Next
  EndIf

  Print_On(cFileTxt)
  If fSendto == "2"
     ?? TypeLet(L_12_CPP)+TypeLet(L_CONDENSADO)
  EndIf
  cChr:= If(fSendto == "2"," ",";"); CabGenxClt(dClimnd)

  Select(cFiletmp)
  DbGotop()
  While !Eof()
     ? " "+Dtoc(dFacfre)+cChr+dGrlids+cChr+dFacmnd+cChr+dFacnum+cChr
     If dFacmpp>0
        ?? Tran(dFactot,'@R 9,999,999.99')+cChr
        ?? Tran(dFactic,'@R 9,999,999.99')+cChr
        ?? Tran(dFacmpp,'@R 9,999,999.99')+cChr
        ?? Tran(dFacppp,'@R 999.99')+cChr+Spac(12)
     Else
        ?? Spac(12)+cChr+Spac(12)+cChr+Spac(12)+cChr+Spac( 6)+cChr+Tran(dFacmpa,'@R 9,999,999.99')
     EndIf
   *-?? cChr+Spac( 8)+cChr+Spac(18)+cChr+Dtoc(dFacfrc)+cChr+Str(dNumdia,4)
     ?? cChr+Spac( 8)+cChr+If(fSendto == "2",Padr(dFacref,18),allTrim(dFacref))+cChr+Dtoc(dFacfrc)+cChr+Str(dNumdia,4)+cChr+dOrdedc

     nTSiVencS+= If(dFacmnd == "S",If(dFactip == "D" .and. dNumdia > 0,dFacmpp,0),0)
     nTSiVencD+= If(dFacmnd == "D",If(dFactip == "D" .and. dNumdia > 0,dFacmpp,0),0)
     nTNoVencS+= If(dFacmnd == "S",If(dFactip == "D" .and. !(dNumdia > 0),dFacmpp,0),0)
     nTNoVencD+= If(dFacmnd == "D",If(dFactip == "D" .and. !(dNumdia > 0),dFacmpp,0),0)

     nTotPagoS+= If(dFacmnd == "S",If(dFactip == "D",dFacmpp,0),0)
     nTotPagoD+= If(dFacmnd == "D",If(dFactip == "D",dFacmpp,0),0)
     nTotApliS+= If(dFacmnd == "S",If(dFactip == "H",dFacmpa,0),0)
     nTotApliD+= If(dFacmnd == "D",If(dFactip == "H",dFacmpa,0),0)

     nTotSol+= If(dFacmnd == "S",If(dFactip == "D",dFacmpp,dFacmpa*-1),0)
     nTotDol+= If(dFacmnd == "D",If(dFactip == "D",dFacmpp,dFacmpa*-1),0)

     If fSendto == "2" .and. (nLine++ > 34)
        ? Repl('-', nLon)
        ? Padc("***** Continua *****",nLon)
        Eject; nLine:= 0; nPage++; CabGenxClt(dClimnd)
     EndIf
     DbSkip()
  End

  ? Repl(If(fSendto == "2",'-',' '), nLon)

  If nTotPagoS > 0
     ?  "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")
     ?? "T O T A L  A  P A G A R      "+cChr+cChr+cChr+"S/.:"+cChr+Tran(nTotPagoS,'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf
  If nTotApliS > 0
     ?  "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")
     ?? "T O T A L  A  A P L I C A R  "+cChr+cChr+cChr+"S/.:"+cChr+Spac(13)+cChr+Tran(nTotApliS,'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf
  If nTotPagoD > 0
     ?  "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")
     ?? "T O T A L  A  P A G A R      "+cChr+cChr+cChr+"US$:"+cChr+Tran(nTotPagoD,'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf
  If nTotApliD > 0
     ?  "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")
     ?? "T O T A L  A  A P L I C A R  "+cChr+cChr+cChr+"US$:"+cChr+Spac(13)+cChr+Tran(nTotApliD,'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf

  ? Repl(If(fSendto == "2",'-',' '), nLon)
  If Abs(nTotSol) > 0
     ? "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")+"D I F E R  "
     ?? If(nTotSol < 0,"A  F A V O R      ", "A  P A G A R      ")+cChr+cChr+cChr
     ?? "S/.:"+cChr+If(nTotSol < 0,Spac(13)+cChr,"")+Tran(Abs(nTotSol),'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf
  If Abs(nTotDol) > 0
     ? "   "+If(fSendto == "2",Typelet(L_NEGRITA),"")+"D I F E R  "
     ?? If(nTotDol < 0,"A  F A V O R      ", "A  P A G A R      ")+cChr+cChr+cChr
     ?? "US$:"+cChr+If(nTotDol < 0,Spac(13)+cChr,"")+Tran(Abs(nTotDol),'@R 9,999,999.99')
     ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")
  EndIf

  ? Repl(If(fSendto == "2",'-',' '), nLon)
  ? Padc(If(fSendto == "2","***** Fin del Reporte *****",Spac(27)),nLon)

  If fFrmpag > 0 .and. nTSiVencS+nTSiVencD+nTNoVencS+nTNoVencD > 0
     ? // Linea de Separacion
     If nTSiVencS > 0
        ? PadR("TOTAL  VENCIDO",30)+cChr+cChr+"S/. "+cChr+Tran(nTSiVencS,'@R 9,999,999.99')
     EndIf
     If nTNoVencS > 0
        ? PadR("TOTAL X VENCER",30)+cChr+cChr+"S/. "+cChr+Tran(nTNoVencS,'@R 9,999,999.99')
     EndIf
     If nTSiVencD > 0
        ? PadR("TOTAL  VENCIDO",30)+cChr+cChr+"US$ "+cChr+Tran(nTSiVencD,'@R 9,999,999.99')
     EndIf
     If nTNoVencD > 0
        ? PadR("TOTAL X VENCER",30)+cChr+cChr+"US$ "+cChr+Tran(nTNoVencD,'@R 9,999,999.99')
     EndIf
  EndIf

  If fSendto == "2"
     ?? TypeLet(L_CONDENSADO,.F.)
     Eject
  EndIf

  If fAdjcta == "S"
     For xx:= 1 To Len(aMnd)
         nTotX:= &("nTot"+aMnd[xx]+"ol")
         If nTotX > 0
            Tenor(nTotX,aMnd[xx])
         EndIf
     Next
  EndIf

  If fSendto == "2"
     ?? Chr(ESC) + "@"
  EndIf
  Print_Off(); Mensaje()

  If fSendto == "1"
     CreaXls(PATH_XLS,cFileTxt,nLon+152)
  Else
     ViewFile(cFileTxt,nLon+20,05,01,22,78,.F.,.T.)
  EndIf

  Ferase(cFileTxt)
  Sele(nArea)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure UndoPagos(cFile,nIndi,cFile2,nIndi2)
   Local nSele := Sele(), nNtx:= IndexOrd(), nGoto:= Recno()
   Local aFiles:= {M_CANCELACION,D_CANCELACION}
   Local fCancce, fBuscar, fCamimp, nF, nGoto2
   Priva aBuscar:= {"Cantdc+Canndc","Cantpo+Candoc"}

   DbSelect(D_CANCELACION,6)
   DbSeek(fClicod+Dtos(fFecfin+1),.T.)
   While Clicod+Dtos(Canfre) <= fClicod+Dtos(Date()) .and. !Eof()
      fCancce:= Cancce; nGoto2:= Recno()
      For nF:= 1 To Len(aFiles)
         fBuscar:= ""; fCanimp:= 0
         DbSelect(aFiles[nF],3)
         DbSeek(fCancce)
         While fCancce == Cancce .and. !eof()
            fBuscar:= &(aBuscar[nF]); fCanimp:= Canimp
            DbSelect(cFile,nIndi)
            If DbSeek(fClicod+fBuscar) .and. Recordlock()
               Repl Facfca With If(!Empty(Facfca),Ctod(''),Facfca)
               Repl Factic With Factic-fCanimp
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
            DbSelect(cFile2,nIndi2)
            If DbSeek(fClicod+fBuscar) .and. Docfre <= fFecfin .and. Recordlock()
               Repl Docfca With If(!Empty(Docfca),Ctod(''),Docfca)
               Repl Docsld With Docsld+fCanimp
               Repl Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
            Select(aFiles[nF])
            DbSkip()
         End
      Next
      DbSelect(D_CANCELACION,6)
      DbGoto(nGoto2)
      While fCancce == Cancce .and. !Eof()
         DbSkip()
      End
   End


   *- Verificar si hay documentos cancelados posteriores al rango
   *- establecido, pero de abonos pertenecientes a ese rango.

   aTpc:= {"C","P"}

   for nF:= 1 To len(aTpc)
       dbSelect(cFile,1)
       dbSeek(aTpc[nF]+fCliCod+dtos(fFecFin+1),.T.)
       while aTpc[nF]+fCliCod == if(empty(facFca),'P','C')+cliCod_2 .and. !eof()

          fFacTip:= facTip
          fFacNum:= facNum
          fFacFca:= facFca

          dbSelect(M_CANCELACION,2)
          dbSeek(fFacTip+fFacNum)
          while fFacTip+fFacNum == CanTdc+CanNdc .and. !eof()
             fCanCce:= CanCce
             fAboNum:= darItem(D_CANCELACION,3,fCanCce,"CanTpo+CanDoc")
             fCanMnd:= (D_CANCELACION)->Canmnd
             fCanImp:= (D_CANCELACION)->CanImp
             fCanTca:= (D_CANCELACION)->CanTca
             fCanfre:= (D_CANCELACION)->CanFre

             if fCanfre <= fFecFin
                if fFacFca <= fFecFin .or. empty(fFacFca)
                   dbSelect(cFile2,1)
                   if dbSeek(fCliCod+fAboNum) .and. Docfre <= fFecFin
                      cFrm:= "fCanImp"
                      if fCanmnd <> docMnd
                         cFrm+= if(docMnd == "S","*","/")+"fCanTca"
                      endIf
                      fDocsld:= &cFrm
                      Repl docFca With If(!empty(docFca),ctod(''),docFca)
                      Repl docSld with docSld+fDocSld
                      dbCommit()
                   endIf
                endIf
             endIf

             select(M_CANCELACION)
             dbSkip()
          end

          select(cFile)
          dbSkip()
       end
   next

   DbSelect(nSele,nNtx)
   DbGoto(nGoto)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CabGenxClt(dClimnd)
  Local cExpresa:= "( Expresado en "+If(dClimnd == "S","Soles       ","Dolares")+" )"

  If fSendto == "2"
     ?; ?; ?; ?
     ? PadR(DS_EMPRESA,30)+Spac(95)+"PAGINA : "+Str(nPage,8)
     ? Spac(58)+"ESTADO DE CUENTA X CLIENTE"+Spac(41)+"FECHA  : "+Dtoc(Date())
     ? Spac(63)+"( al "+Dtoc(fFecfin)+" )"+Spac(45)+"  HORA   : "+Time()
     ? "CLIENTE : "+Typelet(L_NEGRITA)+Daritem(M_CLIENTES,1,fClicod,'Left(Clides,40)')+Typelet(L_NEGRITA,.F.)
     ? "ATT.    : "+Typelet(L_NEGRITA)+fCliatt+Typelet(L_NEGRITA,.F.)
     ? "TELEFONO: "+Typelet(L_NEGRITA)+fClitel+Typelet(L_NEGRITA,.F.)
     If fFrmpag > 0
        ? "F.PAGO  : "+Str(fFrmpag,2)+" DIAS"+Spac(20)
     EndIf
     ? "+--------+---------------+-+------------+------------+------------+------------+------+------------+--------+------------------+--------+----+--+"
     ? "|Emision |   Documento   |M|   Numero   | Monto Doc. |Monto Abonad| Saldo/Doc. |Sld % | Por Aplicar|        |  Referencia(s)   |Recepcio|Dias|EC|"
     ? "+--------+---------------+-+------------+------------+------------+------------+------+------------+--------+------------------+--------+----+--+"
  Else
     ? DS_EMPRESA
     ? "ESTADO DE CUENTA X CLIENTE"
     ? Dtoc(fFecfin)
     ? Daritem(M_CLIENTES,1,fClicod,'allTrim(Clides)')
     If fFrmpag > 0
        ? "F.PAGO  : ;"+Str(fFrmpag,2)+" DIAS"
     EndIf
     ?
     ? "Emisi¢n;Documento;M;Numero;Monto Doc;Monto Abonado;Saldo Doc;Saldo %;Por Aplicar;;;Recepcio;Dias;EC"
  EndIf

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Tenor(fFactot,cFacmnd)
  Local aAdeudo:= {}

  aadd(aAdeudo,fFactot)
  aadd(aAdeudo,cFacmnd)
  aadd(aAdeudo,"Callao, "+Fecha(Date()))
  aadd(aAdeudo,Daritem(M_CLIENTES,1,fClicod,"allTrim(Clides)"))
  aadd(aAdeudo,(M_CLIENTES)->(AllTrim(Clidir)))
  aadd(aAdeudo,(M_CLIENTES)->(AllTrim(Cliatt)))
  aadd(aAdeudo,OURCOMPANY)
  aadd(aAdeudo,OURCONTACT)

  Prndebt(aAdeudo,fClicod)

*-aadd(aTxt,Spac(nMgn)+"Mediante la presente les formulamos el REQUERIMIENTO de "+;
*-          "PAGO de la suma de "+Upper(NumtoChar(Int(fFactot)))+"y "+cDeci+;
*-          "/100 "+cMnd+" que su Representada nos adeuda por el "+;
*-          "concepto de servicios prestados por nuestro deposito "+;
*-          "temporal 'ALMACENES MUNDO S.A.'."+;
*-          "Por ello, agradecemos se sirvan cancelar dicho "+;
*-          "importe a la brevedad.")
*-aadd(aTxt,Spac(nMgn)+"Asimismo, de ser el caso que el importe mencionado haya "+;
*-          "sido cancelado, sirvanse enviarnos el dep¢sito al Telefax "+;
*-          "498-0030/420-6980 Axo. 101.")
*-
*-?; ?; ?; ?; ?; ?; ?; ?; ?; ?
*-? Spac(nLft+nMgn)+"Callao, "+Fecha(Date()); ?
*-? Spac(nLft)+"Se¤ores"
*-? Spac(nLft)+TypeLet(L_NEGRITA)+Daritem(M_CLIENTES,1,fClicod,"Clides")+Typelet(L_NEGRITA,.F.)
*-? Spac(nLft)+TypeLet(L_SUBRAYADO)+"Presente"+TypeLet(L_SUBRAYADO,.F.)+".-"; ?
*-? Spac(nLft+nMgn)+TypeLet(L_SUBRAYADO)+"Atenci¢n: "+(M_CLIENTES)->(AllTrim(Cliatt))+TypeLet(L_SUBRAYADO,.F.); ?
*-? Spac(nLft)+"Estimados se¤ores:"; ?
*-
*-For nI:= 1 To Len(aTxt)
*-    For nL:= 1 To MlCount(aTxt[nI],nLon)
*-        cChr:= If(nL == MlCount(aTxt[nI],nLon),""," ")
*-        nSpc:= nLft+If(nL == 1,nMgn,0)
*-        nAux:= If(nL == 1,nMgn,0)
*-        cTxt:= Memoline(aTxt[nI],nLon,nL)
*-        ? Spac(nSpc)+CharSpRead(allTrim(cTxt),nLon-nAux,cChr)
*-    Next
*-    ?
*-Next
*-? Spac(nLft+nMgn)+"Sin otro particular, quedamos de ustedes."; ?
*-? Spac(nLft+nMgn+10)+"Atentamente,";? ;? ;?
*-
*-Eject

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetTCambio()
   Local nSele:= Sele(), fFecha:= fFecfin
   Local nTcavve:= 0

   DbSelect(T_CAMBIO,1)
   While !DbSeek(fFecha)
      fFecha-= 1
   End
   nTcavve:= Tcavve
   Select(nSele)

Return(nTcavve)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GenTodos()
  Local cFileTxt:= Filetmp()
  Local nArea    := Select(), i:= nLine:= 0, nLon:= 103, aClicod:= {}
  Local nTPPagarD:= nTAFavorD:= nTPPagarS:= nTAFavorS:= 0
  Local nPPagar  := nAFavor  := nSaldoD  := nSaldoS  := 0
  Local aFilesTmp:= {M_FACTURAS,M_ABONOSCTA}
  Local aIndicTmp:= {{14,15},{2,6}}, aIndi:= {}, cCadena:= cMoneda := ""
  Priva nTcavve  := GetTCambio()
  Priva nPage    := 1, nTotSol := nTotDol:= nAuxtot:= 0

  Mensaje("Generando Reporte"," Mensaje ",C_ACCION)
  If fFecfin < Date()
     For i:= 1 To Len(aFilesTmp)
         Select(aFilesTmp[i])
         cFilesTmp:= Left(Filetmp('dbf'),8); Inkey(1)
         Copy to &cFilesTmp
         NetUse(cFilesTmp,,.F.)
         If Str(i,1) == "1"
            DbCreateIndex(cFilesNt1:= Left(Filetmp('ntx'),8),"If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)",{|| If(Empty(Facfca),'P','C')+Clicod_2+Dtos(Facfre)}); Inkey(1)
            DbCreateIndex(cFilesNt2:= Left(Filetmp('ntx'),8),"Clicod_2+Factip+Facnum",{|| Clicod_2+Factip+Facnum}); Inkey(1)
         Else
            DbCreateIndex(cFilesNt1:= Left(Filetmp('ntx'),8),"Clicod+Doctip+Docnum",{|| Clicod+Doctip+Docnum}); Inkey(1)
            DbCreateIndex(cFilesNt2:= Left(Filetmp('ntx'),8),"Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)",{|| Clicod+If(Docsld>0,'1','0')+Dtos(Docfre)}); Inkey(1)
         EndIf
         aadd(aIndi,cFilesNt1)
         aadd(aIndi,cFilesNt2)
         DbClearIndex()
         DbSetIndex(cFilesNt1)
         DbSetIndex(cFilesNt2)
         aFilesTmp[i]:= cFilesTmp
         aIndicTmp[i][1]:= 1; aIndicTmp[i][2]:= 2
     Next
  EndIf

  (cFiletmp)->(__DbZap())
  DbSelect(M_CLIENTES,1)
  DbGoTop()
  While !Eof()
     If Clisit # "0"
        fClicod:= Clicod
        fClides:= Left(Clides,40)
        dClimnd:= Climnd
        nTotSol := nTotDol:= nAuxtot:= 0; cCadena:= ""

        If fFecfin < Date()
           UndoPagos(aFilesTmp[1],aIndicTmp[1][2],aFilesTmp[2],aIndicTmp[2][1])
        EndIf

        For i:= 1 To 2-1
            DbSelect(aFilesTmp[i],aIndicTmp[i][1])
            DbSeek("P"+fClicod)
            While If(Empty(Facfca),"P","C")+Clicod_2+Dtos(Facfre) <= "P"+fClicod+Dtos(fFecfin) .and. !eof()
               nTotSol+= If(Facmnd == "S",If(Factip == "C",-1,1)*(Factot-Factic),0)
               nTotDol+= If(Facmnd == "D",If(Factip == "C",-1,1)*(Factot-Factic),0)
               DbSkip()
            End

            DbSelect(aFilesTmp[i+1],aIndicTmp[i+1][2])
            DbSeek(fClicod+"1")
            While Clicod+If(Docsld>0,"1","0")+Dtos(Docfre) <= fClicod+"1"+Dtos(fFecfin) .and. !eof()
               nTotSol+= If(Docmnd == "S",-1*Docsld,0)
               nTotDol+= If(Docmnd == "D",-1*Docsld,0)
               DbSkip()
            End
        Next

        If Abs(nTotSol) > 0 .And. Abs(nTotDol) > 0
           If dClimnd == "D"
              nAuxtot:= nRound(nTotSol/nTcavve,10,2)
              nAuxtot:= nTotDol+nAuxtot
           Else
              nAuxtot:= nRound(nTotDol*nTcavve,10,2)
              nAuxtot:= nTotSol+nAuxtot
           EndIf
           cCadena:= dClimnd+fClides+If(nAuxtot > 0,Str(Abs(nAuxtot),10,2)+Str(0,10,2),Str(0,10,2)+Str(Abs(nAuxtot),10,2))
        Else
           If Abs(nTotSol) > 0
              If dClimnd == "D"
                 nAuxtot:= nRound(nTotSol/nTcavve,10,2)
                 nAuxtot:= nTotDol+nAuxtot
                 nTotSol:= nAuxtot; nAuxtot:= 0
              EndIf
              cCadena:= dClimnd+fClides+If(nTotSol > 0,Str(Abs(nTotSol),10,2)+Str(0,10,2),Str(0,10,2)+Str(Abs(nTotSol),10,2))
           EndIf
           If Abs(nTotDol) > 0
              If dClimnd == "S"
                 nAuxtot:= nRound(nTotDol*nTcavve,10,2)
                 nAuxtot:= nTotSol+nAuxtot
                 nTotDol:= nAuxtot; nAuxtot:= 0
              EndIf
              cCadena:= dClimnd+fClides+If(nTotDol > 0,Str(Abs(nTotDol),10,2)+Str(0,10,2),Str(0,10,2)+Str(Abs(nTotDol),10,2))
           EndIf
        EndIf

        If !Empty(cCadena)
           aadd(aClicod,cCadena)
        EndIf
     EndIf
     Select(M_CLIENTES)
     DbSkip()

  End

  If fFecfin < Date()
     aClose(aFilesTmp)
     For i:= 1 to Len(aFilesTmp)
         Ferase(aFilesTmp[i]+".dbf")
     Next
     For i:= 1 To Len(aIndi)
         Ferase(aIndi[i]+".ntx")
     Next
  EndIf

  aSort(aClicod)
  Print_On(cFileTxt)
  cChr:= If(fSendto == "2"," ",";")
  CabGenTodos()
  For n:= 1 To Len(aClicod)
      nPPagar:= Val(SubS(aClicod[n],42,10))
      nAFavor:= Val(SubS(aClicod[n],52,10))
      cMoneda:= Left(aClicod[n],1)

      If nPPagar+nAFavor > 0
         ?  " "+Str(n,4)+cChr+SubS(aClicod[n],2,40)+cChr+cMoneda+cChr
         ?? If(nPPagar > 0,Tran(nPPagar,'@R 9,999,999.99'),Spac(12))+cChr
         ?? If(nAFavor > 0,Tran(nAFavor,'@R 9,999,999.99'),Spac(12))

         If fSendto == "2" .and. (nLine++ > 39)
            ? Repl('-', nLon)
            ? Padc("***** Continua *****",nLon)
            Eject; nLine:= 0; nPage++ ; CabGenTodos()
         EndIf
      EndIf

      If cMoneda == "D"
         nTPPagarD+= nPPagar
         nTAFavorD+= nAFavor
      Else
         nTPPagarS+= nPPagar
         nTAFavorS+= nAFavor
      EndIf

  Next
  ? Repl(If(fSendto == "2",'-',' '), nLon)

  ?  Spac(20)+cChr+If(fSendto == "2",Typelet(L_NEGRITA),"")
  ?? "TOTAL  POR  PAGAR "+cChr+"S/. :  "+cChr+Tran(nTPPagarS,'@R 9,999,999,999.99')
  ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")

  ?  Spac(20)+cChr+If(fSendto == "2",Typelet(L_NEGRITA),"")
  ?? "TOTAL  A    FAVOR "+cChr+"S/. :  "+cChr+Tran(nTAFavorS,'@R 9,999,999,999.99')
  ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")

  ?  Spac(20)+cChr+If(fSendto == "2",Typelet(L_NEGRITA),"")
  ?? "TOTAL  POR  PAGAR "+cChr+"US$ :  "+cChr+Tran(nTPPagarD,'@R 9,999,999,999.99')
  ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")

  ?  Spac(20)+cChr+If(fSendto == "2",Typelet(L_NEGRITA),"")
  ?? "TOTAL  A    FAVOR "+cChr+"US$ :  "+cChr+Tran(nTAFavorD,'@R 9,999,999,999.99')
  ?? If(fSendto == "2",Typelet(L_NEGRITA,.F.),"")

  ? Repl(If(fSendto == "2",'-',' '), nLon)
  ? Padc(If(fSendto == "2","***** Fin del Reporte *****",Spac(17)),nLon)
  If fSendto == "2"
     Eject
     ?? Chr(ESC) + "@"
  EndIf
  Print_Off(); Mensaje()

  If fSendto == "1"
     CreaXls(PATH_XLS,cFileTxt,nLon+20)
  Else
     ViewFile(cFileTxt,nLon+20,05,01,22,78,.F.,.T.)
  EndIf

  Ferase(cFileTxt)
  Sele(nArea)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CabGenTodos()

  If fSendto == "2"
     ? Padr(DS_EMPRESA,30)+Spac(28)+"PAGINA :"+Str(nPage,9)
     ? Spac(24)+Typelet(L_NEGRITA)+"ESTADO DE CUENTA X CLIENTE"+Typelet(L_NEGRITA,.F.)+Spac( 8)+"FECHA  : "+Dtoc(Date())
     ? Spac(25)+Typelet(L_NEGRITA)+"( Al "+Shortdate(fFecfin)+" )"+Typelet(L_NEGRITA,.F.)+Spac(17)+"HORA   : "+Time()
     ? "T/C : "+Tran(nTcavve,'@R 9.999')
     ?"+----+----------------------------------------+-+------------+------------+"
     ?"|Item|                Cliente                 |M| Por Pagar  |  A Favor   |"
     ?"+----+----------------------------------------+-+------------+------------+"
  Else
     ? DS_EMPRESA
     ? "ESTADO DE CUENTA X CLIENTE"
     ? Dtoc(fFecfin)
     ? "T/C    :;"+Tran(nTcavve,'@R 9.999'); ?
     ?" Item;Cliente;M;Por Pagar;A Favor"
  EndIf

Return
