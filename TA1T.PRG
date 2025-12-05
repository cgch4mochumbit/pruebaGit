*----------------------------------------------------------------------------*
* SISTEMA     ¯ Facturacion                                                  *
* UBICACION   ¯                                                              *
* PROGRAMA    ¯ Ta1t                                                         *
* DESCRIPCION ¯ Cobro de Intereses                                           *
* AUTOR(ES)   ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 27.12.17 al 27.12.17                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta1t()
  Local aFiles:= {M_CLIENTES,TAB_GENERAL,T_DOCUMENTOS,;
                  M_FACTURAS,M_INTERESES,T_CAMBIO,M_CANCELACION,D_CANCELACION}
  Local lWhile:= .T.
  Local aStruc:= {{"Docnum","C", 9, 0},;
                  {"Docfec","D", 8, 0},{"Docfca","D", 8, 0},;
                  {"Cccfrc","D", 8, 0},{"Docfgi","D", 8, 0},;
                  {"Docmnd","C", 1, 0},{"Docimp","N",10, 2},;
                  {"Doctin","N", 8, 2},{"Docdia","N", 4, 0},;
                  {"Docflg","C", 1, 0},{"Ordedc","C", 2, 0},;
                  {"Ordcre","C",50, 0},{"Intnum","C", 4, 0}}

  Set Decimals To 10
  Priva cFile := Left(Filetmp("dbf"),8)
  Priva fIntnum, fDocsts, nNewPos, _Ordedc, _Docnum, fEdccod
  Priva fClicod, fFecfin, aDocsts,lGenerado, fSendto, cDoccod:= "Z", cChr, aDel, cFileNtx
  Priva nTotalS, nTotalD
  Priva _aMnd, _aAux, nIntMor_D, nIntMor_S, nIntCom_D, nIntCom_S

  Inkey(1); cFileNtx:= Left(Filetmp("ntx"),8)
  DbCreate(cFile,aStruc)
  If !aOpen(aFiles) .Or. !Netuse(cFile,,.F.)
     Ferase(cFile+".dbf")
     aClose(aFiles); Return
  EndIf
  IUnique()

  (M_FACTURAS )->(DbSetFilter({|| Factip $ "A.F.O" .and. Facsit <> "0" .and. !Empty(Factpg) }))

*-_aMnd := {"D","S"}
*-For _r:= 1 To Len(_aMnd)
*-    _aAux:= Split(DarItem(TAB_GENERAL,1,"SR"+_aMnd[_r],"allTrim(Grlids)"),";")
*-   &("nIntMor_"+_aMnd[_r]):= Val(_aAux[1])
*-   &("nIntCom_"+_aMnd[_r]):= Val(_aAux[2])
*-Next

  Showtecla({"Esc"},{"Salir"})
  Window(5,0,22,79," Calculo de Interes ",,FALSE)
  @09,00 Say "Ã"+Repl("Ä",78)+"´" Color C_INTENSO
  @10,02 Say "Documento  F.Vencim F.Recep. F.Intere F.Cancel M    Total      Interes   M EC" Color C_INTENSO
  @20,00 Say "Ã"+Repl("Ä",78)+"´" Color C_INTENSO
  While lWhile
     InitVars(); Scroll(21,21,21,54)
   *-@06,03 Say "Interes  ¯" Get fIntnum In Intnum View "Intnum+' '+DarItem(M_CLIENTES,1,Clicod,'Left(Clides,15)')+' '+"+;
   *-                        "Dtoc(Intfgi)+' '+DarItem('TSI002',1,'34'+Left(Intobs,1),'Left(Upper(Grlids),12)')+' DIAS: '+SubS(Intobs,3,2)+', T.M: '+SubS(Intobs,6,5)" Valid CargaInt()
     @06,03 Say "Interes  ¯" Get fIntnum In Intnum View "Intnum+' '+DarItem(M_CLIENTES,1,Clicod,'Left(Clides,15)')+' '+"+;
                             "Dtoc(Intfgi)+' '+DarItem('TSI002',1,'34'+Left(Intobs,1),'Left(Upper(Grlids),12)')" Valid CargaInt()
   *-@06,54 Say "Tasa Mensual ¯ " Get nTasaM Pict "@K 9.9999" When !lGenerado Valid nTasaM > 0
     @07,03 Say "Cliente  ¯" Get fClicod In Clicod Show 19 When !lGenerado
   *-@07,54 Say "Dias Libres  ¯" Get nMaxDi Pict "@K 99" When !lGenerado Valid nMaxDi >= 0
     @08,03 Say "Estado   ¯" Get fDocsts In Facsta Show 15 When !lGenerado
     @08,54 Say "Calcular al  ¯" Get fFecfin Pict "@D" When !lGenerado Valid !Empty(fFecfin)
     @21,03 Say "Dias ¯"+Spac( 6)+" REF ¯"
     @21,45 Say "S/  "+Tran(nTotalS,'@R 9,999,999.99') Color C_INTENSO
     @21,62 Say "US$ "+Tran(nTotalD,'@R 9,999,999.99') Color C_INTENSO
     SetCursor(ON); Read; SetCursor(OFF)
     If !lGenerado
        If Lastkey() # ESC

           _aMnd := {"D","S"}
           For _r:= 1 To Len(_aMnd)
               _aAux:= Split(DarItem(TAB_GENERAL,1,"SR"+_aMnd[_r]+fClicod,"allTrim(Grlids)"),";")
               If !(Len(_aAux) > 0)
                  _aAux:= Split(DarItem(TAB_GENERAL,1,"SR"+_aMnd[_r],"allTrim(Grlids)"),";")
               EndIf
              &("nIntMor_"+_aMnd[_r]):= Val(_aAux[1])
              &("nIntCom_"+_aMnd[_r]):= Val(_aAux[2])
           Next

           If fDocsts == "E"
              aadd(aDocsts,"P"); aadd(aDocsts,"C")
           Else
              aadd(aDocsts,fDocsts)
           EndIf
           Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
           CalInte()
           Mensaje()
           ViewInte()
        Else
           lWhile:= .F.
        EndIf
     Else
        Clear Gets
        ViewInte()
     EndIf
  End
  Window(); Showtecla()
  aClose(aFiles)
  (cFile)->(DbClosearea())
  Ferase(cFile+".dbf"); Ferase(cFileNtx+".ntx")

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ViewInte()
  Local aFields:= {"' '+Tran(Docnum,'@R 9-99999999')+' '+Dtoc(Docfec)+' '+Dtoc(Cccfrc)+"+;
                   "' '+Dtoc(Docfgi)+' '+Dtoc(Docfca)+' '+Docmnd+' '+Tran(Docimp,'@R 9,999,999.99')+"+;
                   "' '+Tran(Doctin,'@R 999,999.99')+' '+Docflg+' '+Ordedc+' '"}
  Local bFuncti:= {|x,y| CtrInte(x,y)}

  Select(cFile)
  DbGotop(); aDel:= {}
  Keyb Chr(19)
  If !lGenerado
     nTotaS:= nTotalD:= 0
     Showtecla({"Esc","Barra","+/-","F2","F5"},{"Salir","Marcar","Todos","Procesar","Buscar"})
  Else
     Showtecla({"Esc","Barra","+/-","Del","F5","F7"},{"Salir","Marcar","Todos","Quitar","Buscar","Imprimir"})
  EndIf
  Browsing(11,01,19,78, aFields,, bFuncti,"","",,)
  __DbZap()
  Showtecla(); Scroll(11,01,19,78)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrInte(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nMod == 0 .and. nNewPos > 0
     DbGoto(nNewpos); nNewPos:= 0
  ElseIf Chr(nKey) $ Chr(19)+Chr(24)+Chr(4)+Chr(5)+Chr(30)+;
                     Chr(31)+Chr(18)+Chr(3)
     @21,10 Say Tran(Docdia,'@R 9,999') Color C_INTENSO
     @21,22 Say Left(Ordcre,22) Color C_INTENSO
  ElseIf nKey == DEL .and. lGenerado .and. Len(aDel) > 0 .and. !Empty(Docnum)
     If Multibox("¨ Quitar de relacion de interes a este(os) documento(s) ?"," Confirme ",;
                {" No "," Si "},C_TABLA) == 2

        For i:= 1 To Len(aDel)
           DbGoto(Val(aDel[i]))
           cBuscar:= fClicod+Docnum+Intnum
           DbSelect(M_INTERESES,2)
           If DbSeek(cBuscar) .and. Recordlock()
              Repl Imgflg With Flag(Imgflg,.F.)
              DbCommit(); Dbdelete()
              DbUnlock()
              (cFile)->(Dbdelete()); (cFile)->(DbSkip())
           EndIf
           Select(cFile)
        Next
        aDel:= {}; nReturn:= 2

     EndIf
     Keyb Chr(19)
  ElseIf nKey == BARSPACE .and. !Empty(Docnum)
     If lGenerado
        fAuxnum:= DarLastItem(M_INTERESES,2,fClicod+Docnum,"Intnum")
        If fAuxnum == fIntnum
           If Empty(Docflg)
              Repl Docflg with "*"
              aadd(aDel,Str(Recno(),10))
           Else
              Repl Docflg with ""
              adel(aDel,ascan(aDel,Str(Recno(),10)))
              asize(aDel,Len(aDel)-1)
           EndIf
        Else
           Error("Existe el interes "+fAuxnum+" posterior, para "+Docnum+", verifique")
        EndIf
     Else
        Repl Docflg with If(Empty(Docflg),"*","")
        &("nTotal"+Docmnd)+= (Doctin*If(Empty(Docflg),-1,1))
        @21,45 Say "S/  "+Tran(nTotalS,'@R 9,999,999.99') Color C_INTENSO
        @21,62 Say "US$ "+Tran(nTotalD,'@R 9,999,999.99') Color C_INTENSO
     EndIf
     Keyb Chr(19)
  ElseIf Chr(nKey) $ "+-" .and. !Empty(Docnum)
     cFiltro:= ""; _Docnum:= Spac( 9); _Ordedc:= "  "
     cTitulo:= " "+If(Chr(nKey) == "+","","Des")+"Marcar todos "
     cFiltro+= If(Chr(nKey) == "+","","!")+"Empty(Docflg)"
     fDocflg:= If(Chr(nKey) == "+","*","")
     nSigno := If(Chr(nKey) == "+",1,-1)

     nGoto:= Recno()
     DbGotop()
     While !eof()
        If &cFiltro
           If lGenerado
              fAuxnum:= DarLastItem(M_INTERESES,2,fClicod+Docnum,"Intnum")
              If fAuxnum <= fIntnum
                 Repl Docflg With fDocflg
                 If Chr(nKey) == "+"
                    aadd(aDel,Str(Recno(),10))
                 Else
                    adel(aDel,ascan(aDel,Str(Recno(),10)))
                    asize(aDel,Len(aDel)-1)
                 EndIf
              Else
                 Error("Existe el interes "+fAuxnum+" posterior, para "+Docnum+", verifique")
              EndIf
           Else
              Repl Docflg With fDocflg
              &("nTotal"+Docmnd)+= (Doctin*nSigno)
           EndIf
        EndIf
        DbSkip()
     End
     DbGoto(nGoto)
     nReturn:= 2
     @21,45 Say "S/  "+Tran(nTotalS,'@R 9,999,999.99') Color C_INTENSO
     @21,62 Say "US$ "+Tran(nTotalD,'@R 9,999,999.99') Color C_INTENSO
     Keyb Chr(19)
  ElseIf nKey == F2 .and. !lGenerado .and. nTotalS+nTotalD > 0 .and. !Empty(Docnum)
     If Multibox("¨ Seguro de asignar fecha "+Dtoc(fFecfin)+" de interes a los documentos seleccionados ?"," Confirme ",;
                {" No "," Si "},C_TABLA) == 2
        nReturn:= SaveInt()
        Keyb fIntnum
     Else
        Keyb Chr(19)
     EndIf
  ElseIf nKey == F5 .and. !Empty(Docnum)
     nReturn:= If(Buscar_F5(),2,nReturn)
  ElseIf nKey == F7 .and. lGenerado .and. !Empty(Docnum)
     nReturn:= PrintInte()
     Keyb Chr(19)
  ElseIf nKey == ESC
     If !Empty(Docnum)
        nReturn:= If(Multibox("¨ Salir de Calculo de interes ?"," Confirme ",;
                             {" Si "," No "},C_TABLA) == 1,0,1)
     Else
        nReturn:= 0
     EndIf
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CalInte()
   Local nTMD, nTCD, nJ:= 0
   Local fFacfca                                        // 26.01.10

   DbSelect(M_FACTURAS,14)
   For nJ:= 1 To Len(aDocsts)
      DbSeek(aDocsts[nJ]+fClicod+"1")
      While If(Empty(Facfca),"P","C")+Clicod_2+If(Factip <> "C","1","0") == aDocsts[nJ]+fClicod+"1" .and. !eof()
         fFacfca:= Ctod('')                             // 26.01.10
         fIntfgi:= DarLastItem(M_INTERESES,2,fClicod+Factip+Facnum,"Intfgi")
         fFecini:= If(!Empty(fIntfgi),fIntfgi+1,If(!Empty(Cccfrc),Cccfrc,If(Factpg == "0",Facfre,Facfpc)+1))

       *-If (nMas:= If(!Empty(fIntfgi),0,1)) > 0
       *-   fFecini:= fFecini+nMaxDi
       *-EndIf

         nTMD:= &("nIntMor_"+Facmnd)/100
         nTMD:= ((nTMD+1) ^ (1/360))-1

         nTCD:= &("nIntCom_"+Facmnd)/100
         nTCD:= ((nTCD+1) ^ (1/360))-1

         If aDocsts[nJ] == "C"
            fFacfca:= GetFacfca(Factip+Facnum)          // 26.01.10
            If !Empty(fIntfgi) .and. fFacfca > fIntfgi  // 26.01.10
               nDias:= fFacfca-fIntfgi                  // 26.01.10
            Else
               nDias:= (fFacfca-fFecini)+1              // 26.01.10
            EndIf
         Else
            fFacfca:= GetFacfca(Factip+Facnum)          // 26.01.10
            nDias:= (fFecfin-fFecini)+1
         EndIf

         If !(Factip $ "C") .and. nDias > 0
            fDocnum:= Factip+Facnum; fDocmnd:= Facmnd
            fDocimp:= Factot; fDoctin:= 0; aFecpag:= {}
          *-fDocfec:= Facfre; fCccfrc:= Cccfrc; fDocfgi:= fFecfin
            fDocfec:= If(Factpg == "0",Facfre,Facfpc); fCccfrc:= Cccfrc; fDocfgi:= fFecfin
            fDocfca:= fFacfca; fDocdia:= nDias ; fDocflg:= ""   // 26.01.10
            fCanfre:= Ctod(''); fCanimp:= n:= 0
            fOrdedc:= ""
            fOrdcre:= Facref_2

            DbSelect(M_CANCELACION,2)
            DbSeek(fDocnum)
            While fDocnum == Cantdc+Canndc .and. !eof()
               fCanfre:= DarItem(D_CANCELACION,3,Cancce,"Canfre")
               fCanimp:= Canimp
               If fDocmnd # Canmnd
                  fTcavve:= DarItem(T_CAMBIO,1,fCanfre,"Tcavve")
                  If fDocmnd == "D"
                     fCanimp:= nRound(Canimp/fTcavve,10,2)
                  Else
                     fCanimp:= nRound(Canimp*fTcavve,10,2)
                  EndIf
               EndIf
               If Len(aFecpag) > 0
                  n:= ascan(aFecpag,{|x| x[1] == Dtos(fCanfre)})
               EndIf
               If !(n > 0)
                  aadd(aFecpag,{Dtos(fCanfre),fCanimp})
               Else
                  aFecpag[n][2]+= fCanimp
               EndIf
               DbSkip()
            End
            aSort(aFecpag,,,{|x,y| x[1] < y[1]})

            For n:= 1 To Len(aFecpag)
                If Stod(aFecpag[n][1]) >= fFecini
                 *-nIntxD := nRound((fDocimp*nTasaD)/100,15,8)
                 *-fDoctin+= nRound(nIntxD*fDocdia,15,2); Exit

                   fDoctin+= (((1+nTMD) ^ fDocdia)-1)*fDocimp
                   fDoctin+= (((1+nTCD) ^ fDocdia)-1)*fDocimp; Exit
                EndIf
                fDocimp-= aFecpag[n][2]
            Next

            If !(fDoctin > 0)
             *-nIntxD := nRound((fDocimp*nTasaD)/100,15,8)
             *-fDoctin+= nRound(nIntxD*fDocdia,15,2)

               fDoctin+= (((1+nTMD) ^ fDocdia)-1)*fDocimp
               fDoctin+= (((1+nTCD) ^ fDocdia)-1)*fDocimp
            EndIf

            Select(cFile)
            If Recordadd()
               For n:= 1 To FCount()-1
                   Repl &(Field(n)) With &('f'+Field(n))
               Next
               DbCommit()
            EndIf
         EndIf
         Select(M_FACTURAS)
         DbSkip()
      End
   Next

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure SaveInt()
   Local uValIC, uValIM

   fIntnum:= GenCodigo(cDoccod,.T.)
 *-fIntobs:= fDocsts+";"+allTrim(Str(nMaxDi,2))+";"+allTrim(Str(nTasaM,6,4))
   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   Select(cFile)
   DbGoTop()
   While !Eof()
      If !Empty(Docflg)
         uValIC:= &("nIntCom_"+(cFile)->Docmnd)
         uValIM:= &("nIntMor_"+(cFile)->Docmnd)
         fIntobs:= fDocsts+";"+Str(uValIM,5,2)+";"+Str(uValIC,5,2)

         Select(M_INTERESES)
         If Recordadd()
            Repl Intnum with fIntnum        , Intfgi with (cFile)->Docfgi
            Repl Clicod with fClicod        , Ordedc with (cFile)->Ordedc
            Repl Docnum with (cFile)->Docnum, Docimp with (cFile)->Docimp
            Repl Docdia with (cFile)->Docdia, Docmnd With (cFile)->Docmnd
            Repl Doctin with (cFile)->Doctin, Intobs with fIntobs
            Repl Imgflg with Flag(Imgflg)
            DbCommit(); DbUnlock()
         EndIf
      EndIf
      Select(cFile)
      DbSkip()
   End
   Mensaje()

Return(0)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CabSaveInt(nPage)
   If fSendto == "2"
      ? Padr(Rtrim(DS_EMPRESA),30)+Spac(35)+"PAGINA : "+Str(nPage,8)
      ? Spac(25)+"INTERESES GENERADOS AL "+Dtoc(fFecfin)+Spac( 9)+"FECHA  : "+Dtoc(Date())
      ? Spac(65)+"HORA   : "+Time()
      ? "NUMERO   : "+fIntnum
    *-? "TASA M   : "+Tran(nTasaM,'@R 9.9999')+Spac(34)+"DIAS LIBRES : "+Str(nMaxDi,2)
      ? "CLIENTE  : "+DarItem(M_CLIENTES,1,fClicod,"Left(Clides,40)")+"T.Cbo : "+Str(DarItem(T_CAMBIO,1,fFecfin,"Tcavve"),6,3)
      ? "Estado   : "+DarItem(TAB_GENERAL,1,"34"+fDocsts,"Upper(Grlids)")
      ? "+------------+--------+--------+--------+--------+-+------------+-----+----------+--+--------------------------------------------------+"
      ? "| Documento  |Vencimie|Recepcio|Ult.Inte|Cancelac|M|Total/Saldo |Dias | Interes  |EC|                Referencia Cliente                |"
      ? "+------------+--------+--------+--------+--------+-+------------+-----+----------+--+--------------------------------------------------+"
   Else
      ? DS_EMPRESA
      ? "INTERESES GENERADOS AL "+Dtoc(fFecfin)
      ? "NUMERO;"+fIntnum
    *-? "TASA M;"+Tran(nTasaM,'@R 9.9999')+";DIAS LIBRES;"+Str(nMaxDi,2)
      ? "CLIENTE;"+DarItem(M_CLIENTES,1,fClicod,"Clicod")+";T.Cbo;"+Str(DarItem(T_CAMBIO,1,fFecfin,"Tcavve"),6,3)
      ? "Estado;"+DarItem(TAB_GENERAL,1,"34"+fDocsts,"Upper(Grlids)")
      ? "Documento;Vencimiento;Recepcion;Ult.Inte;Cancelacion;M;Total/Saldo;Dias;Interes;Encargado;Referencia"
   EndIf
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Buscar_F5()
   Local lReturn:= .F., nGoto:= Recno()

   _Docnum:= Spac( 9)
   Window(19,47,22,77," Buscar ")
   Showtecla({"Esc"},{"Salir"})
   @20,49 Say "Clave     ¯ Tipo+Documento"
   @21,49 Say "Expresion ¯" Get _Docnum Pict "@R !-99999999" Valid !Empty(_Docnum)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      DbGotop(); lFound:= .F.
      While !lFound .and. !eof()
         If _Docnum == Docnum
            nGoto:= nNewPos:= Recno(); lFound:= .T.
            lReturn:= .T.
         EndIf
         DbSkip()
      End
      If !lFound
         Error("Documento "+_Docnum+" no existe, verifique")
      EndIf
      DbGoto(nGoto)
   EndIf
   Window(); Showtecla()

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure InitVars()
   fIntnum:= Spac( 4); fDocsts:= " "; nNewPos:= 0; nTotalS:= nTotalD:= 0
   fClicod:= Spac( 6); fFecfin:= Date(); aDocsts:= {}; lGenerado:= .F.; fEdccod:= "  "
Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CargaInt()
   Local fDocnum, aIntobs, lReturn:= .T.

   DbSelect(M_INTERESES,1)
   If Empty(fIntnum)
      fIntnum:= Gencodigo(cDoccod,.F.)
   Else
      fIntnum:= PadL(Val(fIntnum),4,"0")
      If DbSeek(fIntnum)
         fClicod:= Clicod; fFecfin:= Intfgi; lGenerado:= .T.; fEdccod:= Ordedc
         aIntobs:= Split(Intobs,";"); nTotalS:= nTotalD:= 0
       *-fDocsts:= aIntobs[1]; nMaxDi:= Val(aIntobs[2]); nTasaM:= Val(aIntobs[3])
         fDocsts:= aIntobs[1]
         Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
         While fIntnum == Intnum .and. !eof()
            fDocnum:= Docnum
            &("nTotal"+Docmnd) += Doctin
            Select(cFile)
            If Recordadd()
               Repl Docnum with fDocnum
               Repl Docfec with DarItem(M_FACTURAS,1,fDocnum,"If(Factpg == '0',Facfre,Facfpc)")
               Repl Docfca with GetFacfca((M_FACTURAS)->Factip+(M_FACTURAS)->Facnum) // 26.01.10
               Repl Cccfrc with (M_FACTURAS)->Cccfrc, Docfgi with fFecfin
               Repl Docmnd with (M_INTERESES)->Docmnd
               Repl Docimp with (M_INTERESES)->Docimp
               Repl Docdia with (M_INTERESES)->Docdia
               Repl Doctin with (M_INTERESES)->Doctin
               Repl Intnum with (M_INTERESES)->Intnum
             *-Repl Ordedc with (M_FACTURAS)->Edccod
               Repl Ordcre with (M_FACTURAS)->Facref_2
               DbCommit()
            EndIf
            Select(M_INTERESES)
            DbSkip()
         End
         Mensaje()
         @21,45 Say "S/  "+Tran(nTotalS,'@R 9,999,999.99') Color C_INTENSO
         @21,62 Say "US$ "+Tran(nTotalD,'@R 9,999,999.99') Color C_INTENSO
      Else
         Error("Numero "+fIntnum+" de interes no existe, verifique"); lReturn:= .F.
      EndIf
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure PrintInte()

   fSendto:= "2"; _Ordedc:= "  "
   Window(12,27,16,54," Imprimir ")
   Showtecla({"Esc"},{"Salir"})
   @14,29 Say "Enviar a ¯" Get fSendto In Sendto Show 9
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      cChr:= If(fSendto == "2"," ",";")
      GenInte()
   EndIf
   Window(); Showtecla()

Return(1)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenInte()
   Local nPage:= 1, nLine:= 0, nLon:= 132, cFiletxt:= Filetmp()
   Local nGoto:= Recno()
   Priva nTotD:= nTotS:= 0

   Select(cFile)
   DbGotop()
   Print_On(cFiletxt)
   If fSendto == "2"; ?? Typelet(L_CONDENSADO); EndIf
   CabSaveInt(nPage)
   While !Eof()
      ffFactip:= SubS(Docnum,2,1); ffFacnum:= SubS(Docnum,3)
      ffDoccod:= If(ffFactip == "J","M",;
                 If(ffFactip == "0","4",;
                 If(ffFactip == "9","D",ffFactip)))

      cDocser:= ""; cIDFE:= ""
      FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)

      ? If(fSendto == "2"," ","")+cIDFE+cDocser+"-"+ffFacnum
      ?? cChr+Dtoc(Docfec)+cChr+Dtoc(Cccfrc)+cChr
      ?? Dtoc(Docfgi)+cChr+Dtoc(Docfca)+cChr+Docmnd+cChr
      ?? Tran(Docimp,'@R 9,999,999.99')+cChr+Tran(Docdia,'@R 9,999')+cChr
      ?? Tran(Doctin,'@R 999,999.99')+cChr+Ordedc+cChr+Ordcre
      If fSendto == "2" .and. (nLine++ > 50)
         ? Repl('-', nLon)
         ? Padc("***** Continua *****",nLon)
         Eject; nLine:= 0; CabSaveInt(++nPage)
      EndIf
      &("nTot"+Docmnd)+= Doctin
      DbSkip()
   End
   If fSendto == "2"
      ? Repl("-",nLon); ?? Typelet(L_NEGRITA)
      ? " Total S/           : "+Spac(46)+Tran(nTotS,'@R 99,999,999.99')
      ? " Total US$          : "+Spac(46)+Tran(nTotD,'@R 99,999,999.99')
      ? Repl("-",nLon); ?? Typelet(L_NEGRITA,.F.)
      ? Padc("***** Fin de Reporte *****",nLon)
      ?? Typelet(L_CONDENSADO,.F.)
      Eject
      ?? Chr(ESC)+"@"
   Else
      ? "Total S/ ;;;;;;;;"+Tran(nTotS,'@R 99,999,999.99')
      ? "Total US$;;;;;;;;"+Tran(nTotD,'@R 99,999,999.99')
   EndIf
   Print_Off()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+20)
   Else
      ViewFile(cFiletxt,nLon+20,05,01,22,78,.F.,.T.)
   EndIf
   Ferase(cFiletxt)
   DbGoto(nGoto)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure IUnique()

   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   Select(M_INTERESES)
   Index On Intnum to &(cFileNtx) UNIQUE
   (M_INTERESES)->(DbCloseArea())
   NetUse(M_INTERESES)
   DbSetIndex(cFileNtx)
   Mensaje()

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetFacfca(cBuscar)
   Local fFacfca:= (M_FACTURAS)->Facfca, nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local fCanfre:= Ctod(''), fCancce

   DbSelect(M_CANCELACION,2)
   DbSeek(cBuscar)
   While cBuscar == Cantdc+Canndc .and. !eof()
      fCancce:= Cancce
      cCondi := DarItem(D_CANCELACION,3,fCancce,"Cantpo+Left(Candoc,1)")
      If !("D" $ cCondi) .and. !("R" $ cCondi)
         If (D_CANCELACION)->Canfre > fCanfre
            fCanfre:= (D_CANCELACION)->Canfre
         EndIf
      EndIf
      DbSkip()
   End
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(If(!Empty(fCanfre),fCanfre,fFacfca))
