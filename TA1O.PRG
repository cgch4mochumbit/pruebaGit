*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Deposito Temporal                                         *
* PROGRAMA    : Ta1o                                                      *
* DESCRIPCION : Cancelaci¢n de Documentos                                 *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 13/06/13 al 13/06/13                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
#Define ANULADA   "0"
#Define PENDIENTE "P"
Procedure Ta1o(lOpen,Clicod1)
  Local aFiles:= {M_ABONOSCTA,M_CANCELACION,D_CANCELACION,M_FACTURAS,M_CLIENTES,;
                  T_RETIENE,TAB_GENERAL,T_CAMBIO,T_DOCUMENTOS}
  Local lWhile:= .T.
  Priva aFields := {"Factip+' '+Facnum+' '+VerClt()+' '+Dtoc(Facfre)+' '+"+;
                   "' '+Facmnd+' '+Tran(Factot,'@R 9,999,999.99')+' '+Tran(Factot-Factic,'@R 9,999,999.99')+' '+Facflg"}
  Priva bFiltro := {|| If(Empty(Facfca),"P","C")+Clicod_2+If(Factip <> "C","1","0") == PENDIENTE+fClicod+"1" }, bFuncti:= {|x,y| CtrxFact(x,y)}

  Priva aFields1:= {"dCanite+'  '+dCantpo+' '+dCandoc+' '+VerBanco()+' '+"+;
                   "Dtoc(dCanfec)+' '+dCanmnd+' '+Tran(dCantca,'@R 99.99999')+' '+Tran(dCanimp,'@R 9,999,999.99')"}
  Priva bFuncti1:= {|x,y| CtrCancel(x,y)} , lCargo , lPlanilla
  Priva cFileTmp:= Filetmp('Dbf'), aStruc , lGenera, fAuxcce, fSendto, cChr
  Priva cSelmnd, nSelecc, nTotSel, nTotSum, nTcavve, lReturn
  Priva fClicod, fCannum, fCanite, fCanfre, fCantpo, fCandoc, lCanje, fAuxdoc
  Priva fBannum, fCanfec, fCanmnd, fCantca, fCanimp, fCancce, nNewubi
  Priva fCanimp2, fDate, fDate2  , _Clicod:= "", lReset, oBannum_, oCanmnd_, oCandoc_
  Priva cPDFTMP:= PATH_TMP+"PDFTMP\", lAnulado

  If APP_MODO == "CLT"
     Set Delete Off
  EndIf

  If Dirchange(SubS(cPDFTMP,1,Len(cPDFTMP)-1)) <> 0
     Dirmake(SubS(cPDFTMP,1,Len(cPDFTMP)-1))
  Else
     Dirchange(SubS(PATH_TMP,1,Len(PATH_TMP)-1))
  EndIf

  lOpen  := If(lOpen == NIL,.T.,lOpen)
  aStruc := { { "dCannum","C", 8, 0 },{ "dCanite","C", 3, 0 },;
              { "dCanfre","D", 8, 0 },{ "dCantpo","C", 1, 0 },;
              { "dCandoc","C",10, 0 },{ "dBannum","C", 2, 0 },;
              { "dCanfec","D", 8, 0 },{ "dCanmnd","C", 1, 0 },;
              { "dCantca","N", 8, 5 },{ "dCanimp","N",10, 2 } }

  Dbcreate(cFiletmp,aStruc)

  If lOpen
     If !aOpen(aFiles)
        aClose(aFiles); Return
     EndIf
  Else
     GetList:= {}
  EndIf

  If !NetUse(Left(cFileTmp,8),,.F.)
     Ferase(cFileTmp); Return
  EndIf

*-If !aOpen(aFiles) .Or. !NetUse(Left(cFileTmp,8),,.F.)
*-   aClose(aFiles); Ferase(cFileTmp); Return
*-EndIf

*-(M_FACTURAS )->(DbSetFilter({|| Facsit # ANULADA .and. !(Factip $ "T.Z") }))
  (M_FACTURAS )->(DbSetFilter({|| Facsit # ANULADA .and. !(Factip $ "T.Z") .and. !(Val(Sntcod) > 0) }))
  (M_CLIENTES )->(DbSetFilter({|| Clisit # INACTIVO }))

  SetKey(F3, {|| GenCargo() } )
  DbSelect(M_FACTURAS,14)
  Showtecla({"Esc","F3"},{"Salir","Planilla"})
  Window(5,5,21,76," Cancelaci¢n de Documentos ")
  @06,07 Say "Cliente ¯"
  @07,07 Say "Abono # ¯"
  @08,05 Say "Ã"+PadC(' Documentos Pendientes de Pago ',70,"Ä")+"´" Color C_Intenso
  @09,06 Say "T Nro.Doc.       Cliente       Emision   M   Importe       Saldo     S" Color C_Intenso
  @19,05 Say "Ã"+Repl("Ä",70)+"´" Color C_Intenso
  @20,07 Say "Items ¯"+Spac(25)+"Total ¯"
  nTcavve:= Daritem(T_CAMBIO,1,Date(),'Tcavve')

  If !( nTcavve > 0)
     Error("No se ha ingresado el Tipo de Cambio")
     lWhile:= .F.
  EndIf

  While lWhile
     nSelecc:= nTotSel:= nAuxSel:= 0; cSelmnd:= " "
     fClicod:= If(lOpen,Spac( 6),Clicod1); nNewubi:= 0
     oBannum_:= "  "; oCanmnd_:= " "; oCandoc_:= Spac(10)
     _aDocsal:= {}; _aDocnum:= {}
     @20,15 Say Str(nSelecc,3) Color C_Intenso
     @20,48 Say Spac(4)+Tran(nTotSel,'@R 999,999,999.99') Color C_Intenso
     If !lOpen
        @06,17 Get fClicod In Clicod Show 30 Valid PCtoPRN() .and. CanIPass(fClicod,"Climar","Empty(Climar)","0"+CD_USUARIO)
     Else
        @06,17 Get fClicod In Clicod Show 30 When APP_MODO == "SRV" Valid Empty(fClicod) .Or. (PCtoPRN() .and. CanIPass(fClicod,"Climar","Empty(Climar)","0"+CD_USUARIO))
        @07,17 Get oBannum_ In Bannum When Empty(fClicod)
        @07,19 Say "-"
        @07,20 Get oCanmnd_ In Canmnd When !Empty(oBannum_)
        @07,21 Say "-"
        @07,22 Get oCandoc_ In Candoc When !Empty(oBannum_)
     EndIf

     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() != ESC
        If !Empty(oCandoc_)
           ExistCandoc()
        Else
           Keyb Chr(19); SetKey(F3, NIL)
           Showtecla({"Esc","F5","Space","Enter"},{"Salir","Buscar","Selecci¢n","Cancelar"})
           Browsing(10,6,18,75, aFields,, bFuncti,"","", "P"+fClicod+"1", bFiltro)
           Scroll(10,6,18,75); Restaurar(); CanIPass(fClicod,"Climar","!Empty(Climar)","")
           Showtecla(); SetKey(F3, {|| GenCargo() } )
        EndIf
     Else
        lWhile:= .F.
     EndIf
  End
  Window(); Showtecla()

  (M_FACTURAS )->(DbClearFilter())
  (M_CLIENTES )->(DbClearFilter())

  If lOpen
     aClose(aFiles)
  EndIf

  (cFileTmp)->(DbClosearea())
  Ferase(cFileTmp); SetKey(F3, NIL)

  If APP_MODO == "CLT"
     Set Delete On
  EndIf

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure VerClt()
Return(Daritem(M_CLIENTES,1,Clicod_2,'Left(Clides,19)'))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrxFact(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nNewubi > 0
     oObj:Refreshall(); oObj:GoTop()
     DbGoto(nNewubi); nNewubi:= 0
  ElseIf nKey == BARSPACE .And. !Empty(Facnum) .And. Recordlock()
     lReset:= .F.
     If !Existe(M_CANCELACION,3,Spac(8)+CD_USUARIO)
        If !((_nX:= Ascan(_aDocnum,Factip+Facnum)) > 0)
           aadd(_aDocnum,Factip+Facnum); aadd(_aDocsal,Factot-Factic); _nX:= Len(_aDocnum)
        EndIf

      *-If Existe(T_RETIENE,1,fClicod) .and. Empty(Facflg)
        If Empty(Facflg)
           Window(11,26,16,56," Pago Parcial o Total ")
           Do While .T.
              @13,28 Say "Documento ¯ "+_aDocnum[_nX]
              @14,28 Say "Monto     ¯" Get _aDocsal[_nX] Pict "@R 9,999,999.99";
                                       Valid (_aDocsal[_nX] <= Factot-Factic)
              SetCursor(ON); Read; SetCursor(OFF)
              If LastKey() # ESC
                 Window(); Exit
              EndIf
           EndDo
        EndIf

        cSelmnd:= If(nSelecc == 0,Facmnd,cSelmnd)
        nSelecc+= If(Empty(Facflg),1,-1)
        If (cSelmnd # Facmnd)
           nAuxtot:= nRound(If(cSelmnd == "S",_aDocsal[_nX]*nTcavve,_aDocsal[_nX]/nTcavve),10,2)*If(Empty(Facflg),1,-1)
        Else
           nAuxtot:= _aDocsal[_nX]*If(Empty(Facflg),1,-1)
        EndIf
        nTotSel+= nAuxtot
        Repl Facflg With If(Empty(Facflg),'*'+CD_USUARIO,' ')
        Repl Imgflg With Flag(Imgflg,.F.)
        DbUnlock(); DbCommit()
        @20,15 Say Str(nSelecc,3) Color C_Intenso
        @20,48 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSel,'@R 999,999,999.99') Color C_Intenso
     Else
        Error("No ha generado PC (Cargo) para la cancelacion anterior, verifique")
     EndIf

     If lReset
        Keyb Chr(32)
     Else
        Keyb Chr(19)
     EndIf

  ElseIf nKey == ENTER .And. !Empty(Facnum) .and. nSelecc > 0
     If AddCancel()
        nReturn:= 2
     EndIf
     If If(Empty(Facfca),"P","C")+Clicod_2+If(Factip <> "C","1","0") # PENDIENTE+fClicod+"1"
        oObj:Refreshall(); oObj:GoTop()
     EndIf
     Keyb Chr(19)
  ElseIf nKey == F5 .and. !Empty(Facnum)
     If BuscarF5()
        nReturn:= 2
     EndIf
     If If(Empty(Facfca),"P","C")+Clicod_2+If(Factip <> "C","1","0") # PENDIENTE+fClicod+"1"
        oObj:Refreshall(); oObj:GoTop(); nNewubi:= 0
     EndIf
     Keyb Chr(19)
  ElseIf nKey == ESC
     nReturn:= If(Multibox("¨ Salir de Cancelaci¢n de Documentos ?"," Confirme ",;
                          {" Si "," No "},C_TABLA) == 1,0,1)
     Keyb Chr(19)
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure AddCancel()
  Local nArea:= Select(), nOrder:= IndexOrd()

  fCannum:= If(nSelecc > 0,GenCodigo("R",.F.),Spac(8))
  nTotSum:= 0; lReturn:= lGenera:= .T.; lCargo:= .F.

  Window(8,7,19,73," Detalle de Cancelaci¢n ")
  Showtecla({"Esc"},{"Salir"})
  If ShowCancel()
     Keyb Chr(19)
     If !lCargo
        Showtecla({"Esc","Ins","Enter","Del"},{"Salir","Nuevo","Modificar","Borrar"})
     Else
        Showtecla({"Esc","Enter"},{"Salir","Consultar"})
     EndIf
     Select(Left(cFileTmp,8))
     Browsing(13,09,16,71, aFields1,, bFuncti1,"","",,); Showtecla()
  EndIf
  Scroll(13,10,16,71); Window(); Showtecla()
  nTotSel:= If(nSelecc > 0,nTotSel,0)
  @20,15 Say Str(nSelecc,3) Color C_Intenso
  @20,48 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSel,'@R 999,999,999.99') Color C_Intenso
  DbSelect(nArea,nOrder)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrCancel(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nKey == INSERT .And. (nRound(nTotSum,10,2) < nRound(nTotSel,10,2)) .And. !lCargo
     nReturn:= If(AddItem(.T.),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == ENTER .And. !Empty(dCanite)
     nReturn:= If(AddItem(.F.),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == DEL .And. !Empty(dCanite) .And. !lCargo
     nReturn:= If(Delitem(),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == ESC
     lReturn:= .F.
     If !Empty(dCanite) .And. !lCargo
        x:= Multibox("¨ Grabar Cancelaci¢n Nro "+fCannum+" ?"," Confirme ",;
                    {" Si "," No "},C_TABLA)
        If Str(x,1) $ "12"
           nReturn:= If(x == 1,SaveCancel(),Undo())
           (cFileTmp)->(__DbZap())
        EndIf
     Else
        x:= Multibox("¨ Salir de Cancelaci¢n Nro "+fCannum+" ?"," Confirme ",;
                    {" Si "," No "},C_TABLA)
        If x == 1
           nReturn:= 0; (cFileTmp)->(__DbZap())
        EndIf
     EndIf
     Keyb Chr(19)
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure VerBanco()
Return(Daritem(TAB_GENERAL,1,"15"+dBannum,"Left(Grlids,12)"))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ShowCancel()
  Local lShowCancel:= .T.

  fDate:= Date()
  @11,07 Say "Ã"+Repl("Ä",65)+"´" Color C_Intenso
  @17,07 Say "Ã"+Repl("Ä",65)+"´" Color C_Intenso
  @09,09 Say "Cancelacion ¯"
  @10,09 Say "Fecha Pago  ¯"
  @10,46 Say "Importe ¯"
  @12,09 Say "Ite. T Nro.Doc.      Banco       Fecha   M  T.C.     Importe" Color C_Intenso
  @18,48 Say "Total ¯"
  @10,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSel,'@R 9,999,999.99') Color C_Intenso
  @18,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSum,'@R 9,999,999.99') Color C_Intenso
  If nSelecc > 0
     @09,23 Say fCannum Color C_INTENSO
     @10,23 Get fDate Pict "@D" Valid !Empty(fDate) .and. fDate <= Date()
  Else
     @09,23 Get fCannum In Cannum Valid Get2Information()
  EndIf
  SetCursor(ON); Read; SetCursor(OFF)
  If Lastkey() == ESC
     lShowCancel:= .F.
  EndIf

Return(lShowCancel)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Additem(lEstado)
  Local nGoto  := (M_FACTURAS)->(Recno()), nInd:= (M_FACTURAS)->(IndexOrd())
  Local cTitulo:= If(!lCargo,If(lEstado," A¤adir "," Modificar ")," Consultar ")
  Local nSele  := Select(), lActual:= .T., nAuxSum:= nAuximp:= 0, cGet:= " "

  fCanite:= If(lEstado,Padl(RecC()+1,3,'0'),dCanite)
  fCanfre:= If(lEstado,fDate   ,dCanfre)
  fCantpo:= If(lEstado,Spac( 1),dCantpo)
  fCandoc:= If(lEstado,Spac(10),dCandoc)
  fBannum:= If(lEstado,Spac( 2),dBannum)
  fCanfec:= If(lEstado,fDate   ,dCanfec)
  fCanmnd:= If(lEstado,Spac( 1),dCanmnd)
  fCantca:= If(lEstado,nTcavve ,dCantca)
  fCanimp:= fCanimp2:= If(lEstado,0.00    ,dCanimp)
  lCanje := .F.; fAuxdoc:= fCantpo+fCandoc+fBannum

  If !lCargo
     If lEstado
        nTotSum-= 0
     Else

        If fCantpo == "C"   // Notas de Credito - N.Cdto CPE
           DbSelect(M_FACTURAS,15)
           If DbSeek(fClicod+fCantpo+fCandoc)
              nSaldo:= Factic-fCanimp
           EndIf
           DbSelect(M_FACTURAS,nInd)
           DbGoto(nGoto)
        ElseIf fCantpo == "5"   // Abonos en Cta.Cte
           DbSelect(M_ABONOSCTA,2)
           If DbSeek(fClicod+fCantpo+fCandoc)
              nSaldo:= Docsld+fCanimp
           EndIf
        EndIf
        Sele(nSele)

        nAuxSum:= nTotSum
        If (cSelmnd # fCanmnd)
           nTotSum-= nRound(If(cSelmnd == "S",fCanimp*fCantca,fCanimp/fCantca),10,2)
        Else
           nTotSum-= nRound(fCanimp,10,2)
        EndIf
     EndIf
  EndIf

  Window(8,24,17,56,cTitulo+"Item "+fCanite+" ")
  Showtecla({"Esc"},{"Salir"})
  @09,26 Say "Tipo     ¯" Get fCantpo In Cantp2 Show 15 Valid Existe(TAB_GENERAL,1,"85"+fCantpo) .and. Valtipo(lEstado)
  @10,26 Say "Nro.Doc. ¯" Get fCandoc In Candoc When !(fCantpo $ "C.5")
  @11,26 Say "Banco    ¯" Get fBannum In Bannum Show 15 When !(fCantpo $ "C.5");
         Valid Existe(TAB_GENERAL,1,"15"+fBannum) .and. ChkOtroPago()
  @12,26 Say "Moneda   ¯" Get fCanmnd In Canmnd Show 10 When !(fCantpo $ "C.5")
  @13,26 Say "T.C.     ¯" Get fCantca In Cantca When TcCoin()
  @14,26 Say "Importe  ¯" Get fCanimp In Canimp Valid Tcmoney()
  Tcmoney()
  @16,26 Say "Fecha    ¯" Get fCanfec In Canfec
  If lCargo
     Clear Gets
     @0,80 Get cGet
     Read
  Else
     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() # ESC
        If (cSelmnd # fCanmnd)
           nAuximp:= nRound(If(cSelmnd == "S",fCanimp*fCantca,fCanimp/fCantca),10,2)
        Else
           nAuximp:= nRound(fCanimp,10,2)
        EndIf
        If nRound((nTotSum+nAuximp),10,2) <= nRound(nTotSel,10,2)
           If If(lEstado,Recordadd(),Recordlock())
              If lEstado
                 Repl dCannum With fCannum, dCanite With fCanite
                 Repl dCanfre With fCanfre
              EndIf
              Repl dCantpo With fCantpo, dCandoc With fCandoc, dBannum With fBannum
              Repl dCanfec With fCanfec, dCanmnd With fCanmnd, dCantca With fCantca
              Repl dCanimp With fCanimp
              DbUnlock(); DbCommit()

              If fCantpo == "C"    // Notas de Credito
                 DbSelect(M_FACTURAS,15)
                 If DbSeek(fClicod+fCantpo+fCandoc) .and. Recordlock()
                    _dDocsal:= If(lEstado,Factic,nSaldo)
                    If nRound(_dDocsal+fCanimp,10,2) == Factot
                     *-Repl Facsit With CANCELADA  // Canjeado
                       Repl Facfca With fDate
                    Else
                     *-Repl Facsit With If(Facsit == CANCELADA,PENDIENTE,Facsit)
                       Repl Facfca With If(!Empty(Facfca),Ctod(''),Facfca)
                    EndIf
                    Repl Factic With _dDocsal+fCanimp
                    Repl Imgflg With Flag(Imgflg,.F.)
                    DbCommit(); DbUnlock()
                 EndIf
                 DbSelect(M_FACTURAS,nInd)
                 DbGoto(nGoto)
              ElseIf fCantpo == "5"    // Abonos Cta. Cte
                 DbSelect(M_ABONOSCTA,2)
                 If DbSeek(fClicod+fCantpo+fCandoc) .and. Recordlock()
                    _dDocsal:= If(lEstado,Docsld,nSaldo)
                    If nRound(_dDocsal-fCanimp,10,2) == 0.00
                       Repl Docfca With fDate      // Canjeado
                    Else
                       Repl Docfca With If(!Empty(Docfca),Ctod(''),Docfca)
                    EndIf
                    Repl Docsld With _dDocsal-fCanimp
                    Repl Imgflg With Flag(Imgflg,.F.)
                    DbCommit(); DbUnlock()
                 EndIf
              EndIf

              nTotSum+= nAuximp
              @18,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSum,'@R 9,999,999.99') Color C_Intenso
           EndIf
        Else
           Error("Importe no debe exceder de "+If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSel-nTotSum,'@R 9,999,999.99'))
           nTotSum:= If(!lEstado,nAuxSum,nTotSum)
           lActual:= .F.
        EndIf
     Else
        nTotSum:= If(!lEstado,nAuxSum,nTotSum)
     EndIf
  EndIf
  Window(); Showtecla()
  Sele(nSele)

Return(lActual)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Valtipo(lEstado)
  Local lReturn:= .F., nRow:= Row(), nCol:= Col()

  If fCantpo $ "1.2.3.9"
     fCandoc:= Spac(10)  ; fBannum:= Spac(2)
     Getlist[2]:Display(); Getlist[3]:Display(); lReturn:= .T.
  ElseIf fCantpo $ "C.5" .and. lEstado
     If CjexDoc()
        Getlist[2]:Display(); Getlist[3]:Display()
        Getlist[4]:Display(); Getlist[6]:Display()
        lCanje:= lReturn:= .T.
     EndIf
*-ElseIf fCantpo $ "D.R"  // 24.Set.04 Detraccion del IGV
  ElseIf fCantpo $ RUB_TPO
     lReturn:= .T.
  EndIf
  SetPos(nRow,nCol)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Tcmoney()
  Local lGet:= .T., nMoney:= 0

  If (cSelmnd # fCanmnd)
     nMoney:= nRound(If(cSelmnd == "S",fCanimp*fCantca,fCanimp/fCantca),10,2)
  Else
     If !(fCantpo $ RUB_TPO) .and. nRound(fCanimp,10,2) > nRound(fCanimp2,10,2)
        Error("Monto no puede exceder de "+allTrim(Tran(fCanimp2,'@R 9,999,999.99'))+", verifique")
        lGet:= .F.
     EndIf
  EndIf
  @15,26 Say If(cSelmnd == "D","US$","S/.")+Spac(6) Color C_Intenso
  @15,37 Say Tran(nMoney,'@R 9,999,999.99') Color C_Intenso

Return(lGet)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure TcCoin()
  Local lReturn:= .T.

  If fCanmnd == cSelmnd
     fCantca:= nRound(0.00000,8,5)
     lReturn:= .F.
  Else
     fCantca:= nTcavve
  EndIf
  Getlist[5]:Display()

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Delitem()
  Local nGoto:= (M_FACTURAS)->(Recno()), nInd:= (M_FACTURAS)->(IndexOrd())
  Local fCanite, nRecno, lReturn:= .F.
  Local fCanimp:= 0, fCantpo, fCandoc, nSele:= Sele()

  If (Multibox("¨ Eliminar Item Nro "+dCanite+" ?"," Confirme ",;
               {" Si "," No "},C_TABLA)) == 1
     fCanite:= dCanite; nRecno:= Recno()
     fCantpo:= dCantpo; fCandoc:= dCandoc; fCanimp:= dCanimp
     If (cSelmnd # dCanmnd)
        nTotSum-= nRound(If(cSelmnd == "S",dCanimp*dCantca,dCanimp/dCantca),10,2)
     Else
        nTotSum-= nRound(dCanimp,10,2)
     EndIf
     Dbdelete(); DbSkip()
     While dCanite > fCanite .And. !Bof()
        Repl dCanite With Padl(Val(dCanite)-1,3,'0')
        DbSkip()
     End
     __DbPack(); DbGoTo(nRecno); lReturn:= .T.

     If fCantpo == "C"        // Notas de Credito
        DbSelect(M_FACTURAS,15)
        If DbSeek(fClicod+fCantpo+fCandoc) .and. Recordlock()
         *-Repl Facsit With If(Facsit == CANCELADA,PENDIENTE,Facsit)
           Repl Facfca With If(!Empty(Facfca),Ctod(''),Facfca)
           Repl Factic With Factic-fCanimp
           Repl Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf
        DbSelect(M_FACTURAS,nInd)
        DbGoto(nGoto)
     ElseIf fCantpo == "5"    // Abonos Cta. Cte
        DbSelect(M_ABONOSCTA,2)
        If DbSeek(fClicod+fCantpo+fCandoc) .and. Recordlock()
           Repl Docfca With If(!Empty(Docfca),Ctod(''),Docfca)
           Repl Docsld With Docsld+fCanimp
           Repl Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf
     EndIf

     @18,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSum,'@R 9,999,999.99') Color C_Intenso
  EndIf
  Sele(nSele)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure SaveCancel()
  Local fFacflg:= "*", cBuscar, lGrabar, aFacturas:= {}, aFacflg:= {}
  Local nArea:= Select(), fFactic, fCanimp:= 0
  Local fCantpo, fCandoc

  Mensaje("Grabando Informaci¢n", " Procesando ", C_Accion)

  *----------- Desprocesando Archivos de CANCELACION y Facturas ------------*

  If !lGenera
     cSelmnd:= Daritem(M_CANCELACION,1,fCannum,"Canmnd")
     DbSelect(M_CANCELACION,1)
     DbSeek(fCannum)
     While fCannum == Cannum .And. !Eof()
        aadd(_aDocnum,Cantdc+Canndc); aadd(_aDocsal,Canimp)
        fCanimp:= Canimp
        If Recordlock()
           Repl Canimp With 0, Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf
        cBuscar:= Cantdc+Canndc
        DbSelect(M_FACTURAS,10)
        If DbSeek(cBuscar) .And. Recordlock()
         *-Repl Factic With Factic-fCanimp, Facsit With PENDIENTE
           Repl Factic With Factic-fCanimp
           Repl Facfca With Ctod(""), Imgflg With Flag(Imgflg,.F.)
           Repl Facflg With "*"+CD_USUARIO
           DbCommit(); DbUnlock()
        EndIf
        Select(M_CANCELACION)
        DbSkip()
     End
  EndIf

  *-------------------- Actualizando Archivo de Facturas ---------------------*

  fCannum:= If(lGenera,Gencodigo("R",.T.),fCannum)
  DbSelect(M_FACTURAS,13)
  DbSeek(fFacflg+CD_USUARIO+fClicod)
  While fFacflg+CD_USUARIO+fClicod == Facflg+Clicod_2 .and. nRound(nTotSum,10,2) > 0.00 .And. !Eof()
     If Recordlock()
        _nI:= Ascan(_aDocnum,Factip+Facnum)
        If nRound(_aDocsal[_nI],10,2) <= nRound(nTotSum,10,2)
           fFactic:= _aDocsal[_nI]
           If Str(Factic+_aDocsal[_nI],10,2) == Str(Factot,10,2)
            *-Repl Facfca With fDate, Facsit With CANCELADA
              Repl Facfca With fDate
           EndIf
           Repl Factic With Factic+_aDocsal[_nI]
        Else
           fFactic:= nTotSum
           Repl Factic With Factic+nTotSum
        EndIf
        Repl Imgflg With Flag(Imgflg,.F.)
        DbUnlock(); DbCommit()
        aadd(aFacflg,Recno()); aadd(aFacturas,Factip+Facnum)
     EndIf

  *----------------- Actualizando Cabecera de CANCELACION ------------------*

     cBuscar:= Factip+Facnum+fCannum
     DbSelect(M_CANCELACION,2)
     If If(lGrabar:= DbSeek(cBuscar),Recordlock(),Recordadd())
        If !lGrabar
           Repl Cannum With fCannum, Cantdc With Left(cBuscar,1)
           Repl Canndc With SubS(cBuscar,2,8), Canmnd With cSelmnd
           Repl Canusr With CD_USUARIO, Clicod With fClicod
        EndIf
        Repl Canimp With fFactic
        Repl Imgflg With Flag(Imgflg,If(!lGrabar,,.F.))
        DbCommit(); DbUnlock()
     EndIf

     Select(M_FACTURAS)
     nTotSum-= fFactic
     DbSkip()
  End

  *-------- Desmarcando Items Cancelados y Sobrantes en M. Facturas --------*

  While fFacflg+CD_USUARIO+fClicod == Facflg+Clicod_2 .and. !Eof()
     aadd(aFacflg,Recno())
     DbSkip()
  End

  For nF:= 1 To Len(aFacflg)
      DbGoto(aFacflg[nF])
      If Recordlock()
         Repl Facflg With "", Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
  Next

  *------------  Eliminando Items Sobrantes en M. CANCELACION --------------*

  DbSelect(M_CANCELACION,1)
  DbSeek(fCannum)
  While fCannum == Cannum .And. !Eof()
     If !(Ascan(aFacturas,Cantdc+Canndc) > 0) .And. Recordlock()
        Repl Imgflg With Flag(Imgflg,.F.)
        Dbdelete(); DbUnlock()
     EndIf
     DbSkip()
  End

  *------------------ Actualizando Detalle de CANCELACION ------------------*

  Select(Left(cFileTmp,8))
  DbGoTop()
  While !Eof()
     cBuscar:= fCannum+dCanite
     DbSelect(D_CANCELACION,1)
     If If(lGrabar:= DbSeek(cBuscar),Recordlock(),Recordadd())
        If !lGrabar
           Repl Cannum With fCannum
           Repl Canite With (Left(cFileTmp,8))->dCanite
           Repl Canfre With (Left(cFileTmp,8))->dCanfre
           Repl Canusr With CD_USUARIO, Clicod With fClicod
        EndIf
        Repl Cantpo With (Left(cFileTmp,8))->dCantpo, Candoc With (Left(cFileTmp,8))->dCandoc
        Repl Bannum With (Left(cFileTmp,8))->dBannum, Canfec With (Left(cFileTmp,8))->dCanfec
        Repl Canmnd With (Left(cFileTmp,8))->dCanmnd, Cantca With (Left(cFileTmp,8))->dCantca
        Repl Canimp With (Left(cFileTmp,8))->dCanimp, Imgflg With Flag(Imgflg,If(!lGrabar,,.F.))
        DbCommit(); DbUnlock()
     EndIf
     Select(Left(cFileTmp,8))
     DbSkip()
  End

  *------------- Eliminando Items Sobrantes en D. CANCELACION --------------*

  Selec(D_CANCELACION); DbSkip()
  While Left(cBuscar,8) == Cannum .And. !Eof()
     If Recordlock()
        Repl Imgflg With Flag(Imgflg,.F.)
        Dbdelete(); DbUnlock()
     EndIf
     DbSkip()
  End

  nTotSel:= nSelecc:= 0; _aDocnum:= {}; _aDocsal:= {}; lReturnB:= .T.
  Select(nArea); _Clicod:= fClicod
  Mensaje()

Return(0)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Get2Information()
  Local nArea:= Sele(), nOrder:= IndexOrd(), nRecno:= Recno()
  Local lGet:= .T., cBuscar:= ""

  fCannum:= Padl(Val(fCannum),8,'0')
  GetList[1]:Display()
  cSelmnd:= Daritem(M_CANCELACION,1,fCannum,"Canmnd")
  lCargo := If(!Empty((M_CANCELACION)->Cancce),.T.,lCargo)
  DbSelect(M_CANCELACION,1)
  If DbSeek(fCannum)
     If fClicod == Daritem(M_FACTURAS,10,Cantdc+Canndc,"Clicod")
        While fCannum == Cannum .And. !Eof()
           cBuscar:= Cantdc+Canndc
           DbSelect(M_FACTURAS,10)
           nTotSel+= If(DbSeek(cBuscar),Factot,0)
           Sele(M_CANCELACION)
           DbSkip()
        End

        DbSelect(D_CANCELACION,1)
        If DbSeek(fCannum)
           While fCannum == Cannum .And. !Eof()
              Select(Left(cFileTmp,8))
              If Recordadd()
                 Repl dCannum With (D_CANCELACION)->Cannum, dCanite With (D_CANCELACION)->Canite
                 Repl dCanfre With (D_CANCELACION)->Canfre, dCantpo With (D_CANCELACION)->Cantpo
                 Repl dCandoc With (D_CANCELACION)->Candoc, dBannum With (D_CANCELACION)->Bannum
                 Repl dCanfec With (D_CANCELACION)->Canfec, dCanmnd With (D_CANCELACION)->Canmnd
                 Repl dCantca With (D_CANCELACION)->Cantca, dCanimp With (D_CANCELACION)->Canimp
                 DbUnlock(); DbCommit()
                 If (cSelmnd # dCanmnd)
                    nTotSum+= nRound(If(cSelmnd == "S",dCanimp*dCantca,dCanimp/dCantca),10,2)
                 Else
                    nTotSum+= nRound(dCanimp,10,2)
                 EndIf
              EndIf
              Select(D_CANCELACION)
              DbSkip()
           End
           (cFileTmp)->(DbGoTop()); lGenera:= .F.
           @10,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSel,'@R 9,999,999.99') Color C_Intenso
           @18,56 Say If(cSelmnd == "D","US$ ","S/. ")+Tran(nTotSum,'@R 9,999,999.99') Color C_Intenso
        EndIf
     Else
        Error("Cancelaci¢n "+fCannum+" No pertenece a este Cliente"); lGet:= .F.
     EndIf
  Else
     Error("Cancelaci¢n "+fCannum+" No existe"); lGet:= .F.
  EndIf
  DbSelect(nArea,nOrder)
  DbGoTo(nRecno)

Return(lGet)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenCargo()
  Local nArea:= Sele(), nOrder:= IndexOrd(), nRecno:= Recno()
  Local Getlist:= {}, bBlock:= SetKey(F4,"")
  Local nPosTabla:= (DICC_DATOS)->(Recno())
  Local bF3:= SetKey(F3,"")

  fDate2:= Ctod(''); fSendto:= "3"
  Window(10,24,15,56," Generar Planilla ")
  Showtecla({"Esc"},{"Salir"})
  @12,26 Say "Planilla ¯" Get fCancce In Cancce Valid FormatCargo()
  @13,26 Say "Enviar a ¯" Get fSendto In Sendt4 Show 14 When !Empty(fCancce) .and. !lAnulado Valid Existe(TAB_GENERAL,1,"T4"+fSendto) .and. If(fSendto <> "4",.T.,Empty(DarItem(D_CANCELACION,3,fCancce,'Canftx')))
  SetCursor(ON); Read
  If Lastkey() # ESC
     ProcesaCargo(); _Clicod:= ""
  EndIf
  Window(); Showtecla()
  DbSelect(nArea,nOrder)
  DbGoTo(nRecno)
  SetKey(F4,bBlock)
  SetKey(F3,bF3)
  (DICC_DATOS)->(DbGoTo(nPosTabla))

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure FormatCargo()
  Local lFormat:= .T.

  lAnulado:= .F.
  DbSelect(D_CANCELACION,3)
  If !Empty(fCancce)
     If !DbSeek(fCancce:= Padl(Val(fCancce),8,'0'))
        Error("Planilla "+fCancce+" No Existe"); lFormat:= .F.
     Else
        fDate2:= Canfre
        lAnulado:= Deleted()
     EndIf
     lPlanilla:= .F.
  Else
     If APP_MODO == "SRV"
        If !DbSeek(fCancce+CD_USUARIO)
           Error("No hay informaci¢n para generar planilla"); lFormat:= .F.
        Else
           fDate2:= Canfre
        EndIf
        lPlanilla:= .T.
     Else
        lFormat:= .F.
     EndIf
  EndIf

Return(lFormat)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ProcesaCargo()
  Local cBuscar:= "", fClicod:= "", nArea:= Sele(), cFileTxt:= Filetmp()
  Local fCannum:= "", aPlav05:= {}, aPlav04:= {}, n:= 0
  Local fCantot1:= fCantot2:= fCantot3:= fResiduo:= 0, aAboCta:= {}
  Priva nLine:= 0, nLon:= 75, nPage:= 0, nIte:= 0, nLenDes:= If(fSendto <> "1",10,30)

  DbSelect(D_CANCELACION,3)
  cBuscar:= fCancce+If(lPlanilla,CD_USUARIO,"")
  If DbSeek(cBuscar)
     fAuxcce:= If(lPlanilla,Gencodigo("S",.T.),fCancce)
     Mensaje("Generando Reporte"," Mensaje ",C_ACCION)
     Print_On(cFileTxt)
     If fSendto <> "1"
        ?? TypeLet(L_12_CPP)
     EndIf
     cChr:= If(fSendto <> "1"," ",";")
     CabPlanilla(++nPage)
     While cBuscar == Cancce+If(lPlanilla,Canusr,"") .And. !Eof()
        fCannum:= Cannum; fCantot1:= 0
        ? " "+fCannum+cChr; CheckLine()
        While fCancce+fCannum == Cancce+Cannum .And. !Eof()
         *-?? If(fCantot2+fCantot3 > 0,If(fSendto $ "2.3",Space(10),""),"")+Dtoc(Canfec)+cChr+Daritem(TAB_GENERAL,1,'85'+Cantpo,'Left(Grlids,10)')+cChr+;
           ?? Dtoc(Canfec)+cChr+Daritem(TAB_GENERAL,1,'85'+Cantpo,'Left(Grlids,10)')+cChr+;
           Candoc+cChr+Daritem(TAB_GENERAL,1,'15'+Bannum,'Left(Grlids,nLenDes)')+cChr+;
           Canmnd+cChr+Tran(Cantca,'@R 99.99999')+cChr+Tran(Canimp,'@R 9,999,999.99')

           If fSendto == "4" .and. !Empty(PATH_SNT) .and. !lPlanilla
              If Cantpo == "C"
                 BuscaCPE(,Cantpo,Candoc)
              Else
                 ccFileCPE:= allTrim(Candoc)+".pdf"
                 If LF_IsFile(PATH_TMP+ccFileCPE)
                    ccFileNEW:= Dtos(Date())+StrTran(Left(Time(),8),":","")+".pdf"
                    If LF_FCopy(PATH_TMP+ccFileCPE,cPDFTMP+ccFileNew) < 0
                       Mensaje("No se pudo copiar el archivo "+PATH_TMP+ccFileCPE+" en "+cPDFTMP+ccFileNew+", verifique"," Advertencia ",,C_TABLA)
                    Else
                       Inkey(1)
                    EndIf
                 Endif
              EndIf
           EndIf

           If Canmnd == "D"
              fCantot2+= Canimp
           Else
              fCantot3+= Canimp
           EndIf
           ? Spac( 9)+cChr

           If Cantpo $ "C.5"
              aadd(aAboCta,Clicod+Cantpo+Candoc+Canmnd)
           EndIf

           If(lPlanilla,aadd(aPlav05,Recno()),)
           CheckLine()
           DbSkip()
        End
        DbSelect(M_CANCELACION,4)
        DbSeek(fCannum+fCancce); nIte:= 0
        While fCannum+fCancce == Cannum+Cancce .And. !Eof()
           fClicod:= Daritem(M_FACTURAS,10,Cantdc+Canndc,'Clicod')
           fClicod:= Clicod
           fCantot1+= Canimp
           ? " "+Str(++nIte,3)+cChr+Daritem(TAB_GENERAL,1,"86"+Cantdc,'Left(Grlids,9)')+cChr+Canndc+cChr+;
           Daritem(M_FACTURAS,10,Cantdc+Canndc,'Dtoc(Facfre)')+cChr+;
           Daritem(M_CLIENTES,1,fClicod,'Left(Clides,nLenDes)')+cChr+Canmnd+cChr+Tran(Canimp,'@R 9,999,999.99')

           If fSendto == "4" .and. Cantdc $ "FAOV" .and. !Empty(PATH_SNT) .and. !lPlanilla
              BuscaCPE(.F.,Cantdc,Canndc)
           EndIf

           If(lPlanilla,aadd(aPlav04,Recno()),)
           CheckLine()
           DbSkip()
        End
        If fSendto <> "1"
           ? Spac(46)+Repl('=',12); CheckLine()
           ? Spac(46)+Tran(fCantot1,'@R 9,999,999.99'); CheckLine()
           ? Spac(10); CheckLine()
        Else
           ? ";;;;;;"+Tran(fCantot1,'@R 99,999,999.99')
        EndIf
        Select(D_CANCELACION)
     End
     If fSendto <> "1"
        ? Repl('-', nLon); CheckLine()
        ? " "+Typelet(L_NEGRITA)+"T O T A L E S  :  "+;
          "S/. "+Tran(fCantot3,'@R 9,999,999.99')+Spac(6)+;
          "US$ "+Tran(fCantot2,'@R 9,999,999.99')+Typelet(L_NEGRITA,.F.)
     Else
        ? "TOTALES :;S/.;"+Str(fCantot3,11,2)+";;US$;"+Str(fCantot2,11,2)
     EndIf

 *---------------------- Asignando Numero de Cancelacion ---------------------*

     Select(M_CANCELACION)
     For n:= 1 To Len(aPlav04)
        DbGoto(aPlav04[n])
        If Recordlock()
           Repl Cancce With fAuxcce, Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf
     Next
     Select(D_CANCELACION)
     For n:= 1 To Len(aPlav05)
        DbGoto(aPlav05[n])
        If Recordlock()
           Repl Cancce With fAuxcce, Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf
     Next

 *-------------------------- Verificando Saldo de Abonos ---------------------*

     For nI:= 1 To Len(aAboCta)
         nCancce:= 0
         If nI == 1
            ?; CheckLine()
         EndIf
         DbSelect(D_CANCELACION,7)
         DbSeek(SubS(aAboCta[nI],1,22))
       *-DbEval({|| nCancce+= If(fClicod == DarItem(M_FACTURAS,1,DarItem(M_CANCELACION,3,Cancce,"Cantdc+Canndc"),"Clicod"),1,0) },,;
         DbEval({|| nCancce+= If(fClicod == Clicod,1,0) },,;
                {|| SubS(aAboCta[nI],1,22) == Clicod+Cantpo+Candoc },,,.T.)
         DbSelect(M_ABONOSCTA,2)
         DbSeek(SubS(aAboCta[nI],1,22))
         If (Docsld == 0 .and. nCancce > 1) .Or. (Docsld > 0)
            ?  " "+Daritem(TAB_GENERAL,1,'85'+SubS(aAboCta[nI],12,1),'Left(Grlids,10)')+cChr
            ?? SubS(aAboCta[nI],13,10)+cChr+Right(aAboCta[nI],1)+cChr
            ?? Tran(Doctot,'@R 9,999,999.99')+cChr+"Saldo :"+cChr+Tran(Docsld,'@R 9,999,999.99')
            DbSelect(D_CANCELACION,7)
            DbSeek(SubS(aAboCta[nI],1,22))
            While SubS(aAboCta[nI],1,22) == Clicod+Cantpo+Candoc .and. !eof()
             *-If fClicod == DarItem(M_FACTURAS,1,DarItem(M_CANCELACION,3,Cancce,"Cantdc+Canndc"),"Clicod")
               If fClicod == Clicod
                  ?
                  If fSendto <> "1"; ?? Spac(46)
                  Else             ; ?? ";;;;;;"
                  EndIf
                  ?? Tran(Canimp,'@R 9,999,999.99')+cChr+"PC :"+cChr+If(!Empty(Cancce),Cancce,fAuxcce)
               EndIf
               DbSkip()
            End
         EndIf
     Next

     If fSendto <> "1"
        ? Repl('-', nLon)
        ? Padc("***** Fin del Reporte *****",nLon)
        Eject
        ?? Chr(ESC) + "@"
     EndIf

     Print_Off(); Mensaje()
     If fSendto == "1"
        CreaXls(PATH_XLS,cFileTxt,nLon+20)
     ElseIf fSendto $ "3.4"
        cFilePDF:= fAuxcce+'.txt'
        FileCopy(cFileTxt,PATH_XLS+cFilePDF)
        uF:= LF_FCreate(PATH_XLS+Left(cFilePDF,8)+".pd"+If(fSendto == "3","0","1"))
        FClose(uF)

        If fSendto == "4" .and. !Empty(PATH_SNT) .and. !lPlanilla
           Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
           While !(GetLonFile(PATH_XLS+Left(cFilePDF,8)+".pdf") > 0)
              Inkey(1)
           End

           ccFileNEW:= Dtos(Date())+"000000.pdf"
           LF_FCopy(PATH_XLS+Left(cFilePDF,8)+".pdf",cPDFTMP+ccFileNEW)
           Inkey(1)

           ccFileBAT:= Left(Filetmp2("ctb",PATH_TMP),8)
           ccFileCTB:= Dtos(fDate2)+"_"+fCancce+".pdf"
           Print_On(PATH_TMP+ccFileBAT+".ctb")
              ?? "C:"
              ?  "CD\"
              ?  "start /wait pdftk "+PATH_TMP+"PDFTMP\*.pdf cat output "+cPDFTMP+ccFileCTB
              ?  cPDFTMP+ccFileCTB
           Print_Off()
           Inkey(1)

           FileCopy(PATH_TMP+ccFileBAT+".ctb",PATH_TMP+ccFileBAT+".btk"); Inkey(1)
           FileDelete(PATH_TMP+ccFileBAT+".ctb"); Inkey(1)
           Mensaje()

           Inkey(2)
           llWhile:= .T.; nnOpc:= 0
           While llWhile
              nnOpc:= Multibox("¨ Enviar "+ccFileCTB+" hacia CTB ?"," Confirme ",{" No "," Si "},C_TABLA)
              If nnOpc > 1
                 nPtr:= LF_FOpen(cPDFTMP+ccFileCTB,1)
                 If nPtr <> -1
                    fClose(nPtr); Inkey(1)
                    LF_FCopy(cPDFTMP+ccFileCTB,PATH_TA+"SEND\"+ccFileCTB)
                    Putftx()
                    llWhile:= .F.
                 Else
                    Error("No se puede proceder con el envio porque el archivo "+ccFileCTB+" esta en uso, verifique")
                 EndIf
              Else
                 If Multibox("Si continua no se enviara el archivo "+ccFileCTB+" hacia CTB"," Confirme ",{" Regresar "," Continuar "},C_TABLA) > 1
                    llWhile:= .F.
                 EndIf
              EndIf
           End
           FileDelete(PATH_TMP+"PDFTMP\*.pdf")
        EndIf
     Else
        ViewFile(cFileTxt,nLon+20,05,01,22,78)
     EndIf
     Ferase(cFileTxt)
     Select(nArea)
  Else
     Error("No existe informacion a procesar")
  EndIf
  Select(nArea)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CabPlanilla(nPage)

  If fSendto <> "1"
     ? PadR(DS_EMPRESA,22)+Spac(6)+"PARTE DE COBRANZA"+Spac(10)+"PAGINA : "+Str(nPage,8)
     ? Spac(32)+fAuxcce+Spac(15)+"FECHA  : "+Dtoc(Date())
     ? Spac(31)+"("+Dtoc(fDate2)+")"+Spac(14)+"HORA   : "+Time()
     If lAnulado
        ? Spac(28)+"**** ANULADO ****"
     EndIf
     ?"---------------------------------------------------------------------------"
     ?" N.Cancel  Fecha      Tipo    Document   Banco    M   T/C     Importe      "
     ?"  Ite   Tipo   Document Emisi¢n   Cliente   M   Importe                    "
     ?"---------------------------------------------------------------------------"
  Else
     ? DS_EMPRESA
     ? "PARTE DE COBRANZA"
     ? fAuxcce+";"+"FECHA  :;"+Dtoc(Date())
     ? "("+Dtoc(fDate2)+")"
     If lAnulado
        ? "**** ANULADO ****"
     EndIf
     ?" N.Cancel;Fecha;Tipo;Document;Banco;M;T/C;Importe"
     ?"  Ite;Tipo;Document;Emisi¢n;Cliente;M;Importe"
  EndIf

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CheckLine()
  If (nLine++ > 50) .and. fSendto <> "1"
     ? Repl('-', nLon)
     ? Padc("***** Continua *****",nLon)
     Eject; nLine:= 0; CabPlanilla(++nPage)
  EndIf
Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure BuscarF5()
   Local cBuscar:= Spac(10), nRecno:= Recno()
   Local lReturn:= .F., nInd:= IndexOrd()
   Local fDoctip:= " "

   DbSelect(M_FACTURAS,15)
   Window(19,47,22,77," Buscar ")
   Showtecla({"Esc"},{"Salir"})
   @20,49 Say "Clave     ¯"
   @21,49 Say "Expresion ¯"
   @21,62 Say "-" Color "I"
   @21,61 Get fDoctip In Facti4
   @21,63 Get cBuscar Pict "@!" Valid !Empty(cBuscar)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      cBuscar:= fClicod+fDoctip+Rtrim(cBuscar)
      If !DbSeek(cBuscar,.T.)
         Error("Documento no existe")
         DbGoTo(nRecno)
      Else
         lReturn:= .T.; nNewubi:= Recno()
      EndIf
   EndIf
   Window(); Showtecla()
   DbSelect(M_FACTURAS,nInd)

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CjexDoc()
   Local cFile  , nIndi  , cBuscar, cCampos, x
   Local fDocnum, fDocfec, fDocmnd, fDocsld, fDoctot, fDocbco
   Local nGoto:= (M_FACTURAS)->(Recno()), nInd:= (M_FACTURAS)->(IndexOrd())
   Local nSele:= Sele(), cTitulo:= Daritem(TAB_GENERAL,1,'85'+fCantpo,'Rtrim(Grlids)')
   Priva aCje := {}, lCje:= .T., nCje:= 0, lReturn:= .F.

   cFile  := If(fCantpo == "C",M_FACTURAS,M_ABONOSCTA)
   nIndi  := If(fCantpo == "C",14,5)
   cBuscar:= If(fCantpo == "C",PENDIENTE+fClicod+'0'+fCantpo,fClicod+"1")
   cCampos:= If(fCantpo == "C","If(Empty(Facfca),'P','C')+Clicod_2+If(Factip <> 'C','1','0')+Factip","Clicod+If(Docsld>0,'1','0')")
   x      := If(fCantpo == "C","Fac","Doc")
   fDocnum:= x+"num"
   fDocfec:= "Dtoc("+x+"fre)"
   fDocmnd:= x+"mnd"
   fDocsld:= If(fCantpo == "C","Factot-Factic","Docsld")
   fDoctot:= x+"tot"
   fDocbco:= If(fCantpo == "C","Chr(32)+Chr(32)","Docbco")

   DbSelect(cFile,nIndi)
   If DbSeek(cBuscar)
      While cBuscar == &cCampos .and. !Eof()
         aadd(aCje,PadR(&fDocnum,10)+' '+&fDocfec+' '+&fDocmnd+' '+Str(&fDocsld,10,2)+' '+Str(&fDoctot,10,2)+' '+&fDocbco)
         DbSkip()
      End
      Window(06,28,16,78," Canje x "+cTitulo)
      Showtecla({"Esc"},{"Salir"})
      @08,30 Say "Documento  Emision  M    Saldo     Total" Color C_Intenso
      While lCje
         Achoice(09,30,15,76,aCje,,"CtrCje",nCje)
      End
      Window(); Showtecla()
   Else
      Multibox("No existen "+cTitulo+" para canje"," Aviso ",,C_TABLA)
   EndIf

   DbSelect(M_FACTURAS,nInd)
   DbGoto(nGoto)
   Sele(nSele)

Return(lReturn)

*---------------------------------------------------------------------------*
* Funci¢n que controla el movimiento el movimiento del cursor y la pulsa-   *
* ci¢n de cualquier tecla dentro del Achoice.                               *
*---------------------------------------------------------------------------*
Function CtrCje(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2
   If     nModo == 1
      Tone(300,1); nCje:= 1; nReturn:= 0
   ElseIf nModo == 2
      Tone(300,1); nCje:= Len(aCje); nReturn:= 0
   Else
      If nKey == ESC
         lCje:= .F.; nReturn:= 0
      ElseIf nKey == ENTER
         fCandoc:= SubS(aCje[nPos], 1,10)
         fCanmnd:= SubS(aCje[nPos],21, 1)
         fCanimp:= fCanimp2:= Val(SubS(aCje[nPos],23,10))
         fBannum:= Right(aCje[nPos],2)
         lReturn:= .T.; lCje:= .F.; nReturn:= 0
      EndIf
   EndIf
Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Undo()
   Local nSele:= Sele(), fBuscar:= "", fCanimp:= 0

   Select(Left(cFiletmp,8))
   DbGotop()
   While !eof()
      fBuscar:= fClicod+dCantpo+dCandoc; fCanimp:= dCanimp
      DbSelect(M_FACTURAS,15)
      If DbSeek(fBuscar) .and. Recordlock()
         Repl Factic With Factic-fCanimp
       *-Repl Facsit With If(Facsit == CANCELADA,PENDIENTE,Facsit)
         Repl Facfca With If(!Empty(Facfca),Ctod(""),Facfca)
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      DbSelect(M_ABONOSCTA,2)
      If DbSeek(fBuscar) .and. Recordlock()
         Repl Docsld With Docsld+fCanimp
         Repl Docfca With If(!Empty(Docfca),Ctod(""),Docfca)
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      Select(Left(cFiletmp,8))
      DbSkip()
   End
   Select(nSele)

Return(0)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Static Procedure Restaurar()
  Local nArea:= Select(), nNtx:= IndexOrd()
  Local nRecno:= Recno(), fFacflg:= "*"

  DbSelect(M_FACTURAS,13)
  While DbSeek(fFacflg+CD_USUARIO+fClicod)
     If Recordlock()
        Repl Facflg With "", Imgflg With Flag(Imgflg,.F.)
        DbCommit(); DbUnlock()
     EndIf
  End
  DbSelect(nArea,nNtx)
  DbGoTo(nRecno)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CanIPass(fClicod,cCampo,cCondi,cVal)
   Local lReturn:= .T., nSele:= Sele()
   Local fUsunom, nF:= Row(), nC:= Col(), cCD_USUARIO:= ""

   DbSelect(M_CLIENTES,1)
   If DbSeek(fClicod)
      If &cCondi .and. Recordlock()
         Repl &cCampo With cVal
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      Else
         If !Empty(cVal)
            cCD_USUARIO:= Right(&cCampo,1)
            fUsunom:= allTrim(DarItem2(DICC_USUARIOS,1,cCD_USUARIO,"Usunom"))
            If &cCampo <> cVal
               Error("Cuenta en uso por "+fUsunom+", verifique"); lReturn:= .F.
            Else
               If !(MultiBox("Cuenta en uso x Ud. ¨ desea continuar ?"," Aviso ",{" No "," Si "},C_TABLA) > 1)
                  lReturn:= .F.
               Else
                  DevPos(nF,nC)
               EndIf
            EndIf
         EndIf
      EndIf
   Else
      Error("El Dato Ingresado No es V lido. Presione F4 para Tabla de Ayuda")
      lReturn:= .F.
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PCtoPRN()
   Local lReturn:= .T.

   If !Empty(_Clicod)
      Error("No se ha generado Parte Cobranza, para cancelacion anterior, verifique")
      lReturn:= .F.
   EndIf

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChkOtroPago()
   Local nSele:= Sele(), lReturn:= .T., fAuxcce:= "", nIndi, nGoto

   If !(fCantpo $ NoChkTpo) .and. fAuxdoc <> fCantpo+fCandoc+fBannum
      nIndi:= (D_CANCELACION)->(IndexOrd()); nGoto:= (D_CANCELACION)->(Recno())
      If Empty(fAuxcce:= DarItem(D_CANCELACION,8,fClicod+fCantpo+fCandoc+fBannum,"Cancce"))
         fAuxdoc:= fCantpo+fCandoc+fBannum
      Else
         Error("Documento "+allTrim(fCandoc)+" se ubica en PC: "+fAuxcce+", verifique")
         lReturn:= .F.
      EndIf
      DbSelect(D_CANCELACION,nIndi)
      DbGoto(nGoto)
   EndIf
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*- Se movio a existcan.prg en carpeta OBJ                                -*
*-------------------------------------------------------------------------*
*-Procedure ExistCandoc()
*-   Local nSele:= Sele(), aCancce:= {}
*-   Local nOpc:= 0
*-
*-   DbSelect(D_CANCELACION,9)
*-   DbSeek(oBannum_+oCanmnd_+oCandoc_)
*-   while oBannum_+oCanmnd_+oCandoc_ == Bannum+Canmnd+Candoc .and. !eof()
*-      aadd(aCancce,Cancce)
*-      DbSkip()
*-   End
*-
*-   If Len(aCancce) > 0
*-      nOpc:= CreaTabla(aCancce," Cancelaciones ",1)
*-      If nOpc > 0
*-         fCancce:= aCancce[nOpc]
*-         GenCargo()
*-      EndIf
*-   Else
*-      Error("Abono "+allTrim(oCandoc_)+" no existe en partes de cobranza, verifique")
*-   EndIf
*-
*-   Select(nSele)
*-
*-Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*- Se movio a existcan.prg en carpeta OBJ                                -*
*-------------------------------------------------------------------------*
*-Procedure BuscaCPE(lNC,ffCantpo,ffCandoc)
*-   Local ffFacnum:= allTrim(ffCandoc)
*-   Local cDocser:= "", cIDFE:= "", ccFileCPE:= ccFileNEW:= ""
*-   Local ffFactip:= Left(ffFacnum,1)
*-   Local ffDoccod:= If(ffFactip == "J","M",;
*-                    If(ffFactip == "N","U",;
*-                    If(ffFactip == "O","M",;
*-                    If(ffFactip == "A","M","V"))))
*-
*-   Local ccCod:= If(ffDoccod == "M","01",If(ffDoccod == "U","07","08"))
*-   Local nnYear, aaAnio, cRuctal:= "20182077705"
*-
*-   lNC:= If(lNC == NIL,.T.,lNC)
*-   If lNC
*-      nnYear:= DarItem(M_FACTURAS,10,ffCantpo+ffFacnum,"Year(Facfre)")
*-   Else
*-      nnYear:= (M_FACTURAS)->(Year(Facfre))
*-   EndIf
*-
*-   FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)
*-   aaAnio:= {"","CPE"+Str(nnYear,4)+"\","CPE"+Str(nnYear-1,4)+"\"}
*-   For tt:= 1 To Len(aaAnio)
*-       ccFileCPE:= cRucTal+"-"+ccCod+"-"+cIDFE+cDocser+"-"+SubS(ffFacnum,2)+".pdf"
*-       If LF_IsFile(PATH_SNT+aaAnio[tt]+ccFileCPE)
*-          ccFileNEW:= Dtos(Date())+StrTran(Left(Time(),8),":","")+".pdf"
*-          If LF_FCopy(PATH_SNT+aaAnio[tt]+ccFileCPE,cPDFTMP+ccFileNew) < 0
*-             Mensaje("No se pudo copiar el archivo "+PATH_SNT+aaAnio[tt]+ccFileCPE+" en "+cPDFTMP+ccFileNew+", verifique"," Advertencia ",,C_TABLA)
*-          Else
*-             Inkey(1)
*-          EndIf
*-          Exit
*-       Endif
*-   Next
*-
*-Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*- Se movio a existcan.prg en carpeta OBJ                                   -*
*----------------------------------------------------------------------------*
*-Procedure Putftx()
*-   Local nSele:= Sele()
*-   Local fCanftx:= Dtos(Date())+Left(Time(),5)+CD_USUARIO
*-
*-   DbSelect(D_CANCELACION,3)
*-   DbSeek(fCancce)
*-   While fCancce == Cancce .and. !eof()
*-      If Recordlock()
*-         Repl Canftx With fCanftx
*-         Repl Imgflg With Flag(Imgflg,.F.)
*-         DbCommit(); DbUnlock()
*-      EndIf
*-      DbSkip()
*-   End
*-   Select(nSele)
*-
*-Return
