*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define SEND "9999"
#DEFINE CRLF Chr(13)+Chr(10)
Procedure ViewWin(cFile, nInd, cClave, aCmpView, cRet, cTitle )
   Local nArea := Select(), nLong, nMaxi:= 0, cCadena:= aCmpView[1]
   Local cTitulo := If( cTitle==NIL, " Tabla ", cTitle)
   Local bBlock  := SetKey(F4, NIL)
   Priva cDatRet := If( cRet==NIL, "", cRet)

   If( nInd == NIL, Select(cFile), DbSelect(cFile,nInd))
   If (cClave == "")
      Dbgotop()
      nMaxi := If(LastRec()>13, 13, LastRec())
   Else
      DbSeek(cClave)
      While ( &(IndexKey()) = cClave ) .And. (nMaxi < 13)
         nMaxi++  ;  DbSkip()
      Enddo
   Endif

   If nMaxi == 0
      Error("Lo Siento, No hay elementos a Elegir")
   Else
      nLong := Len(&cCadena) + 3
      cAuxColor := SetColor(C_Tabla)
      Window(05,75-nLong,nMaxi+6,75, cTitulo)
      bFuncB    := {|x,y| CrtView(x,y)}
      If Empty(cClave)
         Browsing(06,76-nLong,nMaxi+5,74, aCmpView ,,bFuncB,"","")
      Else
         bFiltro := {|| &(IndexKey()) = cClave }
         Browsing(06,76-nLong,nMaxi+5,74, aCmpView ,,bFuncB,"","",cClave, bFiltro)
      EndIf
      Window()
      SetColor(cAuxColor)
   EndIf
   SetKey(F4, bBlock)

Return

Function CrtView(nModo, nPos)
  Local nKey := Lastkey()

  If nModo == 4
     If nKey = ENTER
        Keyb If(cDatRet=="","",&cDatRet) + If(Set(27), Chr( ENTER),'')
        Return( DB_CANCELAR )
     ElseIf nKey = ESC
        Return( DB_CANCELAR )
     Endif
  Endif
Return( DB_CONTINUAR )

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Procedure CrtPgUp
   nVentana := If(nVentana>1,nVentana-1, nMaxWin)
   Clear Gets
Return

Procedure CrtPgDn
   nVentana := If(nVentana<nMaxWin,nVentana+1, 1)
   Clear Gets
Return

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function DisplayBox(nF1, nC1, nF2, nC2, cTitulo, cColor, cPiso)

  cTitulo = If(cTitulo = NIL, "", cTitulo)
  cColor  = If(cColor  = NIL, C_Intenso, cColor)
  Dispbox(nF1, nC1, nF2, nC2, "ÚÄ¿³ÙÄÀ³"+If(cPiso==NIL," ",cPiso), cColor)
  @nF1,nC1+1 Say Padc(cTitulo,nC2-nC1-1,"Ä") Color cColor
Return

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function GenCodigo(cCodigo, lSave)
   Local cAliasTmp := Alias(), cNuevo := "", nLong

   lSave := If( lSave == NIL, .T., lSave )
   DbSelect( T_DOCUMENTOS )
   If DbSeek(cCodigo)
      cNuevo := Padl(Docnro + 1, Doclon, "0")
      If lSave .And. RecordLock()
         Replace Docnro With Docnro + 1, Docfec With Date()
         DbCommit()  ;  DbUnlock()
      Endif
   Else
      Error("El Documento no tiene un Numerador definido")
      cNuevo := "******"
   Endif
   DbSelect(cAliasTmp)

Return( cNuevo )

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function NTran(nValor, cPict )
Return ( If(nValor>0, Tran(nValor, cPict), Space(Len(cPict)) ) )

*-------------------------------------------------------------------------*
*-                                                                        *
*-                                                                        *
*-                                                                        *
*-------------------------------------------------------------------------*
Function Packet()
   Local cPack, cFecha, cHora

   cFecha := Dtoc(Date())
   cHora  := Time()
   cPack  := Subs(cFecha,1,2)+Subs(cFecha,4,2)+Subs(cFecha,7)+;
             Subs(cHora ,1,2)+Subs(cHora ,4,2)+CD_USUARIO

Return( cPack )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
*-Function Brevete_Ok(nK, cNroBre, cVarGet, nGet)
*-
*-     If nK == 1
*-        cVarGet := DarItem(T_BREVETES,1,cNroBre,'Brenom')
*-        Getlist[nGet]:Display()
*-     ElseIf !Existe(T_BREVETES,1,cNroBre) .And. !Empty(cVarGet)
*-        If (T_BREVETES)->( RecordAdd() )
*-           (T_BREVETES)->Brenum := cNroBre
*-           (T_BREVETES)->Brenom := cVarGet
*-           (T_BREVETES)->( DbUnlock() )
*-        EndIf
*-     EndIf
*-
*-Return( .T. )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function Tran2(nVal,cPic)
  Local nDec:= Len(cPic)-At(".",cPic), cVal:= Str(nVal)
  nVal:= Val(Subs(cVal,1,At(".",cVal)+nDec))
Return(Tran(nVal,cPic))

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function AvanceReport(nRow,nCol, cDisplay)

   Set Device to Screen
   @nRow, nCol Say cDisplay Color C_Intenso
   Set Device to Print

Return NIL

*-------------------------------------------------------------------------*
*                                                                         *
*-------------------------------------------------------------------------*
Function PadNumero( cNumero, nLog )
    cNumero := Padl(Val(cNumero), nLog, '0')
Return(.T.)

*-------------------------------------------------------------------------*
*                                                                         *
*-------------------------------------------------------------------------*
Procedure OrdTrabAut()
   If fVolfre >= fNET .and.;
      xComxCli(fComcod,fContrt) .and. &xCondi .Or.;
      Existe(T_TARIFA_SERV,1,"Q"+fTrfcod) .And. &xCondi .Or.;
      Existe(T_TARIFA_SERV,1,"N"+fConcen) .And. &xCondi
      Crea_OT({"Q"+fTrfcod,"N"+fConcen}); Crea_OT2()
   ElseIf !(fVolfre >= fNET) .and.;
      Existe(T_TARIFA_SERV,1,"O"+fTrfcod) .And. &xCondi .Or.;
      Existe(T_TARIFA_SERV,1,"N"+fConcen) .And. &xCondi
      Crea_OT({"O"+fTrfcod,"N"+fConcen})
   EndIf
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GetAut(lSave)
   Local i, aTxts[aDir(PATH_TA+"MAILBOX\INBOX\*.017")], cLine
   Local dOrdnum, dConexp, dConfex, nSele:= Sele()
   Local dContas, dContpd

   lSave:= If(lSave == NIL,.F.,lSave)
   aDir(PATH_TA+"MAILBOX\INBOX\*.017", aTxts)
   For i:= 1 To Len(aTxts)
       cLine:= Memoread(PATH_TA+"MAILBOX\INBOX\"+aTxts[i])
       If Str(Len(cLine)-2,2) == "14"
          dOrdnum:= Left(aTxts[i],6)
          dConexp:= SubS(cLine,9,6)
          dConfex:= Stod(Left(cLine,8))

          DbSelect(M_CONOCIMIENTO,3)
          If DbSeek(dOrdnum)
             dContas:= Contas; dContpd:= Contpd
             While dOrdnum == Ordnum .and. !eof()
                If Recordlock()
                   Repl Conexp With dConexp, Confex With dConfex
                   Repl Imgflg With Flag(Imgflg,.F.)
                   DbCommit(); DbUnlock()
                EndIf
                DbSkip()
             End
             Ferase(PATH_TA+"MAILBOX\INBOX\"+aTxts[i])

             If lSave
                Select(cNomTmp)
                If DbSeek(dContpd+dContas+dOrdnum)
                   Repl Conexp With dConexp, Confex with dConfex
                EndIf
             EndIf

          EndIf
       EndIf
   Next
   Select(nSele)


Return(.T.)

*----------------------------------------------------------------------------¯
*-                                                                           ¯
*-                                                                           ¯
*----------------------------------------------------------------------------¯
Function VerPrdo(cBuscar,lView)
   Local nSele:= Sele(), uValor:= ""

   lView:= If(lView == NIL,.T.,lView)
   DbSelect(M_PERIODOS,1)
   If DbSeek(cBuscar)
      If lView
         uValor:= "PERIODO: "+Str(Facprd,2)+" - ("+Dtoc(Facfif)+" al "+Dtoc(Facfff)+")"+Spac( 4)
      Else
         uValor:= Str(Facprd,2)+"-"+Dtoc(Facfif)+"-"+Dtoc(Facfff)
      EndIf
   EndIf
   Select(nSele)

Return(uValor)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CmbImp(cFile,nIndi,cKey,cRetu,cMnd,nNNum,nDDec,nSkip,cCodi,cCnd,cZip,cDes)
   Local nSele:= Select(), nInd2:= IndexOrd(), nGoto:= Recno()
   Local nReturn:= 0

   nNNum:= If(nNNum <> NIL,nNNum,11)
   nDDec:= If(nDDec <> NIL,nDDec, 2)
   nSkip:= If(nSkip <> NIL,nSkip, 0)
   cCodi:= If(cCodi <> NIL,cCodi,"")
   cCnd := If(cCnd  <> NIL,cCnd ,"")
   cZip := If(cZip  <> NIL,cZip ,"")
   cDes := if(cDes  <> NIL,cDes ,"")

   DbSelect(cFile,nIndi)
   If DbSeek(cKey)
      If Upper(cRetu) == "TSEIMP"  // ATAT07

         If Left(cKey,1) == "L" .and. !Empty(Tsecnt)
            cFrm:= 0
            While cKey == Tsetip+Tsecod .and. !eof()
               If !(cFrm > 0)
                  cFrm:= If(Tseabs == "F",strTran(allTrim(Tsefrm),CRLF,""),cRetu)
                  cFrm:= strTran(cFrm,Chr(10),"")
                  cFrm:= strTran(cFrm,Chr(141),"")
                  cFrm:= &cFrm; cCodi:= Tsetip+Tsecod+Tsecnt; cCnd:= allTrim(Tsecnd)
                  cZip:= Tsezip; cDes:= allTrim(tseDes)
               EndIf
               DbSkip(); nSkip+= 1
            End
         Else
            cFrm:= If(Tseabs == "F",strTran(allTrim(Tsefrm),CRLF,""),cRetu)
            cFrm:= strTran(cFrm,Chr(10),"")
            cFrm:= strTran(cFrm,Chr(141),"")
         EndIf

      Else
         cFrm:= cRetu
      EndIf

      If Valtype(cFrm) == "N"
         cFrm:= allTrim(Str(cFrm))
      EndIf

      If &cMnd <> TRF_MND
         cFrm += If(&cMnd == "D","*","/")+"nCambio"
      EndIf

      nReturn:= nRound(&cFrm,nNNum,nDDec)
   EndIf

   DbSelect(nSele,nInd2)
   DbGoto(nGoto)


Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                           *
*-                                                                           *
*-                                                                           *
*----------------------------------------------------------------------------*
Procedure DarLastItem(cFile,nIndi,cBuscar,cExp)
   Local nSele:= Sele(), nIndexOrd:= IndexOrd()
   Local uValor:= "", nGoto:= Recno()

   DbSelect(cFile,nIndi)
   EndSeek(cBuscar)
   uValor:= &cExp
   DbSelect(nSele,nIndexOrd)
   DbGoto(nGoto)

Return(uValor)
*----------------------------------------------------------------------------*
*-                                                                           *
*-                                                                           *
*----------------------------------------------------------------------------*
Procedure Ta54
   Local nNum:= 0
   Priva cCodUsr := CD_USUARIO

   SetKey(F10, {|| __Keyboard( Chr(ESC) ) })
   Keyboard Chr(CTRL_PGDN)
   CrtBrowse(06,14,21,65,T_CAMBIO,,"PrnAtat08")
*  CrtBrowse(06,14,21,65,CD_EMPRESA+"tat08",,"PrnAtat08")
   SetKey(F10, NIL)

   If !NetUse(M_FACTURAS)
      Return
   EndIf
   DbSelect(M_FACTURAS,9)
   DbSeek(Spac( 8)+"1T")
   DbEval({|| nNum++ },,{|| Facnfa+Facsit+Factip == Spac( 8)+"1T" },,,.F.)
   If nNum > 0
      Multibox(" Hay "+Ltrim(Str(nNum,3))+" Factura(s) tipo 'T' x Agrupar"," Aviso ",,C_TABLA)
   EndIf
   (M_FACTURAS)->(DbCloseArea())

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function Vis_Ok( fSernum )
   Priva lOkey := TRUE
   fSernum := Padl(Val(fSernum), 6,"0")
   If !Existe( M_SERVICIO, 1,fSernum )
      lOkey := FALSE
   EndIf
Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GenBat(send)
   Local oFBat, oCade

   oCade:= Memoread(PATH_TLS+send+".bat")
   oFBat:= Filetmp2("txt",PATH_XLS)
   Print_On(PATH_XLS+oFBat)
   ?? oCade
   Print_Off()
   LF_Fcopy(PATH_XLS+oFBat,PATH_XLS+Left(oFBat,Len(oFBat)-4)+".btk"); Inkey(0.7)
   LF_FErase(PATH_XLS+oFBat)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure oLoadPRL(cPATH)
   Local nnI, aaLcc, nnLcc, aaTmp, ccItem
   Local lReturn:= .T., fFacnum, aaPRL, nCursor:= SetCursor()

   aaTmp:= LF_Directory(cPATH+"*.pdf",,,,.F.); aaLcc:= {}; aaPRL:= {}
   For nnI:= Len(aaTmp) To 1 Step -1
       fFacnum:= Split(aaTmp[nnI][6],"-")
       fFacnum:= Left(fFacnum[4],7)
       ccItem:= fFacnum+"|"+GetDataPRL(fFacnum)+"|"+Dtoc(aaTmp[nnI][3])+"|"+aaTmp[nnI][4]
       aadd(aaLcc,ccItem)
       aadd(aaPRL,aaTmp[nnI][6])
   Next
   If Len(aaLcc) > 0
      nnLcc:= CreaTabla(aaLcc," Pre-Liquidaciones ",,.T.)
      If nnLcc > 0
         oShowPDF(cPATH+aaPRL[nnLcc])
      EndIf
   Else
      Error("No hay Pre-Liquidaciones, verifique"); lReturn:= .F.
   EndIf
   SetCursor(nCursor)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure oShowPDF(ccFile)
   Local ccFil3:= ccFile
   Local ccTmp, ccCmd

   If LF_IsFile(ccFil3)
      ccTmp:= Filetmp2("btk",PATH_TMP)
      ccCmd:= "start "+ccFil3

      Print_On(PATH_TMP+ccTmp)
       ?? ccCmd
      Print_Off()
   EndIf

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GetDataPRL(oFacnum)
   Local nSele:= Sele()
   Local nIndi:= (M_FACTURAS)->(IndexOrd()), nGoto:= (M_FACTURAS)->(Recno())
   Local nIndi_2:= (M_CLIENTES)->(IndexOrd()), nGoto_2:= (M_CLIENTES)->(Recno())
   Local fFacnum:= "X"+oFacnum, cCade:= ""

   Set Delete Off
   DbSelect(M_FACTURAS,2)
   DbSeek(fFacnum)
   cCade:= DarItem(M_CLIENTES,1,Clifac,"Left(Clides,25)")+"|"
   cCade+= If(Facmnd == "D","US$","S/ ")+"|"+Tran(Factot,"@R 999,999.99")
   Set Delete On

   DbSelect(M_FACTURAS,nIndi); DbGoto(nGoto)
   DbSelect(M_CLIENTES,nIndi_2); DbGoto(nGoto_2)

   Select(nSele)

Return(cCade)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function NuevoPrdo(cBuscar,nMaxPes)
   Local nSele:= Sele(), x:= nTrf:= 0, bError
   Priva cPad2

   DbSelect(M_PERIODOS,1)
   If EndSeek(cBuscar)
      fFacfif:= Facfff+1
   Else
      fFacfif:= fSerfud+fTradls
   EndIf
   fFacprd:= Facprd+1
   fFacfff:= fFacfif+(fTrfs_p-1)

   Select(nSele)
   bError := ErrorBlock({ |oError| Quiebra(oError) })
   For x:= 1 To fFacprd
       cPad2:= Alltrim(Str(x,3))
       Begin Sequence
          If Traic&cPad2 > 0
             cFrm:= "Traic"+cPad2
             If Tramnd <> TRF_MND
                cFrm += If(Tramnd == "D","*","/")+"nCambio"
             EndIf
             nTrf:= nRound(&cFrm,10,4)
          EndIf
          Recover Using oError
          // Comentarios
       End
   Next
   ErrorBlock( bError )   // Restaurando controlador de errores

Return(nRound(nMaxPes*nTrf,11,2))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure DLtoCom(uTradls)
   Local fFecini:= fSerfud-RNG_DIAS_DL
   Local fFecfin:= fSerfud, nSele:= Sele(), nCnt:= 0
   Local nIndi  := (M_CONOCIMIENTO)->(IndexOrd()), nGoto  := (M_CONOCIMIENTO)->(Recno())
   Local nIndi2 := (M_INGRESOS)->(IndexOrd())    , nGoto2 := (M_INGRESOS)->(Recno())
   Local nIndi3 := (M_TRATOS)->(IndexOrd())      , nGoto3 := (M_TRATOS)->(Recno())

   DbSelect(M_INGRESOS,3)
   DbSeek(Dtos(fFecini),.T.)
   While Dtos(Ingfre) <= Dtos(fFecfin) .and. !eof()
      If !Empty(Cntnur) .and. DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Comcod") == fComcod
         nCnt+= 1
      EndIf
      DbSkip()
   End

   If nRound((nCnt/NUM_MES_DL),5,0) >= nRound(MIN_CTN_DL,5,0)
      uTradls+= ADD_DIAS_DL
      DbSelect(M_TRATOS,1)
      If DbSeek(fSernum+fConite+fContrt) .and. Recordlock()
         Repl Concbr with Str(uTradls,3)
         DbCommit(); DbUnlock()
      EndIf
   EndIf

   DbSelect(M_CONOCIMIENTO,nIndi ); DbGoto(nGoto)
   DbSelect(M_INGRESOS    ,nIndi2); DbGoto(nGoto2)
   DbSelect(M_TRATOS      ,nIndi3); DbGoto(nGoto3)
   Select(nSele)

Return(uTradls)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Quiebra(oError)
   Break oError
Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetGoto(cFile)
   Local nIndi, nGoto
   Local nLen:= Len(aGoto)
   Static aGoto:= {}

   If !(PCount() > 0)
      (aGoto[nLen,1])->(DbSetOrder(aGoto[nLen,2]))
      (aGoto[nLen,1])->(DbGoto(aGoto[nLen,3]))
      aSize(aGoto, nLen-1)
   Else
      nIndi:= (cFile)->(IndexOrd())
      nGoto:= (cFile)->(Recno())
      aadd(aGoto,{cFile,nIndi,nGoto})
   EndIf

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GenFileEDI(aEDI)
   Local nSele:= Sele(), cFiletxt
   LOcal fCntsll, fEntsll, cFiltro:= "CA.CU.SH.TO"

   *-  1 = Tipo de operacion
   *-  2 = NUmero correlativo
   *-  3 = Tipo de envio   9 = Original 5 = Reemplazar 1 = Cancelar
   *-  4 = Numero de Viaje
   *-  5 = Lyod de la nave
   *-  6 = Nombre de la nave
   *-  7 = Contenedor
   *-  8 = Codigo ISO del contenedor
   *-  9 = Lleno (5) o vacio (4)
   *- 10 = BL
   *- 11 = Numero de ticket
   *- 12 = Fecha de ticket
   *- 13 = Hora de ticket
   *- 14 = Peso bruto
   *- 15 = Precintos
   *- 16 = Entidades o propietarios del precinto
   *- 17 = Placa del vehiculo
   *- 18 = RUC de la empresa de transporte
   *- 19 = Nombre del chofer
   *- 20 = Brevete del chofer
   *- 21 = NUmero de lineas antes de contar precintos
   *- 22 = Tabla de tickets
   *- 23 = Campo de la tabla a editar
   *- 24 = Valor a grabar en campo de la tabla
   *- 25 = Extension del archivo EDI

   cFiletxt:= Filetmp2(,PATH_TA+"EDI\")
   Print_On( PATH_TA+"EDI\"+cFiletxt )
      ?? "UNB+UNOA:1+PECLLAE+MSC+070713:0926+0000177'"
      ? "UNH+1+CODECO:D:95B:UN:ITG13'"
      ? "BGM+"+aEDI[1]+"+"+aEDI[2]+"+"+aEDI[3]+"'"
      ? "TDT+20+"+Rtrim(aEDI[4])+"+1++MSC:172:166+++"+Rtrim(aEDI[5])+":146::"+Rtrim(aEDI[6])+"'"
      ? "NAD+CA+MSC:172:166'"
      ? "EQD+CN+"+Rtrim(aEDI[7])+"+"+Rtrim(aEDI[8])+":102:5++3+"+aEDI[9]+"'"
      ? "RFF+BM:"+Rtrim(aEDI[10])+"'"
      ? "RFF+PUN:"+aEDI[11]+"'"
      ? "DTM+7:"+aEDI[12]+aEDI[13]+":203'"
      ? "LOC+165+ALM:129:ZZZ'"
      ? "LOC+99+LIC:129:ZZZ'"
      ? "LOC+100+ALM:129:ZZZ'"
      ? "MEA+AAE+G+KGM:"+allTrim(Str(aEDI[14],9))+"'"

      nE:= -1; nTLin:= aEDI[21]
      If Len(aEDI[15]) > 0
         For nS:= 1 To Len(aEDI[15])
             nE+= 2
             fCntsll:= aEDI[15,nS]              // Precinto
             fEntsll:= SubS(aEDI[16],nE,2)      // Propietario

             If fEntsll $ cFiltro               // Verificar que propietario sea el autorizado a transmitir a MSC
                nTLin+= 1
                ? "SEL+"+fCntsll+"+"+fEntsll+"+1'"
             EndIf

         Next
      EndIf
      nTLin+= 4

      ? "TDT+1+"+Rtrim(aEDI[17])+"+3+31+"+aEDI[18]+":172:87:"+allTrim(aEDI[19])+"+++"+Rtrim(aEDI[20])+"'"
      ? "CNT+1:1'"
      ? "UNT+"+allTrim(Str(nTLin,6))+"+1'"
      ? "UNZ+1+0000177'"
   Print_Off()
   LF_FCopy(PATH_TA+"EDI\"+cFiletxt,PATH_TA+"EDI\PECLLAE_"+Rtrim(aEDI[7])+"_"+aEDI[25]+".edi")
   FErase(PATH_TA+"EDI\"+cFiletxt)

   If !Empty(aEDI[22])
      GetGoto(aEDI[22])
      DbSelect(aEDI[22],1)
      If DbSeek(aEDI[11]) .and. Recordlock()
         Repl &(aEDI[23]) With aEDI[24], Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      GetGoto()
   EndIf
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure getFirmaUsu()
   Local firmaUsuario:= "&nbsp"
   Local firmaImagen:= PATH_PTL+lower(allTRim(DS_USUARIO))+".png"

   If LF_IsFile(firmaImagen)
      firmaUsuario:= "<img src='"+firmaImagen+"'>"
   EndIf

Return(firmaUsuario)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure getInfoTal(cBuscar,fAlmTip,fOpetip)
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local aFiles:= {T_LIGADOS    ,M_TRATOS    ,M_CONOCIMIENTO,T2_TARIFAS,;
                   T2_COMISIONES,TAB_GENERAL ,T_TERMINALES  ,;
                   M_SERVICIO   ,T_PUERTOS   ,M_CLIENTES    ,M_INGRESOS  ,M_RETIROS,;
                   M_VOLANTES   ,T_DOCUMENTOS,H_CONTENEDOR  ,M_MERCADERIA,M_TARJAS ,M_FACTURAS}

   Local fSerNum:= SubS(cBuscar,1,6), fConIte:= SubS(cBuscar,7,3), fConTrt:= SubS(cBuscar,10)
   Local fOpeDes:= if(fOpeTip == "I","IMPORTACION","EXPORTACION")
   Local fAlmDes:= if(fAlmTip == "T","TEMPORAL","AUTORIZADO")
   Local fTrfCod, fComCod, fPerNum, aFiles_2:= {}, aFiles_3:= {}
   Local ffDocCod, ffFacTip
   Local fVolNum

   if empty(PATH_JSN)  // Verifica que exista la ruta para grabar las acciones
      return
   endIf

   *- Verificar que archivos se necesitan abrir o en todo caso guardar su posicion actual

   for i:= 1 to len(aFiles)
       if !(select(aFiles[i]) > 0)
          aadd(aFiles_2,aFiles[i])
       else
          aadd(aFiles_3,{aFiles[i],(aFiles[i])->(IndexOrd()),(aFiles[i])->(Recno())})
       endIf
   next

   if !aOpen(aFiles_2)
      aClose(aFiles_2); Return
   endIf

   *---------------------------------------------------------------------------

   dbSelect(M_TRATOS,1)
   if dbSeek(fSerNum+fConIte+fConTrt)
      cJson:= "{"+CRLF
      cJson+= '"sernum":"'+serNum+'",'+CRLF
      cJson+= '"conite":"'+conIte+'",'+CRLF
      cJson+= '"contrt":"'+conTrt+'",'+CRLF
      cJson+= '"almdes":"DEPOSITO '+fAlmDes+'",'+CRLF
      cJson+= '"opedes":"'+fOpeDes+'",'+CRLF
      cJson+= '"contpm":'+allTrim(Str(conTpm,12,3))+','+CRLF
      cJson+= '"contbm":'+allTrim(Str(conTbm,7))+','+CRLF
      cJson+= '"contcn":'+allTrim(Str(conTcn,4))+','+CRLF
      cJson+= '"contpr":'+allTrim(Str(conTpr-conTtr,12,3))+','+CRLF
      cJson+= '"contbr":'+allTrim(Str(conTbr,7))+','+CRLF
      cJson+= '"contcr":'+allTrim(Str(conTcr,4))+','+CRLF

      if fConTrt <> "STO"
         cCondi:= "Contcn == Contcr"
      else
         cCondi:= "Contbm == Contbr"
      endIf

      if &cCondi
         cAccion:= "MERCADERIA INGRESADA"
         cAcccod:= "1"
      else
         cAccion:= "MERCADERIA POR INGRESAR"
         cAcccod:= "0"
      endIf

      fSntCod:= ""
      If !empty(volNum)
       *-fVolNum:= "V"+volNum+if(empty(volIte),"","-")+allTrim(volIte)
         fVolNum:= volNum

         cJson+= '"volnum":"V'+fVolNum+'",'+CRLF
         cAccion:= "MERCADERIA CON VOLANTE"
         cAcccod:= "2"

         dbSelect(M_VOLANTES,1)
         if dbSeek(fVolNum) .and. !empty(comAtt)
            fSntCod:= allTrim(comAtt)
            cJson+= '"sntcod":"'+fSntCod+'",'+CRLF
         endIf
      endIf

      dbSelect(M_MERCADERIA,1)
      if dbSeek(fSerNum+fConIte+fContrt)
         cJson+= '"merdes":"'+allTrim(MerDes)+allTrim(MerDes_2)+'",'+CRLF
      endIf

      fRetFre_2:= ""; fRetHsa:= ""; fPerNum:= ""

      dbSelect(M_FACTURAS,5)
      if endSeek(fSerNum+fConIte+fConTrt)

         if facTip == "X"
            cDocSer:= ""; cIDFE:= ""
            FmtSerie(T_DOCUMENTOS,"b",@cDocSer,@cIDFE)
            fPlqNum:= cIDFE+cDocSer+"-"+subS(facNum,2)

            cJson+= '"plqnum":"'+fPlqNum+'",'+CRLF
         endIf

         while fSerNum+fConIte+fConTrt == serNum+conIte+conTrt .and. !bof()
            fPerNum:= allTrim(perNum)
            if !empty(fPerNum)

               cDocSer:= ""; cIDFE:= ""; ffFacTip:= Left(facNum,1)
               ffDocCod:= If(ffFacTip == "J","M",;
                          If(ffFacTip == "0","4",;
                          If(ffFacTip == "9","D",;
                          If(ffFacTip == "Z","9",;
                          If(ffFacTip == "X","b",ffFacTip)))))

               FmtSerie(T_DOCUMENTOS,ffDocCod,@cDocSer,@cIDFE)

               cJson+= '"factip":"'+facTip+'",'+CRLF
               cJson+= '"facnum":"'+cIDFE+cDocSer+"-"+subS(facNum,2)+'",'+CRLF

               cJson+= '"pernum":"P'+fPerNum+'",'+CRLF
               cAccion:= "MERCADERIA CON PERMISO"
               cAcccod:= "3"

               *- Obtener fecha y hora de ultimo bulto retirado

               dbSelect(M_TARJAS,4)
               if !dbSeek("P"+fSerNum+fConIte+fConTrt)
                  dbSelect(M_RETIROS,3)
                  if endSeek(fPerNum)
                     fRetFre_2:= dtos(retFre_2); fRetHsa:= retHsa
                  endIf
               endIf

               exit
            endIf
            dbSkip(-1)
         end

      endIf

      fIicNum:= ""
      dbSelect(H_CONTENEDOR,5)
      if dbSeek(fSerNum+fConIte)
         while fSerNum+fConIte == impSer+impIte .and. !eof()
            if !empty(cntIic)
               aCntIic:= split(cntIic,";")
               if val(dtos(impFst)+aCntIic[2]) > val(fRetFre_2+fRetHsa)
                  fRetFre_2:= dtos(impFst); fRetHsa:= aCntIic[2]; fIicNum:= aCntIic[1]
               endIf
            endIf
            dbSkip()
         end
      endIf

      if !empty(fPerNum+fIicNum)
         if !empty(fIicNum)
            cJson+= '"iicnum":"I'+fIicNum+'",'+CRLF
         endIf

         if !empty(fPerNum)
            if !empty(fSntCod)
               cAccion:= "DELIGENCIADA POR SUNAT"
               cAcccod:= "6"
            else
               if !empty(fRetFre_2+fRetHsa)
                  cAccion:= "MERCADERIA RETIRADA"
                  cAcccod:= "4"
               else
                  cAccion:= "RETIRO NO CONCLUIDO"
                  cAcccod:= "7"
               endIf
            endIf
         else
            cAccion:= "MERCADERIA PASA A STO"
            cAcccod:= "5"
         endIf

         if !empty(fRetFre_2+fRetHsa)
            cJson+= '"retfus":"'+fmtToMySQL(fRetFre_2+fRetHsa)+'",'+CRLF
         endIf

      endIf

      dbSelect(M_CONOCIMIENTO,1)
      dbSeek(fSerNum+fConIte)
      fTrfCod:= trfCod; fComCod:= comCod

      cJson+= '"conmdr":"'+allTrim(conMdr)+'",'+CRLF
      cJson+= '"detmdr":"'+allTrim(conCra_2)+'",'+CRLF
      cJson+= '"conhjo":"'+allTrim(conHjo)+'",'+CRLF
      cJson+= '"dethjo":"'+allTrim(conCra)+'",'+CRLF
      cJson+= '"contpo":"'+darItem(TAB_GENERAL,1,"62"+conTpo,"allTrim(grlIds)")+'",'+CRLF
      cJson+= '"concon":"'+allTrim(conCon)+'",'+CRLF
      cJson+= '"contas":"'+darItem(T_TERMINALES,1,conTas,"allTrim(talDes)")+'",'+CRLF
      cJson+= '"contpd":"'+darItem(TAB_GENERAL,1,"24"+conTpd,"allTrim(grlIds)")+'",'+CRLF
      cJson+= '"puecod":"'+allTrim(pueCod)+'",'+CRLF
      cJson+= '"puedes":"'+darItem(T_PUERTOS,1,pueCod,"allTrim(pueDes)")+'",'+CRLF
      cJson+= '"conlin":"'+darItem(TAB_GENERAL,1,"02"+conLin,"allTrim(grlIds)")+'",'+CRLF

      if !empty(fTrfCod)
         cJson+= '"trfcod":"'+allTrim(trfCod)+'",'+CRLF
         dbSelect(T2_TARIFAS,1)
         if dbSeek(fTrfCod) .and. !empty(cliCod)
            cJson+= '"clitdc":"'+darItem(M_CLIENTES,1,cliCod,"allTrim(cliTdc)")+'",'+CRLF
            cJson+= '"cliruc":"'+allTrim((M_CLIENTES)->cliRuc)+'",'+CRLF
            cJson+= '"clides":"'+allTrim((M_CLIENTES)->cliDes)+'",'+CRLF
         endIf
         Select(M_CONOCIMIENTO)
      endIf

      if !empty(fComCod)
         cJson+= '"comcod":"'+allTrim(comCod)+'",'+CRLF
         dbSelect(T2_COMISIONES,1)
         if dbSeek("1"+fComCod) .and. !empty(cliCod)
            cJson+= '"comtdc":"'+darItem(M_CLIENTES,1,cliCod,"allTrim(cliTdc)")+'",'+CRLF
            cJson+= '"comruc":"'+allTrim((M_CLIENTES)->cliRuc)+'",'+CRLF
            cJson+= '"comdes":"'+allTrim((M_CLIENTES)->cliDes)+'",'+CRLF
         endIf
         Select(M_CONOCIMIENTO)
      endIf

      if consit == "A"
         cAccion:= "ANULADO"
         cAcccod:= consit
      endIf

      dbSelect(M_SERVICIO,1)
      dbSeek(fSerNum)

      cJson+= '"sernav":"'+darItem(TAB_GENERAL,1,"03"+serNav,"allTrim(grlIds)")+'",'+CRLF

      if !empty(serFlg)
         cJson+= '"serflg":"'+fmtToMySQL(dtos(serFlg))+'",'+CRLF
      endIf

      if !empty(serFud)
         cJson+= '"serfud":"'+fmtToMySQL(dtos(serFud))+'",'+CRLF
      endIf

      cJson+= '"seradu":"'+serAdu+'",'+CRLF
      cJson+= '"sernma":"'+allTrim(serNma)+'",'+CRLF
      cJson+= '"servje":"'+allTrim(serVje)+'",'+CRLF

      *- Obtener fecha y hora de ultimo bulto ingresado

      dbSelect(M_INGRESOS,11)
      if endSeek(fSerNum+fConIte)
         cJson+= '"ingfui":"'+fmtToMySQL(dtos(ingFre)+ingHin)+'",'+CRLF
      else
         dbSelect(T_LIGADOS,2)
         if endSeek(fSerNum+fConIte)
            fIngNum:= ingNum
            dbSelect(M_INGRESOS,1)
            if dbSeek(fIngNum)
               cJson+= '"ingfui":"'+fmtToMySQL(dtos(ingFre)+ingHin)+'",'+CRLF
            endIf
         endIf
      endIf

      cJson+= '"mersta":"'+cAccion+'",'+CRLF
      cJson+= '"codsta":"'+cAcccod+'"'+CRLF
      cJson+= "}"+CRLF
   endIf

   *- Cerrar archivos y restaurar posiciones

   aClose(aFiles_2)

   for i:= 1 to len(aFiles_3)
       dbSelect(aFiles_3[i][1],aFiles_3[i][2])
       dbGoto(aFiles_3[i][3])
   next

   *---------------------------------------------------------------------------

   cFileJson:= "json_"+dtos(Date())+"_"+charRem(":",Time())
   nH:= LF_Fcreate(PATH_JSN+cFileJson+".jsn")
   fwrite(nH,cJson)
   fclose(nH)

   dbSelect(nSele,nIndi)
   dbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*- Copia HTML para generar PDF hacia la Web                              -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CopyHtmToPdf(cFileHtm,cID)

   LF_Ferase(PATH_JSN+"PDF\"+cID+cFileHtm+".htm")
   LF_FCopy(PATH_TMP+cFileHtm+".htm",PATH_JSN+"PDF\"+cID+cFileHtm+".htm")

Return


*-------------------------------------------------------------------------*
*- Formatea dia y hora para MySQL                                        -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure fmtToMySQL(cadena)
   Local cDate:= tran(left(cadena,8),"@R 9999-99-99")
   Local cTime:= subS(cadena,9)

   cTime:= if(len(cadena) > 8," "+posIns(cTime,":",3)+":00","")

return(cDate+cTime)

*-------------------------------------------------------------------------*
*- Generar nueva factura desde otra rechazada por SUNAT                  -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure genNewFac(fFacnum)
   local aFiles:= {M_FACTURAS, D_FACTURAS, M_ORDEN_TRAB}
   local aGoto:= {}, i, xFacnum, xImgflg

   mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
   for i:= 1 to len(aFiles)
       aadd(aGoto,(aFiles[i])->(Recno()))
   next

   dbSelect(M_FACTURAS,2)
   if dbSeek(fFacnum)
      Priva aCam[fCount()]
      aFields(aCam)

      for i:= 2 to fCount()-1
          cCampo:= &(aCam[i])
          &("f"+aCam[i]):= cCampo
      next

      xFacnum:= creaCodigo()
      fFacfre:= Date()
      fSntcod:= ""
      fSntfec:= Ctod("")
      xImgflg:= "0"
      fFacprn:= Chr(0)

      if recordAdd()
         repl facnum with xFacnum
         for i:= 2 to fCount()-1
             cCampo:= aCam[i]
             repl &(cCampo) with &("f"+cCampo)
         next
         repl imgflg with xImgflg
         dbCommit()
      endIf

      genNewFac_2(D_FACTURAS  ,1,fFacnum,xFacnum,xImgflg,.F.)
      genNewFac_2(M_ORDEN_TRAB,4,fFacnum,xFacnum,xImgflg)
   endIf

   for i:= 1 to len(aGoto)
       (aFiles[i])->(DbGoto(aGoto[i]))
   next
   getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

   mensaje()

Return(xFacnum)

*-------------------------------------------------------------------------*
*- Deriva de genNewFac                                                   -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure genNewFac_2(cFile,nIndi,fFacnum,xFacnum,xImgflg,lOTrab)
   local i, nGoto, nSele:= sele()

   lOTrab:= if(lOTrab == NIL,.T.,lOTrab)

   dbSelect(cFile,nIndi)
   dbSeek(fFacnum)
   while fFacnum == facnum .and. !eof()
      Priva aCam[fCount()]
      aFields(aCam)

      for i:= 1 to fCount()-1
          cCampo:= &(aCam[i])
          &("f"+aCam[i]):= cCampo
      next

      if lOTrab
         fOrdnum:= genCodigo("6",.T.)
      endIf

      nGoto:= recno()
      if recordAdd()
         for i:= 1 to fCount()-1
             cCampo:= aCam[i]
             repl &(cCampo) with &("f"+cCampo)
         next
         repl facnum with xFacnum
         repl imgflg with xImgflg
         dbCommit()
      endIf
      dbGoto(nGoto)
      dbSkip()
   end
   select(nSele)

Return
