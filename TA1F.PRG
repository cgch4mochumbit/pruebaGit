*---------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenanmiento                           *
* UBICACION   : Manifiestos                                           *
* PROGRAMA    : TA1F                                                  *
* DESCRIPCION : Registro de Facturas Otras, Notas de Credito          *
* AUTOR(ES)   : Alfredo Cordova Arandia                               *
* DURACION    : Del 22.Dic.97  al 22.Dic.97                           *
* MODIFICADO  : Carlos Chamochumbi Tejada                             *
* DURACION    : Del 07.Dic.06  al 07.Dic.06                           *
*---------------------------------------------------------------------*
#Include "Atlantis.ch"
#Include "Inkey.ch"
#Define  MAX_LINS  12
#Define  NEW_LINES 87
#Define  RUB_GTOADM "32"
#DEFINE  CRLF     Chr(13)+Chr(10)
Procedure Ta1f()
   Local aDbfs, aStru, sCreen, nCursor := SetCursor()
   Priva lExiste, cNumero, cTempo, aCampos, fFactig, fFactin, fFacret, fFactga, fFactvr, aItems
   Priva fFacnum, fClicod, fNottip, fFactip, fFacmnd, fFacre1, fFacre2, fFacpdi, fCccnum, fCccfrc, fClicga, fSernum, fConite, fContrt, fFactpm
   Priva fFacfre, nCambio, cModoTrt, fFactot, Factot1, Factot2, lTracc, fFacmot, lElimina, lCreaXML, fFactic
   Priva fAuxdes, fAuxdir, fAuxruc , xClicod, lNoRUC:= .F., cRuctal:= "20182077705", fAuxcor, fSntcod, fSntfec, fFactpg, fFacfpc, fClindp, fAuxffe, fFacrig, fF4cr1g, fAuxfpc
   Priva cDocdes, fNotti2, aIntCom , nINFact, fVolnum, aLine, fFacnfa, nImpbas, Gasto_ADM, fFacti3, fNotti3, fSsdcod, fSerori, lGasto_ADM, _nCTN
   Priva lNota:= "fNottip $ '6.N.V'"
   Priva cCondiXML:= "fNottip $ 'J.N.V'", ccRubtsr:= '12.26'
   Priva cCabeXML:= cDetaXML:= cRefeXML:= "", cDetaErr:= "", nnSumTvr:= 0, fTrfcod

   Set Decimals to 6
   If !((nCambio:= DarItem2(T_CAMBIO, 1, Date(), "Tcavve")) > 0)
      Error("Ud. No ingres¢ Tipo de Cambio para Hoy")
      Return
   Endif

   cTempo := Left( FileTmp("DBF"), 8 )
   aStru := { {"Notdet","C",62,0},;
              {"Notsub","N", 9,2},;
              {"Notrub","C", 2,0},;
              {"Goptpo","C", 2,0},;
              {"Osfxml","C",30,0}}

   aCampos := {"Str(Recno(),2)","Notdet",;
               "If(Empty(Notsub),Space(09),Notsub)", "Notrub" }

   aDbfs := { M_CONOCIMIENTO, M_DESGLOSE, T_RETIENE , M_INGRESOS, T_RUBROS  , M_CLIENTES  , M_ORDEN_TRAB, T_AGENCIAS, T_DOCUMENTOS, T_TARIFA_SERV,;
              M_TARJAS, T2_TARIFAS, M_VOLANTES, T_TERMINALES, D_NOTAS , T_CAMBIO  , TAB_GENERAL , M_FACTURAS }

   DbCreate( cTempo, aStru )
   If !NetUse(cTempo,,.F.) .Or. !aOpen(aDbfs)
      Ferase( cTempo+".DBF" ); Return
   Endif
 *-(T_RUBROS )->(DbSetFilter({|| Osfsit == "1" }))

   TOPE_SUNAT   := Daritem(T_DOCUMENTOS , 1, 'H','Docnro')
   RETENCION    := (T_DOCUMENTOS)->Doclon/100
 *-Glosa_GAdm   := DarItem(T_TARIFA_SERV,1,"205","Left(Upper(Tsedes),35)")
   Glosa_GAdm   := DarItem(T_TARIFA_SERV,1,"206","allTrim(Upper(Tsedes))")

   SetKey(F5, {|| BuscarXCnt()})

   ShowTecla({"Esc","F5"},{"Salir","Buscar CNT"})
   Window(05,00,22,79," Documentos Otros ")
   Panta()
   sCreen := SaveScreen(05,00,22,79)
   While TRUE
      RestScreen(05,00,22,79, sCreen)
      Inicio()
      @06,12 Get fNottip In Facti2 Show 20 Key "55"+cKEY Ret SubS(Grlicd,2,1)
      @06,68 Say fFacfre Color "I"
      @07,12 Get fFacnum Pict "@K 9999999" Valid Lastkey() == ARROW_UPP .Or. ValFacOtr(fNottip,@fFacnum)
      @07,30 Get fFacmnd In Facmnd Show 10 When !(&lNota)
      @07,68 Get fVolnum In Volnum When !(&lNota) Valid Chknum("",@fVolnum)
      @08,12 Get fClicod In Clicod Show 25 When !(&lNota) Valid TieneRUC(M_CLIENTES,1,fClicod,@fAuxcor,"Cliruc","A",cCondiXML)
      @08,51 Get fFactpg In Factpg Show 4 When !(&lNota) Valid Existe(TAB_GENERAL,1,"SQ"+fFactpg) .and. If(fFactpg == "1",ChkDayToPaid(fClicod,@fClindp,M_CLIENTES,1,"Clides"),.T.)   // 15.03.21

      @08,68 Get fSerori In Serori Show 8 When Empty(fVolnum) Valid Empty(fSerori) .Or. Existe(TAB_GENERAL,1,'70'+fSerori)
      @09,12 Get fFacmot In Facmot Show 20 Key "A0"+fNottip Ret SubS(Grlicd,2,2) When &lNota
      @09,68 Get fFacti3 In Facti5 Key "98"+fNottip Ret SubS(Grlicd,2,1) When !(fNottip $ "9.C") .and. Empty(fVolnum);
             Valid Existe(TAB_GENERAL,1,"98"+fNottip+fFacti3) .Or. Empty(fFacti3)
           *-Valid If(&lNota,!Empty(fFacti3) .and. Existe(TAB_GENERAL,1,"98"+fNottip+fFacti3),Empty(fFacti3))
      @09,69 Say "-" Color "I"
      @09,70 Get fFacnfa In Facnum When !Empty(fFacti3) Valid Chknum(fFacti3,@fFacnfa,.F.) .and. !Empty(fFacnfa)
      @10,12 Get fFacre1 In Facre3 When &lNota
      @11,12 Get fFacre2 In Facre3 When &lNota
    *-@11,68 Get fFacfpc Pict "@D" When fNottip+fFactpg == "N1" Valid !Empty(fFacfpc) .and. Chkfcp(fAuxffe,fFacfpc)
      @11,68 Get fFacfpc Pict "@D" When fNottip+fFacmot == "N13" ;
             Valid If(fFactpg == "0",!Empty(fFacfpc) .and. Chkfcp(fAuxffe,fFacfpc),;
                                      Empty(fFacfpc) .Or. (!Empty(fFacfpc) .and. fFacfpc <> fAuxfpc .and. Chkfcp(fAuxffe,fFacfpc)))

      @20,09 Say Tran(nCambio,'@R 99.999') Color C_INTENSO
      SetCursor(ON); Read; SetCursor(OFF)
      If LastKey() == ESC
         Exit
      Else

         If fNottip+fFacmot == "N13"
            fFactpg:= If(!Empty(fFacfpc),"1","0")
            Aeval(Getlist, { |x| x:Display()})
         EndIf

         (cTempo)->( ReadDetFac(fNottip+fFacnum) )

         If cModoTrt < 2
            CalcValues()
            CalcDetrac(.F.)
         EndIf
         ViewTotal()

         If EditaFact()
            If cModotrt < 1
               fFacnum:= SubS(GenCodigo(fNotti2),2)
            EndIf
            (M_FACTURAS)->(SaveFacOtr())

            ccMsj:= If(&cCondiXML,"Generar ","Imprimir ")
            If MultiBox(ccMsj+cDocdes+" "+fNottip+fFacnum, " Confirme ",;
                        { " Si ", " No "}, C_Tabla) == 1
               Fa1FPrn()
            EndIf
         EndIf
      Endif
   Enddo
   Window()  ;  ShowTecla()
   aClose(aDbfs)
   Close (cTempo)
   FErase( cTempo+".DBF" )   ;   SetCursor(nCursor)
   SetKey(F5 , NIL)
   Set Decimals to 2

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ValFacOtr(fNottip,fFacnum)
   Local lResult:= .T., cBuscar, aGlosa:= {"Editar","Consultar"}

   fFactip:= DarItem(TAB_GENERAL,1,"A1"+fNottip,"SubS(Grlicd,2,1)")
   fNotti2:= SubS((TAB_GENERAL)->Grlicd,3,1)
   fNotti3:= SubS((TAB_GENERAL)->Grlicd,4,1)

   cDocdes:= DarItem(TAB_GENERAL,1,'55'+cKEY+fNottip,"Alltrim(Grlids)")
   lNoRuc := fNottip $ "9.C"

   DbSelect(M_FACTURAS,2)
   If Empty( fFacnum )
      If fNottip $ "1.6" .and. cKEY == "2" .and. !(&cCondiXML) // CPE
         Error("Solo se pueden generar CPE, verifique"); lResult := .F.
      ElseIf fNottip == "9"
         Error("Boletas son emitidas por CTB a traves de SOL, verifique"); lResult := .F.
      Else
         @05,05 Say Padc(" "+aGlosa[1]+" "+cDocdes+" ",70,'Ä') Color C_Intenso
         fFacnum:= SubS(GenCodigo(fNotti2,.F.),2)
      EndIf
   Else
      fFacnum:= Padl( Val(fFacnum), 7, "0" )
      cBuscar:= If(fNottip == "1","0",fNottip)+fFacnum

      If !DbSeek(cBuscar)
         Error(cDocdes+" "+cBuscar+" no existe, verifique"); lResult := .F.
      ElseIf Facsit == INACTIVO
         Error(cDocdes+" "+cBuscar+" esta anulado(a), verifique"); lResult := .F.
      ElseIf !(Factip $ DocOtros)
         Error(cDocdes+" "+cBuscar+" no es un documento otros, verifique"); lResult := .F.
      Else
         fFactig := Factig  ;  fFactot := Factot  ;  cModoTrt := If(Asc(Facprn) > 0, 2, 1)
         fFacfre := Facfre  ;  fFactip := Factip  ;  fFactic:= Factic
         fFacmnd := Facmnd  ;  fFactin := Factin  ;  fFacret:= Facret
         fFactpg := Factpg  ;  fFacfpc := Facfpc  ;  fClindp:= 0     ; fFacrig:= Facrig; fF4cr1g:= Facrig
         fClicod := Clicod  ;  fVolnum := Volnum  ;  fFactga:= Factga; fSerori:= Facrfl

         If fFactpg == "1"
            ChkDayToPaid(fClicod,@fClindp,M_CLIENTES,1,"Clides")
         EndIf

         fCccnum := Cccnum  ;  fCccfrc := Cccfrc  ;  Keyb(PGDN)
         fSernum := Sernum  ;  fConite := Conite  ;  fContrt:= Contrt; fFactpm:= Factpm
         fFacti3 := Left(Facnfa,1);  fSntcod := Sntcod; fSntfec:= Sntfec
         fFacnfa := SubS(Facnfa,2);  nImpbas := Val(Cannum); Factot1:= Factse
         fFactvr := Factvr  ;  fFacpdi := Facpdi  ;  fFacmot:= Facbco
         fFacre1 := SubS(Facref_3, 1,45)          ;  nCambio:= Tcavve
         fFacre2 := SubS(Facref_3,46,45)          ;  fSsdcod:= Ssdcod
         fAuxruc := DarItem(M_CLIENTES,1,fClicod,"Cliruc")
         fAuxdes := (M_CLIENTES)->Clides; fAuxdir:= (M_CLIENTES)->Clidir
         fAuxcor := allTrim((M_CLIENTES)->Clicor)
       *-fClicga := DarItem(T2_TARIFAS,1,(M_CLIENTES)->Trfcod,"Clicga")
         fTrfcod := DarItem(M_CONOCIMIENTO,1,fSernum+fConite,"Trfcod")
         fClicga := DarItem(T2_TARIFAS,1,fTrfcod,"Clicga")
         lGasto_ADM:= fFactga > 0

         Aeval(Getlist, { |x| x:Display()})   ;  Clear Gets
         ViewDesc()
         @05,05 Say Padc(" "+aGlosa[cModotrt]+" "+cDocdes+" "+ResultCPE(fSntcod),70,'Ä') Color C_Intenso
      Endif
   Endif

Return ( lResult )

Function EditaFact()
   Local nOpci, lGrabar, lDet

   While TRUE
      nOpci := 0

      lDet:= fNottip $ "1.J.V"
      If lDet
         SetKey(F10, {|| CalcDetrac() } )
      EndIf

      If cModoTrt < 2
         SetKey(F2, {|| nOpci := 1, __Keyboard( Chr(ESC) ) } )
         ShowTecla({"Esc", "F2", If(cModotrt < 1 .and. !(&lNota),"F6",""),If(&lNota,"F9",""),If(lDet,"F10",""),If(cModoTrt < 2,"Shift+Tab","")}, {"Salir ","Grabar ",If(cModotrt < 1 .and. !(&lNota),"Copiar",""),If(&lNota,"Items Doc.Aso",""),If(lDet,"Det/V.Ref",""),If(cModoTrt < 2,"(Des)Hab GtoAdm","")})
      Else
         ShowTecla({"Esc", "Del", "F7"}, {"Salir ", "Anular", "Imprimir"})
      Endif
      @20,09 Say Trans(nCambio,"99.999") Color C_Intenso

      (cTempo)->( DbGotop() )
      (cTempo)->( DbEdit(13,01,18,78,aCampos,"FacItems",,"",""," ") )
      ShowTecla()
      SetKey(F2, NIL)
      If lDet
         SetKey(F10,NIL)
      EndIf

      If lElimina
         lGrabar:= .F.; Exit
      EndIf

      If LastKey() == ESC
       *-If nOpci == 1 .and. Validate(M_FACTURAS,2,fNotti3,"Facfre")
         If nOpci == 1 .and. Val1date(fNotti3)
            lGrabar  := .T.
            cMensaje := "¨ Grabar datos ingresados ?"
         Else
            lGrabar  := .F.
            cMensaje := "¨ Abandonar la edicion ?"
         Endif
         If MultiBox(cMensaje, " Confirme ", ;
            {" Si "," No "}, C_TABLA) == 1
            Exit
         Endif
      EndIf
   Enddo
Return ( lGrabar )

Procedure SaveFacOtr()
   Local gFacimp, gFactig, gSele, gIndi, gGoto
   Local lFacnfa:= !Empty(fFacnfa) .and. fNottip $ "1.J" .and. cModoTrt < 1
   Local nnI

   If lFacnfa
      gSele:= Sele(); gIndi:= IndexOrd(); gGoto:= Recno()
      DbSelect(D_NOTAS,1)
      EndSeek(fNottip+fFacnfa)
      While fNottip+fFacnfa == Nottip+Notnum .and. !Bof()
         If Notrub == "IC" .and. Recordlock()
            Repl Imgflg With Flag(Imgflg,.F.)
            Dbdelete(); DbUnlock(); Exit
         EndIf
         DbSkip(-1)
      End

      DbSelect(M_FACTURAS,2)
      If DbSeek(fNotti3+fFacnfa) .and. Recordlock()
         gFactvr:= Factvr; gFacpdi:= Facpdi; gFacret:= Facret
         gFacimp:= Factot-Factig-Factga-Factin ; gSsdcod:= Ssdcod
         gFactig:= nRound(gFacimp*IMP_IGV,12,2); gFacmnd:= Facmnd
         gFactot:= gFacimp+gFactig

         If gFacpdi > 0
            If !(nRound(Max(gFactot,CmbValue(gFactvr,gFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,gFacmnd),12,2))
               gFacpdi:= 0; gFacret:= 0; gSsdcod:= Spac( 3)
            Else
               gFacret:= Max(gFactot,CmbValue(gFactvr,gFacmnd))*(gFacpdi/100)
            EndIf
         EndIf

         Repl Facret With gFacret, Facpdi With gFacpdi
         Repl Factga With 0, Factin With 0
         Repl Factig With gFactig, Factot With gFactot
         Repl Facprn With Chr(Asc(Facprn)+1), Ssdcod With gSsdcod
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      DbSelect(gSele,gIndi)
      DbGoto(gGoto)
   EndIf

   If fNottip $ "1.J"
      aIntCom:= Split(DarItem(TAB_GENERAL,1,"58"+fClicod,"Grlids"),";")
      nINFact:= If(Len(aIntCom)>0 .and. Val(aIntCom[2])>0,Val(aIntCom[2]),0)
   EndIf

   CalcValues()
   CalcDetrac(.F.)

   If fFactin > 0
      GrabaIntCom()
   EndIf

   If If(cModotrt < 1,Recordadd(),Recordlock()) .and. (D_NOTAS)->( FileLock() )
      If cModotrt < 1
         Repl Facnum with fNotti3+fFacnum, Facfre With fFacfre
         Repl Factip With fFactip, Facprn With Chr(0)
         Repl Facsit With ACTIVO
      EndIf

      Repl Factse With Factot1+Factot2
      Repl Factig With fFactig, Factot With fFactot, Cannum With Str(nImpbas,8,2)
      Repl Facmnd WIth fFacmnd, Clicod With fClicod, Factin with fFactin
      Repl Clifac With fClicod, Facret With fFacret, Imgflg With Flag(Imgflg,cModotrt < 1)
      Repl Volnum with fVolnum, Factga With fFactga, Facnfa With fFacti3+fFacnfa
      Repl Facpdi With fFacpdi, Factvr With fFactvr, Facref_3 With fFacre1+fFacre2
      Repl Facbco With fFacmot, Tcavve With nCambio, Clicod_2 With fClicod
      Repl Sernum With fSernum, Conite With fConite, Factpm With fFactpm
      Repl Contrt With fContrt, Ssdcod With fSsdcod, Facrfl With fSerori

      Repl Factpg With fFactpg
      If !(&lNota)
         _Cl1cod_2:= DarIt3m(M_CLIENTES,1,Clicod_2,"Cliruc")
         fFacrig  := CalcRIGV(_Cl1cod_2,fFactot,fFacmnd,nCambio,fFacpdi)
         Repl Facrig With fFacrig

       *-fFacfpc:= If(fFactpg == "1",Date()+fClindp,Ctod(""))      // Deshabiltado por CTB (galvarez) 14/12/21
         fFacfpc:= If(fFactpg == "1",(Date()+fClindp)-1,Ctod(""))  // Indicado por CTB (galvarez)     14/12/21
      EndIf
      Repl Facfpc With fFacfpc

      If &lNota .and. !Empty(fFacfpc)
         Repl Facrig With fF4cr1g
      EndIf

      DbCommit()  ;  DbUnlock()
      (D_NOTAS)->( SaveDetFac(fNottip, fFacnum) )

   Endif
   DbUnlockAll()
Return

Procedure SaveDetFac(Nottip1, Notnum1)
   Local nCont := 99, lGraba

   Set Delete Off
   (cTempo)->( DbGotop() )
   EndSeek(Nottip1+Notnum1)
   While Nottip+Notnum == Nottip1+Notnum1 .And. !Bof()
      DbDelete()
      (D_NOTAS)->Imgflg := Flag(Imgflg,.F.)
      (D_NOTAS)->Notlin := Str(nCont--, 2)
      DbSkip(-1)
   Enddo
   DbSeek(Nottip1+Notnum1)
   For nCont := 1 To MAX_LINS+If(Nottip1 $ "J.N.V",NEW_LINES,If(Nottip1 == "1",6,0))
      lGraba := !(cTempo)->( Empty(Notdet) .And. Empty(Notsub) )
      If lGraba
         If Nottip1+Notnum1 == Nottip+Notnum  // Si estamos sobre la nota
            DbRecall()                        // Recuperamos
            Replace Imgflg With Flag(Imgflg,.F.)
         Else
            DbAppend()                        // Creamos
            Replace Nottip With Nottip1
            Replace Notnum With Notnum1, Imgflg With Flag(Imgflg)
         Endif
         (D_NOTAS)->Notlin := Str( (cTempo)->(Recno()), 2 )
         (D_NOTAS)->Notdet := (cTempo)->Notdet
         (D_NOTAS)->Notsub := (cTempo)->Notsub
         (D_NOTAS)->Notrub := (cTempo)->Notrub
         (D_NOTAS)->Goptpo := (cTempo)->Goptpo
         (D_NOTAS)->Osfxml := (cTempo)->Osfxml
         DbSkip()
      Endif
      (cTempo)->( DbSkip() )
   Next
   Set Delete On
   DbCommit()  ;  DbUnlock()

Return

Procedure ReadDetFac(cBusca)
   Local nSele:= Sele()
   Local nCont, nGoto, lIntCom:= .F.

   __DbZap()
   For nCont := 1 To MAX_LINS+If(&cCondiXML,NEW_LINES,If(fNottip == "1",6,0))
      DbAppend()
   Next

   If cModoTrt < 1
      DbGotop()
      For i:= 1 To Len(aLine)
          Repl Notdet With aLine[i]
          Repl Goptpo With "G"
          DbCommit(); DbSkip()
      Next
   EndIf

   cCondi:= ".T."
   If cModoTrt < 2 .and. fFactin > 0
      Factot1:= 0; cCondi := "Notrub <> 'IC'"; lIntCom:= .T.
   EndIf

   Select(D_NOTAS)
   DbSeek(cBusca)
   While Nottip+Notnum == cBusca .and. !eof()
      If &cCondi
         nGoto:= Val(Notlin)
         Factot1+= If(lIntCom,Notsub,0)
         (cTempo)->(DbGoto(nGoto))
         (cTempo)->Notdet:= Notdet
         (cTempo)->Notsub:= Notsub
         (cTempo)->Notrub:= Notrub
         (cTempo)->Goptpo:= Goptpo
         (cTempo)->Osfxml:= Osfxml
      EndIf
      DbSkip()
   Enddo
   Select(nSele)

Return

Function FacItems(nModa, nPos)
   Local nTec := LastKey(), nReturn := 1, uTempo, nOp:= 0

   If nModa == 0
      If nPos == 1
         Keyboard Chr(ARROW_RIG)
      Endif
   ElseIf nTec == F9 .and. &lNota
      CargaItems(fFacti3+fFacnfa)
   ElseIf nTec == 271 .and. cModoTrt < 2
      cQuestion:= "¨ "+If(lGasto_ADM,"Des","")+"Habilitar Gastos Adm ?"; nOp:= 0
      While !(nOp > 0)
         nOp:= MultiBox(cQuestion, " Confirme ",{ " No ", " Si "}, C_TABLA)
      End
      If nOp > 1
         lGasto_ADM:= !lGasto_ADM
         CalcValues()
         CalcDetrac(.F.)
         ViewTotal()
      EndIf
      Keyb Chr(19)
   Elseif nTec > 31 .and. Empty(Goptpo)   // Se tipeo algo
      Keyboard Chr(ENTER)+Chr(nTec)
   Elseif nTec == DEL   .And. cModoTrt > 1
      ShowTecla({"Esc"}, {"Salir"})
      nOp:= 0
      While nOp <= 0+If(fNottip == "J",1,0)
         nOp:= MultiBox("¨ "+cDocdes+" "+fNottip+fFacnum +" ?", " Confirme ",;
               { " Anular ", " Transferir "," Seguir "}, C_TABLA,3)
      End

    *-If (nOp:= MultiBox("¨ "+cDocdes+" "+fNottip+fFacnum +" ?", " Confirme ",;
    *-          { " Anular ", " Transferir "," Seguir "}, C_TABLA,3)) > 0

         If Str(nOp,1) $ "1.2" .and. DelFacOtr(fNottip+fFacnum)
            llSigue:= .T.
            If Str(nOp,1) == "2" .and. fNotti2 $ DOC_CTB  // Transferir
               fNotti2:= DarItem(TAB_GENERAL,1,"BQ"+CKEY+fNotti2,"SubS(Grlicd,3,1)")
               fNottip:= DarItem(TAB_GENERAL,1,"BR"+fNotti2,"SubS(Grlicd,2,1)")
               fFactip:= DarItem(TAB_GENERAL,1,"A1"+fNottip,"SubS(Grlicd,2,1)")
               fNotti2:= SubS((TAB_GENERAL)->Grlicd,3,1)
               fNotti3:= SubS((TAB_GENERAL)->Grlicd,4,1)
             *-llSigue:= Validate(M_FACTURAS,2,fNotti3,"Facfre")
               llSigue:= Val1date(fNotti3)
            EndIf

            If llSigue
               lElimina:= .T.
               If fNottip <> "J" .and. (M_FACTURAS)->(RecordLock())
                  Repl (M_FACTURAS)->Facsit With INACTIVO
                  Repl (M_FACTURAS)->Imgflg With Flag((M_FACTURAS)->Imgflg,.F.)
                  (M_FACTURAS)->(DbCommit()); (M_FACTURAS)->(DbUnlock())
               Endif
               If nOp == 2  // Transferir
                  @05,01 Say PadC(" Editar documento ",77,'Ä') Color C_INTENSO
                  cModotrt:= 0
                  fFacfre:= Date()
                  fFacnum:= SubS(GenCodigo(fNotti2),2)
                  nCambio:= DarItem(T_CAMBIO, 1, fFacfre, "Tcavve")
                  (M_FACTURAS)->(SaveFacOtr())
                  cModotrt:= 1

                  @06,12 Say fNottip Color "I"
                  @06,68 Say fFacfre Color "I"
                  @07,12 Say fFacnum Color "I"
                  @20,09 Say Trans(nCambio,"99.999") Color C_Intenso
                  Multibox("Se genero el documento "+fNottip+fFacnum," Aviso ",,C_TABLA)
               EndIf
               nReturn := 0
            EndIf
         EndIf
    *-EndIf
      Keyb Chr(19)
      ShowTecla()
   ElseIf nTec == F6 .and. cModoTrt < 1 .and. !(&lNota)
      nReturn:= CopiaDesde()
   Elseif nTec == F7    .And. cModoTrt > 1
      ShowTecla({"Esc"}, {"Salir"})
      ccMsj:= "Imprimir "; lSigue:= .T.

      If &cCondiXML
         ccMsj := "Generar "
         lSigue:= VerifyDocXML(fNottip+fFacnum,@fSntcod,"A")
      EndIf

      If lSigue .and. MultiBox(ccMsj+cDocdes+" "+fNottip+fFacnum, " Confirme ",;
         { " Si ", " No "}, C_Tabla) == 1
         Fa1FPrn()
      EndIf
      ShowTecla()
   Elseif nTec == ENTER .And. cModoTrt < 2 .and. Empty(Goptpo)
      uTempo := FieldGet(nPos-1)
      If nPos == 2
         @Row(),Col() Get uTempo Pict "@!"
      ElseIf nPos == 3 .and. (fNottip+fFacmot <> "N03" .and. fNottip+fFacmot <> "N13")
       *-@Row(),Col() Get uTempo Valid uTempo >= 0.00
       *-PutTempo(@uTempo,"Notrub")
         PutTempo(@uTempo,"Notrub",_nCTN)       // 11.04.23
      ElseIf nPos == 4 .and. !lNoRUC
         @Row(),Col() Get uTempo In Osfrub When Notsub > 0 ;
                      Valid (Existe(T_RUBROS,1,uTempo) .and. If(uTempo $ ccRubtsr,!Empty(fSerori),.T.) ) .Or. LastKey() == ARROW_UPP
      Endif
      ShowTecla({"Esc"},{"Salir "})
      ReadExit(.T.)  ;  SetCursor(1)
      Read
      ReadExit(.F.)  ;  SetCursor(0)
      ShowTecla()
      If LastKey() # ESC
         If nPos == 3
            Factot1:= (Factot1-Notsub)+uTempo
            CalcValues()
            If !(nRound(Max(fFactot,CmbValue(fFactvr,fFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,fFacmnd),12,2))
               fFacpdi:= 0; fSsdcod:= Spac( 3)
            EndIf
          *-CalcDetrac(.F.)
          *-ViewTotal()
         ElseIf nPos == 4 .and. !Empty(Osfxml)
            aTTmp:= Split(Osfxml,";")
            Repl Osfxml With aTTmp[1]+";"+aTTmp[2]+";ZZ"
            DbCommit()
         EndIf

         FieldPut( nPos-1, uTempo )
         CalcDetrac(.F.)
         ViewTotal()

         If LastKey() == ARROW_UPP .Or. LastKey() == ARROW_DOW
            Keyboard Chr( LastKey() )
         Elseif !Empty(uTempo)
            If nPos == 3
               If lNoRuc
                  Keyboard Chr(ARROW_DOW) + Chr(K_CTRL_HOME)
               Else
                  Keyboard Chr(ARROW_RIG) + Chr(ENTER)
               EndIf
            ElseIf nPos = 4
               Keyboard Chr(ARROW_DOW) + Chr(K_CTRL_HOME)
            Else
               Keyboard Chr(ARROW_RIG)
            Endif
         Endif
      Endif
   Elseif nTec == ESC
      nReturn := 0
   Endif

Return (nReturn)

Procedure DelFacOtr(fFacnum,lTa1f)
   Local lContinua:= .T., cCondi

   lTa1f := If(lTa1f == NIL,.T.,lTa1f)
   cCondi:= If(lTa1f,"fNottip == 'J'",".T.")

   If fFactic > 0
      Error("Documento "+fFacnum+" esta cancelada "+;
            "parcial o totalmente, Verifique"); lContinua:= .F.
   ElseIf !Empty(fCccnum)
      Multibox("Documento "+fFacnum+" esta asociada "+;
               "a carta # "+fCccnum," Aviso",,C_TABLA); lContinua:= .F.
   ElseIf !Empty(fCccfrc)
      Multibox("Documento "+fFacnum+" tiene fecha de "+;
               "recepcion "+Dtoc(fCccfrc)," Aviso",,C_TABLA); lContinua:= .F.
   ElseIf &cCondiXML
      If &cCondi                                 // Factura
         If !ChkStatusCPE(fFacnum,fSntcod)
            lContinua:= .F.
       *-ElseIf allTrim(fSntcod) == "0" .and. !ChkNCxAnula(M_FACTURAS,9,fFacnum,"allTrim(Facnfa)","Facsit+Factip == '1C' .and. Facbco $ '01.02'")
         ElseIf allTrim(fSntcod) == "0" .and. !ChkNCxAnula(M_FACTURAS,9,fFacnum,"allTrim(Facnfa)","Facsit+Factip == '1C'")
            Error("CPE "+fFacnum+" no tiene nota de credito asociada, verifique"); lContinua:= .F.
         EndIf
      Else
         Error("CPE "+fFacnum+" no puede anularse, verifique"); lContinua:= .F.
      EndIf
   EndIf

Return(lContinua)

*-Function OkRubro(uTempo)
*-  If Notsub > 0
*-     uTempo:= "01"
*-  EndIf
*-Return(.T.)


*-------------------------------------------------------------------*
*                   Imprimir Factura Otros                          *
*-------------------------------------------------------------------*
Procedure Fa1FPrn()
   Local nLinea, cTotal, cFile := FileTmp("TXT"), nArea:= Select(), nReg,I,J
   Local cBuscar:= If(fNottip <> "1",fNottip,"0")+fFacnum, lSHW, cTipo, ffAuxret

   DbSelect(M_FACTURAS,2)
   DbSeek(cBuscar)

   cCabeXML:= cDetaXML:= cRefeXML:= ""; cDetaErr:= ""; nnSumTvr:= 0
   cMoned := If(fFacmnd = 'S', 'S/  ', 'US$ ')
   cFracc := Right(Str(fFactot), 2)
   cTotal := Alltrim( NumToChar( Int(fFactot) ) )
   cTotal := Upper(cTotal) + " y " +cFracc+ "/100 " +;
             If(fFacmnd = 'S', "SOLES       ", "DOLARES AMERICANOS")

   cDocser:= ""; cIDFE:= ""
   cID:= DarItem(TAB_GENERAL,1,"99"+fNottip,"SubS(Grlicd,2,1)")
   FmtSerie(T_DOCUMENTOS,cID,@cDocser,@cIDFE)

 *-cDocser:= PadL(DarItem(T_DOCUMENTOS,1,cID,"Docser"),3,"0")
 *-aIDFE:= Split((T_DOCUMENTOS)->Docdes,";")
 *-cIDFE:= allTrim(aIDFE[2])

   ffClitdc:= GetClitdc(M_CLIENTES,1,fClicod,"Clitdc")

   * ---------------------
   * -- Cambio

   Print_On(cFile)
   If fNottip == "C"  // Doc. Cobranza
      ?? Chr(ESC)+Chr(67)+Chr(33)
      ?? Chr(ESC)+"3"+Chr(45)
      ?
      ?? Chr(ESC)+"3"+Chr(36)
      ?; ?; ?; ?

      If Asc(Facprn) < 1
         ?
      Else
         ?  Spac(64)+TypeLet(L_NEGRITA)+"(REIMPRESION)"+;
                     TypeLet(L_NEGRITA,.F.)
      EndIf

      ?  Spac( 7)+PadR(fAuxdes,40," ")
      ?? Spac(20)+TypeLet(L_NEGRITA)+fNottip+fFacnum+;
                   TypeLet(L_NEGRITA,.F.)
      ?  Spac( 7)+PadR(fAuxdir,40," ")
      ?? Chr(ESC)+"3"+Chr(45)
      ?  Spac( 5)+fAuxruc+Spac(42)+PadL(Day(fFacfre),2,"0")+Spac( 3)+;
         PadR(Mes(Month(fFacfre)),12)+Spac( 2)+Str(Year(fFacfre),4)
      ?? Chr(ESC)+"3"+Chr(36)
      ?; ?

      Select(cTempo) ; nReg := Recno() ; J := 0
      DbGotop()
      While !Eof()
         ? Spac( 8)+ Notdet  ;  J ++
         If Notsub > 0
            ?? Space(25), Tran(Notsub, "9,999,999.99")
            If Notrub = '02'
               ?? " *"
            EndIf
         Endif
         DbSkip()
      Enddo

      For I:=1 To 15-J
         ?
      Next
      ?? Chr(ESC)+"3"+Chr(18)
      ?
      ?? Chr(ESC)+"3"+Chr(36)
      ? Spac( 8)+ MemoLine(cTotal,40,1) +Space(15)+;
                  If(fFactot>0, cMoned + Tran(fFactot, '999,999,999.99'), "")
      ? Spac( 8)+ MemoLine(cTotal,40,2)
      ? Spac( 8)+ MemoLine(cTotal,40,3)
   ElseIf !(&lNota)
      ?? Chr(ESC) + Chr(67) + Chr(42+If(fNottip == "1",2,0))
      ?? TypeLet(L_12_CPP)

      If fNottip $ "1.J"
         ? Space(37)+TypeLet(L_CONDENSADO)+fClicod+TypeLet(L_CONDENSADO,.F.)
         ?; ?
         ?  Space(4) + TypeLet(L_NEGRITA,.T.) + cIDFE+cDocser+"-"+fFacnum +TypeLet(L_NEGRITA,.F.)
         ?; ?; ?; ?
         ?? Chr(27) + "3" + Chr(27)
         ?
         ?? Chr(27) + "3" + Chr(36)

         ? Space(7)
         ?? PadR(fAuxdes,33," ") +Space( 9)+ fAuxruc
         ?? Space(8) + Padl(Day(fFacfre),2,"0") +'   '+;
            PadR(Mes(fFacfre),9) +Space(9)+ Trans(Year(fFacfre),"9,999")
         ?
         ?  Spac(7)
         ?? fAuxdir; ?
         ?? Chr(27) + "3" + Chr(63)
         ?
         ?? Chr(27) + "3" + Chr(36)

         If &cCondiXML
            cCabeXML+= "1"+cSep+Dtos(fFacfre)+cSep+"01"+cSep+cIDFE+cDocser+"-"+fFacnum+cSep
            cCabeXML+= ffClitdc+"-"+allTrim(fAuxruc)+cSep+allTrim(fAuxdes)+cSep
            ConcatRefeXML(@cRefeXML,fClicod)
         EndIf
      Else
         ?; ?
         ?  Space(53)+TypeLet(L_NEGRITA,.T.)+TypeLet(L_DOBLE_ANCHO,.T.)+TypeLet(L_DOBLE_ANCHO,.T.)+cRucTal+TypeLet(L_NEGRITA,.F.)+TypeLet(L_DOBLE_ANCHO,.F.)
         ?? Chr(27) + "3" + Chr(18)
         ?
         ?? Chr(27) + "3" + Chr(36)
         ? Space(4) + TypeLet(L_NEGRITA,.T.)+cIDFE+cDocser+"-"+fFacnum+TypeLet(L_NEGRITA,.F.)
       *-?; ?; ?; ?
         ?; ?; ?
         ?  TypeLet(L_12_CPP)+Typelet(L_CONDENSADO)+Typelet(L_NEGRITA)+"Dir Clt: "
         ?? Typelet(L_NEGRITA,.F.)+fAuxdir+Typelet(L_CONDENSADO,.F.)+TypeLet(L_10_CPP)

         ? Space(8) + Left(fAuxdes,30) +Space(4)+ fAuxruc +Space(6) +;
           Padl( Day(fFacfre), 2, "0" ) +"   "+;
           PadR(Mes(fFacfre),9) +Space(6)+ Trans(Year(fFacfre),"9,999")

         ?; ?; ?
         ?
         ?; ?; ?; ?; ?

       *-cPago = If(fClicod $ FRM_PAGO[1],"A "+FRM_PAGO[2]+"("+Alltrim(NumToChar(Val(FRM_PAGO[2])))+") DIAS","CONTRA-ENTREGA")
       *-? Spac(50)+TypeLet(L_CONDENSADO)+"Condicion de Pago: "+cPago+TypeLet(L_CONDENSADO,.F.)
         ?

         ?
         ?? Chr(27) + "3" + Chr(63)
         ?
         ?? Chr(27) + "3" + Chr(36)
      EndIf

      If &cCondiXML
         nnRecno:= ChkLineClear()
      EndIf

      nTotIgv:= 0
      Select(cTempo) ; nReg := Recno() ; J := 0
      DbGotop()
      While !Eof() .and. If(&cCondiXML,Str(Recno(),2) <= Str(nnRecno,2),.T.)
         ? Spac( 4)+ Notdet  ;  J ++
         If Notsub > 0
            ?? Space(14), Tran(Notsub, "9,999,999.99")
            If &cCondiXML
               aaAuxxml:= Split(Osfxml,";")
               cDetaXML+= allTrim(Notdet)+cSep
               cDetaXML+= allTrim(Str(Notsub,12,2))+cSep
               cDetaXML+= Calc1gv(fFactig,Notsub,@nTotIgv,Osfxml)+cSep
               cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,Notrub,"Unspsc"),allTrim(Notdet))+cSep
               cDetaXML+= PutTvr(Val(aaAuxxml[1]),Notrub,@nnSumTvr)+CRLF
            EndIf
         Else
            If &cCondiXML
               cDetaXML+= allTrim(Notdet)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
            EndIf
         Endif
         DbSkip()
      Enddo

      If !(&cCondiXML)
         For I:=1 To If(fNottip == "1",18,12)-J
            ?
         Next
      EndIf

      If fFactga > 0
         ? Spac( 4)+PadR(Glosa_GAdm,62)+Spac(15)+Tran(fFactga, "@R 9,999,999.99")
         If &cCondiXML
            cDetaXML+= allTrim(Glosa_GAdm)+cSep
            cDetaXML+= allTrim(Str(fFactga,12,2))+cSep
            cDetaXML+= Calc1gv(fFactig,fFactga,@nTotIgv)+cSep
            cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,RUB_GTOADM,"Unspsc"),allTrim(Glosa_GAdm))+cSep
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
      Else
         ?
         If &cCondiXML
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
      EndIf

      If fFactvr > 0
         _Glosa:= "V.REF S/ : "+allTrim(Tran(fFactvr,"@R 999,999.99"))+"  "
       *-? Spac( 4)+_Glosa
       *-If &cCondiXML
       *-   cDetaXML+= allTrim(_Glosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
       *-EndIf
         ConcatRefeXML(@cRefeXML,_Glosa,"||")
      Else
         ?
      EndIf

      If fFacpdi > 0
         _Glosa:= "SPOT: "+allTrim(Str(fFacpdi,6,2))+"%"
         If fFacret > 0
          *-_Glosa+= Spac(2)+If(fFacmnd == "S","S/ ","US$ ")+allTrim(Tran(fFacret,'@R 999,999.99'))
            If fFacmnd == "S"
               _Glosa+= Spac(2)+"S/ "+allTrim(Str(nRound(fFacret,12,0),12,0))
            Else
               _Glosa+= Spac(2)+"S/ "+allTrim(Str(nRound(fFacret*nCambio,12,0),12,0))
               _Glosa+= Spac(2)+"T.C : "+Tran(nCambio,'@R 9.999')
            EndIf
         EndIf
       *-If fFacmnd <> "S"
       *- *-_Glosa+= " ("+allTrim(Str(nRound(fFacret*nCambio,12,2),12,2))+")"
       *-   _Glosa+= " ( S/ "+allTrim(Str(nRound(fFacret*nCambio,12,0),12,0))+" )"
       *-   _Glosa+= Spac( 2)+"T.C : "+Tran(nCambio,'@R 9.999')
       *-EndIf
       *-? Spac( 4)+_Glosa
       *-If &cCondiXML
       *-   cDetaXML+= allTrim(_Glosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
       *-EndIf
         ConcatRefeXML(@cRefeXML,_Glosa,If(fFactvr > 0,,"||"))
         ConcatRefeXML(@cRefeXML,GLOSA_SPOT,"||")
         ConcatRefeXML(@cRefeXML,"CTA.BN: "+CTABN)
      Else
         ?
      EndIf

      If &cCondiXML
         cCabeXML+= allTrim(Str(fFactot-fFactig,12,2))+cSep
         cCabeXML+= allTrim(Str(fFactig,12,2))+cSep
         cCabeXML+= allTrim(Str(fFactot,12,2))+cSep
         cCabeXML+= If(fFacmnd == "D", "USD","PEN")+cSep
         cCabeXML+= allTrim(cTotal)+cSep
         If fFacpdi > 0
            cCabeXML+= allTrim(Str(fFacpdi, 6,2))+cSep
            ffAuxret:= fFacret
            If fFacmnd <> "S"
               ffAuxret:= nRound(fFacret*nCambio,12,2)
            EndIf
            cCabeXML+= allTrim(Str(ffAuxret,12,2))+cSep
         Else
            cCabeXML+= cSep+cSep
         EndIf
         cCabeXML+= If(fFactvr > 0,allTrim(Str(fFactvr,12,2)),"")+cSep
         cCabeXML+= cSep+cSep+allTrim(fAuxcor)+cSep
         cCabeXML+= allTrim(fAuxdir)+cSep
         cCabeXML+= If(fFacret > 0,If(fFactvr > 0,"1004","1001"),"0101")+cSep
         cCabeXML+= If(fFacmnd <> "S",Str(nCambio,5,3),"")+cSep
       *-cCabeXML+= allTrim(fSsdcod)+CRLF
         cCabeXML+= allTrim(fSsdcod)+cSep
         cCabeXML+= DarItem(TAB_GENERAL,1,"SQ"+fFactpg,"allTrim(Grlids)")+cSep
         cCabeXML+= If(!Empty(fFacfpc),Dtos(fFacfpc),"")+cSep
         cCabeXML+= If(fFacrig > 0,allTrim(Str(fFacrig,12,2)),"")+cSep
         cCabeXML+= If(fFacrig > 0,allTrim(Str(PRET_IGV,7,2)),"")+cSep
       *-cCabeXML+= If(!Empty(fFacfpc),allTrim(Str(fFactot-(fFacret+fFacrig),12,2)),"")+CRLF

         __ImpNET:= fFactot-(fFacret+fFacrig)
         cCabeXML+= If(!Empty(fFacfpc),allTrim(Str(__ImpNET,12,2)),"")+CRLF

         If !Empty(fFacfpc)
            ConcatRefeXML(@cRefeXML,"FORMA DE PAGO: CREDITO - VENCIMIENTO: "+Dtoc(fFacfpc)+" - CUOTA: "+If(fFacmnd == "S","S/ ","US$ ")+allTrim(Tran(__ImpNET,"@R 999,999.99")),If(fFacpdi > 0,"||",))
            ConcatRefeXML(@cRefeXML,GLOSA_TASAS)
         EndIf
      EndIf

    *-If fFactvr > 0
    *-   _Glosa:= "V.REF S/ : "+allTrim(Tran(fFactvr,"@R 999,999.99"))
    *-   ? Spac( 4)+_Glosa
    *-   If &cCondiXML
    *-      cDetaXML+= allTrim(_Glosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
    *-   EndIf
    *-Else
    *-   ?
    *-EndIf

      ?? Chr(27) + "3" + Chr(33)
      ?
      ?? Chr(27) + "3" + Chr(36)

      ? Spac( 6)+ MemoLine(cTotal,40,1) +Space(11)
      ?? Str(IMP_IGV*100,2)+"%"+Space(15)
      ?? If(fFactig>0, cMoned + Tran(fFactig, '999,999,999.99'), "")

      ?? Chr(27) + "3" + Chr(18)
      ?
      ?? Chr(27) + "3" + Chr(36)
      ? Spac( 6)+ MemoLine(cTotal,40,2) +Space(29)+ cMoned + Tran(fFactot, '999,999,999.99')
      ?
      ? Spac( 6)+ MemoLine(cTotal,40,3)
      ?? TypeLet(L_10_CPP)
   Else
      ?? Chr(ESC) + Chr(67) + Chr(33)

      ?; ?
    *-? Spac(35)+"T/C: "+Tran(nCambio, '999.999')  // 17/03/10
      ?? Chr(27) + "3" + Chr(45)
      ?
      ?? Chr(27) + "3" + Chr(36)
      ? Spac(35)+TypeLet(L_NEGRITA,.T.)+cIDFE+cDocser+"-"+fFacnum+TypeLet(L_NEGRITA,.F.)
      ? Spac(10)+Left(fAuxdes,40); ?

      ?? TypeLet(L_12_CPP)
      ? Spac(10)+Memoline(fAuxdir,45,1)
      ? Spac(10)+Memoline(fAuxdir,45,2)
      ?? TypeLet(L_10_CPP)

      ? Spac( 8)+fAuxruc+Spac(36)+Padl(Day(fFacfre),2,"0")+Spac( 4)+Left(Mes(fFacfre),9)+Spac( 7)+Tran(Year(fFacfre),"9,999")
      ?; ?; ?

      If &cCondiXML
         cCabeXML+= "1"+cSep+Dtos(fFacfre)+cSep+fFacmot+cSep+cIDFE+cDocser+"-"+fFacnum+cSep
         cCabeXML+= ffClitdc+"-"+allTrim(fAuxruc)+cSep+allTrim(fAuxdes)+cSep
         ConcatRefeXML(@cRefeXML,fClicod)
      EndIf

      If &cCondiXML
         nnRecno:= ChkLineClear()
      EndIf

      nTotIgv:= 0
      Select(cTempo) ; nReg := Recno() ; J := 0
      DbGotop()
      While !Eof() .and. If(&cCondiXML,Str(Recno(),2) <= Str(nnRecno,2),.T.)
         ? '   '+ Notdet  ;  J ++
         If Notsub > 0
            If &cCondiXML
               cDetaXML+= allTrim(Notdet)+cSep
               cDetaXML+= allTrim(Str(Notsub,12,2))+cSep
               cDetaXML+= Calc1gv(fFactig,Notsub,@nTotIgv,Osfxml)+cSep
               cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,Notrub,"Unspsc"),allTrim(Notdet))+cSep
               cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
            EndIf
            ?? Space(29), Tran(Notsub, "999,999.99")
         Else
            If &cCondiXML
               If fNottip == "N" .and. fFacmot $ "03.13" .and. Existe(T_RUBROS,1,Notrub)
                  cDetaXML+= "<VALUE>"
               EndIf
               cDetaXML+= allTrim(Notdet)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
            EndIf
         Endif
         DbSkip()
      Enddo

      If !(&cCondiXML)
         For I:=1 To 10-J
            ?
         Next
      EndIf

      If fFactga > 0
         ? Spac( 8)+Glosa_GAdm+Spac(22)+Tran(fFactga, "@R 9,999,999.99")
         If &cCondiXML
            cDetaXML+= allTrim(Glosa_GAdm)+cSep
            cDetaXML+= allTrim(Str(fFactga,12,2))+cSep
            cDetaXML+= Calc1gv(fFactig,fFactga,@nTotIgv)+cSep
            cDetaXML+= VerUNSPSC(@cDetaErr,GetUNSPSC(T_RUBROS,1,RUB_GTOADM,"Unspsc"),allTrim(Glosa_GAdm))+cSep
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
      Else
         ?
         If &cCondiXML
            cDetaXML+= cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
      EndIf

      If &cCondiXML
         cCabeXML+= allTrim(Str(fFactot-fFactig,12,2))+cSep
         cCabeXML+= allTrim(Str(fFactig,12,2))+cSep
         cCabeXML+= allTrim(Str(fFactot,12,2))+cSep
         cCabeXML+= If(fFacmnd == "D", "USD","PEN")+cSep
         cCabeXML+= allTrim(cTotal)+cSep
         If fFacpdi > 0
            cCabeXML+= allTrim(Str(fFacpdi, 6,2))+cSep
            ffAuxret:= fFacret
            If fFacmnd <> "S"
               ffAuxret:= nRound(fFacret*nCambio,12,2)
            EndIf
            cCabeXML+= allTrim(Str(ffAuxret,12,2))+cSep
         Else
            cCabeXML+= cSep+cSep
         EndIf
         cCabeXML+= If(fFactvr > 0,allTrim(Str(fFactvr,12,2)),"")+cSep

         cDocser:= ""; cIDFE:= ""
         cID:= DarItem(TAB_GENERAL,1,"99"+fFacti3,"SubS(Grlicd,2,1)")
         FmtSerie(T_DOCUMENTOS,cID,@cDocser,@cIDFE)

         cCabeXML+= "01-"+cIDFE+cDocser+"-"+fFacnfa+cSep
         cCabeXML+= FmtMotivo(fFacre1,fFacre2)+cSep+allTrim(fAuxcor)+cSep
         cCabeXML+= allTrim(fAuxdir)+cSep
       *-cCabeXML+= cSep+If(TRF_MND <> "S",Str(nCambio,5,3),"")+cSep
         cCabeXML+= cSep+If(fFacmnd <> "S",Str(nCambio,5,3),"")+cSep
       *-cCabeXML+= allTrim(fSsdcod)+CRLF
         cCabeXML+= allTrim(fSsdcod)+cSep
         cCabeXML+= DarItem(TAB_GENERAL,1,"SQ"+fFactpg,"allTrim(Grlids)")+cSep
         cCabeXML+= If(!Empty(fFacfpc),Dtos(fFacfpc),"")+cSep+""+cSep+""+cSep
       *-cCabeXML+= If(fFacrig > 0,allTrim(Str(fFacrig,12,2)),"")+cSep
       *-cCabeXML+= If(fFacrig > 0,allTrim(Str(PRET_IGV,7,2)),"")+cSep
       *-cCabeXML+= If(!Empty(fFacfpc),allTrim(Str(fFactot-(fFacret+fFacrig),12,2)),"")+CRLF
         cCabeXML+= If(!Empty(fFacfpc),allTrim(Str(fF4cr1g,12,2)),"")+CRLF

         If !Empty(fFacfpc)
            ConcatRefeXML(@cRefeXML,"FORMA DE PAGO: CREDITO - VENCIMIENTO: "+Dtoc(fFacfpc))
         EndIf
      EndIf

      If fFactvr > 0
         _Glosa:= "V.REF S/ : "+allTrim(Tran(fFactvr,"@R 999,999.99"))
         ? Spac( 8)+_Glosa
         If &cCondiXML
            cDetaXML+= allTrim(_Glosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
      Else
         ?
      EndIf

      ?? Chr(27) + "3" + Chr( 9)
      If fFacpdi > 0
         _Glosa:= "SPOT: "+allTrim(Str(fFacpdi,6,2))+"%"
         If fFacret > 0
            _Glosa+= Spac(2)+If(fFacmnd == "S","S/ ","US$ ")+allTrim(Tran(fFacret,'@R 999,999.99'))
         EndIf
         If fFacmnd <> "S"
            _Glosa+= " ("+allTrim(Str(nRound(fFacret*nCambio,12,2),12,2))+")"
            _Glosa+= Spac( 2)+"T.C : "+Tran(nCambio,'@R 9.999')
         EndIf
         ? Spac( 8)+_Glosa
         If &cCondiXML
            cDetaXML+= allTrim(_Glosa)+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+cSep+CRLF
         EndIf
         ConcatRefeXML(@cRefeXML,GLOSA_SPOT)
         ConcatRefeXML(@cRefeXML,"CTA.BN: "+CTABN)
      Else
         ?
      EndIf
      ?? Chr(27) + "3" + Chr(36)
      ?
      ? Spac( 8)+MemoLine(cTotal,40,1) +Space( 3)
      ?? Str(IMP_IGV*100,2)+"%"+Space( 6)
      ?? If(fFactig>0, cMoned + Tran(fFactig, '999,999,999.99'), "")

      ? Spac( 8)+MemoLine(cTotal,40,2)
      ? Spac(60)+cMoned + Tran(fFactot, '999,999,999.99')
   EndIf

   Eject
   ?? Chr(ESC) + "@"    ;  Print_Off()

   lCreaXML:= .F.
   If &cCondiXML
      lSHW:= allTrim(fSntcod) == "0"
      If ChkTvr() .and. ChkDetaErr(cDetaErr) .and. ChkTextXML(cCabeXML,cDetaXML,cSep) .and. TienEmail(fAuxcor) .and.;
         If(!lSHW,Mult1box("Este CPE sera emviado a :"+allTrim(fAuxcor)," Confirme ",{" No "," Si "},C_TABLA) > 1,.T.)
         lCreaXML:= CreaTextCPE("D",fNottip,cCabeXML,cDetaXML,cRefeXML,lSHW)
      EndIf
   Else
      If Upper(DIS_SAL) <> "TXT"
         PrintFile(cFile, 1)  ;  Ferase(cFile)
      EndIf
   EndIf

   DbGoto( nReg )
   Select(M_FACTURAS)
   If RecordLock() .and.;
      (!(&cCondiXML) .Or. (&cCondiXML .and. lCreaXML))
      Repl Facprn With Chr(Asc(Facprn)+1)
      Repl Imgflg With Flag(Imgflg,.F.)
      DbUnlock() ; DbCommit()
   EndIf
   Select( nArea )

   cModotrt:= If(cModotrt < 2, 2,cModotrt)
Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CopiaDesde()
   Local Getlist:= {}, nSele:= Select(), nLon:= 7
   Local cGlosa := DarItem(TAB_GENERAL,1,'55'+cKEY+fNottip,"Alltrim(Grlids)")+" "
   Local dFacnum:= Space(nLon), cCondi, cBusca

   (M_FACTURAS )->(DbSetFilter({|| !(Factip $ "A.F.G.T.Z") .and. Facsit <> "0" }))

   Window(10,21,15,55," Copiar Desde ")
   Showtecla({"Esc"},{"Salir"})

   @12,23 Say "Tipo   ¯" Get fNottip In Facti2 Key "55"+cKEY Ret SubS(Grlicd,2,1) Show 12 When .F.
   @13,23 Say "Numero ¯" Get dFacnum Pict "@!" Valid Existe(M_FACTURAS,2,fNottip+PadL(Val(dFacnum),nLon,'0'))
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC .and. Multibox("¨ Copiar contenido de "+cGlosa+fNottip+PadL(Val(dFacnum),nLon,'0')+" hacia "+cGlosa+fNottip+fFacnum+" ?",;
                                     " Confirme ",{" Si "," No "},C_TABLA) == 1

      Select(cTempo)
      __DbZap()
      For nCont := 1 To MAX_LINS+If(&cCondiXML,NEW_LINES,If(fNottip == "1",6,0))
         DbAppend()
      Next

      DbGotop()
      For i:= 1 To Len(aLine)
          Repl Notdet With aLine[i]
          Repl Goptpo With "G"
          DbCommit(); DbSkip()
      Next

      dFacnum:= PadL(Val(dFacnum),nLon,"0")
      cBusca := If(fNottip <> "1",fNottip,"0")+dFacnum

      fFactin:= DarItem(M_FACTURAS,2,cBusca,"Factin")
      fFactvr:= (M_FACTURAS)->Factvr
      fFacpdi:= (M_FACTURAS)->Facpdi
      fSsdcod:= (M_FACTURAS)->Ssdcod
      fFactot:= Factot1:= Factot2:= fFacret:= fFactga:= fFactig:= 0

      cCondi:= ".T."
      If fFactin > 0
         cCondi := "Notrub <> 'IC'"
      EndIf

      Select(D_NOTAS)
      DbSeek(cBusca)
      While Nottip+Notnum == cBusca .and. !eof()
         If &cCondi
            nGoto:= Val(Notlin)
            Factot1+= Notsub
            (cTempo)->(DbGoto(nGoto))
            If (cTempo)->Goptpo <> "G"
               (cTempo)->Notdet:= Notdet
               (cTempo)->Notsub:= Notsub
               (cTempo)->Notrub:= Notrub
               (cTempo)->Goptpo:= Goptpo
               (cTempo)->Osfxml:= Osfxml
            EndIf
         EndIf
         DbSkip()
      Enddo
      CalcValues()
      CalcDetrac(.F.)
      ViewTotal()
      Multibox(" Proceso concluido "," Aviso ",,C_TABLA)
   EndIf

   (M_FACTURAS)->( DbClearFilter() )

   Window(); Showtecla()
   Select(nSele)

Return(1)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GrabaIntCom()
   Local nSele:= Sele()

   Select(cTempo)
   DbGobottom()
   While !bof()
      If !Empty(Notdet) .Or. Notsub > 0
         DbSkip(); Exit
      EndIf
      DbSkip(-1)
   End
   Repl Notdet with Upper(aIntCom[1]), Notsub with fFactin
   Repl Notrub with "IC"
   DbCommit()
   Select(nSele)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure Chknum(cID,cBuscar,lVolnum)
   Local dFactot:= 0, lReturn:= .T.
   Local nLon:= 7, cCondi, nSele:= Sele()

   lVolnum:= If(lVolnum == NIL,.T.,lVolnum)
   cAlias := If(lVolnum,M_VOLANTES,M_FACTURAS)
   nIndic := If(lVolnum,1,2)

   aLine:= {}; nLon+= If(lVolnum,1,0)
   If !Empty(cBuscar)
      cBuscar:= cID+Padl(Val(cBuscar),nLon,"0")
      If Existe(cAlias,nIndic,cBuscar)
         If lVolnum
            fAuxnum:= DarItem2(M_TRATOS  ,3,cBuscar,"Sernum+Conite+Contrt")
            fSernum:= SubS(fAuxnum, 1,6)
            fConite:= SubS(fAuxnum, 7,3)
            fContrt:= SubS(fAuxnum,10)
            Agecod1:= Split(DarItem(M_VOLANTES,1,cBuscar,"Agecod+';'+Clicod"),";")
            aSer   := Split(DarItem2(M_SERVICIO,1,fSernum,"Dtoc(Serflg)+';'+Dtoc(Serfud)+';'+Sernma+';'+Sernav+';'+Serori"),";")
            Conhjo1:= Split(DarItem(M_CONOCIMIENTO,1,fSernum+fConite,"Conmdr+';'+Conhjo"),";")
            fTrfcod:= (M_CONOCIMIENTO)->Trfcod
            fClicga := DarItem(T2_TARIFAS,1,fTrfcod,"Clicga")
            fFactpm:= SumValue("Ingtpn"); fSerori:= aSer[5]
            Aeval(Getlist, { |x| x:Display()})
            ViewDesc()

            If fContrt == "FCL"                            // 11.04.23
               DbSelect(M_TARJAS,1)
               DbSeek(fSernum+fConite+fContrt)
               While fSernum+fConite+fContrt == Sernum+Conite+Contrt .and. !eof()
                  _nCTN+= 1; DbSkip()
               End
               Sele(nSele)
            EndIf

            aadd(aLine,"S:"+Tran(fSernum+fConite+fContrt,'@R 999999-999-!!!')+ " V:"+cBuscar+" ETA:"+aSer[1])
            aadd(aLine,"FUD:"+aSer[2]+" MF:"+aSer[3])
            aadd(aLine,"VAPOR:"+DarItem(TAB_GENERAL,1,"03"+aSer[4],"allTrim(Grlids)"))
            aadd(aLine,"AG:"+DarItem(T_AGENCIAS,1,Agecod1[1],"allTrim(Agedes)"))
            aadd(aLine,"CLIENTE:"+DarItem(M_CLIENTES,1,Agecod1[2],"allTrim(Clides)"))
            aadd(aLine,"BLM:"+allTrim(Conhjo1[1])+" BLH:"+allTrim(Conhjo1[2]))
         Else
            dFactot:= DarItem(cAlias,nIndic,cBuscar,"Factot")

            If fNottip+fFacmot == "N13"
               fFactpg:= (cAlias)->Factpg
               fFactpg:= If(!Empty(fFactpg),fFactpg,"0")
               fFacfpc:= (cAlias)->Facfpc; fAuxffe:= (cAlias)->Facfre
               fF4cr1g:= (cAlias)->Factot-((cAlias)->Facret+(cAlias)->Facrig)  // Importe neto
               fAuxfpc:= fFacfpc                                               // Fecha auxiliar de pago de cuota
            Else
             *-fFactpg:= " "; fFacfpc:= Ctod(''); fAuxffe:= Ctod('')
             *-fF4cr1g:= 0  ; fAuxfpc:= Ctod('')
               fAuxffe:= Ctod(''); fF4cr1g:= 0
            EndIf

            If (cAlias)->Factip <> "O" .and. !(&lNota)
               Error("Documento "+cBuscar+" no es del tipo otros, verifique")
               lReturn:= .F.
            ElseIf (cAlias)->Clicod <> fClicod .and. !(&lNota)
               Error("Documento "+cBuscar+" no pertenece al mismo cliente, verifique")
               lReturn:= .F.
            ElseIf (cAlias)->Facmnd <> fFacmnd .and. !(&lNota)
               Error("Documento "+cBuscar+" no corresponde a la moneda, verifique")
               lReturn:= .F.
            ElseIf &lNota .and. cID == "J" .and. !ChkStatusCPE(cBuscar,(cAlias)->Sntcod)
               lReturn:= .F.
          *-ElseIf &lNota .and. fFacmot+fFactpg == "130"
          *-   Error("Documento "+cBuscar+" no es al credito, verifique")
          *-   lReturn:= .F.
            Else
               nImpbas := (cAlias)->Factot-(cAlias)->Factig-(cAlias)->Factga-(cAlias)->Factin
               cBuscar := If(cID == "0","1",cID)+SubS(cBuscar,2)

               If &lNota
                  nImpbas:= 0
                  fFacmnd:= (cAlias)->Facmnd
                  fClicod:= (cAlias)->Clicod_2

                  cDocser:= ""; cIDFE:= ""
                  cID2:= DarItem(TAB_GENERAL,1,"99"+Left(cBuscar,1),"SubS(Grlicd,2,1)")
                  FmtSerie(T_DOCUMENTOS,cID2,@cDocser,@cIDFE)

                *-cDocser:= PadL(DarItem(T_DOCUMENTOS,1,cID2,"Docser"),3,"0")
                *-aIDFE:= Split((T_DOCUMENTOS)->Docdes,";")
                *-cIDFE:= allTrim(aIDFE[2])

                  aadd(aLine,"REF:"+cIDFE+cDocser+"-"+SubS(cBuscar,2)+" - "+Dtoc((cAlias)->Facfre)+" - "+If((cAlias)->Facmnd == "S","S/ ","US$")+" "+allTrim(Tran((cAlias)->Factot,"@R 9,999,999.99")))
                  Aeval(Getlist, { |x| x:Display()})
                  ViewDesc()
                  lReturn:= TieneRUC(M_CLIENTES,1,fClicod,@fAuxcor,"Cliruc","A","'"+cID+"' == 'J'")
               EndIf

               If lReturn
                  DbSelect(D_NOTAS,1)
                  DbSeek(cBuscar)
                  While cBuscar == Nottip+Notnum .and. !eof()
                     If !Empty(Notsub)
                        Exit
                     EndIf
                     aadd(aLine,Notdet)
                     DbSkip()
                  End
               EndIf
               cBuscar:= SubS(cBuscar,2)

               Select(nSele)
            EndIf

         EndIf
      Else
         Error(If(lVolnum,"Volante","Factura")+" # "+cBuscar+" no existe, verifique")
         lReturn:= .F.
      EndIf

      If !lVolnum .and. !lReturn
         cBuscar:= SubS(cBuscar,2)
      EndIf
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure BuscarXCnt()
   Local Getlist:= {}, nCursor:= SetCursor()
   Local nSele := Sele(), nIndi:= (D_NOTAS)->(IndexOrd())
   Local nGoto := (D_NOTAS)->(Recno()), afNottip:= {"1","J"}, lReturn:= .F.
   Local bSetF5:= SetKey(F5,""), sCreen:= SaveScreen(10,58,11,79)
   Local ffNottip, ffNotnum, ffCntnum:= Spac(11), ffNotdet:= Spac(62)

   @10,58 Say "Busc CNT¯" Color "RG+/R"
   @11,58 Say "Rubro   ¯" Color "RG+/R"
   @10,68 Get ffCntnum in Cntnum Valid !Empty(ffCntnum)
   @11,68 Get ffNotdet Pict "@!S11"

   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
      DbSelect(D_NOTAS,1)
      For nK:= 1 To Len(afNottip)
          EndSeek(afNottip[nK])
          While afNottip[nK] == Nottip .and. !bof()
             If ffCntnum $ Notdet .Or. Tran(ffCntnum,'@R !!!!999999-9') $ Notdet .Or.;
                Tran(ffCntnum,'@R !!!! 999999-9') $ Notdet .Or. Tran(ffCntnum,'@R !!!! 9999999') $ Notdet
                fNottip:= Nottip; fFacnum:= Notnum; lReturn:= .T.

                If !Empty(ffNotdet)
                   ffNottip:= Nottip; ffNotnum:= Notnum; lReturn:= .F.
                   EndSeek(ffNottip+ffNotnum)
                   While ffNottip+ffNotnum == Nottip+Notnum .and. !bof()
                      If allTrim(ffNotdet) $ Notdet
                         lReturn:= .T.
                      EndIf
                      DbSkip(-1)
                   End
                EndIf

                If lReturn
                   Exit
                EndIf
             EndIf
             DbSkip(-1)
          End
          If lReturn
             Exit
          EndIf
      Next
      Mensaje()

      DbSelect(D_NOTAS,nIndi)
      DbGoto(nGoto)
      Select(nSele)

      If !lReturn
         Error("Contenedor "+ffCntnum+" no encontrado, verifique")
      Else
         Keyb fNottip+fFacnum
      EndIf
   EndIf
   RestScreen(10,58,11,79,sCreen)
   SetCursor(nCursor)
   SetKey(F5,bSetF5)

Return(lReturn)

Procedure CalcValues()
   Local cBuscar:= "205"

   Gasto_ADM:= 0
   If fNottip $ "1.J.V" .and. lGasto_ADM
      If Empty(fClicga)
       *-fClicga:= DarItem(T2_TARIFAS,1,DarItem(M_CLIENTES,1,fClicod,"Trfcod"),"Clicga")
         cBuscar:= "206"
      EndIf
      Gasto_ADM:= DarItem(T_TARIFA_SERV,1,cBuscar+allTrim(fClicga),"Tseimp")
   EndIf

   fFactga:= nRound((nImpbas+Factot1+Factot2)*Gasto_ADM,12,2)
   fFactin:= nRound(((1+IMP_IGV)*(Factot1+Factot2+fFactga))*nINFact,12,2)
   fFactig:= nRound((Factot1+fFactin+fFactga)*If(!lNoRuc,IMP_IGV,0),12,2)
   fFactot:= Factot1+fFactin+Factot2+fFactig+fFactga

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CmbValue(nValue,fFacmnd)
Return(nRound(nValue/If(fFacmnd == "D",nCambio,1),12,2))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Static Procedure ViewTotal
   @20,64 Say Tran(fFactig,"@R 9,999,999.99") Color C_INTENSO
   @20,40 Say fSsdcod Color C_INTENSO
   @20,52 Say Tran(fFacpdi,"@R 999.99") Color C_INTENSO
   @20,22 Say Tran(fFactvr,"@R 999,999.99") Color C_INTENSO
   @21,12 Say Tran(fFacret,'@R 999,999.99') Color C_INTENSO
   @21,33 Say Tran(fFactga,'@R 99,999.99') Color C_INTENSO
   @21,64 Say Tran(fFactot,"@R 9,999,999.99") Color C_INTENSO
   @21,58 Say If(fFacmnd == "S","S/ ","US$") Color C_INTENSO
Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CalcDetrac(lWrite)
   Local Getlist:= {}, nTot, bSetF10, cCursor, lSsd

   If fNottip $ "1.J.V"
      lWrite:= If(lWrite == NIL,.T.,lWrite)
      If lWrite
         bSetF10:= SetKey(F10,"")
         cCursor:= SetCursor()
      EndIf

      fFactvr:= GetTvr()
      lSsd:= nRound(Max(fFactot,CmbValue(fFactvr,fFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,fFacmnd),12,2)

      If lSsd
         If fFactvr > 0
            fSsdcod:= "027"
            fFacpdi:= Val(DarItem(TAB_GENERAL,1,"SD"+fSsdcod,"Rtrim(SubS(Grlicd,5))"))
         EndIf
      Else
         fFacpdi:= 0; fSsdcod:= Spac( 3)
      EndIf

      @20,22 Get fFactvr In Factvr When .F.
      @20,40 Get fSsdcod In Ssdcod Key "SD" Ret Left(Grlicd,3) View Grlids+Grlicd When If(fFactvr > 0 .Or. !lSsd,.F.,.T.) Valid Empty(fSsdcod) .Or. Existe(TAB_GENERAL,1,"SD"+fSsdcod)
    *-@20,46 Get fFacpdi In Facpdi When nRound(Max(fFactot,CmbValue(fFactvr,fFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,fFacmnd),12,2)
      @20,52 Get fFacpdi In Facpdi When Getpdi(fSsdcod,@fFacpdi)
      If lWrite
         SetCursor(ON); Read; SetCursor(cCursor)
      Else
         Clear Gets
      EndIf

    *-If !(nRound(Max(fFactot,CmbValue(fFactvr,fFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,fFacmnd),12,2))
    *-   fFacpdi:= 0; fSsdcod:= Spac( 3)
    *-EndIf

      If fFacpdi > 0                                                      // 11-08-2016
         fFacret:= Max(fFactot,CmbValue(fFactvr,fFacmnd))*(fFacpdi/100)   // 11-08-2016
         @21,12 Say Tran(fFacret,'@R 999,999.99') Color C_INTENSO
      Else                                                        // 11-08-2016
         fFacret:= 0; fSsdcod:= Spac( 3)
         @21,12 Say Tran(fFacret,'@R 999,999.99') Color C_INTENSO
      EndIf                                                       // 11-08-2016

      @20,40 Say fSsdcod Color C_INTENSO
      @20,52 Say Tran(fFacpdi,"@R 999.99") Color C_INTENSO
      @20,22 Say Tran(fFactvr,"@R 999,999.99") Color C_INTENSO

      If lWrite
         SetKey(F10,bSetF10)
      EndIf
   EndIf

Return(1)

Procedure Inicio()
   fFactip:= fFacmnd:= fNotti2:= fNottip:= fFacti3:= " "; fSernum:= fConite:= fContrt:= ""; fFactpm:= 0
   fFacnum:= fFacnfa:= Spac( 7); fClicod:= Spac( 6); fFacfre:= Date(); fClicga:= ""; fTrfcod:= "  "
   fVolnum:= Spac( 8); lTracc:= .F.; fFacmot:= "  "; fSntcod:= Spac( 4); fSerori:= " "
   fFactot:= fFacret:= fFactig:= Factot1:= Factot2:= fFactic:= 0; fSntfec:= Ctod('')
   fFacpdi:= fFactvr:= fFactga:= nImpbas:= fFactin:= cModoTrt:= 0
   fFacre1:= fFacre2:= Spac(45); aIntCom:= {}; nINFact:= 0; lElimina:= .F.; fFactpg:= " "
   fFacfpc:= Ctod(''); fClindp:= 0; fAuxffe:= Ctod(''); fFacrig:= 0
   fCccnum:= ""; fCccfrc:= Ctod(""); fSsdcod:= Spac( 3); lGasto_ADM:= .T.; fF4cr1g:= 0; fAuxfpc:= Ctod(''); _nCTN:= 0
Return


Procedure Panta()
   @06,02 Say "Tipo    ¯"
   @06,58 Say "Emision ¯"
   @07,02 Say "Numero  ¯"
   @07,21 Say "Moneda ¯"
   @07,58 Say "Volante ¯"
   @08,58 Say "Exp x OP¯"
   @08,02 Say "Cliente ¯"
   @08,46 Say "FP ¯"
   @09,02 Say "Tpo     ¯"
   @09,58 Say "Doc Aso ¯"
   @10,02 Say "Motivo  ¯"
   @11,58 Say "F.Cuota ¯"
   @12,00 Say "Ã" + Repl("Ä",78) + "´"  Color C_INTENSO
   @19,00 Say "Ã"+Repl("Ä",78)+"´" Color C_INTENSO
 *-@20,02 Say "T.Cmb ¯ "+Spac( 5)+" V.Ref S/ ¯ "+Spac(11)+"% Det ¯ "+Spac( 6)+"Igv    ¯ "+Spac(12)
 *-@21,02 Say "Ret/Det ¯ "+Spac(10)+"  G.Adm ¯ "+Spac(20)+"Total     ¯ "+Spac(12)
   @20,02 Say "T.Cmb ¯       V.R ¯            C.Det¯     % Det ¯        Igv¯ "
   @21,02 Say "Imp Det ¯             G.Adm ¯                     Total S/  ¯ "
Return

Procedure CargaItems(ffFacnfa)
   Local nSele  := Sele(), cColor:= SetColor(), cLinea:= ""
   Local lFacOtr:= DarItem(M_FACTURAS,2,ffFacnfa,"Factip") == "O"
   Local aImp:= {"Factde","Factal","Factse","Facttr","Factce",;
                 "Factga","Factin","Factma","Factls","Factlq","Factrt"}
   Local aGlo:= {"DESCARGA","ALMACENAJE","","TRACCION","CONSUMO ELECTRICO",;
                 "GASTOS ADMINISTRATIVOS","INTERES COMPENSATORIO","MANIPULEO",;
                 "LAVADO SIMPLE","LAVADO QUIMICO","TRINCAJE"}
   Local aRub:= {"01","00","","26","29","32","IC","02","03","04","05"}
   Local ffFacmnd, nI, ffFactip, ffFactga, ffFactin
   Local ffAuxnfa, ffOrdimp, x1:= 0, x:= 0, y:= 1, ffNotsub

   aItems:= {}
   DbSelect(M_FACTURAS,2)
   DbSeek(ffFacnfa)
   ffFacmnd:= Facmnd; ffAuxnfa:= Facnum; nnCambio:= Tcavve
   ffFactga:= If(fFacmot $ "03.13",0,Factga)
   ffFactin:= If(fFacmot $ "03.13",0,Factin)

   If lFacOtr
      ffFactip:= If(IsDigit(ffAuxnfa),"1",Left(ffAuxnfa,1))
      ffAuxnfa:= SubS(ffAuxnfa,2)
      DbSelect(D_NOTAS,1)
      DbSeek(ffFactip+ffAuxnfa)
      While ffFactip+ffAuxnfa == Nottip+Notnum .and. !eof()
         If Notsub > 0 .and. !(Notrub $ "32.IC")
            ffNotsub:= If(fFacmot $ "03.13",0,Notsub)
            cLinea:= allTrim(Notdet)+";"+allTrim(Str(ffNotsub,12,2))+";"+Notrub
            aadd(aItems,cLinea); x1:= If(Len(cLinea)>x1,Len(cLinea),x1)
         EndIf
         DbSkip()
      End
      If ffFactga > 0  // Gto.Adm
         cLinea:= aGlo[6]+";"+allTrim(Str(ffFactga,12,2))+";"+RUB_GTOADM
         aadd(aItems,cLinea); x1:= If(Len(cLinea)>x1,Len(cLinea),x1)
      EndIf
      If ffFactin > 0  // Interes Compensatorio
         cLinea:= aGlo[7]+";"+allTrim(Str(ffFactin,12,2))+";IC"
         aadd(aItems,cLinea); x1:= If(Len(cLinea)>x1,Len(cLinea),x1)
      EndIf
   Else
      For nI:= 1 To Len(aImp)
          If &(aImp[nI]) > 0
             If Str(nI,1) <> "3"  // SERVICIOS
                ffNotsub:= If(fFacmot $ "03.13",0,&(aImp[nI]))
                cLinea:= aGlo[nI]+";"+allTrim(Str(ffNotsub,12,2))+";"+aRub[nI]
                aadd(aItems,cLinea); x1:= If(Len(cLinea)>x1,Len(cLinea),x1)
             Else
                DbSelect(M_ORDEN_TRAB,4)
                DbSeek(ffAuxnfa)
                While ffAuxnfa == Facnum .and. !eof()
                   If fFacmot $ "03.13"
                      ffOrdimp:= 0
                   Else
                      If ffFacmnd <> Ordmnd
                         ffOrdimp:= nRound(&("Ordimp"+If(ffFacmnd == "D","/","*")+"nnCambio"),12,2)
                      Else
                         ffOrdimp:= nRound(Ordimp,12,2)
                      EndIf
                   EndIf
                   cLinea:= allTrim(Orddsv)+";"+allTrim(Str(ffOrdimp,12,2))+";"+Osfrub
                   aadd(aItems,cLinea); x1:= If(Len(cLinea)>x1,Len(cLinea),x1)
                   DbSkip()
                End
                Select(M_FACTURAS)
             EndIf
          EndIf
      Next
   EndIf

   x:= If(Len(aItems) > 15,14,Len(aItems))+1; x1+= 1
   SetColor(C_TABLA)
   Window(04,30,04+x,30+x1," Items de - "+ffFacnfa)
   aChoice(05,31,04+x-1,30+x1-1,aItems,,"CtrItems",y)
   Window()
   SetColor(cColor)
   Sele(nSele)

Return

Function CtrItems(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2, aCade

   If     nModo == 1
      Tone(300,1); nPos:= 1
   ElseIf nModo == 2
      Tone(300,1); nPos:= Len(aItems)
   Else
      If nKey == ESC
         nReturn:= 0
      ElseIf nKey == ENTER
         aCade:= Split(aItems[nPos],";")
         (cTempo)->Notdet:= aCade[1]
         (cTempo)->Notrub:= aCade[3]
         If Len(aCade) > 3
            (cTempo)->Osfxml:= aCade[4]+";"+aCade[5]+";"+aCade[6]
         EndIf
         uTempo:= Val(aCade[2])
         Factot1:= (Factot1-(cTempo)->Notsub)+uTempo
         CalcValues()
         If !(nRound(Max(fFactot,CmbValue(fFactvr,fFacmnd)),12,2) >= nRound(CmbValue(DET_IGV,fFacmnd),12,2))
            fFacpdi:= 0; fSsdcod:= Spac( 3)
         EndIf
         CalcDetrac(.F.)
         ViewTotal()
         (cTempo)->Notsub:= Val(aCade[2])
         (cTempo)->(DbCommit())
         nReturn:= 0
      EndIf
   EndIf

Return(nReturn)

Procedure ViewDesc()
   Local nGoto:= (TAB_GENERAL)->(Recno())

   @06,68 Say fFacfre Color "I"
   @07,32 Say DarItem(TAB_GENERAL,1,"14"+fFacmnd,"Left(Grlids,10)")
   @08,19 Say DarItem(M_CLIENTES,1,fClicod,"Left(Clides,25)")
   @08,70 Say DarItem(TAB_GENERAL,1,'70'+fSerori,"Left(Grlids,8)")
   If !Empty(fFacmot)
      @09,15 Say DarItem(TAB_GENERAL,1,"A0"+fNottip+fFacmot,"Left(Grlids,20)")
   EndIf
   (TAB_GENERAL)->(DbGoto(nGoto))

Return

Procedure ChkLineClear()
   Local nSele:= Sele(), nI:= 1

   Select(cTempo)
   DbGoBottom()
   While !Bof()
      If !Empty(Notdet)
         nI:= Recno(); Exit
      EndIf
      DbSkip(-1)
   End
   Select(nSele)

Return(nI)

Procedure GetTvr()
   Local nSele:= Sele(), nGoto:= (cTempo)->(Recno())
   Local nTvr1:= nTvr2:= 0, aaOsfxml, ccCondi:= "Notrub $ '" + ccRubtsr +"'"
   Local nRetu:= nnVrf:= 0, fAuxtrt:= If(Empty(fContrt),"FCL",fContrt)

   Select(cTempo)
   DbGotop()
   While !Eof()
      If &ccCondi
         nnVrf:= DarItem(TAB_GENERAL,1,"64"+fAuxtrt+If(Notrub == "12","V",""),"Val(Grlids)")
         If fAuxtrt == "FCL"
            aaOsfxml:= Split(Osfxml,";")
            nnCan:= Val(aaOsfxml[1])
            nTvr1:= nnCan*nnVrf; nTvr2:= 0
         Else
            nTvr1:= nnVrf*(fFactpm/1000)
            nTvr2:= (FTR_VRF*SumValue("Val('1')"))*nnVrf
         EndIf
         nRetu+= Max(nTvr1,nTvr2)
      EndIf
      DbSkip()
   End
   DbGoto(nGoto)

   Select(nSele)

Return(nRetu)
