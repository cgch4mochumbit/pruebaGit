*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal                                                     *
* UBICACION   ¯ Consultas                                                    *
* PROGRAMA    ¯ Ta21                                                         *
* DESCRIPCION ¯ Historia de Contenedores (Importacion)                       *
* AUTOR(ES)   ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ 11.01.10 - 11.01.10                                          *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta21()
   Local aFiles:= {M_RETIROS,D_RETIROS,T_BREVETES,M_TRATOS,M_TIKEXP_ING,M_TIKEXP_SAL,;
                   M_PERMISOS_EXP,M_DAMS_ING_EXP, M_EXP_SERVICIO,M_CTN_EXP,;
                   M_FACTURAS,M_INGRESOS ,M_SERVICIO,M_CONOCIMIENTO,;
                   M_CONTENEDOR,M_TARJAS,T_AGENTES,;
                   M_DESGLOSE,T_PUERTOS ,TAB_GENERAL,H_CONTENEDOR}
   Local lWhile:= .T., n:= 0
   Local aField:= {"Tran(Cntnum,'@R XXXX-9999999')+'-'+Cnttpo+' '"}
   Local bFunct:= { |x, y| CtrTa21(x, y) }
   Local bFiltr:= { || Cntnum == fCntnur }
   Local aTec  := {"Esc"}, aFun:= {"Salir"}, nSele
   Priva aFieldEXP:= {"allTrim(Tran(Cntnum,'@R XXXX-9999999'))+'-'+Cntclb+' '"}
   Priva bFunctEXP:= { |x, y| CtrTa21Exp(x, y) }
   Priva bFiltrEXP:= { || If(!Empty(Cntmdi),"1","0")+Cntnum == "1"+fCntnur }
   Priva fCntnur, fSernum, fConite, cScreen, fContrt, fCntite, dCntpes, fRetnum
   Priva fServje, fConlin, fCntiso, fSerlyd, fNavdes, fConmdr, lEdita, fRethsa, lNoIsGone

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   (M_FACTURAS)->(DbSetFilter({|| !Empty(Pernum) }))
   (M_RETIROS )->(DbSetFilter({|| Retsit <> "A"  }))

   Window(06,07,21,73," Historia de Contenedores ")
   @09,07 Say "Ã"+Repl("Ä",65)+"´" Color C_INTENSO
   @09,23 Say "Â" Color C_INTENSO
   @21,23 Say "Á" Color C_INTENSO
   For n:= 1 To 11
       @09+n,23 Say "³" Color C_INTENSO
   Next
   @07,34 Say "Tpm ¯"
   @07,43 Say "Scan ¯"
   @08,08 Say "Contenedor ¯"
   @08,34 Say "Tam ¯"
   @08,43 Say "Tipo ¯"

   @10,25 Say "Importacion:" Color C_INTENSO
   @10,43 Say "R.Cli¯"
   @11,25 Say "Serv ¯"
   @11,43 Say "Manif¯"
   @11,61 Say "FD¯"
   @12,25 Say "Nave     ¯"
   @12,61 Say "OP¯"
   @13,25 Say "Ag.Marit ¯"
   @14,25 Say "Origen   ¯"
   @15,25 Say "Ingreso  ¯"
   @15,44 Say "-"
   @15,50 Say "-"

   @16,25 Say "Interchange:" Color C_INTENSO
   @17,25 Say "Numero   ¯"
   @18,25 Say "Salida   ¯"
   @18,44 Say "-"
   @18,50 Say "-"
   @17,51 Say "Tara CNT ¯"
   @19,25 Say "Placa    ¯"
   @19,47 Say "-"
   @20,25 Say "Brevete  ¯"
   @20,47 Say "-"

   Showtecla({"Esc"},{"Salir"})
   cScreen:= SaveScreen(07,08,21,72)

   DbSelect(H_CONTENEDOR,1)
   While lWhile
      aTec:= {"Esc"}; aFun:= {"Salir"}
      fCntnur:= Spac(11)
      @08,21 Get fCntnur In Cntnur
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         nSele:= Sele()
         If DbSeek(fCntnur)
            aadd(aTec,"Tab"); aadd(aFun,"Exportacion")
          *-If &lADMIN .and. (Empty(Impfst) .Or. !Empty(Implin__))
          *-If &lADMIN .and. Empty(Impfst)
               aadd(aTec,"Shift+Tab"); aadd(aFun,"Fecha Salida")
          *-EndIf
            Showtecla(aTec,aFun); Keyb Chr(19); lNoIsGone:= .F.
            Browsing(10,08,20,22, aField,, bFunct,"","", fCntnur, bFiltr)
            Showtecla()
         Else
            DbSelect(M_CTN_EXP,2)
            If DbSeek("1"+fCntnur)
               cScr33n:= SaveScreen(07,08,21,72); ViewEXP()
               Keyb Chr(19)
               Browsing(10,08,20,22, aFieldEXP,, bFunctEXP,"","", "1"+fCntnur, bFiltrEXP)
               RestScreen(07,08,21,72,cScr33n)
            Else
               Error("Contenedor "+fCntnur+" No existe, verifique")
            EndIf
         EndIf
         RestScreen(07,08,21,72,cScreen)
         Select(nSele)
      Else
         lWhile:= .F.
      EndIf
   End

   Window(); Showtecla()
   aClose(aFiles)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CtrTa21(nModo, nPos)
   Local nKey:= Lastkey(), nReturn:= 1, nSele

   If Chr(nKey) $ Chr(ARROW_DOW)+Chr(ARROW_UPP)+Chr(PGUP)+;
                  Chr(PGDN)+Chr(30)+Chr(31)+Chr(19)
      fSernum:= Impser; fConite:= Impite; fRethsa:= Spac( 4)
      fRetnum:= Spac( 8); dCntpes:= 0
      DbSelect(M_CONTENEDOR,5)
      If !DbSeek(fSernum+fCntnur)
         DbSelect(M_CONTENEDOR,2)
         DbSeek(fSernum+SubS(fCntnur,5,7)+SubS(fCntnur,1,4))
      EndIf
      fContrt:= Contrt
      fCntite:= Cntite; fCntiso:= Cntiso
      lNoIsGone:= CntIsGone(fSernum+fConite+fContrt)

      @07,40 Say Cnttpo Color "I"
      @07,50 Say Cntscn Color "I"
      @08,40 Say Cnttam Color "I"
      @08,50 Say Cntclb Color "I"
      @08,54 Say DarItem(TAB_GENERAL,1,'09'+Cntclb,'Left(Grlids,10)')

      nTarsel:= DarItem(M_DESGLOSE,2,Sernum+Conite+Cntite,"Tarsel")
      If !Empty(nTarsel)
         @07,08 Say DarItem(TAB_GENERAL,1,"65"+nTarsel,"Left(Grlids,25)") Color "RG+/R"
      EndIf

    *-@12,50 Say Left(DarItem(M_FACTURAS,5,fSernum+fConite+(M_CONTENEDOR)->Contrt,"Facref_2"),23) Color "I"
      @10,50 Say Left(DarItem(M_FACTURAS,5,fSernum+fConite+fContrt,"Facref_2"),23) Color "I"
      @11,32 Say Tran(fSernum+fConite,'@R 999999-999') Color "I"
      DbSelect(M_SERVICIO,1)
      DbSeek(fSernum)
      fSerlyd:= Serlyd; fServje:= Servje; fNavdes:= ""
      @11,50 Say Sernma Color "I"
      @11,65 Say Dtoc(Serfud) Color "I"
      @12,65 Say Serori Color "I"
      @12,67 Say DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,3)')
      @12,36 Say Sernav Color "I"
      fNavdes:= DarItem(TAB_GENERAL,1,'03'+Sernav,'Grlids')
      @12,40 Say Left(fNavdes,20)

      @13,36 Say Seragm Color "I"
      @13,41 Say DarItem(T_AGENTES,1,If(Sernav=="VTE","3","2")+Seragm,'Left(Agedes,25)')

      DbSelect(M_CONOCIMIENTO)
      DbSeek(fSernum+fConite)
      fConlin:= Conlin; fConmdr:= Conmdr
      @08,64 Say DarItem(TAB_GENERAL,1,'60'+Ubicod,'Left(Grlids,8)') Color C_INTENSO
      @10,38 Say fConlin Color "I"

    *-@15,36 Say Conlin Color "I"
    *-@15,40 Say DarItem(TAB_GENERAL,1,'02'+Conlin,'Left(Grlids,25)')

      @14,36 Say Puecod Color "I"
      @14,43 Say DarItem(T_PUERTOS,1,Puecod,'Left(Puedes,25)')
      Select(H_CONTENEDOR)
      @18,36 Say Dtoc(Impfst) Color "I"
      @15,36 Say Dtoc(Impfit) Color "I"
      @15,45 Say DarItem(M_INGRESOS,6,fSernum+fCntnur,'PosIns(Inghin,":",3)') Color "I"
      @15,51 Say (M_INGRESOS)->Ingnum Color "I"
      dCntpes:= (M_INGRESOS)->Ingtar
      @17,62 Say Tran(dCntpes,"@R 999,999.99") Color "I"

      aCntiic:= Split(Cntiic,";")
      If Len(aCntiic) > 0
         dImpitc:= aCntiic[1]
         dImphst:= aCntiic[2]
         dPlacod:= aCntiic[3]
         dBrecod:= aCntiic[4]
         @17,36 Say dImpitc Color "I"
         @18,45 Say Tran(dImphst,"@R 99:99") Color "I"
         @19,36 Say dPlacod Color "I"
         @19,49 Say DarItem(T_BREVETES,1,"1"+allTrim(dPlacod),"Emplic") Color "I"
         @20,36 Say Left(dBrecod,10) Color "I"
         @20,49 Say DarItem(T_BREVETES,1,"2"+allTrim(dBrecod),"Left(Empdes,23)") Color "I"
      Else
         @17,36 Say Spac( 9) Color "I"
         @19,36 Say Spac( 8) Color "I"
         @20,36 Say Spac(10) Color "I"
         @18,45 Say Tran(fRethsa,"@R 99:99") Color "I"
         @18,51 Say fRetnum Color "I"
      EndIf

    *-@17,62 Say Dtoc(Impfst) Color "I"
   ElseIf nKey == TAB .and. !Empty(Cntnum) .and. Existe(M_CTN_EXP,2,"1"+fCntnur)
      nSele:= Sele()
      DbSelect(M_CTN_EXP,2)
      DbSeek("1"+fCntnur); Keyb Chr(19)
      cScr33n:= SaveScreen(07,08,21,72); ViewEXP()
      Showtecla({"Esc"},{"Salir"})
      Keyb Chr(19)
      Browsing(10,08,20,22, aFieldEXP,, bFunctEXP,"","", "1"+fCntnur, bFiltrEXP)
      Showtecla()
      RestScreen(07,08,21,72,cScr33n)
      Select(nSele); Keyb Chr(19)
 *-ElseIf nKey == 271 .and. !Empty(Cntnum) .and. (Empty(Impfst) .Or. !Empty(Implin__))
   ElseIf nKey == 271 .and. !Empty(Cntnum) .and. (Empty(Impfst) .Or. (!Empty(Impfst) .and. lNoIsGone))

    *-cBuscar:= fSernum+fConite+(M_CONTENEDOR)->Contrt+(M_CONTENEDOR)->Cntite

      dImpfst:= Impfst; dImpfit:= Impfit
      aCntiic:= Split(allTrim(Cntiic),";")
      lEdita := Len(aCntiic) > 0

      dImpitc:= If(!lEdita,Spac( 9),aCntiic[1])
      dImphst:= If(!lEdita,Spac( 4),aCntiic[2])
      dPlacod:= If(!lEdita,Spac( 8),aCntiic[3])
      dBrecod:= If(!lEdita,Spac(10),aCntiic[4])
      dPlaruc:= dBrenom:= ""

      @17,36 Get dImpitc Pict "@!" Valid PadNumero(@dImpitc, 9) .and. Val(dImpitc) > 0
      @18,36 Get dImpfst Pict "@D" Valid dImpfst > dImpfit
      @18,45 Get dImphst Pict "@R 99:99" Valid Timevalid(Tran(dImphst,"@R 99:99"))
      @19,36 Get dPlacod In Placod Key "1" View Placod Ret Left(Placod,8) Valid oChkCod(dPlacod,"1",19,49,11,@dPlaruc,"Emplic")
      @20,36 Get dBrecod In Emplic Key "2" View Placod+' '+Empdes Ret Placod Valid oChkCod(dBrecod,"2",20,49,23,@dBrenom,"Empdes")
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         If fConlin == "MED" .and. (Empty(fSerlyd) .Or. Empty(fCntiso))
            Error("Contenedor pertenece a linea "+fConlin+" pero no cuenta con LYD o ISO, verifique")
         Else
            If Multibox("¨ Asignar fecha de salida "+Dtoc(dImpfst)+"-"+dImphst+" a "+fCntnur+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1 .and. Recordlock()
               Repl Impfst With dImpfst, Imgflg With Flag(Imgflg,.F.)
               Repl Implin__ With "*"
               Repl Cntiic With dImpitc+";"+dImphst+";"+Padr(dPlacod,8)+";"+Padr(dBrecod,10)
               DbCommit(); DbUnlock()

               *- 19.04.2023 

             *-If fContrt == "FCL" .and. Existe(M_TRATOS,1,fSernum+fConite+"VEI")
                  nSele:= Sele()
                  DbSelect(M_TARJAS,1)
                  If DbSeek(fSernum+fConite+fContrt+fCntite) .and. Recordlock()
                     Repl Tarfst With "C", Imgflg With Flag(Imgflg,.F.)
                     DbCommit(); DbUnlock()
                  EndIf
                  Select(nSele)
             *-EndIf

               *- 19.04.2023 

               If fConlin == "MED"
                  aEDI:= {"36",dImpitc,If(!lEdita,"9","5"),fServje,fSerlyd,fNavdes,;
                          fCntnur,fCntiso,"4",fConmdr,dImpitc,Dtos(dImpfst),dImphst,;
                          dCntpes,{},"",dPlacod,dPlaruc,dBrenom,dBrecod,13,"","","","ICO"}
                  GenFileEDI(aEDI)
               EndIf

            EndIf
         EndIf
      EndIf
      lNoIsGone:= .F.
      nReturn:= 2; Keyb Chr(19)
   ElseIf nKey == ESC
      nReturn:= 0
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CtrTa21Exp(nModo, nPos)
   Local nKey:= Lastkey(), nReturn:= 1

   If Chr(nKey) $ Chr(ARROW_DOW)+Chr(ARROW_UPP)+Chr(PGUP)+;
                  Chr(PGDN)+Chr(30)+Chr(31)+Chr(19)

      fSernum:= Sernum
      @07,40 Say Spac(2) Color "I"
      @07,50 Say Cntmdi Color "I"
      @08,40 Say Cnttam Color "I"
      @08,50 Say Cntclb Color "I"
      @07,52 Say DarItem(TAB_GENERAL,1,'SL'+Cntmdi,'Left(Grlids,20)')
      @08,54 Say DarItem(TAB_GENERAL,1,'09'+Cntclb,'Left(Grlids,10)')

      DbSelect(M_EXP_SERVICIO,1)
      DbSeek(fSernum)

      @10,50 Say Left(Serbkg,23) Color "I"
      @11,50 Say Sernma Color "I"
      @11,65 Say Dtoc(Seretd) Color "I"
      @12,65 Say Serori Color "I"
      @12,67 Say DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,3)')
      @12,36 Say Sernav Color "I"
      @12,40 Say DarItem(TAB_GENERAL,1,'03'+Sernav,'Left(Grlids,20)')

      @13,36 Say Seragm Color "I"
      @13,41 Say DarItem(T_AGENTES,1,If(Sernav=="VTE","3","2")+Seragm,'Left(Agedes,25)')

      @14,36 Say Puecod Color "I"
      @14,43 Say DarItem(T_PUERTOS,1,Puecod,'Left(Puedes,25)')

      fIngnum:= DarItem(M_DAMS_ING_EXP,3,fSernum+fCntnur,"Ingnum")
      fConite:= (M_DAMS_ING_EXP)->Conite
      fPernum:= DarItem(M_PERMISOS_EXP,2,fSernum+fCntnur,"Pernum")

      @11,32 Say Tran(fSernum+fConite,'@R 999999-999') Color "I"
      @15,36 Say Dtoc(DarItem(M_TIKEXP_ING,1,fIngnum,"Ingfre")) Color "I"
      @15,45 Say (M_TIKEXP_ING)->(PosIns(Inghin,":",3)) Color "I"
      @15,62 Say Dtoc(DarItem(M_TIKEXP_SAL,4,fPernum,"Retfre")) Color "I"
      Select(M_CTN_EXP)
   ElseIf nKey == ESC
      nReturn:= 0
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ViewEXP()

   @07,34 Say "     "
   @07,43 Say "M.ing¯"
   @10,25 Say "Exportacion:" Color "RG+/R"
   @11,25 Say "Serv ¯"
   @10,43 Say "Book ¯"
   @11,43 Say "Manif¯"
   @11,61 Say "FE¯"
   @12,61 Say "OP¯"
   @12,25 Say "Nave     ¯"
   @13,25 Say "Ag.Marit ¯"
   @14,25 Say "Destino  ¯"
   @15,25 Say "Ingreso  ¯"
   @15,44 Say "-"
   @15,51 Say "Salida   ¯"

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure oChkcod(cValue,cKey,nF,nC,n,cReturn,cBusca)

   @nF,nC Say Spac( n)
   cReturn:= DarItem(T_BREVETES,1,cKey+allTrim(cValue),cBusca)
   @nF,nC Say Left(cReturn,n) Color "I"

Return(.T.)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CntIsGone(cBuscar)
   Local nSele:= Sele(), lReturn:= .F., lContinue:= .T.
   Local fPernum

   DbSelect(M_FACTURAS,5)
   If DbSeek(cBuscar)
      While cBuscar == Sernum+Conite+Contrt .and. lContinue .and. !eof()
         fPernum:= Pernum
         DbSelect(M_RETIROS,3)
         If DbSeek(fPernum)
            While fPernum == Pernum .and. lContinue .and. !eof()
               fRetnum:= Retnum; fRethsa:= Rethsa
               DbSelect(D_RETIROS,1)
               If DbSeek(fRetnum)
                  While fRetnum == Retnum .and. lContinue .and. !eof()
                     If fCntite == Padl(Val(Facite),3)
                        lReturn:= .T.; lContinue:= .F.
                     EndIf
                     DbSkip()
                  End
               EndIf
               Select(M_RETIROS)
               DbSkip()
            End
         EndIf
         Select(M_FACTURAS)
         DbSkip()
      End
   EndIf
   Select(nSele)

Return(lReturn)
