*----------------------------------------------------------------------------*
* SISTEMA     ¯ TAL                                                          *
* UBICACION   ¯ Reportes                                                     *
* PROGRAMA    ¯ Ta4o                                                         *
* DESCRIPCION ¯ Genera un archivo (cargo) en excel con la relacion de        *
*               documentos emitidos hacia el cliente.                        *
* AUTOR(ES)   ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 25/05/11 al 25/05/11                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta4o()
   Local lWhile:= .T., aFiles:= {M_FACTURAS,M_CLIENTES,T_DOCUMENTOS,;
                                 TAB_GENERAL}
   Local aStruc:= { {"tClicod"  ,"C", 11,0},;
                    {"tDoctip"  ,"C",  1,0},;
                    {"tDocnum"  ,"C", 10,0},;
                    {"tOrdcre_2","C",200,0},;
                    {"tDocfec"  ,"D",  8,0},;
                    {"tDocbas"  ,"N", 12,2},;
                    {"tDocimp"  ,"N", 12,2},;
                    {"tDocmnd"  ,"C",  1,0},;
                    {"tCccnum"  ,"C", 10,0},;
                    {"tCccite"  ,"C",  3,0},;
                    {"tCccfem"  ,"D",  8,0},;
                    {"tCccfrc"  ,"D",  8,0},;
                    {"tOrdnum"  ,"C", 10,0},;
                    {"tDocsel"  ,"C",  1,0} }

   Priva fCccnu1, fOrdnum, cGencod, nGennum, aOrdnum:= {}, aGraba:= {}
   Priva cFilentx:= cFiledbf:= Left(Filetmp("dbf"),8), cIndex
   Priva cFiletxt:= cFiledbf+".txt"
   Priva nY:= Right(Str(Year(Date()),4),2), nLon:= 88, cID
   Priva DS_CIADES:= DarItem2(DICC_EMPRESAS,1,CD_EMPRESA,"allTrim(Ciades)")

   DbCreate(cFiledbf,aStruc)
   If !aOpen(aFiles) .Or. !NetUse(cFiledbf,,.F.)
      Ferase(cFiledbf+".dbf")
      aClose(aFiles); Return
   EndIf

   (M_FACTURAS)->(DbSetFilter({ || Dtos(Facfre) >= FEC_CDC }))

   Window(05,00,23,79," Cargos a Clientes ",,.F.)
   Showtecla({"Esc","F8"},{"Salir","Anula Carta"})

   @06,02 Say "Cargo #   ¯"
   @07,02 Say "Cliente   ¯"
   @08,00 Say "Ã"+Repl("Ä",78)+"´" Color C_INTENSO
   @09,04 Say "Emision  Documento  Referencia      Base         Total       Cargo   Item" Color C_INTENSO

   SetKey(F8,{|| AnulaCcc()})
   While lWhile
      fCccnu1:= Spac(10); fClicod:= Spac( 6); aDocsel:= {}
      aGraba:= {}; nGennum:= 0; cGencod:= ""
      @06,14 Get fCccnu1 Pict "@!" When TabFa3m() Valid Empty(fCccnu1) .Or. Carta_Ok(fCccnu1,@fClicod)
      @07,14 Get fClicod In Clicod Show 30 When Empty(fCccnu1) Valid fClicod $ CLI_CDC .and. Existe(M_CLIENTES,1,fClicod)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         SetKey(F8,NIL)
         Showtecla({"Esc","F3","F7","Del","Barra"},{"Salir","F.Recep","Imprimir","Quitar","(Des)Marca"})
         CreaFileTmp()
         Showtecla()
         SetKey(F8,{|| AnulaCcc()})
      Else
         lWhile:= .F.
      EndIf
   End

   aClose(aFiles)
   (cFiledbf)->(DbClosearea())
   Ferase(cFiledbf+".dbf")
   Ferase(cFilentx+".ntx")
   Window(); Showtecla()
   SetKey(F8,NIL)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CreaFileTmp()
   Local dDocflg, dDoctip, dDocnum, dOrdcre_2, dDocfec, dDocimp, dDoccmm
   Local dDocabo, dOrdedc, dOrdnum, dCccnum, dCccite
   Local cBusca:= If(Empty(fCccnu1),Spac(13)+'1',fCccnu1)
   Local cCondi:= If(Empty(fCccnu1),"Spac(13)+'1' == Cccnum+Cccite+If(Clifac $ '200005.200030.202902','1','0') .and. ","")+"!eof()"

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   DbSelect(M_FACTURAS,12)
   DbSeek(cBusca)
   While &cCondi
      If Facsit <> "0" .and. !(Factip $ "Z")
         dDoctip  := Factip
         dDocnum  := Facnum
         dDocfec  := Facfre
         dDocbas  := Factot-Factig
         dDocimp  := Factot
         dDocmnd  := Facmnd
         dCccnum  := Cccnum
         dCccite  := Cccite
         dCccfem  := Cccfem
         dCccfrc  := Cccfrc
         dOrdcre_2:= Facref
         dOrdnum  := ""

         Select(cFiledbf)
         If Recordadd()
            Repl tClicod With fClicod, tDoctip With dDoctip
            Repl tDocnum With dDocnum, tOrdcre_2 With dOrdcre_2, tDocfec With dDocfec
            Repl tDocimp With dDocimp, tDocbas With dDocbas, tOrdnum With dOrdnum
            Repl tCccnum With dCccnum, tCccite With dCccite, tDocmnd With dDocmnd
            Repl tCccfem With dCccfem, tCccfrc With dCccfrc
            DbCommit()
         EndIf
         Select(M_FACTURAS)
      EndIf
      DbSkip()
   End

   cIndex:= "Dtos(tDocfec)+tDocnum"

   Select(cFiledbf)
   If Empty(fCccnu1)
      Index on &cIndex to (cFilentx)
      PutCcc()
   EndIf
   Index on tCccnum+tCccite to (cFilentx)
   Mensaje()

   bFuncti:= {|x,y| CtrFa3m(x,y)}
   aFields:= {"tDocsel+' '+Dtoc(tDocfec)+' '+tDocnum+' '+Left(tOrdcre_2,10)+"+;
              "' '+Str(tDocbas,12,2)+' '+Str(tDocimp,12,2)+' '+tCccnum+'  '+tCccite"}
   Keyb Chr(19)
   DbGotop()
   Browsing(10,01,22,78, aFields,, bFuncti,"","",,)
   __DbZap()
   Scroll(07,57,07,78); Scroll(10,01,22,78)

Return

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function CtrFa3m(nMod, oObj)
   Local nKey:= Lastkey(), nReturn:= 1

   If Chr(nKey) $ Chr(19)+Chr( 4)+Chr(24)+Chr( 5)+Chr(31)+Chr(30)+Chr( 3)+Chr(18)
      @06,57 Say tOrdnum+" - "+Dtoc(tCccfem) Color C_INTENSO
      @07,57 Say "F.Recepcion¯"
      @07,70 Say tCccfrc Color "6+/B"
   ElseIf nKey == F7 .and. !Empty(tDoctip) .and. !(Len(aDocsel) > 0) .and. Multibox("¨ Seguro de procesar informacion ?"," Confirme ",{" No "," Si "},C_TABLA) == 2
      CartaPGP()
      nReturn:= 2
      Keyb Chr(19)
   ElseIf nKey == F3 .and. !Empty(tDoctip) .and. !Empty(fCccnu1)
      nReturn:= If(Frc(),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == BARSPACE .and. !Empty(tDoctip)
      If !Empty(tCccfem)
         Error("No se puede retirar item procesado, Verifique")
      Else
         If Empty(tDocsel)
            Repl tDocsel With "*"; aadd(aDocsel,Str(Recno()))
         Else
            Repl tDocsel With ""
            Adel(aDocsel,Ascan(aDocsel,Str(Recno())))
            Asize(aDocsel,Len(aDocsel)-1)
         EndIf
         nReturn:= 2
      EndIf
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(tDoctip) .and. Len(aDocsel) > 0 .and. ;
      Multibox("¨ Seguro de retirar item(s) ?"," Confirme ",{" No "," Si "},C_TABLA) == 2
      BorrarItems(aDocsel); aDocsel:= {}
      nReturn:= 2
      Keyb Chr(19)
   ElseIf nKey == ESC .and. Multibox("¨ Esta seguro de salir ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
      nReturn:= 0
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure PutCcc()
   Local dCccnum:= GenCodigo("Q",.F.), dCccite:= 0
   Local cID:= DarItem(T_DOCUMENTOS,1,"Q","Left(Docdes,3)")

   DbGotop()
   While !Eof()
      Repl tCccnum With cID+nY+dCccnum
      Repl tCccite With Str(++dCccite,3)
      DbCommit(); DbSkip()
   End

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CartaPGP()
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local cID:= DarItem(T_DOCUMENTOS,1,"Q","Left(Docdes,3)"), cCIA:= "TAL"
   Local fCccnum:= If(Empty(fCccnu1),cID+nY+GenCodigo("Q",.T.),fCccnu1)

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   Print_On(cFiletxt)
   ? allTrim(fCccnum)+cCIA
   ? "MMO;MMO;MMO;MMO;GO;AUTO;MMO;MMO;MMO;MMO;MMO;AUTO;MMO"
   ? "Fecha envio o Pre-Screening;Fecha Emision;Fecha de Recepcion Planta;Cia;RUC;Razon Social;Tipo;Documento;Monto sin IGV;Monto Total incluido IGV;Moneda;L6P o Ctc.?;Nro. Orden Compra"
   DbSelect(cFiledbf,1)
   DbGotop()
   While !Eof()
      fCccfem:= If(Empty(fCccnu1),Date(),tCccfem)
      fDoctip:= tDoctip
      fDocnum:= tDocnum

      If Empty(fCccnu1)
         DbSelect(M_FACTURAS,2)
         If DbSeek(fDocnum) .and. Recordlock()
            Repl Cccnum With fCccnum, Cccite With (cFiledbf)->tCccite
            Repl Cccfem With fCccfem
            DbCommit(); DbUnlock()
         EndIf
         Select(cFiledbf)
      EndIf

      fDoctip:= If(fDoctip == "B","D",If(fDoctip == "C","L","4"))
      fDoctip:= DarItem(T_DOCUMENTOS,1,fDoctip,"PadL(Docser,3,'0')")

      aVal:= Split(VAL_CDC,";")
      ? Dtoc(fCccfem)+";"+Dtoc(tDocfec)+";"+Dtoc(tCccfrc)+";"+aVal[1]+";"+aVal[2]+";"+Upper(DS_CIADES)+";"+aVal[3]+";"+fDoctip+"-"+fDocnum+";"+allTrim(Str(tDocbas,12,2))+";"
      ?? allTrim(Str(tDocimp,12,2))+";"+DarItem(TAB_GENERAL,1,"14"+tDocmnd,"allTrim(Grlids)")+";"+aVal[4]+";"+allTrim(tOrdcre_2)
      DbSkip()
   End
   Print_Off()
   Mensaje()
   CreaXls(PATH_XLS,cFiletxt,300)

   If Empty(fCccnu1)
      fCccnu1:= fCccnum
      @06,14 Say fCccnu1 Color "I"
      @06,70 Say Dtoc(fCccfem) Color C_INTENSO
   EndIf

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure BorrarItems(aDocsel)
   Local nCccite, nGoto

   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   For _x:= 1 To Len(aDocsel)
       DbGoto(Val(aDocsel[_x]))
       nCccite:= Val(tCccite)-1
       Dbdelete(); DbSkip(); nGoto:= Recno()
       While !Eof()
          Repl tCccite With Str(++nCccite,3)
          DbCommit(); DbSkip()
       End
   Next
   DbGoto(nGoto)
   Mensaje()

Return(.T.)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Carta_Ok(fCccnum,fClicod)
   Local lReturn:= .F.

   If !Empty(fClicod:= DarItem(M_FACTURAS,12,fCccnum,"Clifac"))
      lReturn:= .T.
   EndIf

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Frc()
   Local lWhile:= .T., lReturn:= .F., nOpc, cGlosa
   Local nSele:= Sele(), nGoto:= Recno()
   Local dCccacc, dCccfrc

   Window(11,24,16,52," Fecha de Recepcion ")
   Showtecla({"Esc"},{"Salir"})
   @13,26 Say "Accion    ¯"
   @14,26 Say "Recepcion ¯"

   While lWhile
      dCccacc:= " "; dCccfrc:= Ctod("")
      @13,38 Get dCccacc In Cccacc Show 10
      @14,38 Get dCccfrc Pict "@D" When dCccacc == "A" Valid Lastkey() == ARROW_UPP .Or. !Empty(dCccfrc)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         cGlosa:= DarItem(TAB_GENERAL,1,"76"+dCccacc,"Rtrim(Grlids)"); nOpc:= 0
         While !(nOpc > 0)
            nOpc:= Multibox("¨ "+cGlosa+" Recepcion a este Cargo ?"," Confirme ",;
                   {" Si "," No "},C_TABLA)
         End
         If nOpc == 1
            Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
            DbGotop()
            While !eof()
               cBuscar:= tDocnum
               Repl tCccfrc With dCccfrc
               DbCommit()
               DbSelect(M_FACTURAS,2)
               If DbSeek(cBuscar) .and. Recordlock()
                  Repl Cccfrc With dCccfrc
                  DbCommit(); DbUnlock()
               EndIf
               Select(cFiledbf)
               DbSkip()
            End
            Mensaje()
            lWhile:= .F.; lReturn:= .T.
         EndIf
      Else
         lWhile:= .F.
      EndIf
   End
   Window(); Showtecla()
   Select(nSele); DbGoto(nGoto)

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure TablaFa3m()
   Local nSele:= Sele(), bSet:= SetKey(F4,"")
   Local nColor := SetColor()
   Priva aCccnum:= {}, x:= 0, y:= 1

   DbSelect(M_FACTURAS,12)
   DbGoBottom()
   Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
   While !Bof() .and. Cccnum <> Repl("0",10)
      If !(Ascan(aCccnum,Cccnum+"-"+Dtos(Cccfem)) > 0)
         aadd(aCccnum,Cccnum+"-"+Dtos(Cccfem))
      EndIf
      DbSkip(-1)
   End
   Mensaje()

   If !(Len(aCccnum) > 0)
      Error("Lo siento no hay elementos a escoger")
   Else
      x:= If(Len(aCccnum) > 15,15,Len(aCccnum))
      SetColor(C_TABLA)
      Window(04,49,04+x,75," Tabla ")
      Achoice(05,50,05+(x-1),74,aCccnum,,"CtrFa3mChoice",y)
      Window()
      SetColor(nColor)
   EndIf

   SetKey(F4,bSet)
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function CtrFa3mChoice(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2

   If     nModo == 1
      Tone(300,1); y:= 1
   ElseIf nModo == 2
      Tone(300,1); y:= Len(aCccnum)
   Else
      If nKey == ESC
         nReturn:= 0
      ElseIf nKey == ENTER
         y:= nPos
         &(Readvar()):= Left(aCccnum[y],10); Keyb Chr(13)
         nReturn:= 0
      EndIf
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function TabFa3m()
  SetKey(F4, {|| TablaFa3m()})
Return(.T.)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AnulaCcc()
   Local dCccnum:= Spac(10), bSet:= SetKey(F8,"")
   Local Getlist:= {}, nSetC:= SetCursor(), dCccfrc

   Window(13,25,17,53," Anula Cargo ")
   Showtecla({"Esc"},{"Salir"})

   @15,27 Say "Cargo ¯ " Get dCccnum Pict "@!" Valid !Empty(dCccnum) .and. Existe(M_FACTURAS,12,dCccnum)
   SetCursor(ON); Read; SetCursor(nSetC)
   If Lastkey() # ESC
      dCccfrc:= DarItem(M_FACTURAS,12,dCccnum,"Cccfrc")
      If Empty(dCccfrc)
         If Multibox("¨ Seguro de anular Cargo "+dCccnum+" ?",;
                     " Confirme",{" No "," Si "},C_TABLA) == 2
            DbSelect(M_FACTURAS,12)
            While DbSeek(dCccnum) .and. Recordlock()
               Repl Cccnum With "", Cccite With "", Cccfem With Ctod('')
               DbCommit(); DbUnlock()
            End
            Multibox(" Cargo "+dCccnum+" anulada "," Aviso ",,C_TABLA)
         EndIf
      Else
         Error("Cargo # "+dCccnum+" tiene Fecha Recepcion "+Dtoc(dCccfrc)+", verifique")
      EndIf
   EndIf

   Window(); Showtecla()
   SetKey(F8,bSet)

Return
