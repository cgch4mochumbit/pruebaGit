*----------------------------------------------------------------------------*
* SISTEMA     ¯ Almusa Deposito Temporal                                     *
* UBICACION   ¯ Registros                                                    *
* PROGRAMA    ¯ Ta1s                                                         *
* DESCRIPCION ¯ Recepcion de Documentos x el Cliente                         *
* AUTOR(ES)   ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 15.12.04 al 15.12.04                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta1s()
   Local lWhile := .T., aFiles:= {M_FACTURAS,M_CLIENTES,TAB_GENERAL}
   Local bFiltro:= {|| dClicod+Dtos(dFacfrc) == Clicod+Dtos(Cccfrc) }
   Local bFuncti:= {|x,y| Ctral1k(x,y)}
   Priva dClicod, dFacfrc, cGlosa, cFiletmp:= Left(Filetmp('dbf'),8)
   Priva aGoto  := {}, aFields:= {"' '+Factip+' '+Facnum+' '+Dtoc(Facfre)+' '+Dtoc(Facfca)+' '+Facmnd+"+;
                                  "' '+Tran(Factot,'@R 9,999,999.99')+' '+If(ascan(aGoto,Recno())>0,'*',' ')+' '"}
   Priva aFacnum:= {}, cFilent1:= cFiletmp

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   Window(05,10,23,69," Recepcion x el Cliente ",,.F.)
   Showtecla({"Esc"},{"Salir"})
   @06,12 Say "Cliente   ¯"
   @07,12 Say "Recepcion ¯"
   @08,10 Say "Ã"+Repl("Ä",58)+"´" Color C_INTENSO
   @09,17 Say "T Factura  Emision  Cancelac M    Total     S" Color C_INTENSO

   While lWhile
      dClicod:= Spac( 6); dFacfrc:= Ctod(''); aGoto:= {}; aFacnum:= {}
      @06,24 Get dClicod In Clico1 Ret Clicod Show 25
      @07,24 Get dFacfrc Pict "@D"
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
         Select(M_FACTURAS)
         cFiletmp:= Left(Filetmp('dbf'),8)
         Copy to &cFiletmp For Clicod+Dtos(Cccfrc) == dClicod+Dtos(dFacfrc) .and. Facsit == "1" .and. !(Factip $ "Z.D.B")
         NetUse(cFiletmp,,.F.)
         DbCreateIndex(cFilent1,"Clicod+Dtos(Cccfrc)+Dtos(Facfre)+Facnum",{|| Clicod+Dtos(Cccfrc)+Dtos(Facfre)+Facnum})
         DbClearIndex()
         DbSetIndex(cFilent1)
         Mensaje()
         cGlosa:= If(Empty(dFacfrc),"","Re")+"Asignar"; lMueve:= .F.
         Showtecla({"Esc","Barra","F3"},{"Salir","Marcar",cGlosa+" F.Recep"})
         Browsing(10,11,22,68, aFields,, bFuncti,"","", dClicod+Dtos(dFacfrc), bFiltro)
         Scroll(10,11,22,68)
         Showtecla()
         DbCloseArea()
         Ferase(cFiletmp+".dbf")
         Ferase(cFilent1+".ntx")
      Else
         lWhile:= .F.
      EndIf
   End

   aClose(aFiles)
   Window(); Showtecla()

Return

*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function Ctral1k(nMod, oObj)
   Local nKey:= Lastkey(), nReturn:= 1

   If nMod == 0 .and. !lMueve
      lMueve:= .T.
      oObj:Refreshall(); oObj:GoBottom(); nReturn:= 2
   ElseIf nKey == BARSPACE .and. !Empty(Facnum)
      If (n:= ascan(aGoto,Recno())) > 0
         adel(aGoto,n); asize(aGoto,Len(aGoto)-1)
         nn:= ascan(aFacnum,Facnum)
         adel(aFacnum,nn); asize(aFacnum,Len(aFacnum)-1)
      Else
         aadd(aGoto,Recno()); aadd(aFacnum,Facnum)
      EndIf
      nReturn:= 2; Keyb Chr(19)
   ElseIf nKey == F3 .and. Len(aGoto) > 0
      If Fill()
         oObj:Refreshall(); oObj:GoTop(); nReturn:= 2; lMueve:= .F.
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC .and. Multibox("¨ Esta seguro de salir ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
      nReturn:= 0
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Fill()
   Local fFacfrc:= dFacfrc, lWhile:= .T., lReturn:= .F., i:= 0
   Local nSele:= Sele()

   Window(12,24,16,52," Fecha de Recepcion ")
   Showtecla({"Esc"},{"Salir"})
   @14,26 Say "Recepcion ¯"

   While lWhile
      @14,38 Get fFacfrc Pict "@D"
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC .and. Multibox("¨ "+cGlosa+" "+Dtoc(fFacfrc)+" a este Rango ?",;
                                        " Confirme ",{" Si "," No "},C_TABLA) == 1
         Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
         For i:= 1 To Len(aGoto)
             DbGoto(aGoto[i])
             Repl Cccfrc With fFacfrc
             DbCommit(); DbUnlock()

             DbSelect(M_FACTURAS,2)
             If DbSeek(aFacnum[i]) .and. Recordlock()
                Repl Cccfrc With fFacfrc
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
             Sele(nSele)
         Next
         Mensaje()
         lReturn:= .T.; lWhile:= .F.; aGoto:= {}; aFacnum:= {}
      Else
         lWhile:= .F.
      EndIf
   End
   Window(); Showtecla()

Return(lReturn)
