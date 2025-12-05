*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : Ta1i                                                      *
* DESCRIPCION : Facturas Agrupadas                                        *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 03.05.04 al 03.05.04                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta1i()
   Local aFiles:= {T_AGENCIAS,TAB_GENERAL,T_RETIENE,T_DOCUMENTOS,;
                   M_ORDEN_TRAB,M_TRATOS,M_VOLANTES,M_FACTURAS,M_CLIENTES}, lWhile:= .T.
   Local cTitle:= "Emision  Factura     Cliente      Referencia      Total     Servic Ite Trt S"
   Local bFunct:= {|x,y| CtrTa1i(x,y)}, bFiltr
   Local aField:= {"' '+Dtoc(Facfre)+' '+Facnum+' '+DarItem(M_CLIENTES,1,Clifac,'Left(Clides,14)')+' '+Left(Facref,13)+"+;
                   "' '+Tran(Factot,'@R 9,999,999.99')+' '+Sernum+' '+Conite+' '+Contrt+' '+If(!Empty(Facbco),'*',' ')"}
 *-Priva dFactcc, dClifac, dCliaux, cBuscar, cFields, cCondi, aNum, nTopeSUNAT
   Priva dFactcc, dClifac, dCliaux, cBuscar, cFields, cCondi, aNum

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf
 *-nTopeSUNAT:= Daritem(T_DOCUMENTOS,1,'H','Docnro')
   nCambio   := DarItem2(T_CAMBIO, 1, Date(), "Tcavve")

   Window(04,00,23,79," Facturas x Agrupar ",,.F.)
   Showtecla({"Esc","Barra","F2"},{"Salir","(Des)Marcar","Procesar"})
   @06,03 Say "Tipo    ¯"
   @07,03 Say "Cliente ¯"
   @08,00 Say "Ã"+Repl("Ä",78)+"´" Color C_INTENSO
   @09,03 Say cTitle Color C_INTENSO

   While lWhile
      dFactcc:= " "; dCliaux:= "Clicod"
      dClifac:= Spac( 6); cCondi:= ""; aNum:= {}
      @06,13 Get dFactcc In Factcc Show 15 Valid ChgTipo()
      @07,13 Get dClifac In &dCliaux Show 20 Valid Empty(dClifac) .Or. Existe(If(dFactcc == "A",T_AGENCIAS,M_CLIENTES),1,allTrim(dClifac))
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         cFields:= "Facnfa+Facsit+Factip"+If(!Empty(dClifac),"+Clifac","")
         cBuscar:= Spac( 8)+"1T"+If(!Empty(dClifac),dClifac,"")
         bFiltr := {|| &cFields == cBuscar}
         DbSelect(M_FACTURAS,9)
         Browsing(10,02,22,78, aField,, bFunct,"","", cBuscar, bFiltr)
         Scroll(10,02,22,78); ClearFlg()
      Else
         lWhile:= .F.
      EndIf
   End

   Window(); Showtecla()
   aClose(aFiles)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrTa1i(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1, nNum:= 0

  If nKey == BARSPACE .and. !Empty(Facnum) .and. Recordlock()
     If If(Empty(cCondi),.T., cCondi == Clifac+Sernum+Conite+Contrt+Facmnd)

        If Empty(Facbco)
           aadd(aNum,Str(Recno(),10))
        Else
           nNum:= aScan(aNum,Str(Recno(),10))
           aDel(aNum,nNum)
           aSize(aNum,Len(aNum)-1)
        EndIf

        If Len(aNum) > 0
           cCondi:= If(Empty(cCondi),Clifac+Sernum+Conite+Contrt+Facmnd,cCondi)
        Else
           cCondi:= ""
        EndIf
        Repl Facbco With If(Empty(Facbco),"*",""), Imgflg With Flag(Imgflg,.F.)
     Else
        Error("No se pueden agrupar facturas con diferentes caracteristicas, verifique")
     EndIf
     DbCommit(); DbUnlock()
     Keyb Chr(19)
  ElseIf nKey == F2 .and. !Empty(Facnum)
     If !(Len(aNum) > 0)
        Error("No hay facturas seleccionadas, verifique")
     Else
        If Multibox("¨ Procesar facturas seleccionadas ?"," Confirme ",;
                    {" Si "," No "},C_TABLA) == 1
           nReturn:= GenOneFact("AGRUPADA",{})
        EndIf
     EndIf

     If &cFields # cBuscar
        oObj:Refreshall(); oObj:GoTop()
     EndIf

     Keyb Chr(19)
  ElseIf nKey == ESC .and. Multibox("¨ Salir de agrupar facturas ?"," Confirme ",;
                                   {" Si "," No "},C_TABLA) == 1
     nReturn:= 0
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ClearFlg()
   Local n

   For n:= 1 To Len(aNum)
      DbGoto(Val(aNum[n]))
      If Recordlock()
         Repl Facbco With "", Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
   Next

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenOneFact(dFacadc,aValue)
   Local dFacnum:= "", dFacfre:= Date(), dFactip:= "", cCursor:= SetCursor()
   Local dSernum, dConite, dContrt, dClinfa, dVolnum, dClicod_2
   Local dFacmnd, dClifac, dAgecod, dAgeruc, lPrimero:= .F.
   Local dFactpr:= dFaccif:= 0, dFacref:= "", n, TRF_MND, dFacpdi
   Local aImp:= {"dFactde","dFactal","dFactse","dFacttr","dFactce",;
                 "dFactga","dFactin","dFactma","dFactls","dFactlq","dFactrt"}
   Local aGlo:= {"DESCARGA","ALMACENAJE","SERVICIOS","TRACCION","CONSUMO ELECTRICO",;
                 "GASTOS ADMINISTRATIVOS","INTERES COMPENSATORIO","MANIPULEO",;
                 "LAVADO SIMPLE","LAVADO QUIMICO","TRINCAJE"}
   Local dFactpm:= dFactvm:= dFactde:= dFactal:= dFactse:= dFacttr:= 0
   Local dFactce:= dFactga:= dFactma:= dFactls:= dFactlq:= dFactrt:= dFactin:= 0
   Local dFactdc:= dFactig:= dFactot:= dFacret:= dFactbf:= dFactbr:= dFactvr:= 0, dFactpg:= " ", dClindp:= 0
   Priva lNoRUC:= .F.

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   For n:= 1 To Len(aNum)
      DbGoto(Val(aNum[n]))
      dFactde+= Factde; dFactal+= Factal; dFactse+= Factse; dFacttr+= Facttr
      dFactce+= Factce; dFactga+= Factga; dFactin+= Factin; dFactma+= Factma
      dFactls+= Factls; dFactlq+= Factlq; dFactrt+= Factrt; dFactdc+= Factdc

      dFactig+= Factig; dFactot+= Factot; dFactvr+= Factvr

      dFactpm+= Factpm; dFactvm+= Factvm; dFactpr+= Factpr
      dFactbf+= Factbf; dFactbr+= Factbr; dFaccif+= Faccif

      If !lPrimero
         dFacref:= Facref; dFacref_2:= Facref_2; dFacfnp:= Facfnp
         dFacfcp:= Facfcp; dFacpol:= Facpol; dFacrgp:= Facrgp
         dVolnum:= Volnum; dAgecod:= Agecod; lPrimero:= .T.; dClicod_2:= Clicod_2
         dClicod:= SubS(cCondi, 1,6); dClifac:= dClicod
         dSernum:= SubS(cCondi, 7,6); dConite:= SubS(cCondi,13,3)
         dContrt:= SubS(cCondi,16,3); dFacmnd:= SubS(cCondi,19)
         TRF_MND:= dFacmnd; dFacpdi:= 0
      EndIf
   Next
   Mensaje()

   ffFacimp:= dFactde+(dFactal-dFactdc)+dFactse+dFacttr+dFactce+dFactga+dFactin+dFactma
   ffFacimp+= dFactls+dFactlq+dFactrt
   ffFactig:= nRound(IMP_IGV*ffFacimp,11,2)
   ffFactot:= ffFacimp+ffFactig
   If Str(ffFactot-dFactot,11,2) <> Str(0,11,2)
      Multibox("Total calculado: "+allTrim(Str(ffFactot,11,2))+;
               " difiere del acumulado: "+allTrim(Str(dFactot,11,2))+;
               ", se tomara el calculado"," Aviso ",,C_TABLA)
   EndIf
   ffFactal:= dFactal-dFactdc; lContinue:= .T.

   Window(03,24,24,55,,,.F.)
   @04,27 Say "DESCARGA   ¯ " Get dFactde In Canic1  When .F.
   @05,27 Say "ALMACENAJE ¯ " Get ffFactal In Canic1 When .F.
   @06,27 Say "SERVICIOS  ¯ " Get dFactse In Canic1  When .F.
   @07,27 Say "TRACCION   ¯ " Get dFacttr In Canic1  When .F.
   @08,27 Say "C.ELECTRIC ¯ " Get dFactce In Canic1  When .F.
   @09,27 Say "GTOS ADMIN ¯ " Get dFactga In Canic1  When .F.
   @10,27 Say "INT COMPEN ¯ " Get dFactin In Canic1  When .F.
   @11,27 Say "MANIPULEO  ¯ " Get dFactma In Canic1  When .F.
   @12,27 Say "LAV SIMPLE ¯ " Get dFactls In Canic1  When .F.
   @13,27 Say "LAV QUIMIC ¯ " Get dFactlq In Canic1  When .F.
   @14,27 Say "TRINCAJE   ¯ " Get dFactrt In Canic1  When .F.
   @15,27 Say Repl("-",25)
   @16,27 Say "IGV        ¯ " Get ffFactig In Canic1 When .F.
   @17,27 Say "TOTAL  "+If(TRF_MND=="S","S/ ","US$")+" ¯ " Get ffFactot In Canic1 When .F.
   @18,27 Say Repl("-",25)

   While lContinue
      @19,27 Say "Forma Pago ¯ " Get dFactpg In Factpg Show 7 Valid Existe(TAB_GENERAL,1,"SQ"+dFactpg) .and. If(dFactpg == "1",ChkDayToPaid(dClicod_2,@dClindp,M_CLIENTES,1,"Clides"),.T.)   // 15.03.21
      @20,27 Say "V.REF  S/  ¯ " Get dFactvr In Canic1
      @21,27 Say "% Det      ¯ " Get dFacpdi Pict "@K 99" When nRound(Max(ffFactot,CmbValue(dFactvr,TRF_MND)),12,2) >= nRound(CmbValue(If(dFacttr>0,DET_MTC,DET_IGV),TRF_MND),12,2)
      SetCursor(ON); Read; SetCursor(cCursor)
      If !(nRound(Max(ffFactot,CmbValue(dFactvr,TRF_MND)),12,2) >= nRound(CmbValue(If(dFacttr>0,DET_MTC,DET_IGV),TRF_MND),12,2))
         dFacpdi:= 0
      EndIf
      @21,41 Say Tran(dFacpdi,"@R 99") Color C_INTENSO
      If dFacpdi > 0
         dFacret:= Max(ffFactot,CmbValue(dFactvr,TRF_MND))*(dFacpdi/100)
         @21,43 Say Tran(dFacret,'@R 999,999.99') Color C_INTENSO
      Else
         dFacret:= 0
         @21,43 Say Tran(dFacret,'@R 999,999.99') Color C_INTENSO
      EndIf
      @20,41 Say Tran(dFactvr,"@R 9,999,999.99") Color C_INTENSO
      @23,29 Prompt " Continuar "
      @23,40 Prompt " Regresar "
      Menu to nnAlt
      If Str(nnAlt,1) == "1"
         lContinue:= .F.
      EndIf
   End
   Window()

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   dFacnum:= If(dFactot>0, CreaCodigo(.T.),'Z'+GenCodigo('9',.T.))
   dFactip:= If(dFactot>0, 'F','Z')

   For n:= 1 To Len(aNum)
       DbGoto(Val(aNum[n]))
       If Recordlock()
          Repl Facnfa With dFacnum
          Repl Facbco With "", Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()
          GenOTJoin(Facnum,dFacnum,dFacfre)
       EndIf
   Next

   If Recordadd()
      Repl Facnum With dFacnum , Facfre With dFacfre , Volnum With dVolnum
      Repl Factip With dFactip , Factpm With dFactpm , Factvm With dFactvm
    *-Repl Factde With dFactde , Factal With dFactal , Factse With dFactse
      Repl Factde With dFactde , Factal With ffFactal, Factse With dFactse
      Repl Facttr With dFacttr , Factce With dFactce , Factga With dFactga
      Repl Factma With dFactma , Factls With dFactls , Factlq With dFactlq
    *-Repl Factrt With dFactrt , Factdc With dFactdc , Factig With dFactig
    *-Repl Factot With dFactot , Facret With dFacret , Factbf With dFactbf
      Repl Factrt With dFactrt , Factdc With dFactdc , Factig With ffFactig
      Repl Factot With ffFactot, Facret With dFacret , Factbf With dFactbf
      Repl Factbr With dFactbr , Factpr With dFactpr , Faccif With dFaccif
      Repl Clicod With dClicod , Clifac With dClifac , Facref With dFacref
      Repl Sernum With dSernum , Conite With dConite , Facref_2 With dFacref_2
      Repl Contrt With dContrt , Facmnd With dFacmnd , Agecod With dAgecod
      Repl Facsit With "1"     , Imgflg With "0"     , Facfcp With dFacfcp
      Repl Facrgp With dFacrgp , Facpol With dFacpol , Facfnp With dFacfnp
      Repl Factin With dFactin , Factvr With dFactvr , Facpdi With dFacpdi
      Repl Facadc With dFacadc , Clicod_2 With dClicod_2
      Repl Factpg With dFactpg                                              // 15/03/21 Pago al Cretido / Contado

                                                                            // 15/03/21 Fecha de cuota unica
    *-Repl Facfpc With If(dFactpg == "1",Date()+dClindp,Ctod(""))           // Deshabiltado por CTB (galvarez) 14/12/21
      Repl Facfpc With If(dFactpg == "1",(Date()+dClindp)-1,Ctod(""))       // Indicado por CTB (galvarez)     14/12/21

      DbCommit(); DbUnlock()
   EndIf
   Mensaje(); aNum:= {}
   Multibox("Factura "+dFacnum+" generada"," Aviso ",,C_TABLA)

Return(2)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChgTipo()
   Local lReturn:= .F.

   If !Existe(TAB_GENERAL,1,"49"+dFactcc)
      Error("El Dato Ingresado No es V lido. Presione "+;
            "F4 para Tabla de Ayuda")
   Else
      dCliaux:= If(dFactcc == "A","Agecod","Clicod"); lReturn:= .T.
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenOTJoin(ffFacnum,dFacnum,dOrdfre)
   Local ii, nn, nSele:= Sele(), aNum:= {}

   DbSelect(M_ORDEN_TRAB,4)
   DbSeek(ffFacnum)
   While ffFacnum == Facnum .and. !eof()
      If Ordsit <> "A"
         aadd(aNum,Recno())
      EndIf
      DbSkip()
   End

   For nn:= 1 To Len(aNum)
       DbGoto(aNum[nn])
       Priva aaCam[FCount()]

       aFields(aaCam)
       For ii:= 1 To FCount()
           &("oo"+aaCam[ii]):= &(aaCam[ii])
       Next

       ooFacnum:= dFacnum
       ooOrdfre:= dOrdfre
       ooOrdnum:= GenCodigo("6", TRUE)
       ooImgflg:= "0"

       If RecordAdd()
          For ii:= 1 To FCount()
              Repl &(aaCam[ii]) with &("oo"+aaCam[ii])
          Next
          DbCommit(); DbUnlock()
       EndIf
   Next
   Select(nSele)

Return

*-Procedure CreaCodigo(lCrea)
*-   Local fDoccod:= If(CKEY == "2","M","4")
*-   Local nI:= If(fDoccod == "M",2,1)
*-
*-   lCrea:= If(lCrea == NIL,.T.,lCrea)
*-
*-Return(If(fDoccod == "M","J","")+SubS(GenCodigo(fDoccod,lCrea),nI))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure CmbValue(nValue,fFacmnd)
*-Return(nRound(nValue/If(fFacmnd == "D",nCambio,1),12,2))
