*-------------------------------------------------------------------------*
* SISTEMA     : Control de Almacen                                        *
* UBICACION   : Deposito Temporal                                         *
* PROGRAMA    : Ta1p                                                      *
* DESCRIPCION : Documentos Cancelados                                     *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 21/06/13 al 21/06/13                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta1p()
  Local aFiles:= {M_CANCELACION,D_CANCELACION,M_FACTURAS,M_CLIENTES,;
                  D_FACTURAS,TAB_GENERAL,T_CAMBIO,T_DOCUMENTOS}
  Local lWhile:= .T.
  Priva aFields := {"Factip+' '+Facnum+' '+Space(10)+' '+VerClt()+' '+Dtoc(Facfre)+' '+"+;
                    "Dtoc(Facfca)+' '+Facmnd+' '+Tran(Factot,'@R 9,999,999.99')"}
  Priva bFiltro := {|| If(Empty(Facfca),"P","C")+Clicod_2 == "C"+fClicod }, bFuncti:= {|x,y| CtrxFact1(x,y)}

  If !aOpen(aFiles)
     aClose(aFiles); Return
  EndIf

  (M_FACTURAS )->(DbSetFilter({|| Facsit # "0" .and. Dtos(Facfca) >= FACFCANEW }))
  (M_CLIENTES )->(DbSetFilter({|| Clisit # INACTIVO }))

  DbSelect(M_FACTURAS,14)
  Showtecla({"Esc"},{"Salir"})
  Window(5,1,22,78," Documentos Cancelados ")
  @07,03 Say "Cliente ¯"
  @08,01 Say "Ã"+Repl("Ä",76)+"´" Color C_Intenso
  @09,03 Say "T Nro.Doc. Nota Ing      Cliente          Emision  Cancel.  M   Importe" Color C_Intenso

  While lWhile
     fClicod:= Spac( 6)
     @07,13 Get fClicod In Clicod Show 30
     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() != ESC
        Keyb Chr(19)
        Showtecla({"Esc","Tab","F5"},{"Salir","Consultar","Buscar"})
        Browsing(10,3,21,77, aFields,, bFuncti,"","", "C"+fClicod, bFiltro)
        Scroll(10,3,21,77)
        Showtecla()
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
Procedure CtrxFact1(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nKey == TAB
     CheckCancel()
     Keyb Chr(19)
  ElseIf nKey == F5 .and. !Empty(Factip)
     nReturn:= If(BuscarDoc(),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == ESC
     nReturn:= If(Multibox("¨ Salir de Documentos Cancelados ?"," Confirme ",;
                          {" Si "," No "},C_TABLA) == 1,0,1)
     Keyb Chr(19)
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CheckCancel()
  Local nArea:= Select(), nOrder:= IndexOrd(), nRecno:= Recno()
  Local cBuscar:= Factip+Facnum, n:= 0
  Local aFields:= {"Cantdc+'-'+Canndc"}, bFiltro:= {|| Cantdc+Canndc == cBuscar }
  Local bFuncti:= {|x,y| CtrxCan(x,y)}

  DbSelect(M_CANCELACION,2)
  DbSeek(cBuscar)
  Window(8,3,19,77," Detalle de Cancelaci¢n ")
  @09,06 Say "Document" Color C_Intenso
  @08,15 Say "Â" Color C_Intenso
  @19,15 Say "Á" Color C_Intenso
  For n:=  9 To 18
     @n,15 Say "³" Color C_Intenso
  Next
  @13,15 Say "Ã"+Repl("Ä",61)+"´" Color C_Intenso
  @10,17 Say "Cancelaci¢n ¯"+Spac(18)+""
  @11,17 Say "Tipo        ¯"+Spac(18)+"Moneda   ¯"
  @12,17 Say "Importe     ¯"+Spac(18)+"F.Cancel ¯"
  @14,17 Say "Tipo   N£mero    Banco      F.Cancel M   T.C      Importe" Color C_Intenso
  Showtecla({"Esc"},{"Salir"})
  Keyb Chr(19)
  Browsing(10,4,18,14, aFields,, bFuncti,"","", cBuscar, bFiltro)
  Window(); Showtecla()
  DbSelect(nArea,nOrder)
  DbGoTo(nRecno)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrxCan(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1
  Local nArea:= Sele(), n:= 0, fCannum

  If Str(nMod,1,0) $ "12"
     Tone(250 , 0)
  ElseIf Chr(nKey) $ Chr(30)+Chr(31)+Chr(19)+Chr(4)+Chr(24)+;
                 Chr(5)+Chr(18)+Chr(3)+Chr(1)+Chr(6)+Chr(32)
     @10,31 Say Cancce Color C_Intenso
     @11,31 Say Daritem(TAB_GENERAL,1,"86"+Cantdc,"Left(Grlids,12)") Color C_Intenso
     @12,31 Say Tran(Canimp,'@R 9,999,999.99') Color C_Intenso
     @11,60 Say Daritem(TAB_GENERAL,1,"14"+Canmnd,"Left(Grlids,15)") Color C_Intenso
     @12,60 Say (M_FACTURAS)->(Dtoc(Facfca)) Color C_Intenso
     fCannum:= Cannum
     DbSelect(D_CANCELACION,1)
     DbSeek(fCannum)
     While fCannum == Cannum .And. ++n < 5 .And. !Eof()
        @14+n,17 Say Daritem(TAB_GENERAL,1,"85"+Cantpo,"Left(Grlids,5)")+" "+;
        Candoc+" "+Daritem(TAB_GENERAL,1,"15"+Bannum,"Left(Grlids,10)")+" "+;
        Dtoc(Canfec)+" "+Canmnd+" "+Tran(Cantca,'@R 999.999')+" "+;
        Tran(Canimp,'@R 9,999,999.99')
        DbSkip()
     End
     Sele(nArea)
  ElseIf nKey == TAB
     CheckDetCan()
     Keyb Chr(19)
  ElseIf nKey == ESC
    nReturn:= 0
    Keyb Chr(19)
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CheckDetCan()
  Local nArea:= Sele(), cBuscar:= Cannum
  Local aFields:= {"Vertipo()+' '+Candoc+' '+VerBanco1()+' '+Dtoc(Canfec)+' '+"+;
                   "Canmnd+' '+Tran(Cantca,'@R 999.999')+' '+Tran(Canimp,'@R 9,999,999.99')"}
  Local bFiltro:= {|| Cannum == cBuscar }
  Local bFuncti:= {|x,y| CtrxDetCan(x,y)}

  DbSelect(D_CANCELACION,1)
  Browsing(15,16,18,74, aFields,, bFuncti,"","", cBuscar, bFiltro)
  Sele(nArea)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrxDetCan(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nKey == ESC .Or. nKey == TAB
    nReturn:= 0
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure VerTipo()
Return(Daritem(TAB_GENERAL,1,"85"+Cantpo,"Left(Grlids,5)"))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure VerBanco1()
Return(Daritem(TAB_GENERAL,1,"15"+Bannum,"Left(Grlids,10)"))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure BuscarDoc()
   Local nSele:= Sele(), nIndi:= IndexOrd(), nGoto:= Recno()
   Local cKey := Left(Indexkey(),34), lReturn:= .F.
   Local uFactip:= " ", uFacnum:= Spac( 8)

   ShowTecla({"Esc"}, {"Salir"})
   Window(19,50,22,77, " Buscar ")
   @20,52 Say "Clave     ¯" Get uFactip In Facti4 Show 10
   @21,52 Say "Expresion ¯" Get uFacnum Pict "@!" Valid !Empty(uFacnum)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      DbSelect(M_FACTURAS,10)
      If DbSeek(uFactip+uFacnum) .and. "C"+fClicod == &cKey
         nGoto:= Recno(); lReturn:= .T.
      Else
         Error("Documento # "+uFactip+"-"+uFacnum+" no esta cancelado, verifique")
      EndIf
   EndIf
   Window(); Showtecla()
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(lReturn)
