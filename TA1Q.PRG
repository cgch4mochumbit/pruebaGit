*-------------------------------------------------------------------------*
* SISTEMA     : Almacen                                                   *
* UBICACION   : Deposito Temporal                                         *
* PROGRAMA    : Ta1q                                                      *
* DESCRIPCION : Abonos Cta. Cte                                           *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 20/06/13 al 20/06/13                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta1q()
  Local lWhile  := .T.
  Local aFiles  := {M_CUENTAS, M_DEPOSITOS, T_AGENCIAS, D_CANCELACION,M_ABONOSCTA,TAB_GENERAL,M_CLIENTES}
  Local aFields := {"' '+Doctip+'   '+Docnum+'  '+Dtoc(Docfre)+"+;
                    "'  '+Docmnd+'  '+Tran(Doctot,'@R 9,999,999.99')+' '+Tran(Docsld,'@R 9,999,999.99')"}
  Local bFiltro := {|| Clicod == fClicod }
  Local bFuncti := {|x,y| Ctral1f(x,y)}
  Priva fClicod, lNoEdita, fAneruc
  Priva cError:= "El Dato Ingresado No es V lido. Presione "+;
                 "F4 para Tabla de Ayuda"
  Priva nPag

  If !aOpen(aFiles)
     aClose(aFiles); Return
  EndIf
  (M_CLIENTES )->(DbSetFilter({|| Clisit # INACTIVO }))
  (M_DEPOSITOS)->(DbSetFilter({|| Depmod <> "L" }))

*-DbSelect(M_ABONOSCTA,2)
  DbSelect(M_ABONOSCTA,6)
  Showtecla({"Esc"},{"Salir"})
  Window(6,10,22,71," Abonos en Cta. Cte. ")
  @08,12 Say "Cliente ¯"
  @09,10 Say "Ã"+PadC(' Relacion de Abonos en Cta. Cte',60,"Ä")+"´" Color C_Intenso
  @10,12 Say "Tipo  Documento   Emision   M    Importe        Saldo " Color C_Intenso
  @09,10 Say "Ã"+Repl("Ä",60)+"´" Color C_Intenso
  While lWhile
     fClicod:= Spac( 6)
     @08,22 Get fClicod In Clicod Show 25
     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() != ESC
        fAneruc:= DarItem(M_CLIENTES,1,fClicod,"Cliruc")
        Keyb Chr(30)
        Showtecla({"Esc","Ins","Enter","Del","F5","F7"},{"Salir","A¤ade","Detalle","Borra","Busca","Imprime"})
        Browsing(11,11,19,70, aFields,, bFuncti,"","", fClicod, bFiltro)
        Scroll(11,11,19,70)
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
Procedure Ctral1f(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If nKey == INSERT
     lNoEdita:= .F.
     nReturn:= If(AddAbono(.T.),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == ENTER .and. !Empty(Doctip)
     lNoEdita:= .T.
     nReturn:= If(AddAbono(.F.),2,nReturn)
     Keyb Chr(19)
  ElseIf nKey == DEL .and. !Empty(Doctip)
     If Docsld < Doctot
        Error("Abono utilizado en P.Cobranza, Verifique"); Keyb Chr(19)
     Else
        If DelAbono()
           If Clicod <> fClicod
              oObj:Refreshall(); oObj:GoTop()
           Else
              nReturn:= 2
           EndIf
        EndIf
        Keyb Chr(19)
     EndIf

  ElseIf nKey == F5 .and. !Empty(Docnum)
    uGoto:= Recno(); uIndi:= IndexOrd()
    DbSetOrder(2)
    ShowTecla({"Esc"}, {"Salir"})
    If xBuscar("Nro. Abono",,fClicod+"5")
       nReturn:= 2; uGoto:= Recno()
    Else
       DbGoto(uGoto); uGoto:= 0
    EndIf
    DbSetOrder(uIndi)
    ShowTecla()
    Keyb Chr(19)
  ElseIf nKey == F7
     AbonoXCliente(); Keyb Chr(19)
  ElseIf nKey == ESC
     If Multibox("¨ Salir de Abonos en Cta. Cte. ?"," Confirme ",;
                    {" Si "," No "},C_TABLA) == 1
        nReturn:= 0
     EndIf
     Keyb Chr(19)
  EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure AddAbono(lEstado)
  Local cTitulo:= If(!lNoEdita,If(lEstado," A¤adir "," Editar ")," Consultar ")
  Priva fDocnum, fDocfre, fDoctot, fDocsld, fDocmnd, fDoctip, fClicod_3
  Priva fDocbco, fOrdnum, fCancce, fCccnum, cGet:= " ", lReturn:= .F.
  Priva fAuxtip:= " ", aDepCyb:= {}, cCondi:= "Len(aDepCyb) > 0"
  Priva lPrimero:= .F.

  fDoctip:= If(lEstado,"5"     ,Doctip)
  fDocnum:= If(lEstado,Spac(10),Docnum)
  fDocfre:= If(lEstado,Date()  ,Docfre)
  fDoctot:= If(lEstado,0.00    ,Doctot)
  fDocsld:= If(lEstado,0.00    ,Docsld)
  fDocmnd:= If(lEstado,Spac( 1),Docmnd)
  fDocbco:= If(lEstado,Spac( 2),Docbco)
*-fCancce:= If(lEstado,Spac(10),Daritem(D_CANCELACION,4,Doctip+Docnum,"Cancce"))
  fCancce:= If(lEstado,Spac(10),Daritem(D_CANCELACION,7,fClicod+Doctip+Docnum,"Cancce"))
  fClicod_3:= If(lEstado,Spac( 6),Clicod_3)

  Window(7,24,17,56,cTitulo+"Abono ")
  Showtecla({"Esc"},{"Salir"})
  @08,26 Say "Tipo Doc ¯" Get fDoctip In Doctip Show 15 When .F.
  @09,26 Say "Nro.Doc. ¯" Get fDocnum In Docnum When CargaDepCyb() Valid ValDocnum()
*-@10,26 Say "Banco    ¯" Get fDocbco In Bannum Show 15 Valid Empty(fDocbco) .Or. Existe(TAB_GENERAL,1,'15'+fDocbco)
  @10,26 Say "Banco    ¯" Get fDocbco In Bannum Show 15 When If(&cCondi,.F.,.T.)
  @11,26 Say "Moneda   ¯" Get fDocmnd In Canmnd Show 10 When If(&cCondi,.F.,.T.)
*-@12,26 Say "Importe  ¯" Get fDoctot In Canimp
  @12,26 Say "Importe  ¯" Get fDoctot In Canimp When If(&cCondi,.F.,.T.)
  @13,26 Say "Saldo    ¯" Get fDocsld In Canimp When.F.
  @14,26 Say "Fecha    ¯" Get fDocfre In Canfec When If(&cCondi,.F.,.T.)
  @15,26 Say "Consig.  ¯" Get fClicod_3 In Clicod Show 12 When Existe(T_AGENCIAS,3,fClicod);
         Valid Empty(fClicod_3) .Or. Existe(M_CLIENTES,1,fClicod_3) Ret Clicod
  @16,26 Say "P.Cobran ¯" Get fCancce In Cancce When .F.
  If lNoEdita
     Clear Gets
     @0,80 Get cGet
     Read
  Else
     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() # ESC
        If If(lEstado,Recordadd(),Recordlock())
           If lEstado
              Repl Clicod With fClicod, Doctip With "5"

              Select(M_DEPOSITOS)
              For j:= 1 To Len(aDepCyb)
                  DbGoto(Val(aDepCyb[j]))
                  If Recordlock()
                     Repl Docnum With fDocnum
                     Repl Imgflg With Flag(Imgflg,.F.)
                     DbCommit(); DbUnlock()
                  EndIf
              Next

              If !Empty(PATH_TLS)
                 GenBat("sendfnz")
              EndIf

              Select(M_ABONOSCTA)

           EndIf
           Repl Imgflg With Flag(Imgflg,lEstado)
           Repl Docnum With fDocnum, Clicod_3 With fClicod_3
           Repl Docbco With fDocbco
           Repl Docfre With fDocfre, Docmnd With fDocmnd
           Repl Doctot With fDoctot, Docsld With fDoctot
           Repl Audpak With Dtos(Date())+Left(Time(),5)+CD_USUARIO
           Repl Imgflg With Flag(Imgflg,If(lEstado,,.F.))
           DbUnlock(); DbCommit(); lReturn:= .T.
        EndIf
     EndIf
  EndIf
  Window(); Showtecla()

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure DelAbono()
   Local lReturn:= .F., fDocnum:= Docnum

   If (Multibox("¨ Eliminar documento "+Rtrim(Docnum)+" de Cta. Cte ?"," Confirme ",;
                {" Si "," No "},C_TABLA)) == 1 .and. Recordlock()

      DbSelect(M_DEPOSITOS,11)
      While DbSeek(fDocnum+fAneruc) .and. Recordlock()
         Repl Docnum   With ""
         Repl Docnum_2 With ""
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      End

      If !Empty(PATH_TLS)
         GenBat("sendfnz")
      EndIf

      Select(M_ABONOSCTA)

      Repl Imgflg With Flag(Imgflg,.F.)
      Dbdelete(); DbUnlock(); DbSkip()
      lReturn:= .T.
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ValDocnum()
   Local nSele:= Sele(), lReturn:= .T.
   Local nGoto:= (M_CLIENTES)->(Recno())
   Local nIndi:= (M_CLIENTES)->(IndexOrd()), fClides

   If Empty(fDocnum)
      Error("Documento no valido, verifique"); lReturn:= .F.
   Else
      If !(PosAlpha(allTrim(fDocnum)) > 0)
         fDocnum:= PadL(Val(fDocnum),10,"0")
      EndIf

      If Existe(M_DEPOSITOS,11,fDocnum+fAneruc)
         Error("Documento "+Rtrim(fDocnum)+" ya esta asociado a otro(s) deposito(s)"); lReturn:= .F.
      ElseIf Existe(M_ABONOSCTA,2,fClicod+"5"+fDocnum)
         Error("Documento "+Rtrim(fDocnum)+" ya se encuentra en Cta.Cte"); lReturn:= .F.
      ElseIf Existe(M_ABONOSCTA,1,"5"+fDocnum)
         fClides:= DarItem(M_CLIENTES,1,fClicod,"Clides")
         Error("Documento "+Rtrim(fDocnum)+" ya se encuentra en Cta.Cte asociado a "+allTRim(fClides)); lReturn:= .F.
         (M_CLIENTES)->(DbSetOrder(nIndi))
         (M_CLIENTES)->(DbGoto(nGoto))
      EndIf
   EndIf
   Select(nSele)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure AbonoXCliente()
   Local fAbosit
   Priva fSendto:= "2", fFecini:= fFecfin:= Date()

   Window(10,19,16,61," Abonos en Cta. Cte")
   Showtecla({"Esc"},{"Salir"})
   @12,21 Say "Enviar a  ¯" Get fSendto In Sendto Show 18
   @13,21 Say "Situaci¢n ¯" Get fAbosit In Abosit Show 18
   @14,21 Say "Del       ¯" Get fFecini Pict "@D" When fAbosit == "2"
   @14,45 Say "Al ¯" Get fFecfin Pict "@D" When fAbosit == "2"
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      GenToFile(fAbosit)
   EndIf
   Window()
   Showtecla()

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenToFile(fAbosit)
   Local nI, nLine, nLon:= 92, nGoto:= Recno()
   Local cFileTxt, nReturn:= 1, aLine:= {}
   Local cFoot  := If(fAbosit == "1","X  A P L I C A R ","A P L I C A D O S")
   Local cBuscar:= "fClicod+"+If(fAbosit == "1","'1'","'0'+Dtos(fFecini)")
   Local cWhile := "Clicod+If(Docsld>0,'1','0')"+If(fAbosit == "1"," == ","+Dtos(Docfca) <= ")+;
                   "fClicod+"+If(fAbosit == "1","'1'","'0'+Dtos(fFecfin)")
   Local fDocfxx:= "Dtos(Docf"+If(fAbosit == "1","re","ca")+")"
   Priva nTotalS:= nTotalD:= 0, cChr:= If(fSendto == "2",' ',';')

   Mensaje("Generando Reporte"," Mensaje ",C_ACCION)
   DbSelect(M_ABONOSCTA,3)
   DbSeek(&cBuscar,.T.)
   While &cWhile .and. !eof()
      aadd(aLine,&fDocfxx+cChr+Docnum+cChr+Dtoc(Docfre)+cChr+Docmnd+cChr+;
                 Tran(Doctot,'@R 9,999,999.99')+cChr+Tran(Docsld,'@R 9,999,999.99')+cChr+;
                 DarItem(TAB_GENERAL,1,"15"+Docbco,"Left(Grlids,15)")+cChr+;
                 Daritem(D_CANCELACION,7,fClicod+Doctip+Docnum,"Cancce")+cChr+;
                 DarItem(M_CLIENTES,1,Clicod_3,"Left(Clides,15)"))
      &("nTotal"+Docmnd)+= If(fAbosit == "1",Docsld,Doctot)
      DbSkip()
   End
   aSort(aLine); nI:= nPag:= nLine:= 0

   Print_On(cFileTxt:= Filetmp())
   CabGenToFile(fAbosit)
   For nI:= 1 To Len(aLine)
      ? ' '+SubS(aLine[nI],10)
      If fSendto == "2" .and. (nLine++ > 39)
         ? Repl('-', nLon)
         ? Padc("***** Continua *****",nLon)
         Eject; nLine:= 0; CabGenToFile(fAbosit)
      EndIf
   Next
   If fSendto == "2"
      ? Repl('-', nLon)
      ?? TypeLet(L_NEGRITA)
   EndIf
   ? " T O T A L "+cChr+cFoot+" :"+cChr+"US$"+cChr+Tran(nTotalD,'@R 99,999,999.99')
   ? " T O T A L "+cChr+cFoot+" :"+cChr+"S/."+cChr+Tran(nTotalS,'@R 99,999,999.99')
   If fSendto == "2"
      ?? TypeLet(L_NEGRITA,.F.)
      ? Repl('-', nLon)
      ? Padc("***** Fin del Reporte *****",nLon)
      ?? Chr(ESC) + "@"
   EndIf
   Print_Off(); Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+20)
   Else
      ViewFile(cFileTxt,nLon+20,05,01,22,78,.F.,.T.)
   EndIf
   Ferase(cFileTxt)
 *-DbSelect(M_ABONOSCTA,2)
   DbSelect(M_ABONOSCTA,6)
   DbGoto(nGoto)

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CabGenToFile(fAbosit)
   Local cTitulo:= If(fAbosit == "1","Emision ","Cancel. ")

   If fSendto == "2"
      ?? PadR(Upper(DS_EMPRESA),30)+Spac(29)+"PAGINA : "+Str(++nPag,8)
      ? Spac(25)+"LISTADO DE "+DarItem(TAB_GENERAL,1,"87"+fAbosit,"Upper(Left(Grlids,16))")+Spac( 7)+"FECHA  : "+Dtoc(Date())
      If fAbosit == "2"
         ? Spac(21)+"( Del "+Dtoc(fFecini)+" al "+Dtoc(fFecfin)+" )"
      EndIf
      ? Spac(59)+"HORA   : "+Time()
      ?? TypeLet(L_NEGRITA)
      ? "CLIENTE :"+DarItem(M_CLIENTES,1,fClicod,"Left(Clides,40)")
      ?? TypeLet(L_NEGRITA,.F.)
      ? "+----------+--------+-+------------+------------+---------------+----------+---------------+"
      ? "|Documento |"+cTitulo+"|M|  Importe   |Por Aplicar |     Banco     |P.Cobranza| Consignatario |"
      ? "+----------+--------+-+------------+------------+---------------+----------+---------------+"
   Else
      ?? Upper(DS_EMPRESA)
      ? "LISTADO DE "+DarItem(TAB_GENERAL,1,"87"+fAbosit,"Upper(Left(Grlids,16))")
      If fAbosit == "2"
         ? Dtoc(fFecini)
         ? Dtoc(fFecfin)
      EndIf
      ? "CLIENTE;"+DarItem(M_CLIENTES,1,fClicod,"allTrim(Clides)")
      ? "Documento;"+cTitulo+";M;Importe;Por Aplicar;Banco;P.Cobranza;Consignatario"
   EndIf
Return

*--------------------------------------------------------------------*
*-                                                                  -*
*-                                                                  -*
*--------------------------------------------------------------------*
Procedure CargaDepCYB
   Local nSele:= Sele(), cBuscar:= "DF"+Spac(10)+fAneruc
   Local aFields:= {"If(Ascan(aDepCyb,Str(Recno(),8)) > 0,'*',' ')+' '+Dtoc(Depfde)+' '+Depnum+' '+Moncod+' '+"+;
                    "' '+Tran(Depimp,'@R 99,999,999.99')+' '+Depdoc+' '+DarItem(M_CUENTAS,2,Moncod+Bannum,'Left(Banabr,15)')+' '+Docnum_2+' '"}
*-                  "' '+Tran(Depimp,'@R 99,999,999.99')+' '+DarItem(M_CUENTAS,2,Moncod+Bannum,'Bancta')+' '+DarItem(M_CUENTAS,2,Moncod+Bannum,'Left(Banabr,15)')+' '+Docnum_2+' '"}
   Local bFiltro:= {|| Depsit+Deprub+Docnum+Aneruc == cBuscar}
   Local bFuncti:= {|x,y| CtrDepCYB(x,y)}
   Local bSet:= SetKey(F4,""), cSaveS:= SaveScreen(05,05,21,76)
   Local _nIndi:= (M_ABONOSCTA)->(IndexOrd()), _nGoto:= (M_ABONOSCTA)->(Recno())

   If !Empty(fDocbco)
      CmbBco()
   EndIf

   DbSelect(M_DEPOSITOS,10)
   If DbSeek(cBuscar)
      Keyb Chr(19)
      Window(09,05,19,76," Depositos CYB ")
      @10,08 Say "F.Deposi Deposito M    Importe       Nro. Documento       Banco"  Color C_INTENSO
      Showtecla({"Esc","Barra","Enter"},{"Salir","[Des]Marca","Imp Dep a FAC"})
      Browsing(11,6,18,75, aFields,, bFuncti,"","", cBuscar, bFiltro)
      Window(); Showtecla()
   Else
      Error("No hay informacion disponible, verifique")
   EndIf
   SetKey(F4,bSet)
   RestScreen(05,05,21,76,cSaveS)
   (M_ABONOSCTA)->(DbSetOrder(_nIndi))
   (M_ABONOSCTA)->(DbGoto(_nGoto))
   Select(nSele); Refresca()

Return(.T.)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrDepCYB(nMod,oObj)
  Local nKey:= Lastkey(), nReturn:= 1

  If Chr(nKey) $ Chr(19)+Chr( 4)+Chr(31)+Chr(30)+Chr(24)+Chr( 5)+;
                 Chr(18)+Chr( 3)
     @07,58 Say Tran(fDoctot,'@R 99,999,999.99') Color C_INTENSO
  ElseIf nKey == BARSPACE .and. !Empty(Depnum)
     If Empty(fDocmnd)
        fDocmnd:= Moncod; fDocfre:= Depfde; fDocbco:= Bannum
     ElseIf fDocmnd <> Moncod
        Error("Moneda difiere de la(s) seleccionada(s) anteriormente, verifique"); SetLastKey(0)
        Return(nReturn)
     ElseIf fDocfre <> Depfde
        Error("Fecha Deposito difiere de la(s) seleccionada(s) anteriormente, verifique"); SetLastKey(0)
        Return(nReturn)
     ElseIf fDocbco <> Bannum
        Error("Cuenta difiere de la(s) seleccionada(s) anteriormente, verifique"); SetLastKey(0)
        Return(nReturn)
     EndIf

     If (k:= Ascan(aDepCyb,Str(Recno(),8))) > 0
        If Recordlock()
           If !Empty(Docnum_2)
              Repl Docnum_2 With ""
              DbCommit()
           EndIf
           DbUnlock()

           aDel(aDepCyb,k)
           aSize(aDepCyb,Len(aDepCyb)-1)
           fDoctot-= Depimp
        EndIf
     Else
      *-AsociaDoc()
        aadd(aDepCyb,Str(Recno(),8))
        fDoctot+= Depimp
        If !lPrimero
           fDocnum:= PadR(allTrim(Depdoc),10," "); lPrimero:= .T.
        EndIf
     EndIf

     If !(fDoctot > 0)
        fDocmnd:= " "     ; fDocfre:= Ctod(''); fDocbco:= "  "
        fDocnum:= Spac(10); lPrimero:= .F.
     EndIf
     Keyb Chr(19)
  ElseIf nKey == ENTER .and. !Empty(Depnum)
     If !(Len(aDepCyb) > 0)
        Error("No hay deposito(s) seleccionado(s), verifique")
     Else
        nReturn:= 0; CmbBco(.F.)
     EndIf
     Keyb Chr(19)
  ElseIf nKey == ESC
     If !Empty(fDocbco)
        CmbBco(.F.)
     EndIf
     nReturn:= 0
     Keyb Chr(19)
  EndIf

Return(nReturn)

*--------------------------------------------------------------------*
*-                                                                  -*
*-                                                                  -*
*--------------------------------------------------------------------*
Procedure CmbBco(lCmb)

   lCmb:= IF(lCmb == NIL,.T.,lCmb)
   If lCmb
      (M_DEPOSITOS)->(DbGoto(Val(aDepCyb[1])))
      fDocbco:= (M_DEPOSITOS)->Bannum
   Else
      fDocbco:= DarItem(M_CUENTAS,1,fDocbco,"Bancod")
      fDocbco:= DarItem(TAB_GENERAL,1,"BJ"+fDocbco,"allTrim(Grlids)")
   EndIf

Return

*--------------------------------------------------------------------*
*-                                                                  -*
*-                                                                  -*
*--------------------------------------------------------------------*
*-Procedure AsociaDoc()
*-   Local fDoctip:= Left(Docnum_2,1), fDocnum:= SubS(Docnum_2,2)
*-   Local lReturn:= .T., Getlist:= {}, fAuxdoc:= fDoctip+fDocnum
*-   Local fDepimp:= Depimp
*-
*-   Window(11,25,16,55," Asocia Doc a "+Depnum+" ")
*-   Showtecla({"Esc"},{"Salir"})
*-   @13,27 Say "Documento ¯"
*-   @13,40 Say "-" Color "I"
*-   @13,39 Get fDoctip In Doctpo Show 0 Key "70"+CKEY+"2" Ret SubS(Grlicd,3,1);
*-          Valid Empty(fDoctip) .Or. Existe(TAB_GENERAL,1,"70"+CKEY+"2"+fDoctip)
*-   @13,41 Get fDocnum Pict "@!" When !Empty(fDoctip) Valid !Empty(fDocnum) .and. ChkDocAso(fDoctip,@fDocnum,fAuxdoc)
*-   @14,27 Say "Importe   ¯"
*-   @14,39 Say Tran(fDepimp,'@R 99,999,999.99') Color C_INTENSO
*-   SetCursor(ON); Read; SetCursor(OFF)
*-   If Lastkey() # ESC
*-      If !Empty(fDocnum) .and. RecordLock()
*-       *-Repl Docnum_2 With fDoctip+fDocnum; lReturn:= .T.
*-         Repl Docnum_2 With fDoctip+fDocnum
*-         DbCommit(); DbUnlock()
*-      EndIf
*-   EndIf
*-   Window(); Showtecla()
*-
*-Return(lReturn)

*--------------------------------------------------------------------*
*-                                                                  -*
*-                                                                  -*
*--------------------------------------------------------------------*
*-Procedure ChkDocAso(fDoctip,fDocnum,fAuxdoc)
*-   Local nSele:= Sele(), lReturn:= .T., fDepnum:= ""
*-   Local fDocdes:= DarItem(TAB_GENERAL,1,"12"+CKEY+fDoctip,"allTrim(Grlids)")
*-
*-   fDocnum:= PadL(Val(fDocnum),7,"0")
*-   If fAuxdoc <> fDoctip+fDocnum
*-      pIndi  := IndexOrd(); pGoto:= Recno()
*-      fDepnum:= DarItem(M_DEPOSITOS,12,fDoctip+fDocnum+fAneruc+Spac(10),"Depnum")
*-      DbSetOrder(pIndi) ; DbGoto(pGoto)
*-
*-      DarItem(M_CTACTE,6,fClicod+fDoctip+fDoctip+"-"+fDocnum,"Clicod")
*-      If (M_CTACTE)->Docsts <> "1"
*-         Error(fDocdes+" "+fDocnum+" esta cancelado(a), verifique"); lReturn:= .F.
*-      ElseIf (M_CTACTE)->(Eof())
*-         Error(fDocdes+" "+fDocnum+" no existe, verifique"); lReturn:= .F.
*-      ElseIf !Empty(fDepnum)
*-         Error(fDocdes+" "+fDocnum+" ya fue asignado(a) a "+fDepnum+", verifique"); lReturn:= .F.
*-      EndIf
*-   EndIf
*-   Sele(nSele)
*-
*-Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure AsignaNum()
*-   Local lReturn:= .T.
*-
*-   If fDoctip # fAuxtip
*-      fAuxtip:= fDoctip; fDocnum:= Spac(10)
*-   EndIf
*-
*-Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Static Function Refresca()
   Aeval(Getlist, { |x| x:Display()})
Return(.T.)
