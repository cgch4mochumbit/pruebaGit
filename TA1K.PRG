*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1k                                                      *
* DESCRIPCION : Estadistica                                               *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 28.01.08 al 29.01.08                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "atlantis.ch"
Procedure Ta1k()
   Local aFiles:= {M_GASTOS,M_CHEQUES,M_SERVICIO,M_CONOCIMIENTO,M_CONTENEDOR,;
                   M_ORDEN_TRAB,M_TARJAS,M_FACTURAS,T_CAMBIO,TAB_GENERAL}
   Local lWhile:= .T.
   Local aStruC:= { {"Sernum","C", 6, 0},{"Serflg","D", 8, 0},;
                    {"Serc20","N", 3, 0},{"Serc40","N", 3, 0},;
                    {"Sersto","N",12, 3},{"Servei","N",12, 3},;
                    {"Serhab","N",12, 3},{"Serdeb","N",12, 3},;
                    {"Serbul","N", 6, 0}}

   Local aStruD:= { {"Sernum","C", 6, 0},{"Serglo","C",40, 0},;
                    {"Serhab","N",12, 3},{"Serdeb","N",12, 3} }

   Priva cCabe := Left(Filetmp('dbf'),8)
   Priva cDeta := Left(Filetmp('dbf'),8)
   Priva fSernum, fSerflg, fFecini, fFecfin

   Mensaje(" Espere un momento por favor "," Procesando ",C_ACCION)
   DbCreate(cCabe,aStruC)
   DbCreate(cDeta,aStruD)
   If !aOpen(aFiles) .Or. !NetUse(cCabe,,.F.) .Or. !NetUse(cDeta,,.F.)
      aClose(aFiles)
      (cCabe)->(DbClosearea()); Ferase(cCabe+".dbf")
      (cDeta)->(DbClosearea()); Ferase(cDeta+".dbf")
      Return
   EndIf
   DbCreateIndex(cDeta,"Sernum",{|| Sernum})
   cFiletxt:= Filetmp()
   Mensaje()

   Window(10,19,15,60," Estado de Cta x Servicio ")
   Showtecla({"Esc"},{"Salir"})
   @12,21 Say "Servicio ¯"
   @13,21 Say "Del      ¯"
   @13,45 Say "al ¯"
   While lWhile
      fSernum:= Spac( 6); fFecini:= fFecfin:= Ctod('')
      @12,32 Get fSernum In Sernum View Sernum+' '+DarItem(TAB_GENERAL,1,"03"+Sernav,'Left(Grlids,20)')+;
                 ' V: '+Servje+' '+Dtoc(Serfud) Ret Sernum;
                 Valid Empty(fSernum) .Or. (PadNumero(@fSernum, 6) .and. Existe(M_SERVICIO, 1,fSernum))
      @13,32 Get fFecini In Canfca Valid !Empty(fFecini) When Empty(fSernum)
      @13,50 Get fFecfin In Canfca Valid !Empty(fFecfin) .Or. Lastkey() == ARROW_UPP When Empty(fSernum)
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() <> ESC
         (cCabe)->(__DbZap()); (cDeta)->(__DbZap())
         CalcEstCta()
      Else
         lWhile:= .F.
      EndIf
   End
   Window(); Showtecla()
   (cCabe)->(DbClosearea()); Ferase(cCabe+".dbf")
   (cDeta)->(DbClosearea()); Ferase(cDeta+".dbf"); Ferase(cDeta+".ntx")
   aClose(aFiles)

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CalcEstCta()
   Local cBuscar:= If(!Empty(fSernum),fSernum,Dtos(fFecini))
   Local nIndi  := 1+If(Empty(fSernum),1,0)
   Local cWhile := If(!Empty(fSernum),"fSernum == Sernum","Dtos(Serflg) <= Dtos(fFecfin)")

   Mensaje(" Espere un momento por favor "," Procesando ",C_ACCION)
   DbSelect(M_SERVICIO,nIndi)
   DbSeek(cBuscar,.T.)
   While &cWhile
      fSernum:= Sernum; fSerflg:= Serflg
      GetInfo()
      DbSkip()
   End
   Mensaje()
   BrowseInfo()

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetInfo()
   Local aF     := {{M_TARJAS,6},{M_FACTURAS,5},{M_CONOCIMIENTO,1},{M_GASTOS,1}}
   Priva aOrd   := {}, aGto:= {}, aExt:= {"de","al","dc","tr","ga"}, nSele  := Sele()
   Priva nC20   := nC40:= nVEI:= nSTO:= nBul:= 0, fAuxnum:= fCnttam:= ""
   Priva fFactde:= fFactd2:= fFactal:= fFactdc:= fFacttr:= fFactga:= fTcavve:= 0
   Priva nTothab:= nTotdeb:= 0, aSgcdes

   For i:= 1 To Len(aF)
       DbSelect(aF[i][1],aF[i][2])
       DbSeek(fSernum); fAuxnum:= ""; aSgcdes:= {}
       While fSernum == Sernum .and. !eof()
          Do &("GetInfo"+Str(i,1))
          DbSkip()
       End
   Next
   CargaInfo(cDeta,.F.)
   CargaInfo(cCabe,.T.)
   Select(nSele)

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetImpMN(cMoneda,nTcavve,nMonto)
    Local nSele:= Sele(), nReturn:= nMonto

    If cMoneda <> "S"
       nReturn:= nRound(nMonto*nTcavve,10,2)
    EndIf
    Select(nSele)

Return(nReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetTC(dFecha)
   Local nSele:= Sele(), nReturn:= 0

   DbSelect(T_CAMBIO,1)
   DbSeek(dFecha,.T.)
   If Tcafrg > dFecha
      DbSkip(-1)
   EndIf
   nReturn:= Tcavve
   Select(nSele)

Return(nReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure BuscaGlosa(cBuscar,aAux)
   Local i:= 0, n:= Len(cBuscar), nReturn:= 0

   For i:= 1 To Len(aAux)
       If cBuscar == Left(aAux[i],n)
          nReturn:= i; Exit
       EndIf
   Next

Return(nReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetInfo1()
   If Contrt == "FCL"
      If fAuxnum <> Tarnum
         fAuxnum:= Tarnum
         fCnttam:= DarItem(M_CONTENEDOR,1,Sernum+Conite+Contrt+Merite,"Cnttam")
         &("nC"+fCnttam)+= 1
      EndIf
   Else
      cAux:= If(Contrt == "VEI",Contrt,"STO")
      &("n"+cAux)+= Tarpes
   EndIf
   nBul+= (Tarblt-Tarcrf)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetInfo2()
   Local i:= 0

   If Facsit <> "0"
      fTcavve:= GetTC(Facfre); fFacnum:= Facnum
      For i:= 1 To Len(aExt)
          &("fFact"+aExt[i])+= GetImpMN(Facmnd,fTcavve,&("Fact"+aExt[i]))
      Next

      *- Ordenes de Trabajo -*
      DbSelect(M_ORDEN_TRAB,4)
      DbSeek(fFacnum); nTotimp:= 0
      If (M_FACTURAS)->Facmnd == "S"
         DbEval({|| nTotimp+=If(Ordsit <> 'A',Ordimp,0)},,{|| fFacnum == Facnum },,,.T.)
         fTcavve:= nRound((M_FACTURAS)->Factse/nTotimp,6,3)
      EndIf
      DbSeek(fFacnum)
      While fFacnum == Facnum .and. !eof()
         If Ordsit <> "A"
          *-nImpMN:= GetImpMN("D",fTcavve,Ordimp)
            nImpMN:= Ordimp                              // 01/05/08
            If Ordmnd <> "S"                             // 01/05/08
               nImpMN:= GetImpMN(Ordmnd,fTcavve,Ordimp)  // 01/05/08
            EndIf                                        // 01/05/08
            fOrdsrv:= If(Ordsrv == "X",Ordsrv,"O")
            If (n:= BuscaGlosa(fOrdsrv+Orddsv,aOrd)) > 0
               aTmp:= Split(aOrd[n],";")
               aTmp[2]:= Str(Val(aTmp[2])+nImpMN,10,2)
               aOrd[n]:= aTmp[1]+";"+aTmp[2]
            Else
               aadd(aOrd,fOrdsrv+Orddsv+";"+Str(nImpMN,10,2))
            EndIf
         EndIf
         DbSkip()
      End
      Select(M_FACTURAS)
   EndIf
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetInfo3()
   If Consit <> "A" .and. !Empty(Sgcdes)
      If !(Ascan(aSgcdes,Sgcdes) > 0)
         aadd(aSgcdes,Sgcdes)
         fSgcimp:= DarItem(M_CHEQUES,1,Sgcdes,"Sgcimp")
         fTcavve:= GetTC((M_CHEQUES)->Sgcfre)
         fFactd2+= GetImpMN("D",fTcavve,fSgcimp)
      EndIf
   EndIf
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GetInfo4()
   fTcavve:= GetTC(If(Empty(Gstfre),fSerflg,Gstfre))
   aadd(aGto," "+Gstcon+";"+Str(GetImpMN(Gstmnd,fTcavve,Gstimp),10,2))
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CargaInfo(cFile,lCarga)
   Local i:= 0, aMto:= {{"DESCARGA",fFactde,fFactd2},{"ALMACENAJE",fFactal,0},;
                        {"TRACCION",fFacttr,fFacttr},{"GTO. ADM",fFactga,0}}

   Select(cFile)
   If !lCarga
      For i:= 1 to Len(aMto)
          If Recordadd()
             Repl Sernum with fSernum   , Serglo with aMto[i][1]
             Repl Serhab with aMto[i][2], Serdeb with aMto[i][3]
             DbCommit()
             nTothab+= aMto[i][2]; nTotdeb+= aMto[i][3]
          EndIf
      Next

      If Len(aOrd) > 0
         If Recordadd()
            Repl Sernum with fSernum, Serglo with "ORDENES DE TRABAJO:"
            DbCommit()
         EndIf

         For i:= 1 To Len(aOrd)
             aTmp:= Split(aOrd[i],";")
           *-c      := If(Left(aTmp[1],1) == "O","hab","deb")
             c      := Left(aTmp[1],1)
             aTmp[2]:= Val(aTmp[2])

             If Recordadd()
                Repl Sernum with fSernum, Serglo with "--"+SubS(aTmp[1],2)
                Repl Serhab with aTmp[2]
                Repl Serdeb with If(c == "X",aTmp[2],0)
                DbCommit()
                nTothab+= aTmp[2]; nTotdeb+= If(c == "X",aTmp[2],0)
             EndIf
         Next
      EndIf

      If Len(aGto) > 0
         If Recordadd()
            Repl Sernum with fSernum, Serglo with "GASTOS INCURRIDOS:"
            DbCommit()
         EndIf

         For i:= 1 To Len(aGto)
             aTmp   := Split(aGto[i],";")
             aTmp[2]:= Val(aTmp[2])
             If Recordadd()
                Repl Sernum with fSernum, Serglo with "--"+SubS(aTmp[1],2)
                Repl Serdeb with aTmp[2]
                DbCommit()
                nTotdeb+= aTmp[2]
             EndIf
         Next
      EndIf
   Else
      If Recordadd()
         Repl Sernum with fSernum, Serflg with fSerflg
         Repl Serc20 with nC20   , Serc40 with nC40
         Repl Sersto with nRound(nSTO/1000,12,3)
         Repl Servei with nRound(nVEI/1000,12,3)
         Repl Serhab with nTothab, Serdeb with nTotdeb, Serbul with nBul
         DbCommit(); DbUnlock()
      EndIf
   EndIf

Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure BrowseInfo()
   Local bFuncti:= {|x,y| CtrInfo(x,y)}
   Local aCampos:= {"Sernum+' '+Dtoc(Serflg)+' '+Str(Serc20,3)+"+;
                    "' '+Str(Serc40,3)+' '+Tran(SerSTO,'@R 99,999.999')+"+;
                    "' '+Tran(SerVEI,'@R 9,999.999')+' '+Tran(Serhab,'@R 999,999.99')+"+;
                    "' '+Tran(Serdeb,'@R 999,999.99')+' '+Tran(Serhab-Serdeb,'@R 999,999.99')+If(Serbul > 0,'*',' ')"}
   Window(5,0,22,79," Estado de Cuenta x Servicio ",,.F.)
   @06,01 Say "Servi. LLegada  C20 C40 STO Ton.   VEI Ton.   Ingresos   Egresos     Saldo" Color C_INTENSO
   Showtecla({"Esc","Enter"},{"Salir","Detalle"})
   Select(cCabe)
   DbGoTop(); Keyb Chr(19)
   Browsing(7,1,21,78, aCampos,, bFuncti,"","","","")
   Window()
   ShowTecla()
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CtrInfo(nMod, oObj)
   Local nKey := Lastkey(), nReturn:= 1

   If nKey == ENTER .and. !Empty(Sernum)
      ViewInfo(); Keyb Chr(19)
   ElseIf nKey == ESC
      nReturn:= 0
   EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Static Procedure ViewInfo()
   Local fSernav

   Mensaje(" Espere un momento por favor "," Procesando ",C_ACCION)
   Print_On(cFiletxt:= Filetmp())
   fSernav:= DarItem(M_SERVICIO,1,Sernum,"Sernav")
   ? DS_EMPRESA; ?
   ? "Servicio ¯ "+TypeLet(L_NEGRITA)+Sernum+TypeLet(L_NEGRITA,.F.)+"  Nave ¯ "+DarItem(TAB_GENERAL,1,"03"+fSernav,'Left(Grlids,20)')
   ? "Descarga ¯ "+Dtoc(Serflg); ?
   ? TypeLet(L_NEGRITA)+"Mercaderia:"+TypeLet(L_NEGRITA,.F.)
   ? " Contendor(es) 20'  ¯ "+Str(Serc20,3)
   ? " Contendor(es) 40'  ¯ "+Str(Serc40,3)
   ? " Merc. Suelta  (Tn) ¯ "+Tran(SerSTO,'@R 999,999.999')
   ? " Merc. Rodante (Tn) ¯ "+Tran(SerVEI,'@R 999,999.999'); ?
   ? TypeLet(L_NEGRITA)+"Importes  :"+Spac(33)+"  Ingresos"+Spac( 8)+"Egresos"+TypeLet(L_NEGRITA,.F.)
   DbSelect(cDeta,1)
   DbSeek((cCabe)->Sernum)
   While (cCabe)->Sernum == Sernum .and. !eof()
      ? " "+Serglo+'  '+If(at(":",Serglo) > 0,"",Tran(Serhab,'@R 9,999,999.99')+'   '+Tran(Serdeb,'@R 9,999,999.99'))
      DbSkip()
   End
   Select(cCabe)
   ? Spac(43)+Repl("-",12)+'   '+Repl("-",12)
   ? PadL("Sub Total ¯ ",43)+Tran(Serhab,'@R 9,999,999.99')+'   '+Tran(Serdeb,'@R 9,999,999.99')
   ? Spac(43)+Repl("=",27)
   ? PadL("Total S/. ¯ ",43)+TypeLet(L_NEGRITA)+Tran(Serhab-Serdeb,'@R 9,999,999.99')+TypeLet(L_NEGRITA,.F.)
   Eject
   ?? Chr(ESC) + "@"
   Print_Off(); Mensaje()
   ViewFile(cFiletxt, 90,5,1,22,78)
   Ferase(cFiletxt)

Return
