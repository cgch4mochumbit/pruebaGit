*-------------------------------------------------------------------------*
*- SISTEMA   ¯ TAL                                                       -*
*- PROGRAMA  ¯ Ta4r                                                      -*
*- UBICACION ¯ Contabilidad.                                             -*
*- PROPOSITO ¯ Ubicar en que factura se cobro la factura de APM o DPW    -*
*- AUTOR(ES) ¯                                                           -*
*- DURACION  ¯                                                           -*
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4r()

   Local lWhile:= .T.
 *-Priva M_CONTENEDOR := "ATam05"
 *-Priva C_FAC_PTO    := "ATam31"
 *-Priva T_RUBROS     := "ATat38"
 *-Priva M_FACTURAS   := "ATav01"
 *-Priva D_NOTAS      := "ATan02"
 *-Priva M_DOCUMENTOS := "ATac01"
   Priva aFiles:= { M_DESGLOSE, D_FACTURAS, TAB_GENERAL, T_DOCUMENTOS, T_CAMBIO, M_CONTENEDOR, D_CPE_OP, T_RUBROS, M_FACTURAS, D_NOTAS }

   If !aOpen(aFiles,,)
      aClose(aFiles); Return
   EndIf

   (M_FACTURAS)->( DbSetFilter( {|| !(Factip $ "ABZ") } ) )

   Window(09,22,17,56," CPE de APM/DPW x facturar ")
   Showtecla({"Esc"},{"Salir"})
 *-@10,25 Say "Reporte   ¯"
   @11,25 Say "Enviar a  ¯"
   @12,25 Say "Inicio    ¯"
   @13,25 Say "Final     ¯"
   @14,25 Say "Situacion ¯"
   @15,25 Say "Detalles  ¯"
 *-@16,25 Say "Avance    ¯"
   While lWhile
      fRepIde:= "  ";  fAno:= Year(date());  fMes:= "  ";   fSit="A"
      fSendTo:= "2";  fExpand:="N"; _FecIni:= _FecFin:= Ctod("")
    *-@10,37 Get fRepIde in REPIDE Alias TAB_GENERAL key "69"+CD_EMPRESA Show 15 Ret Right(GRLICD,2)
      @11,37 Get fSendto In SendTo Show 10
    *-@12,37 Get fAno Pict "@R 9,999" Valid fAno > 0
    *-@13,37 Get fMes In Nromes Show 10
      @12,37 Get _FecIni Pict "@D" Valid .T. .Or. LastKey() == ARROW_UPP
      @13,37 Get _FecFin Pict "@D" Valid If(!Empty(_FecFin),_FecFin >= _FecIni,.T.) .Or. LastKey() == ARROW_UPP
      @14,37 Get fSit In SitDoc Show 10
      @15,37 Get fExpand In Expand Show 10
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
       *-cTask:= "Soporte"+fRepIde
       *-Do &cTask
         CpeApmDpw()
      Else
         lWhile:= .F.
      EndIf

   End

   Window(); Showtecla()
   aClose(aFiles)
Return


Procedure CpeApmDpw()
  Local oI, aSernum, lEmpty
  Private nPag:=1; nLin:=nTop:=46;  nLon:=173;  nTotal:=0

  cChr    := If( fSendto<>"1"," ",";")
  nIteDes := If( fSendto<>"1",30,100)
  cWhere  := If( fSit=="C","nCtn==0", If(fSit=="P", "nCtn!=0", ".T.") )
  cSit    := DarItem(TAB_GENERAL,1,"SV"+fSit,"Left(Grlids,10)")
*-_FecIni = Stod( Right(Str(fAno),4) + fMes + "01")
*-_FecFin = AddMonth(_FecIni,1)-1

  lEmpty:= Empty(_FecIni)

  _FecIni:= If(Empty(_FecIni),Ctod("01/01/20"),_FecIni)
  _FecFin:= If(Empty(_FecFin),Date(),_FecFin)

  aRubFac:= {};  aRubTot:= {}

  Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)

  cFileTxt := FileTmp()
  Print_On( cFileTxt )

  DbSelect( D_CPE_OP, 2)
  DbSeek(Dtos(_FecIni),.T.)
  If lEmpty
     _FecIni:= Cpefem
  EndIf
  While CpeFem <= _FecFin .and. !Eof()
    If !Empty(CtnNum)

      If nLin >= nTop
        CabCpeApmDpw()
      EndIf

      aSernum:= {}
      aadd(aSernum,Sernum)
      If !Empty(Sernum_2)
         aadd(aSernum,Sernum_2)
      EndIf

      For oI:= 1 To Len(aSernum)
          aCtn=Split(CtnNum, ";");  nCtn:= IteCan; lExpand:= (fExpand=="S")
          aPrnFac:= {};  aPrnFre:= {};  aPrnCan:= {}

          If Left(aSernum[oI],2) != "00"    // Importacion
            dbSelect(M_CONTENEDOR, 7)
            For i:= 1 to Len(aCtn)
              dbseek(aSernum[oI]+aCtn[i])
              lCtn:= .F.
              While Sernum+Cntnum == aSernum[oI]+aCtn[i] .and. !eof()
              *-_FacFre = DarItem(M_FACTURAS, 5, SerNum+ConIte+ConTrt,"FacFre")
                _FacFre:= GetFacfre(Sernum+Conite+Contrt,Cntite)
                If Empty(_FacFre) .and. !(Cntpre > 0)
                   _FacFre:= GetFacfre(Sernum+Conite+Contrt,Cntite,"STO")
                EndIf

                If !empty(_Facfre) .and. !lCtn
                  If _FacFre<= _FecFin
                    nCtn--; lCtn:= .T.

                    *->> Det. Facturas
                    if lExpand
                      cTmp:= (M_FACTURAS)->FacNum
                      if (nPos:=aScan(aPrnFac,cTmp)) == 0
                        aadd(aPrnFac,cTmp);  aadd(aPrnFre,_FacFre);  aadd(aPrnCan,1)
                      else
                        aPrnCan[nPos]++
                      endif
                    endif
                    *-<< Det. Facturas

                  Endif
                Endif
                dbSkip()
              Enddo
            Next
            Select(D_CPE_OP)

          Else    // Exportacion
            If CpeFem >= _FecIni   // 30.09.2024
               If !Empty( _NotNum:=FacExpNum(aSernum[oI]) )
                 nCtn:= 0
                 nCtn:= 0
                 _FacFre:= DarItem(M_FACTURAS, 2, _NotNum, "FacFre")
                 aadd(aPrnFac,_NotNum);  aadd(aPrnFre,_FacFre);  aadd(aPrnCan,IteCan)
               Endif
            EndIf
          Endif
      Next

      // Impresion
      If &cWhere
        _IteVun:= IteVun;  _IteTot:= IteTot;  _IteVu2:= 0;  _IteTo2:= 0
        If CpeMnd == "D"
          _IteVu2:= IteVun;  _IteTo2:= IteTot
          _Tcavve:= DarItem(T_CAMBIO, 1, CpeFem, "Tcavve")
          _IteVun:= nRound( IteVun * _Tcavve, 13, 2)
          _IteTot:= IteCan * _IteVun
        Endif

        oOsfdrb:= DarItem(T_RUBROS,1,Osfrub,"Osfdrb")

        cTxt = CpeRuc +cChr+ ;
          Cpetpo +cChr+ Left(CpeDoc,4) +cChr+ Right(CpeDoc,8) +cChr+ ;
          Dtoc(CpeFem) +cChr+ If(!Empty(Sernum_2),Sernum_2,Sernum) +cChr+ CpeMnd +cChr+ ;
          IteIte +cChr+ Left(IteDes,nIteDes) +cChr+ If(fSendto <> "2",oOsfdrb, Left(oOsfdrb,20)) +cChr+ ;
          Tran(IteCan,'99999') +cChr+;
          Tran(_IteVun,'99,999.99') +cChr+ Tran(_IteTot,'99,999.99') +cChr+ ;
          Tran(_IteVu2,'99,999.99') +cChr+ Tran(_IteTo2,'99,999.99') +cChr+ ;
          Tran(nCtn,'99999') +cChr+ ;
          Tran(nCtn*_IteVun,'99,999.99') +cChr+;
          Tran(nCtn*_IteVu2,'99,999.99')
          nTotal += (nCtn*_IteVu2)
        ? cTxt;  nLin++
        If lExpand
          for i=1 to Len(aPrnFac)
            ? Space(115) + Replicate(cChr,11) + ExpSerDoc(aPrnFac[i]) +cChr+ Dtoc(aPrnFre[i]) +cChr+ Tran(aPrnCan[i],'99999') +cChr+ ;
            Tran(aPrnCan[i]*_IteVun,'99,999.99') +cChr+;
            Tran(aPrnCan[i]*_IteVu2,'99,999.99');  nLin++
          next
        EndIf

        // Acumulando por Rubros
        if (nPos:=aScan(aRubFac,OsfRub)) == 0
          aadd(aRubFac,OsfRub);  aadd(aRubTot,_IteTot)
        else
          aRubTot[nPos] += _IteTot
        endif

      EndIf
    EndIf
    dbSkip()
  Enddo

  If fSendTo != "1"
    ? Replicate("-",nLon);  Eject
    ? Space(nLon-20) + "Total : " + Trans( nTotal,"9,999,999.99" )
  Else
    ? Replicate(cChr,15) + "Total : " +cChr+ Trans( nTotal,"9,999,999.99" )
  EndIf
  ? "Resumen por Rubros"
  ? Padr("Rubro",20," ") +cChr+ "Val.Tot"
  For i=1 to Len(aRubFac)
    ?  DARITEM(T_RUBROS, 1, aRubFac[i], "Left(OsfDrb,20)") +cChr+ Trans( aRubTot[i],"9,999,999.99" )
  Next
  Print_Off()

  Mensaje()
  If fSendto == "1"
    CreaXls(PATH_XLS,cFileTxt,nLon+20)
  Else
    ViewFile(cFileTxt,nLon+20,5,1,22,78)
  EndIf
  Ferase(cFileTxt)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabCpeApmDpw()
  If fSendTo == "1"                    //Hoja de Calculo
    If nPag == 1
    *-? "Periodo : " + Right(Str(fAno),4) +"-"+ fMes +":"+ cSit
      ? "Periodo :;"+Dtoc(_FecIni)+";"+Dtoc(_FecFin)+";"+ cSit
      ? "Ruc;Td;Serie;Documento;Fecha;Servicio(s);M;It;Descripcion;Rubro;Cant.;Val.Uni;Val.Tot;Val.Uni.$;Val.Tot.$;Saldo;Imp.Tot;Imp.Tot.$"
    EndIf
    nTop=0
  Else
    if nPag > 1
      ? Replicate("-",nLon);  Eject
    endif
    ? NL_EMPRESA + Space(nLon-36) + "Pag.  :    " + Trans( nPag,"9,999" )
    ? PadC("Comprobantes de pago de APM / DPW", nLon, " ")
  *-? "Periodo : " + Right(Str(fAno),4) +"-"+ fMes +":"+ cSit +Space(nLon-44) + "Fecha : " + Dtoc(date())
    ? "Periodo : "+Dtoc(_FecIni)+"-"+Dtoc(_FecFin)+" "+ cSit +Space(nLon-54) + "Fecha : " + Dtoc(date())
    ? Replicate("-",nLon)
    ? "    Ruc     Td   Documento    Fecha    Servic M It          Descripcion              Rubro Asociado    Cant.  Val.Uni   Val.Tot  Val.Uni.$ Val.Tot.$ Saldo  Imp.Tot  Imp.Tot.$"
    ? Replicate("-",nLon)
  Endif
  nPag++
  nLin=8
Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ExpSerDoc( cDoc )
  cTmp = Left(cDoc,1)
  If cTmp="J"
    cTmp = "FT04-"
  else
    cTmp = "0000-"
  Endif
Return cTmp + SubStr( cDoc,2 )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*

Function FacExpNum(oSernum)
   Local _NotDet:= "SERVICIO:"+oSerNum
   Local _NotNum:= "", _NotTip:= "J"

   DbSelect(D_NOTAS,1)
   EndSeek(_NotTip)
   While NotTip == _NotTip .And. !Bof()
      If AllTrim(NotDet) == _NotDet
         _NotNum:= NotTip+NotNum
         Exit
      Endif
      DbSkip(-1)
   End
   Select(D_CPE_OP)

Return(_NotNum)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetFacfre(cBuscar,fCntite,fContrt_2)
   Local nSele:= Sele(), cBuscar_2, nGoto
   Local fFacfre:= Ctod(''), fFacnum, fAuxfre, lContinua:= .T.

   fContrt_2:= If(fContrt_2 == NIL,"",Upper(fContrt_2))

   If fContrt_2 == "STO"
      cBuscar_2:= Left(cBuscar,9)+fCntite
      DbSelect(M_DESGLOSE,2)
      If DbSeek(cBuscar_2)
         fFacfre:= DarItem(M_FACTURAS,5,Sernum+Conite_2+"STO","Facfre")
      EndIf
   Else
      DbSelect(M_FACTURAS,5)
      If DbSeek(cBuscar)
         While cBuscar == Sernum+Conite+Contrt .and. lContinua .and. !eof()
            fFactip:= Factip; fFacnum:= Facnum; fAuxfre:= Facfre; nGoto:= Recno()
            If fFactip <> "O"
               DbSelect(D_FACTURAS,1)
               DbSeek(fFacnum)
               While fFacnum == Facnum .and. !eof()
                  If fCntite == Merite
                     fFacfre:= fAuxfre; lContinua:= .F.
                  EndIf
                  DbSkip()
               End
            Else
               fFacfre:= fAuxfre; Exit
            EndIf
            Select(M_FACTURAS)
            DbSkip()
         End
         DbGoto(nGoto)
      EndIf
   EndIf
   Select(nSele)

Return(fFacfre)
