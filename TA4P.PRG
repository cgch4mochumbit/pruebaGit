*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : AL4P                                                      *
* DESCRIPCION : Listado de Manifiesto                                     *
* AUTOR(ES)   :
* DURACION    : 30.05.11
* MODIFICADO  :
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4P
   Local lSeguir:= TRUE
   Priva fConCpc, fSendTo:="2", cChr, cFileTmp, nCol := 104, nLxp := 56
   Priva fTipRep:="R", cChr, cFileTmp, nCol := 104, nLxp := 56
   Priva aFiles := { TAB_GENERAL, M_TRATOS, M_MERCADERIA, M_FACTURAS,;
                     M_INGRESOS, M_RETIROS }

   If !Aopen(aFiles)
      Aclose(aFiles); Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(10,16,16,64, " Saldo de Producto Controlado ")
   While lSeguir
      @12, 18 Say "Enviar a            ¯" Get fSendto In Sendto Show 20
      @13, 18 Say "Producto Controlado ¯" Get fConCpc In ConCpc Show 19
      @14, 18 Say "Tipo de Reporte     ¯" Get fTipRep In TipRep Show 19
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         PrnTa4P()
      Else
         lSeguir := FALSE
      EndIf
   Enddo

   Window()  ;  ShowTecla()
   Aclose(aFiles)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa4P()

   Local cFileTxt := FileTmp()
   Private Tbr:= Tpn:= tTbr:= tTpn:=0
   Private nLin:=nLxp+1, nPag:=0, cLin:="", lCabe:= .F.
   aRecNo={}
   cChr:= If(fSendto == "2"," ",";")

   Print_On( cFileTxt )
   If fSendto == "2"
     ?? Typelet( L_CONDENSADO )
   Endif
   dbSelect( M_TRATOS, 4 )


   * Listando Items del producto solicitado
   dbSeek( "1"+fConCpc )
   While "1"+fConCpc == ConEst+ConCpc .and. !eof()
     fSerNum=SerNum
     fConIte=ConIte
     fConTrt=ConTrt
     fVolNum=Space(8)
     fFacPol=Space(8)
     fIngFre=DarItem(M_INGRESOS,12,fSerNum+fConIte, 'IngFre')
     fMerClb=DarItem(M_MERCADERIA,1,fSerNum+fConIte+fConTrt, 'MerClb')
     aLinDet:={}
     if fTipRep="D"
       aadd(aLinDet, If(fSendto == "2",Space(31),";;;") + dtoc(fIngFre) +cChr+ Tran( ConTbr,"999,999" ) +cChr+ "(+)" +cChr+ Tran( ConTpr,"999,999,999,999.999")  )
     endif

     * Agrupando permisos de salida efectuados
     aPerNum={}
     dbSelect( M_FACTURAS, 5 )
     dbSeek( fSerNum+fConIte+fConTrt )
     fVolNum=VolNum
     fFacRef=FacRef_2
     fFacPol=FacPol
     While fSerNum+fConIte+fConTrt == SerNum+ConIte+ConTrt .and. !eof()
       If FacSit="1" .And. Len(AllTrim(Pernum))!=0
         If Ascan( aPerNum,PerNum ) = 0
           aadd(aPerNum,PerNum)
         EndIf
       EndIf
       dbSkip()
     End

     * Contado bultos y pesos retirados
     fRetTbr:=fRetTpn:=0
     dbSelect( M_RETIROS, 3 )
     For i=1 to Len(aPerNum)
       dbSeek(aPerNum[i])
       While aPerNum[i] == PerNum .and. !eof()
         if RetSit="S"
           fRetTbr+=RetTbr
           fRetTpn+=RetTpn
           if fTipRep="D"
             aadd( aLinDet, If(fSendto == "2",Space(31),";;;") + dtoc(RetFre) +cchr+ Tran( RetTbr,"999,999" ) +cChr+ "(-)" +cChr+ Tran( RetTpn,"999,999,999,999.999") +cChr+ "T.S."+cChr+RetNum )
           EndIf
         EndIf
         dbSkip()
       End
     Next

     Select( M_TRATOS )
     if Str(ConTbr,7)=Str(fRetTbr,7)
       aadd( aRecNo, RecNo() )
     else
       Tbr = ConTbr-fRetTbr
       Tpn = ConTpr-fRetTpn
       If nLin >= nlxp
         CabRep4P()
       endif
       ? SerNum +"-"+ StrTran(ConIte," ","0") +cChr+ dtoc(fIngFre) +cChr+ fVolNum +cChr+ fFacPol +cChr+ Tran( Tbr,"999,999" ) +cChr+ fMerClb +cChr+ Tran( Tpn,"999,999,999,999.999") +cChr+ fFacRef
       nLin++
       for i = 1 to len(aLinDet)
         if i=1;    ? "";    endif
         if nLin >= nLxp
           CabRep4P()
         endif
         ? aLinDet[i]
         nLin++
         if i=len(aLinDet);   ? "";   endif
       Next
       tTbr += Tbr
       tTpn += Tpn
     Endif
     DbSkip()
   End

   For i=1 to Len( aRecNo )
     dbGoTo( aRecNo[i] )
     If RecordLock()
       Replace ConEst with "0"
       DbCommit()  ;  DbUnlock()
     Endif
   Next

   If fSendto == "2"
     ? Repl('-', nCol)
     ? Space(29) + "TOTALES-> " + Tran( tTbr,"9,999,999" ) +"  "+ Tran( tTpn,"9,999,999,999,999.999" )
     ? Repl('-', nCol)
   EndIf
   If fSendto == "2"
     ?? Typelet( L_CONDENSADO, FALSE)
   Endif
   Print_Off()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nCol+20)
   Else
     ViewFile(cFileTxt, 110,5,1,22,78)
   EndIf
   Ferase(cFileTxt)

  Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
  Procedure CabRep4P()

   If fSendto == "2"
     If nPag!=0
       ? Repl('-', nCol);    Eject
     EndIf
     ? Padr(Upper(DS_EMPRESA), nCol-17) + "Pagina : " + Padl(++nPag,8)
     ? Padc("Existencias Prod.Ctrl. - " + DarItem(TAB_GENERAL,1,'77'+fConCpc,'AllTrim(Grlids)')  , nCol)
     ? Padc( "( Al " + Dtoc(Date()) +" )", nCol)
     ? Repl('-', nCol)
     ? " Servicio  Ingreso  Volante     DUA       Bultos       Peso (kilos)                Referencia"
     ? Repl('-', nCol)
     nLin = 6
   Else
     If !lCabe
        ? Upper(DS_EMPRESA)
        ? "Existencias Prod.Ctrl. - " + DarItem(TAB_GENERAL,1,'77'+fConCpc,'AllTrim(Grlids)')
        ? Dtoc(Date())
        ? "Servicio;Ingreso;Volante;DUA;Bultos;Unidad;Peso (kilos);Referencia"
        lCabe:= .T.
     EndIf
   EndIf

  Return

*          1         2         3         4         5         6         7         8         9         0
* 12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234
* Almacenes Mundo S.A.
*                                 Existencias Prod.Ctrl. - Tripolifosfato
*                                             ( Al 99/99/99 )
* --------------------------------------------------------------------------------------------------------
*  Servicio  Ingreso  Volante     DUA       Bultos       Peso (kilos)                Referencia
* --------------------------------------------------------------------------------------------------------
* 999999-999 99/99/99 12345678 1234567890 999,999 !!! 999,999,999,999.999 12345678901234567890123456789012
* --------------------------------------------------------------------------------------------------------
*                              TOTALES-> 9,999,999  9,999,999,999,999.999



