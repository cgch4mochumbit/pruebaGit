*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA4M                                                      *
* DESCRIPCION : Ordenes de Trabajo Facturadas                             *
* AUTOR(ES)   : Alberto Sandoval R, CCHT                                  *
* DURACION    : 28/12/07 al 28/12/07                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4M
   Local lWhile:= .T.
   Priva aFiles:= {M_CLIENTES,T_AGENCIAS,TAB_GENERAL, M_TRATOS, M_FACTURAS, M_ORDEN_TRAB}
   Priva fTipRep, fFiltro:= Spac(25), fFecini:= fFecfin:= Date(), nAncho, fCliaux:= "Clicod"
   Priva fClicod, fClico2, fFactip, fSendto, cChr

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf
   lModo := &lADMIN

   Window(08,20,18,59," Ordenes de Trabajo Facturadas ")
   Showtecla({"Esc"},{"Salir"})
   @10,22 Say "Enviar a¯"
   @11,22 Say "Tipo    ¯"
   @12,22 Say "Filtro  ¯"
   @13,22 Say "Tipo    ¯"
   @14,22 Say "Fact a  ¯"
   @15,22 Say "Consig. ¯"
   @16,22 Say "Del     ¯"+Spac(11)+"Al   ¯"

   While lWhile
      fFiltro:= allTrim(fFiltro)+Spac(25-Len(allTrim(fFiltro))); fSendto:= "2"
      @10,32 Get fSendto In Sendto Show 18
      @11,32 Get fTipRep In TipRep Show 12
      @12,32 Get fFiltro Pict "@!" When Pass(@fFiltro)
      @13,32 Get fFactip In Facti1 Show 12 When Pass(@fFactip) Valid FacTipo(fFactip)
      @14,32 Get fClicod In &fCliaux Show 18 When Pass(@fClicod);
             Valid Empty(fClicod).Or.!Empty(fClicod)
      @15,32 Get fClico2 In Clicod Show 18 When Pass(@fClico2);
             Valid Empty(fClico2).Or.!Empty(fClico2)
      @16,32 Get fFecini Pict "@D"
      @16,49 Get fFecfin Pict "@D" Valid fFecfin >= fFecini .Or. Lastkey() == ARROW_UPP
      SetCursor(ON); Read; SetCursor(OFF)
      If LastKey() # ESC
         cChr:= If(fSendto == "2"," ",";")
         nAncho:= iif(fTipRep=="R", 61,159)
         Pro4M( fTipRep=="R" )
      Else
         lWhile:= .F.
      EndIf
   End

   Showtecla(); Window()
   aClose(aFiles)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*- Promedio de Almacenaje (CNT-VEI)                                          -*
*-----------------------------------------------------------------------------*
Procedure Pro4M( lRes )

  aNom:={};   aImp:={};   aIte:={};   nTotalS:= nTotalD:= 0;   nItem:=1
  nPag:=1 ;   nLin:=56;   nLon:= 160
  cFileTxt:= FileTmp()
  cInicio:=Dtos(fFecIni);   cFinal:=Dtos(fFecFin)
  fFiltro=Upper(AllTrim(fFiltro))

  cFiltro:= "!Eof()"
  cFiltro+= If(!Empty(fFactip) .and. Empty(fClicod)," .and. "+If(fFactip == "G","Agecod == ","Clicod == ")+"allTrim(Clifac)","")
  cFiltro+= If(!Empty(fClicod)," .and. allTrim(fClicod) == allTrim(Clifac)","")
  cFiltro+= If(!Empty(fClico2)," .and. fClico2 == Clicod","")

  DbSelect( M_ORDEN_TRAB, 4)
  DbSelect( M_FACTURAS, 7)
  DbSeek(cInicio, .T.)
  Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
  Print_on( cFileTxt )
  If fSendto == "2"
     ?? TypeLet(L_CONDENSADO)
  EndIf
  While dtos(FacFre) <= cFinal .And. !Eof()
    If FacSit="1" .and. &cFiltro
      cFile  := If(Len(allTrim(Clifac)) > 4,M_CLIENTES,T_AGENCIAS)
      cRetu  := "Left("+If(Len(allTrim(Clifac)) > 4,"Cli","Age")+"des,20)"

      vFacNum = FacNum;   vFacFre = dtoc(FacFre)
      vAgecod:= Agecod;   vClicod:= Clicod;  vClifac:= allTrim(Clifac)
      Select ( M_ORDEN_TRAB )
      DbSeek( vFacNum )
      While FacNum = vFacNum .And. !eof()
        if lRes
          cNom:= Left(Orddsv,35)+"-"+If(Ordmnd == "S","S/.","US$")
          nIte = aScan(aNom, cNom)
          If nIte = 0
            aadd(aNom, cNom)
            aadd(aImp, 0)
            aadd(aIte, 0)
            nIte = Len(aNom)
          EndIf
          &("nTotal"+Ordmnd)+= OrdImp
          aImp[nIte]+= OrdImp
          aIte[nIte]++
        Else
          If nLin=56
             nLin:= 0; Head4M(lRes)
          End If
          If At(fFiltro, Upper(OrdDsv)) > 0
            ? Trans( nItem++,"9999" ) +cChr+ vFacNum +cChr+ vFacFre +cChr+ OrdDsv +cChr+ iif( lModo, Ordmnd+cChr+Trans( OrdImp,"999,999.99" ), "")
            ?? cChr+Volnum+cChr+DarItem(M_TRATOS,3,Volnum,"Sernum+'-'+Conite")
            ?? cChr+DarItem(T_AGENCIAS,1,vAgecod,"Left(Agedes,20)")
            ?? cChr+DarItem(M_CLIENTES,1,vClicod,"Left(Clides,20)")
            ?? cChr+DarItem(cFile,1,vClifac,cRetu)
            &("nTotal"+Ordmnd)+= OrdImp
            nLin++
          EndIf
        End If
        dbSkip()
      End
      Select ( M_FACTURAS )
    EndIf
    dbSkip()
  End

  if lRes
     nLin:= 0; Head4M(lRes)
     for i = 1 to Len(aNom)
       ? Trans(i, "999") +cChr+ Padl(aNom[i],40) +cChr+ Trans(aIte[i], "9,999") +cChr+ iif( lModo, Trans(aImp[i], "999,999.99"), "")
     next
  EndIf
  If fSendto == "2"
     ? Replicate ("-", nAncho)
  EndIf
  If lModo
     If fSendto == "2"
        ? Space(nAncho - (23+83)) + "Total ==> US$" + Trans(nTotalD,"999,999.99")
        ? Space(nAncho - (23+83)) + "Total ==> S/." + Trans(nTotalS,"999,999.99")
        ? Replicate ("-", nAncho)
     Else
        ? "Total US$;" + Trans(nTotalD,"999,999.99")
        ? "Total S/.;" + Trans(nTotalS,"999,999.99")
     EndIf
  Endif
  If fSendto == "2"
     ?? Typelet(L_CONDENSADO,.F.)
     Eject
  EndIf
  Print_off( ); Mensaje()
  If fSendto == "1"
     CreaXls(PATH_XLS,cFileTxt,nLon+20)
  Else
     ViewFile(cFileTxt,nLon+20, 5,1,22,78,.F.,.T.)
  EndIf
  Ferase(cFileTxt)

Return


*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Head4M(lRes)
   Local cFecha:= "Del "+Dtoc(fFecini)+" al "+Dtoc(fFecfin)

   if nPag!=1 .and. fSendto == "2"
     ? Replicate ("-", nAncho)
     Eject
   endif

   If fSendto == "2"
      ? PadR( DS_EMPRESA, nAncho-12) + "PAGINA : "+  Str(nPag++,3); nLin++
      ? TypeLet(L_NEGRITA) + PadC( "Ordenes de Trabajo Facturadas", nAncho) + TypeLet(L_NEGRITA,.F.); nLin++
      ? PadC( cFecha, nAncho); nLin++
   Else
      ? DS_EMPRESA
      ? "Ordenes de Trabajo Facturadas"
      ? cFecha
   EndIf

   If !lRes
      If !Empty(fClicod)
         ? "Facturar a :"+cChr; nLin++
         If fFactip == "G"
            ?? DarItem(T_AGENCIAS,1,alltrim(fClicod),"Agedes")
         Else
            ?? DarItem(M_CLIENTES,1,alltrim(fClicod),"Left(Clides,40)")
         EndIf
      EndIf
      If !Empty(fClico2)
         ? "Consignat. :"+cChr+DarItem(M_CLIENTES,1,alltrim(fClico2),"Left(Clides,40)"); nLin++
      EndIf
   EndIf

   If fSendto == "2"
      ? Replicate ("-", nAncho); nLin++
      If lRes
         ? "Ord               Descripcion                Veces " + iif( lModo, "Importe", ""); nLin++
      Else
         ? "Ord.  Factura  Fecha                   Concepto                 "  + iif( lModo, "M Importe", "")+"    Volante   Servicio    Agente Aduana        Consignatario          Facturado"; nLin++
      EndIf
      ? Replicate ("-", nAncho); nLin++
   Else
      If lRes
         ? "Ord;Descripcion;Veces;" + iif( lModo, "Importe", "")
      Else
         ? "Ord;Factura;Fecha;Concepto;"  + iif( lModo, "M;Importe;", "")+"Volante;Servicio;Agente Aduana;Consignatario;Facturado"
      EndIf
   EndIf

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Pass(cCampo)
   Local lReturn:= .T.

   If fTiprep == "R"
      cCampo:= Spac(Len(cCampo)); lReturn:= .F.
   EndIf

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Static Procedure Factipo(fFactip)
   Local lReturn:= .T., n:= Len(allTrim(fClicod)), m:= 0

   If !Empty(fFactip)
      lReturn:= Existe(TAB_GENERAL,1,"33"+fFactip)
    *-fCliaux:= If(fFactip == "C","Clicod",If(fFactip == "G","Agecod","Lincod"))
      fCliaux:= If(fFactip == "C","Clicod","Agecod")
      m:= (M_FACTURAS)->(Len(&fCliaux))
      fClicod:= If(!(m-n <> 0),fClicod,Spac( 6))
      fClico2:= If(fFactip == "C",Spac( 6),fClico2)
   EndIf

Return(lReturn)

