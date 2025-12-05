*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA4A                                                      *
* DESCRIPCION : Listado Mensual Valor C.I.F.                              *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 09.10.96 al 09.10.96                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA4A
  Priva lContinue := TRUE , nCol := 19 , nFil := 10
  Priva fFecini := fFecfin := Date(), cChr
  Priva fFileDbf := Left(FileTmp("dbf"),8), fSendto:= "2"
  Priva aStruc  := { { "TAGECOD","C",04,0 } , { "TAGEDES","C",30,0 } ,;
                     { "TSERNAV","C",03,0 } , { "TSERVJE","C",10,0 } ,;
                     { "TSERNMA","C",10,0 } , { "TSERFUD","D",08,0 } ,;
                     { "TCONHJO","C",25,0 } , { "TFACPOL","C",14,0 } ,;
                     { "TFACTBR","N",08,0 } , { "TFACCLB","C",03,0 } ,;
                     { "TMERDES","C",30,0 } , { "TFACTPR","N",12,2 } ,;
                     { "TRETCIF","N",12,2 } , { "TRETCIF2","N",12,2 } }

  DbCreate( fFileDbf,aStruc )

  Priva aFile := { M_FACTURAS, D_FACTURAS, M_SERVICIO, T_AGENCIAS,;
                   M_CONOCIMIENTO, M_RETIROS, M_MERCADERIA, M_VEHICULOS,;
                   TAB_GENERAL, T_CAMBIO }

  If !Aopen( aFile ).Or.!NetUse(fFileDbf,,.F.)
     Aclose( aFile )  ;  Return
  EndIf

  (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO.And.Factbr > 0.And.Factpr > 0 } ) )
  (M_CONOCIMIENTO)->( DbSetfilter( { || Consit != "A" } ) )

  Window(nFil-01,nCol,nFil+04,nCol+41, " Listado Mensual de Valor CIF")
  ShowTecla({"Esc "}, {"Salir"})

  While lContinue
    @nFil+01,nCol+04 Say "Enviar a ¯" Get fSendto In Sendto Show 20
    @nFil+02,nCol+04 Say "Del      ¯" Get fFecIni
    @nFil+02,nCol+25 Say "Al ¯" Get fFecFin Valid fFecFin >= fFecIni .And.  ;
                          fFecFin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor( ON ) ; Read ; SetCursor( OFF)
    IIf( LastKey() == ESC , lContinue := FALSE, ValCif() )
  End
  Window() ; ShowTecla() ; ( fFileDbf )->( DbCloseArea() )  ; Ferase( fFileDbf+".dbf" )
  Aclose( aFile )

Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure ValCif
   Priva fSernum := Space(06), fConIte := Space(03), fContrt := Space(03)
   Priva fFacnum := Space(08), fFacaux := Space(03), fPernum := Space(08)
   Priva fSerAdu := Space(3), fFacpol1 := Space(14)
   Priva fAgecod, fAgedes, fSernav, fServje, fSernma, fSerfud
   Priva fConhjo, fFacpol, fFactbr, fFacclb, fMerdes, fFactpr, fRetcif, fTc

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
 *-DbSelect( M_FACTURAS,3 )
   DbSelect( M_FACTURAS,7 )
   ( M_FACTURAS ) -> ( DbSeek( Dtos( fFecIni ),TRUE ) )
 *-While Facfca <= fFecFin .And. !Eof()
   While Facfre <= fFecFin .And. !Eof()
      fAgecod := Space(04); fAgedes := Space(30); fSernav := Space(03)
      fServje := Space(10); fSernma := Space(10); fSerfud := Ctod("")
      fConhjo := Space(25); fFacpol := Space(10); fFactbr := 0
      fFacclb := Space(03); fMerdes := Space(30); fFactpr := 0
      fRetcif := 0

      fSernum := Sernum ; fConIte := ConIte ; fContrt := Contrt
      fFacnum := Facnum ; fPernum := Pernum
      fAgecod := Agecod
      fFactpr := Factpr ; fFacpol := Facpol
    *-fTC     := DARITEM(T_CAMBIO,1,Facfca,'Tcavve')
      fTC     := DARITEM(T_CAMBIO,1,Facfre,'Tcavve')

      DbSelect( D_FACTURAS,1 ) ; DbSeek( fFacnum )
      fFacaux := Facclb
      While fFacnum == Facnum
         If fFacclb != "BUL"
            fFacclb := Facclb
            fFacclb := IIf( fFacclb != fFacaux, "BUL",fFacclb)
         EndIf
         DbSkip()
      End

      DbSelect( M_RETIROS,3 ) ; DbSeek( fPernum )
      While fPernum == Pernum
         If Retsit == "S"
            fRetcif += Retcif
            fFactbr += Rettbr
         EndIf
         DbSkip()
      End

      fAgeDes := IIf(!Empty(fAgeCod),DarItem(T_AGENCIAS,1,fAgeCod,;
                     "AgeDes"),Space(30))

      DbSelect( M_SERVICIO,1 ) ; DbSeek( fSernum )
      fSernav := Sernav ; fServje := Servje ; fSernma := Sernma
      fSerAdu := SerAdu ; fSerfud := Serfud

      fConhjo  := DarItem( M_CONOCIMIENTO,1,fSernum + fConite,"Conhjo")
      fFacpol1 := fSerAdu+'-'+Left(fFacpol,2)+'-'+Right(fFacpol,8)

      If fContrt == "STO".Or.fContrt == "FL ".Or.;
         fContrt == "FCL".Or.fContrt == "LCL"
         fMerdes := DarItem( M_MERCADERIA,1,fSernum + fConite + fContrt,"Merdes")
      Else
         fMerdes := DarItem( M_VEHICULOS,1,fSernum + fConite + fContrt,"Veides")
      EndIf

      DbSelect(fFileDbf)
      DbAppend()
      Repl Tagecod With fAgecod , Tagedes With fAgedes
      Repl Tsernav With fSernav , Tservje With fServje
      Repl Tsernma With fSernma , Tserfud With fSerfud
      Repl Tconhjo With fConhjo , Tfacpol With fFacpol1
      Repl Tfactbr With fFactbr , Tfacclb With fFacclb
      Repl Tmerdes With fMerdes , Tfactpr With fFactpr
      Repl Tretcif With fRetcif , Tretcif2 With fRetcif * fTc

      Select( M_FACTURAS ) ; DbSkip()
   End
   ViewCif()
 Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure ViewCif
   Priva fFiletxt := FileTmp() , nPag := 1 , nLin := 0 , nLong := 213
   Priva fTotCif  := fTotCif2 := 0

   cChr := If(fSendto == "2",Spac( 1),";")
   cChr2:= If(fSendto == "2",Spac( 2),";")
   cChr3:= If(fSendto == "2",Spac( 3),";")
   cChr6:= If(fSendto == "2",Spac( 6),";")

   DbSelect(fFileDbf) ; DbGoTop()
   Print_On( fFiletxt )
   If fSendto == "2"
      ?? TypeLet( L_CONDENSADO)
   EndIf
   CabCif()
   While !Eof()
      ? If(Empty(cChr),'  ',"")+Tagecod+cChr3+Tagedes+cChr2+Tsernav+cChr2+Tservje+cChr2+ ;
        Tsernma+cChr2+Dtoc(Tserfud)+cChr2+Tconhjo+cChr+Tfacpol+cChr6+;
        Tran(Tfactbr,'99,999,999')+cChr+Tfacclb+cChr+Tmerdes+cChr+;
        Tran(Tfactpr,'999,999,999.99')+cChr+Tran(Tretcif,'9,999,999.99')+cChr+;
        Tran(Tretcif2,'99,999,999.99')
        fTotCif += Tretcif
        fTotCif2+= Tretcif2
        nLin += 1
      If fSendto == "2" .and. nLin > 48
         ? Repl('-', nLong)
         ? PadC("***** Continua *****",nLong)
         ? ; Eject ; nPag++ ; nLin := 0 ; CabCif()
      EndIf
      DbSkip()
   End

   If fSendto == "2"
      ? Repl('-', nLong)
      ? Space(185)+Tran(fTotCif,'999,999,999.99')+Tran(fTotCif2,'999,999,999.99')
      ? Repl('-', nLong)
      ? PadC("***** Fin del Reporte *****", nLong)
      ?? TypeLet( L_CONDENSADO, FALSE)
      Eject
   Else
      ? ";;;;;;;;;;;;"+Tran(fTotCif,'999,999,999.99')+";"+Tran(fTotCif2,'999,999,999.99')
   EndIf
   Print_Off()  ;  Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,fFileTxt)
   Else
      ViewFile(fFiletxt,nLong+20,05,01,22,78,,.T.)
   EndIf
   Ferase(fFiletxt) ; Zap
 Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabCif

   If fSendto == "2"
      ? Padr(DS_EMPRESA,40)+Space(154)+"PAGINA: "+PadL(nPag,8)
      ? Space(93)+"REPORTE DEL VALOR C.I.F."+Space(77)+"FECHA : "+Dtoc(Date())
      ? Space(92)+"Del "+Shortdate(fFecini)+" Al "+Shortdate(fFecfin)+Space(76)+"HORA  : "+Time()
      ? "+-------+-------------------------------+----+----------+-----------+----------+-------------------------+---------------+--------------+---+------------------------------+--------------+------------+-------------+"
      ? "|Cod.Age|            Agencia            |Nave|  Viaje   |  Manif.   | Descarga |      Conocimiento       |      DAM      |Bult.Retirados|Tip|         Descripci¢n          |Peso Retirado | Val.CIF US$| Val.CIF S/. |"
      ? "+-------+-------------------------------+----+----------+-----------+----------+-------------------------+---------------+--------------+---+------------------------------+--------------+------------+-------------+"
   Else
      ? PadR(DS_EMPRESA,40)
      ? "REPORTE DEL VALOR C.I.F."
      ? "Del;"+Shortdate(fFecini)+";al;"+Shortdate(fFecfin)
      ? "Cod.Age;Agencia;Nave;Viaje;Manif.;Descarga;Conocimiento;DAM;Bult.Retirados;Tip;Descripcion;Peso Retirado;Val.CIF US$;Val.CIF S/."
   EndIf
 Return
