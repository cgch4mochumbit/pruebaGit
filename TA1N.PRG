*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1n                                                      *
* DESCRIPCION : Renovar Permisos de manera automatica                     *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 12/01/11 al 12/01/11                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define   K_CTRL_W  23
#Define   AMERICAS  "1784"
Procedure Ta1n(pFacnum)
   Priva lContinuar :=.T., lPrimero :=.T., cCadBrow, lXVolante, lNoRUC, MasIGV, lDocTmp
   Priva nTrfd20, nTrfd40, nTrft20, nTrft40, nC20, nC40, fTrfs_t, fClides, fTrfs_p
   Priva cFileTmp := "", cTitleBw, cScr14, cModoFact, nCambio, fCliruc, fClifca
   Priva fVolnum, fVolite, fFacnum:= pFacnum, fSernum, fConite, fContrt, fAuxfac, fConcbr, cColor_2
   Priva fClicod, fClifac, fFacpol, fFacref, fFacrgp, fFacfnp, ffacfcp, fNavdes, fSerfud, fSerori
   Priva fConhjo, fSernav, fServje, fSerflg, fSernma, fFactde, fFactbf, fFacref_2
   Priva fFactal, fFactpd, fFactdc, fFactse, fFactig, fFactot, fAgecod, fFacret
   Priva fContbm, fContbr, fContbf, fFactpm, fFactvm, fFactdf, fContpm
   Priva fContvm, fContpr, fConfcd, fFaccif, fFactce, fTracod, fFacfre, fFacfuc
   Priva fFacexp, fFacare, fFacdsp, fFactip, fFacfca, fFacadc, fPuedes, fAgedes, fAgeruc, fFactcc
   Priva fOldtdf, fFactbr, fFacttr, fTracud, fMinDes, fMinAlm, fConcen, fClimnd
   Priva Min_DESCARGA, Min_ALMACENA, Tar_ELECTRIC, Min_ALM, fFactvr
   Priva fTradls, nGAFact, fFactga, aPrinte, cI     , cRuctal:= "20182077705"
   Priva fTrfcod, fTrdcod, lRetiene, nRet, nPago, fOrdnum , nINFact, aIntCom, fFactin, fComcod
   Priva dSernum, dConite, dContrt, cCondi, aNum, lResumen, cTarifas, cRng, __Tracod, fVolfre
   Priva fFacfif, fFacfff, fFacprd
   Priva fFactse_2, fFacnfa_2, lPG_GNP, lPG_ALM, lOrden_Trab, lTarja

   Priva xCondi:= "!Existe(M_ORDEN_TRAB, 2,'P'+fVolnum+allTrim(fVolite)) .And. "+;
                  "!SeFacturo(M_FACTURAS, 1,fVolnum+allTrim(fVolite))"

   Priva aFiles := { M_SERVICIOS , M_TRATOS    , M_CONOCIMIENTO, M_MERCADERIA ,;
                     M_CONTENEDOR, M_VEHICULOS , TAB_GENERAL   , M_VOLANTES   ,;
                     M_FACTURAS  , D_FACTURAS  , M_ORDEN_TRAB  , T_DOCUMENTOS ,;
                     M_CLIENTES  , M_TARJAS    , T_TARIFA_DESC , T_TARIFA_ALMA, M_RETIROS   ,;
                     T_PUERTOS   , T_AGENCIAS  , T_TARIFA_SERV , M_INGRESOS   ,T2_COMISIONES,;
                     M_DESGLOSE  , M_PERIODOS  , T_CAMBIO      , T_RETIENE    ,T2_TARIFAS, T_TARIFAS }
                   *-M_CLIENTES  , M_TARJAS    , T_TARIFA_DESC , T_TARIFA_ALMA, M_RETIROS   ,M_CANCELACION,;
                   *-M_DESGLOSE  , M_CHEQUES   , M_PERIODOS    , T_CAMBIO     , T_DSCTO_DESC, T_RETIENE   ,T2_TARIFAS, T_TARIFAS }

   Priva aStr := { {"Merite", "C", 3, 0}, {"Tarite", "C", 3, 0},;
                   {"Tardma", "C",15, 0}, {"Tarblt", "N", 6, 0},;
                   {"Tarbso", "N", 6, 0}, {"Tarclb", "C", 3, 0},;
                   {"Tarclm", "C", 3, 0}, {"Tarpes", "N",12, 3},;  && N10-N13
                   {"Tartpo", "C", 1, 0}, {"Cntnum", "C",11, 0},;
                   {"Cnttam", "C", 2, 0}, {"Cntclb", "C", 2, 0},;
                   {"Cntcne", "C", 1, 0}, {"Veichm", "C",18, 0},;
                   {"Veilla", "C", 5, 0}, {"Facite", "C", 1, 0},;
                   {"Tarfcd", "C", 1, 0}, {"Tarfca", "C", 1, 0},;
                   {"Tarfce", "C", 1, 0}, {"Cntdfl", "N", 8, 0},;
                   {"Cntdfr", "N", 8, 0}, {"Actnum", "C",16, 0},;
                   {"Acttpo", "C", 2, 0}, {"Cntscn", "C", 1, 0}}

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf
   (M_ORDEN_TRAB)->(DbSetFilter({|| Ordsrv # 'D'},Ordsrv # 'D'))

   nCambio:= DarItem(T_CAMBIO, 1, N_Date(), "Tcavve") // 16/10/09
   If !(nCambio>0)
      AddTCambio(3)
      nCambio:= 3
   EndIf

 *-IMP_IGV      := (DarItem(T_DOCUMENTOS,1,'J',"If(Date() > Docfec,Doclon,Docnro)"))/100
   TOPE_SUNAT   := Daritem(T_DOCUMENTOS , 1, 'H','Docnro')
   RETENCION    := (T_DOCUMENTOS)->Doclon/100
   Min_DESCARGA := CmbImp(T_TARIFA_SERV,1,'2'+'01',"Tseimp","Tsemnd")            // 16/10/09
   Min_ALMACENA := Min_ALM:= CmbImp(T_TARIFA_SERV,1,'2'+'02',"Tseimp","Tsemnd")  // 16/10/09
   Tar_ELECTRIC := CmbImp(T_TARIFA_SERV,1,'2'+'03',"Tseimp","Tsemnd")            // 16/10/09
   Tar_SINI     := CmbImp(T_TARIFA_SERV,1,'2'+'06',"Tseimp","Tsemnd")
   Gasto_ADM    := DarItem(T_TARIFA_SERV, 1, '2'+'05', 'Tseimp')

   ChkFactura(@fFacnum)

   cFiletmp := Left(FileTmp("DBF"), 8)
   DbCreate(cFiletmp, aStr)
   If !NetUse(cFiletmp,, .F.)
      Return
   EndIf
   ( cFiletmp )->( __DbZap() )

   CargaXFactura()

   If cModoFact != '2' .And. Empty( fConfcd )
      CalcDescar()
   ElseIf cModoFact == '1'
      CalcAlmace()
   EndIf
   Graba(.F.)

 *-fCannum:= GenCodigo("5", TRUE)
 *-fCanfca:= Date()
 *-Select(M_CANCELACION)
 *-If RecordAdd()
 *-   Repl Cannum With fCannum
 *-   Repl Canfca With fCanfca, Canmef With "S"
 *-   Repl Canief With fFactot, Cantca With fFactot
 *-   Repl Imgflg With Flag(Imgflg)
 *-   DbCommit() ; DbUnlock()
 *-EndIf

   fPernum:= GenCodigo("3", TRUE)
   DbSelect(M_FACTURAS,2)
   If DbSeek( fFacnum ) .And. RecordLock()
    *-Repl Facfca With fCanfca, Cannum With fCannum
      Repl Imgflg With Flag(Imgflg,.F.)
      If Factbf > 0 .And. !(Factip $ 'LG')
         Repl Pernum With fPernum
         Repl Perfre With fCanfca, Persit With ACTIVO
         Repl Perhor With If(Empty(Perhor),CharRem(":",Left(Time(),5)),Perhor)
      EndIf
      DbCommit()  ;  DbUnlock()
   EndIf

   Multibox("Se procedera a imprimir el nuevo permiso "+fPernum,"Aviso",,C_TABLA)

 *-If Bloqueo(fFacnum)
 *-   ImpPermiso(fFacnum)
   If Bloqueo(fPernum)
      ImpPermiso(fPernum)
   EndIf

   Aclose( aFiles )
   (cFiletmp)->( DbCloseArea() )  ;  Ferase( cFiletmp+".DBF" )

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AddTCambio(n)
   Local nSele:= Sele()

   DbSelect(T_CAMBIO,1)
   If RecordAdd()
      Repl Tcafrg With N_Date()
      Repl Tcavco With n, Tcavve With n
      DbCommit(); DbUnlock()
   EndIf
   Select(nSele)

Return
