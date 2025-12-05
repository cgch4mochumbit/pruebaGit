*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Servicios                                                    *
* PROGRAMA    ¯ TA19                                                         *
* DESCRIPCION ¯ Orden de Trabajo                                             *
* AUTOR(ES)   ¯ Alfredo Cordova Arandia                                      *
* DURACION    ¯ Del 10.02.97 al 10.02.97                                     *
* MODIFICADO  ¯ Carlos Chamochumbi Tejada                                    *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta19
   Set Decimals to 6

   Priva lSeguir := TRUE, cScr, fVolnum, fVolite, fHorain, fHorafi, fOrdsit, fVolfre, fComcod, fConcen, fComdes
   Priva fConhjo, fConite, fContrt, fTrfcod, fClicod, fContpr, aCnts, nTotC20, nTotC40, nTotVEI, nTotSTO
   Priva fAgecod, fOrdimp, fOrdsrv, fNavdes, fAgedes, fSernum, fOrdnum, cAux, nTotHC20, nTotHC40, nTotFR20, nTotFR40
   Priva fClides, fTrfs_a, fTrfs_b, fTrfs_m, fTrfs_u, fTrfs_s, fTrfs_v, fClimnd, fTrfs_y, fTrfs_z, fTrfs_f, fTrfs_j, fTrfs_k
   Priva fCobnum, fCobfre, fCobemi, fCobmnd, fCobtot, fTcavve, lNuevo, cTarifas
   Priva nValcan, nValuni, cValclb, fSendto, cKeyFill,nTotHC20, nTotHC40, fSerori, nTotCP20, nTotCP40, nTotOT20, nTotOT40

   Priva aFiles := { T_RUBROS     , T2_COMISIONES, T_TARIFA_SERV, T_CAMBIO   , M_VOLANTES , M_TARJAS  , M_ORDEN_TRAB  , T_DOCUMENTOS  ,;
                     M_CONTENEDOR , M_VEHICULOS, M_TRATOS   , M_CLIENTES, T_TARIFA_SERV ,;
                     TAB_GENERAL  , M_SERVICIO , T_AGENCIAS, M_CONOCIMIENTO, M_DESGLOSE,;
                     M_FACTURAS   , M_COBRANZAS, T2_TARIFAS, T_TARIFAS   , D_ORDEN_TRAB }

   Priva aView  := { "Ordnum +' '+ Dtoc(Ordfre)+' '+If(fOrdsit == 'P',Spac( 8),If(Ordsrv == 'D',Sgcnum+'  ',Facnum)) +' '+ Ordsrv +' '+Ordgnp+'  '+" +;
                     "PadR(OrdDsv,23) +' '+" +;
                     "Ordmnd+' '+Tran(Ordimp, '999,999.99') + ' '"}

   Priva xCondi:= "!Existe(M_ORDEN_TRAB, 7,'0P'+fVolnum+allTrim(fVolite)) .And. "+;
                  "!SeFacturo(M_FACTURAS, 1,fVolnum+allTrim(fVolite))"

   Priva nCambio:= DarItem2(T_CAMBIO, 1, Date(), "Tcavve")        // 19/05/16

 *-If Empty(DarItem2(T_CAMBIO,1,Date(),"Tcavve"))                 // 19/05/16
   If !(nCambio > 0)                                              // 19/05/16
      Error("No ha ingresado el Tipo de Cambio del Dia"); Return
   EndIf

   If !Aopen(aFiles)
      AClose(aFiles) ; Return
   EndIf

 *-SetKey(F6 , {|| ListaCob() } )
 *-ShowTecla({"Esc","F6"}, {"Salir","Lista Cob"})
   ShowTecla({"Esc"}, {"Salir"})
   Window(6,4,20,75, " Orden de Trabajo ")
   @08,06 Say "Tipo          ¯"
   @09,06 Say "Volante       ¯"
   @09,56 Say "Servicio ¯"
   @10,06 Say "Consignatario ¯" + Space(35) + "Trato    ¯"
   @11,04 Say "Ã" + Repl("Ä", 70) +"´" Color C_Intenso
   @12,06 Say " Orden    Fecha   Factura  T GNP    Descripci¢n           Monto "
   @13,04 Say "Ã" + Repl("Ä", 70) +"´" Color C_Intenso
   cScr := SaveScreen(06,04,20,75)
   While lSeguir
      fVolnum := Space(8)  ;  fVolite := Space(3); fOrdsit:= "P"
      aCnts   := {}; cAux:= ""
      RestScreen(06,04,20,75, cScr)
      @08,22 Get fOrdsit In Ordsit Show 15
      @09,22 Get fVolnum In Volnum Valid ChkTa19Vol( 1 )
      @09,30 Say "-" Color "I"
      @09,31 Get fVolite In Volite Valid ChkTa19Vol( 2 )
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() != ESC
         fSernav := DarItem(M_SERVICIO, 1, fSernum, 'Sernav')
         fSerflg := (M_SERVICIO)->Serflg
         fSerori := (M_SERVICIO)->Serori
         fNavdes := DarItem(TAB_GENERAL,1, '03'+fSernav, 'Grlids')
         fConhjo := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Conhjo')

         CargaCnts()
         CountCnt()
         OrdTrabAut()

         DbSelect( M_ORDEN_TRAB, 7)
         cKeyFill:= "0"+fOrdsit+fVolnum+fVolite
         bFiltro := { || cKeyFill == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite }
         bFunct  := {|x, y| CtrTa19(x, y)}

         If fOrdsit == "F"
            aTecla:= {"Esc","Tab","F8"}
            aFunci:= {"Salir","Detalle","Ord.Trab"}
         Else
            aTecla:= {"Esc","Ins","Del","Tab","F7","F8",If(CD_USUARIO $ ORD_CERO,"F9","")}
            aFunci:= {"Salir","A¤ade","Anula","Detalle","Imprime","Ord.Trab",If(CD_USUARIO $ ORD_CERO,"Monto Cero","")}
         EndIf

         ShowTecla(aTecla,aFunci)
         Browsing(14,06,19,73, aView,,bFunct,"","", cKeyFill, bFiltro)
         ShowTecla()
      Else
        lSeguir := FALSE
      EndIf
   EndDo
   Window()  ;  ShowTecla()
 *-SetKey(F6 , NIL)
   Aclose(aFiles)
   Set Decimals to 2

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CtrTa19(nModo, oObj)
    Local nKey := Lastkey(), nResult := 1, cScr, cViewDet

    If nModo == 0
       //
    ElseIf (nKey == INSERT .Or. (nKey == ENTER .and. !Empty(Ordnum) .and. !(Ordsrv $ "M.P.G.H.A.V.S"))) .and. fOrdsit == "P"
       lNuevo:= Chr(nKey) == Chr(INSERT)

       fOrdnum:= If(lNuevo,GenCodigo("6", FALSE),Ordnum)
       fOrddsv:= If(lNuevo,Space(40),Orddsv)
       fOrdsrv:= If(lNuevo," ",Ordsrv)
       fOrdmnd:= If(lNuevo," ",Ordmnd)
       fOrdfre:= If(lNuevo,Date(),Ordfre)
       fOrdgnp:= If(lNuevo,"N",Ordgnp)
       fOrdimp:= If(lNuevo,  0,Ordimp)
       fOsfrub:= If(lNuevo,"  ",Osfrub)
       fComcod:= If(lNuevo,fComcod,Comcod)

       nValcan:= nValuni:= 0; cValclb:= ""
       If !lNuevo
          aOrdxml:= Split(Ordxml,";")
          If Len(aOrdxml) > 0
             nValcan:= Val(aOrdxml[1]); nValuni:= Val(aOrdxml[2])
             cValclb:= aOrdxml[3]
          EndIf
       EndIf

       ShowTecla({"Esc"}, {"Salir"})
       Window(10,20,23,60, " Orden de Trabajo ")
       @12,22 Say "Orden Nro.  ¯"
       @12,36 Say fOrdnum Color C_Intenso
       @13,22 Say "Gto No Plan.¯" Get fOrdgnp In Ordspo Show 2 When fClicod $ Aux_Pago
       @14,22 Say "Servicio    ¯" Get fOrdsrv In Ordsrv Show 20
       @15,22 Say "Cantidad    ¯"
       @16,22 Say "V.Unitario  ¯"
       @17,22 Say "Moneda      ¯"
       @18,22 Say "Importe     ¯"
       @19,22 Say "Concepto    ¯"
       @20,22 Say "Rubro       ¯"
       @21,22 Say "Comisionista¯"
       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          If fOrdsrv $ "A.V.S.F"            // Movimiento Aforo-Previo-Senasa-Sucamec
             fOrdimp := CobraAforo()
          ElseIf fOrdsrv $ "R.Z.P.Y.J.K"    // Dvolucion Vacio-Cuadrilla-Apertura de Contenedor-Trasegado-Manipuleo Vacio-Precintado
             fOrdimp := CobraUsoMq()
          ElseIf fOrdsrv $ "M.B.O.X"        // Uso de Maquina-Serv.Ext-Otros Servicios Varios-Servicios de Terceros
             If lNuevo .and. fOrdsrv == "X"
                fOsfrub:= "09"
             EndIf
             fOrdimp := CobraOtros()
          EndIf
          If fOrdimp > 0
             If !(fOrdsrv $ "M.B.O.X")
                fOrdDsv := DarItem(TAB_GENERAL,1,'12'+fOrdsrv,'Left(Upper(Grlids),25)')
             EndIf
             GrabaOrdTrab(lNuevo,If(!Empty(cValclb),cValclb,"ZZ"))
             Select( M_ORDEN_TRAB )
          EndIf
          Keyb Chr(30-If(!lNuevo,11,0))
          nResult := 2
       EndIf
       Window()  ;  ShowTecla()
    ElseIf nKey == DEL .and. !Empty(Ordnum) .and. fOrdsit == "P"
       If AnulaOrden()
          nResult := 2
       EndIf
       Keyb Chr(19)
    ElseIf nKey == TAB .And. !Empty(Ordnum) .and. Ordsrv # "D"
       cViewDet := "Ordite +'  '+ Cntnum +'  '+ Cnttam + Space(48)"
       xOrdnum := Ordnum

       bFiltro := { || xOrdnum == Ordnum }
       ShowTecla({"Esc"}, {"Salir"})
       cScr := SaveScreen(12,06,20,77)
       @12,06 Say Padc("Numero : " + xOrdnum, 69) Color C_Intenso
       Select( D_ORDEN_TRAB )
       Browsing(14,06,19,73, { cViewDet },,,"","", xOrdnum, bFiltro)
       RestScreen(12,06,20,77, cScr)
       ShowTecla()
       Select( M_ORDEN_TRAB )
    ElseIf nKey == F7 .And. !Empty(Ordnum) .and. fOrdsit == "P"
       fOrdsrv := Ordsrv  ;  fOrdfre := Ordfre
       fOrdnum := Ordnum  ;  fOrddsv := Orddsv
       PrnOrden()
       Keyb Chr(19)
    ElseIf nKey == F8 .and. !Empty(Ordnum)
       DetOrdTrab()
       Keyb Chr(19)
    ElseIf nKey == F9 .And. !Empty(Ordnum) .and. fOrdsit == "P" .and. CD_USUARIO $ ORD_CERO
       If Recordlock() .and. Multibox("¨ Asignar Monto Cero a esta orden ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
          Repl Ordimp With 0, Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock(); nResult:= 2
       EndIf
    ElseIf nKey == ESC
       nResult := 0
    EndIf

Return( nResult )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function ChkTa19Vol( nValid )
    Local lOkey := .F., fTrfdes

    DbSelect(M_VOLANTES,1)
    If nValid == 1
       fVolnum := Padl(Val(fVolnum), 8, '0')
       If DbSeek(fVolnum)
          lOkey := .T.
       Else
          Error("Numero de Volante no existe")
       EndIf
    Else
       If DbSeek(fVolnum+fVolite)
          cTarifas:= If(Volfre >= fNET,T2_TARIFAS,T_TARIFAS)
          fClicod := Clicod
          fAgecod := Agecod; fVolfre:= Volfre
          fAgedes := DarItem(T_AGENCIAS,1, fAgecod, 'Agedes')
          DbSelect(M_TRATOS, 3)
          DbSeek( fVolnum )  ;  fContpr := Contpr
          fSernum := Sernum  ;  fConite := Conite  ;  fContrt := Contrt
          fTrfcod := Daritem(M_CONOCIMIENTO,1,Sernum+Conite,"Trfcod")
          fComcod := (M_CONOCIMIENTO)->Comcod
          fConcen := (M_CONOCIMIENTO)->Concen
        *-fComdes := DarItem(T2_COMISIONES,1,"1"+fComcod,"Comdes")

          If Empty(fTrfcod)
             Error("Mercaderia no tiene una tarifa asignada, verifique")
             Return(lOkey)
          ElseIf Empty(fComcod) .and. fVolfre >= fNET
             Error("Mercaderia no tiene comisionista asignado, verifique")
             Return(lOkey)
          EndIf

          fTrfdes := Daritem(cTarifas,1,fTrfcod,'Trfdes')
          DbSelect(M_CLIENTES, 1)
          DbSeek( fClicod )
          fClides := Clides
          TRF_MND := Climnd
          fTrfs_a := Daritem(cTarifas,1,fTrfcod,'Trfs_a')  // MOVI.AFORO.FISICO / MOVI.PREVIO
          fTrfs_b := (cTarifas)->Trfs_b // SERV.EXT.BALANZA
          fTrfs_m := (cTarifas)->Trfs_m // USO DE MAQUINA
          fTrfs_u := (cTarifas)->Trfs_u // APERTURA DE CONTENEDOR
          fTrfs_v := (cTarifas)->Trfs_v // DEVOLUCION VACIO
          fTrfs_s := (cTarifas)->Trfs_s // MOVI.SENASA
          fTrfs_y := (cTarifas)->Trfs_y // TRASEGADO
          fTrfs_z := (cTarifas)->Trfs_z // CUADRILLA
          fTrfs_f := (cTarifas)->Trfs_f // MOVI.SUCAMEC
          fTrfs_j := (cTarifas)->Trfs_j // MANIPUELO VACIO
          fTrfs_k := (cTarifas)->Trfs_k // PRECINTADO

          @09,35 Say Left(fTrfdes,20) Color C_Intenso
          @09,67 Say fSernum Color C_Intenso
          @10,22 Say Left(fClides,32)
          @10,67 Say fContrt Color C_Intenso
          lOkey   := .T.
       Else
          Error("Numero de Volante no existe")
       EndIf
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CobraAforo()
    Local nArea := Select(), fTrfs_x
    Local aNumCnt, fTsetip

    fTsecod:= If(fOrdsrv $ "A.V",fTrfs_a,If(fOrdsrv == "S",fTrfs_s,fTrfs_f))
    fTsetip:= If(fOrdsrv == "V","A",fOrdsrv)

    If fContrt == "STO" .and. Empty(cAux)
       nValuni:= DarItem(T_TARIFA_SERV,1,fTsetip+fTsecod+'MS','Tseimp')
       nValcan:= nRound(fContpr/1000,11,3)
     *-fOrddsv:= (T_TARIFA_SERV)->Tsedes
       fOrdmnd:= (T_TARIFA_SERV)->Tsemnd
       cValclb:= (T_TARIFA_SERV)->Tseclb
       fOsfrub:= (T_TARIFA_SERV)->Osfrub
       fOrddsv:= DarItem(TAB_GENERAL,1,"12"+fOrdsrv,"Upper(alltrim(Grlids))")
       fOrdimp:= nRound(nValcan*nValuni, 10,2)
       If (fOrdimp:= nRound(nValcan*nValuni, 10,2)) > 0
          GrabaOrdTrab(lNuevo,cValclb)
       EndIf
    Else
       aCnts:= Split(cAux,";")
       aNumCnt := SelectCnts()
       For pp:= 1 To Len(aNumCnt)
           If aNumCnt[pp] > 0
              fTrfs_x:= If(pp > 1,"40","20")
              nValcan:= aNumCnt[pp]
              nValuni:= DarItem(T_TARIFA_SERV,1,fTsetip+fTsecod+fTrfs_x,'Tseimp')
            *-fOrddsv:= (T_TARIFA_SERV)->Tsedes
              fOrdmnd:= (T_TARIFA_SERV)->Tsemnd
              cValclb:= (T_TARIFA_SERV)->Tseclb
              fOsfrub:= (T_TARIFA_SERV)->Osfrub
              fOrddsv:= DarItem(TAB_GENERAL,1,"12"+fOrdsrv,"Upper(alltrim(Grlids))")+" -"+fTrfs_x+"'"
              If (fOrdimp:= nRound(nValcan*nValuni,10,2)) > 0
                 GrabaOrdTrab(lNuevo,cValclb,fTrfs_x)
              EndIf
           EndIf
       Next
       aCnts:= {}
    EndIf

    Select( nArea )
Return(0)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CobraUsoMq()
    Local aNumCnt, nArea := Select()

    aCnts:= Split(cAux,";")
    If !(ChkCnts()>0)
       Error("No hay contenedores a seleccionar, verifique")
    Else
       aNumCnt := SelectCnts()
       For pp:= 1 To Len(aNumCnt)
           If aNumCnt[pp] > 0
              fTrfs_x:= If(pp > 1,"40","20")

              If fOrdsrv == "Y"       // Trasegado
                 fTsecod:= fTrfs_y
              ElseIf fOrdsrv == "Z"   // Cuadrilla
                 fTsecod:= fTrfs_z
              ElseIf fOrdsrv == "P"   // Apertura CTN
                 fTsecod:= fTrfs_u
              ElseIf fOrdsrv == "R"   // Devolucion de vacio
                 fTsecod:= fTrfs_v
              ElseIf fOrdsrv == "K"   // Precintos
                 fTsecod:= fTrfs_k
              EndIf

            *-If fOrdsrv $ "H.G"  // Despacho Parcial - Trasegado
            *-   DbSelect(T_TARIFA_SERV,1)
            *-   If DbSeek(fOrdsrv+fTrfcod+fTrfs_x)
            *-      Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
            *-      While fOrdsrv+fTrfcod+fTrfs_x == Tsetip+Tsecod+Tsecnt .and. !eof()
            *-         nValuni:= Tseimp; fOrdmnd:= Tsemnd; cValclb:= Tseclb; fOsfrub:= Osfrub
            *-         nValcan:= aNumCnt[pp]; fOrddsv:= Tsedes
            *-         If (fOrdimp:= nRound(nValcan*nValuni,10,2)) > 0
            *-            GrabaOrdTrab(lNuevo,cValclb,fTrfs_x)
            *-         EndIf
            *-         DbSkip()
            *-      End
            *-      Mensaje()
            *-   EndIf
            *-ElseIf fOrdsrv $ "M.P"
            *-   fTsecod:= If(fOrdsrv == "M",fTrfs_m,fTrfs_u)
                 nValcan:= aNumCnt[pp]
                 nValuni:= DarItem(T_TARIFA_SERV,1,fOrdsrv+fTsecod+fTrfs_x,'Tseimp')
                 fOrddsv:= (T_TARIFA_SERV)->Tsedes
                 fOrdmnd:= (T_TARIFA_SERV)->Tsemnd
                 cValclb:= (T_TARIFA_SERV)->Tseclb
                 fOsfrub:= (T_TARIFA_SERV)->Osfrub
                 If (fOrdimp:= nRound(nValcan*nValuni,10,2)) > 0
                    GrabaOrdTrab(lNuevo,cValclb,fTrfs_x)
                 EndIf
            *-EndIf
           EndIf
       Next
    EndIf
    aCnts:= {}

    Select(nArea)

Return(0)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CobraOtros()
    @15,36 Get nValcan Pict "@K 999999.999" Valid nValcan >= 0
    @16,36 Get nValuni Pict "@K 99999.9999" When nValcan >= 0 .and. GetValUni() Valid nValuni > 0 .Or. LastKey() == ARROW_UPP
    @17,36 Get fOrdmnd In Facmnd Show 10  // 16/10/09
    @18,36 Get fOrdimp In Ordimp When CalcBImp()
    @19,36 Get fOrddsv In Orddsv
    @20,36 Get fOsfrub In Osfrub Show 20
  *-@21,39 Say Left(fComdes,20)
    @21,36 Get fComcod In Comcod Show 20 Key "1" When fOsfrub == "09" Valid Existe(T2_COMISIONES,1,"1"+fComcod,"Comdes") .Or. Empty(fComcod)
    SetCursor(ON); Read; SetCursor(OFF)
Return( fOrdimp )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GetValUni()
   Local fTsecod

   If fOrdsrv $ "M.B"   // Uso de maquina-Serv.Ext.Balanza
      fTsecod:= &("fTrfs_"+fOrdsrv)
      nValuni:= DarItem(T_TARIFA_SERV,1,fOrdsrv+fTsecod,'Tseimp')
      fOrdmnd:= (T_TARIFA_SERV)->Tsemnd
      fOsfrub:= (T_TARIFA_SERV)->Osfrub
      fOrddsv:= Upper((T_TARIFA_SERV)->Tsedes)
   EndIf

Return(.T.)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function SelectCnts()
    Local cOld := SetColor( C_Tabla ), nS20 := 0, nS40 := 0, nMaxF

    For i:=1 To Len(aCnts)
       aCnts[i] := Subs(aCnts[i],1,19) + '  '
    Next
    nMaxF := 6 + If( Len(aCnts) > 16, 16, Len(aCnts))
    ShowTecla({"Esc","BarSpace","Enter"}, {"Salir ", "Seleccionar ", "Aceptar "})
    Window(5,52,nMaxF,75, " Contenedores ")
    R := Achoice(6,54,nMaxF-1,74, aCnts,,"CtrSeleCnt")
    If Lastkey() != ESC
       For i:=1 To Len(aCnts)
          If Subs(aCnts[i],20,1) = Chr(251)
             nS20 += If(Subs(aCnts[i],17,2) == "20", 1, 0)
             nS40 += If(Subs(aCnts[i],17,2) == "40", 1, 0)
          EndIf
       Next
    EndIf
    Window() ; ShowTecla()

    SetColor( cOld )
Return( {nS20, nS40} )

Function CtrSeleCnt(nModo, nP1, nP2)
    Local nKey := Lastkey(), nResult := A_CONTINUAR

    If nKey == BARSPACE
       aCnts[nP1] := Left(aCnts[nP1],19) +;
                     If(Subs(aCnts[nP1],20,1)=Chr(251),' ',Chr(251)) +' '
    ElseIf nKey == ENTER .Or. nKey == ESC
       nResult := A_CANCELAR
    EndIf

Return( nResult )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CargaCnts()
   Local i:=0, nSele:= Sele()

   DbSelect(M_CONTENEDOR,1)
 *-DbSeek(fSernum+fConite+fContrt)
 *-While Sernum+Conite+Contrt == fSernum+fConite+fContrt .and. !eof()
   DbSeek(fSernum+fConite+"FCL")
   While Sernum+Conite+Contrt == fSernum+fConite+"FCL" .and. !eof()
      If !Empty(Cntnur)
         If !Empty(cAux)
            cAux+= ";"
         EndIf
         cAux+= Str(++i,3)+' '+Cntnur+' '+ Cnttam +'   '
      EndIf
      DbSkip()
   End
   Select(nSele)

Return(cAux)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function AnulaOrden()
    Local lOkey := .F.

    ShowTecla({"Esc"}, {"Salir"})
    nAlt := MultiBox("¨ Anular Orden de Trabajo ?", " Confirme ",;
                     { " Si ", " No "}, C_Tabla)
    ShowTecla()

    If nAlt == 1
       DbSkip()  ;  nReg := Recno()  ; DbSkip(-1)  ;  xOrdnum := Ordnum
       If RecordLock()
          Repl Ordsit With "A" , Imgflg With Flag(Imgflg,.F.)
          DbCommit()  ;  DbUnlock()  ;  DbGoto(nReg)  ;  lOkey := .T.
          If cKeyFill <> If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite
             DbSkip(-1)
             If cKeyFill <> If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite
                DbSeek(cKeyFill)
             EndIf
          EndIf

          DbSelect(D_ORDEN_TRAB,1)
          While DbSeek(xOrdnum) .and. Recordlock()
             Repl Imgflg With Flag(Imgflg,.F.)
             DbDelete(); DbUnlock()
          End
          Select(M_ORDEN_TRAB)

       EndIf
    EndIf

Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrnOrden()
   Local cFileTxt, nArea := Select(), aPiso[12], lOrden := .T., nLon:= 90

   nAlt := MultiBox("¨ Imprimir Orden de Trabajo ?", " Confirme ",;
                    {" Si ", " No "}, C_Tabla)
   If nAlt != 1
      Return
   ElseIf RecordLock()
      Repl Ordprn With Chr(Asc(Ordprn)+1) , Imgflg With Flag(Imgflg,.F.)
      DbCommit()  ;  DbUnlock()
   EndIf

   fSendto:= "2"
   Window(11,24,15,56," Imprimir ")
   Showtecla({"Esc"},{"Salir"})
   @13,21 Say "Enviar a  " Get fSendto In Sendt2 Show 18
   SetCursor(ON); Read; SetCursor(OFF)
   Window(); Showtecla()

   cFileTxt := FileTmp()
   Print_On( cFileTxt )

   Select(D_ORDEN_TRAB)
   DbSeek( fOrdnum )
   While lOrden
      Afill(aPiso, Space(19))  ;  I := 0
      While fOrdnum == Ordnum .And. I<12 .And. !Eof()
         aPiso[++I] := Ordite +'  '+ Cntnum +' '+ Cnttam
         DbSkip()
      Enddo
      lOrden := If(fOrdnum == Ordnum, .T., .F.)

      ?? Chr(ESC) + Chr(67) + Chr(33)
      ? ; ? ; ? ; ?
      ? '                                                       ORDEN : '+ fOrdnum
      ? '                     O R D E N  D E  T R A B A J O     FECHA : '+ Dtoc(fOrdfre)
      ? '                                                       HORA  : '+ Time()


      ? '+----------------------------------------------------------------------+'
      ? '| VAPOR/NAVE  : '+ fNavdes                       +'      LLEGADA  : '+ Dtoc(fSerflg) +'³'
      ? '| AGENCIA     : '+ fAgedes                       +'      SERVICIO : '+ fSernum +'  ³'
      ? '+----------+--------------------------------+--------------------------+'
      ? '|   TIPO   |          DESCRIPCION           |       CONOCIMIENTO       |'
      ? '+----------+--------------------------------+--------------------------+'
      ? '|    '+ fOrdsrv +'      '+ If(fOrdsrv == 'O', Padr(fOrddsv,30),;
        DarItem(TAB_GENERAL,1,'12'+fOrdsrv, 'Upper(Grlids)'))+'   '+ fConhjo +' |'
      ? '|                                                                      |'
      ? '|      ' + aPiso[1] +'  '+ aPiso[5] +'  '+ aPiso[ 9] + '   |'
      ? '|      ' + aPiso[2] +'  '+ aPiso[6] +'  '+ aPiso[10] + '   |'
      ? '|      ' + aPiso[3] +'  '+ aPiso[7] +'  '+ aPiso[11] + '   |'
      ? '|      ' + aPiso[4] +'  '+ aPiso[8] +'  '+ aPiso[12] + '   |'
      ? '|                                                                      |'
      ? '|          -------------------------       -------------------------   |'
      ? '|                 SOLICITANTE                     COORDINADOR          |'
      ? '|            L.E. :                                                    |'
      ? '|                                                                 '+ If(lOrden,'\...',Space(4)) + ' |'
      ? '+----------------------------------------------------------------------+'
      Eject
      ?? Chr(ESC) + "@"
   Enddo

   Print_Off()  ;  Select( nArea )
 *-PrintFile(cFileTxt, 2)

   If fSendto == "3"
      cFilePDF:= Filetmp2('txt',PATH_XLS)
      FileCopy(cFiletxt,PATH_XLS+cFilePDF)
      uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
      FClose(uF)
   Else
      ViewFile(cFiletxt, nLon+20, 5,1,22,78,.T.,.T.)
   EndIf
   Ferase(cFiletxt)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkCnts()
   Local nSele := Sele(), nnI:= 0
   Local nnGoto:= (M_ORDEN_TRAB)->(Recno())
   Local nnIndi:= (M_ORDEN_TRAB)->(IndexOrd())
   Local cBuscar:= "1"+fVolnum+fVolite+fOrdsrv

   DbSelect(M_ORDEN_TRAB,6)
   DbSeek(cBuscar)
   While cBuscar == If(Ordsit $ "P.F","1","0")+Volnum+Volite+Ordsrv .and. !eof()
      gOrdnum:= Ordnum
      DbSelect(D_ORDEN_TRAB,1)
      DbSeek(gOrdnum)
      While gOrdnum == Ordnum .and. !eof()
         For nnI:= 1 To Len(aCnts)
             If Cntnum $ aCnts[nnI]
                aDel(aCnts,nnI)
                aSize(aCnts,Len(aCnts)-1); Exit
             EndIf
         Next
         DbSkip()
      End
      Select(M_ORDEN_TRAB)
      DbSkip()
   End
   DbSelect(M_ORDEN_TRAB,nnIndi)
   DbGoto(nnGoto)
   Select(nSele)

Return(Len(aCnts))

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GrabaOrdTrab(lNuevo,cValclb,cTam)
   Local nSele:= Sele()

   cValclb:= If(cValclb == NIL,"ZZ",cValclb)
   cTam   := If(cTam == NIL,"",cTam)
   nValcan:= If(fOrdsrv == "X" .and. EsComTrfInt(),0,nValcan)  // 07-10-24

   Select( M_ORDEN_TRAB )
   If If(lNuevo,RecordAdd(),RecordLock())
      If lNuevo
         fOrdnum:= GenCodigo("6",.T.)
         Repl Ordnum With fOrdnum, Volnum With fVolnum
         Repl Volite With fVolite, Ordfre With fOrdfre
         Repl Agecod With fAgecod
         Repl Ordprn With If(fOrdsrv # "D",Chr(0),"")
      EndIf
      Repl Ordgnp With fOrdgnp, Osfrub With fOsfrub
      Repl Ordsrv With fOrdsrv, Ordmnd With fOrdmnd
      Repl Ordimp With fOrdimp, Orddsv With fOrddsv
    *-If nValcan > 0
         Repl Ordxml With Fmto1mp(nValcan)+";"+Fmto1mp(nValuni)+";"+cValclb
    *-EndIf
      Repl Imgflg With Flag(Imgflg,lNuevo), Ordsit With "P"
      Repl Comcod With If(fOsfrub == "09",fComcod,"")
      DbCommit()  ;  DbUnlock()
   EndIf

   Select( D_ORDEN_TRAB )     ;  J := 0
   For I:=1 To Len(aCnts)
      If Subs(aCnts[I],20,1) == Chr(251) .and. If(!Empty(cTam),cTam == Subs(aCnts[I],17,2),.T.)
         fOrdite:= Str(++J,3)
         lFound := DbSeek(fOrdnum+fOrdite)
         If If(!lFound,RecordAdd(),RecordLock())
            If !lFound
               Repl Ordnum With fOrdnum, Ordite With fOrdite
            EndIf
            Repl Cntnum With Subs(aCnts[I], 5,11)
            Repl Cnttam With Subs(aCnts[I],17,2)
            Repl Imgflg With Flag(Imgflg,If(lFound,.F.,.T.))
            DbCommit() ; DbUnlock()
         EndIf
      EndIf
   Next
   Select(nSele)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabOrdTrab(nPage)

   ? PadR(DS_EMPRESA,40)+Spac(10)+"PAGINA: "+Str(nPage,8)
   ? Spac(24)+"ORDENES DE TRABAJO"+Spac( 8)+"FECHA : "+Dtoc(Date())
   ? Spac(50)+"HORA  : "+Time()
   ? 'VOLANTE       : ' + fVolnum +If(Empty(fVolite),Spac( 4), '-'+fVolite)+" SERVICIO : "+fSernum+" TRATO : "+fContrt
   ? 'CONSIGNATARIO : ' + Left(fClides,40)
   ?"+----------------------------------------+-+------------+--------+"
   ?"|          Descripcion de Orden          |M|  Importe   |Factura |"
   ?"+----------------------------------------+-+------------+--------+"

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure DetOrdTrab()
   Local cFiletxt, cFiltro, nLine:= 0, nPage:= 1, nLon:= 66
   Local nIndi:= IndexOrd(), nGoto:= Recno(), nSele:= Sele(), nnI, aOTrab:= {}
   Priva nTotS:= nTotD:= 0, fFacnum

   fSendto:= " "
   Window(10,19,15,61," Ordenes de Trabajo ")
   Showtecla({"Esc"},{"Salir"})
   @12,21 Say "Enviar a  ¯" Get fSendto In Sendt2 Show 18
   @13,21 Say "Factura   ¯" Get fFacnum In Facnu2 When fOrdsit <> "P" Valid Empty(fFacnum) .Or. (ChkFacOTrab(@fFacnum) .and. Existe(M_FACTURAS,2,fFacnum))
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      cFiltro:= If(!Empty(fFacnum),"fFacnum == Facnum .and. ","")+"!eof()"

      Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
      Print_On(cFiletxt:= Filetmp())
      CabOrdTrab(nPage)
      DbSelect(M_ORDEN_TRAB,7)
      DbSeek(cKeyFill)
      While cKeyFill == If(Ordsrv == "D","1","0")+Ordsit+Volnum+Volite .and. !eof()
         If &cFiltro
            If (nnI:= ascan(aOTrab,{|mm| mm[1] == Orddsv+Ordmnd })) > 0
               aOTrab[nnI][4]+= Ordimp
            Else
               aadd(aOTrab,{Orddsv+Ordmnd,Orddsv,Ordmnd,Ordimp,Facnum})
            EndIf
            &("nTot"+Ordmnd)+= Ordimp
         EndIf
         DbSkip()
      End

      For nnI:= 1 To Len(aOTrab)
          ? " "+aOTrab[nnI][2]+" "+aOTrab[nnI][3]+" "+Tran(aOTrab[nnI][4],"@R 9,999,999.99")+" "+aOTrab[nnI][5]
          If (nLine++ > 50)
             ? Repl('-', nLon)
             ? Padc("***** Continua *****",nLon)
             Eject; nLine:= 0; CabOrdTrab(++nPage)
          EndIf
      Next

      ? Repl('-', nLon)
      ? " TOTAL S/  : "+Tran(nTotS,"@R 99,999,999.99")
      ? " TOTAL US$ : "+Tran(nTotD,"@R 99,999,999.99")
      ? Repl('-', nLon)
      ? Padc("***** Fin del Reporte *****",nLon)
      Eject
      Print_Off(); Mensaje()

      If fSendto == "3"
         cFilePDF:= Filetmp2('txt',PATH_XLS)
         FileCopy(cFiletxt,PATH_XLS+cFilePDF)
         uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
         FClose(uF)
      Else
         ViewFile(cFiletxt, nLon+20, 5,1,22,78,TRUE,TRUE)
      EndIf
      Ferase(cFiletxt)
   EndIf
   Window()
   Showtecla()

   DbSelect(M_ORDEN_TRAB,nIndi)
   DbGoto(nGoto)

   Select(nSele)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkFacOTrab(fFacnum)
   fFacnum:= If(Left(fFacnum,1)=='Z', 'Z'+Padl(Val(Right(fFacnum,7)),7,'0'),;
             If(Left(fFacnum,1)=='T', 'T'+Padl(Val(Right(fFacnum,7)),7,'0'),;
             If(Left(fFacnum,1)=='J', 'J'+Padl(Val(Right(fFacnum,7)),7,'0'),;
                                          Padl(Val(fFacnum),8,'0'))))
Return(.T.)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CalcBImp()
  Local lReturn:= .F.

  fOrdimp:= nRound(nValcan*nValuni,10,2)
  lReturn:= nValuni > 0 .and. !(nValcan > 0)

*-Return(.F.)
Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure EsComTrfInt()
   Local nSele:= Sele(), lReturn:= .F.
   Local nIndi:= (M_ORDEN_TRAB)->(IndexOrd())
   Local nGoto:= (M_ORDEN_TRAB)->(Recno())

   DbSelect(M_ORDEN_TRAB,2)
   DbSeek(fOrdsit+fVolnum+fVolite)
   While fOrdsit+fVolnum+fVolite == Ordsit+Volnum+Volite .and. !eof()
      If !Empty(Osfzip)
         lReturn:= .T.; Exit
      EndIf
      DbSkip()
   End
   DbSetOrder(nIndi)
   DbGoto(nGoto)

   Select(nSele)

Return(lReturn)
