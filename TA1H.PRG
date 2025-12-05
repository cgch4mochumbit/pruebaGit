*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1H                                                      *
* DESCRIPCION : Solicitud de Giro de Cheques                              *
* AUTOR(ES)   : Alberto Sandoval Ruiz                                     *
* DURACION    : 22/07/03 al 23/07/03                                      *
*-------------------------------------------------------------------------*
#DEFINE UP_BOL Chr(221)+Chr( 15)
#DEFINE UP_EOL Chr( 15)+Chr(221)
#DEFINE UP_BRK Chr(221)+Chr(221)
#Include "Atlantis.ch"

Procedure Ta1H
  Priva lContinue := TRUE,  cCampo:="", nNumInd:= 0, lServInt, lPorDesVar
  Priva cFileTmp:=Left(FileTmp(),8),  dFileTmp:=Left(FileTmp(),8), eFileTmp:= Left(FileTmp(),8)
  Priva fSgcTip, fSerNum, fSgcImp, ChkFiltro, nT20, nT40, fSendto, ffSgctip, nDctoCom
  Priva ca20, ca40, caTN, Tg, IGV:= IMP_IGV+1, _Sgcruc, _Fecini, _Fecfin, nLon:= 143, cChr, bSetF6, bSetF7, uPos

  aFiles     := {TAB_GENERAL, M_ORDEN_TRAB, M_TRATOS, M_CONOCIMIENTO, ;
                 M_TARJAS, M_CONTENEDOR, T_TARIFAS, M_FACTURAS, M_CHEQUES,;
                 M_SERVICIO, T_DOCUMENTOS, T_TARIFA_SERV, D_FACTURAS,;
                 M_MERCADERIA, M_VEHICULOS, T_COMISIONES, T2_TARIFAS,;
                 M_VOLANTES, T_FILTROS,T_SGCRUC }

  If !aOpen(aFiles)
      aClose(aFiles);    Return
  EndIf
  (M_ORDEN_TRAB)->(DbSetfilter({|| OrdSit != "A" .and. Left(Facnum,1) <> "Z" }))

  nCambio:= DarItem2(T_CAMBIO, 1, Date(), "Tcavve")   // 19/02/09

  SetKey(F6, {|| Lista()})
  SetKey(F7, {|| Lista(.F.)})

  // Pantalla
  Window( 06, 00, 21, 79," Solicitud de Giro de Cheque ",C_INTENSO,.F.)
  @09,00 Say "Ã" + Repli("Ä",78) + "´" Color C_INTENSO
  @19,00 Say "Ã" + Repli("Ä",78) + "´" Color C_INTENSO
  @08,03 Say "Tipo ¯"
  @08,25 Say "Servicio ¯"
  @20,64 Say Tran(0,"9,999,999.99") Color C_INTENSO
  ShowTecla({"Esc","F6","F7"},{"Salir","SGC","SGC Comi"})
  cScreen:= SaveScreen(06,00,24,79)
  While lContinue
    fSgcTip:=" "; fSerNum:= Spac( 6); fSernma:= Spac(10); fSernav2:= ""
    RestScreen(06,00,24,79,cScreen)
    @08,10 Get fSgcTip In SgcTip Show 10
    SetCursor( ON ) ; Read ; SetCursor( OFF)
    If Lastkey() # ESC
       If fSgctip == "D"
          Keyb Str(Year(Date()),4)
          @08,25 Say "Manif.   ¯"
          @08,36 Get fSernma In Sernm1 View Sernma +' '+ ;
                     DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
                     ' V: '+ Servje +' '+ Dtoc(Serflg) RET Sernma;
                     Valid ChkSer1H(3,fSernma)
       EndIf
       SetCursor(ON); Read; SetCursor(OFF)
       If LastKey() == ESC
          lContinue:= .F.
       Else
          bSetF6:= SetKey(F6,NIL); bSetF7:= SetKey(F7,NIL)
          Carga1H()
          SetKey(F6,bSetF6); SetKey(F7,bSetF7)
       EndIf
    Else
       lContinue:= .F.
    EndIf
  End
  Window()
  Aclose(aFiles)
  fErase((cFileTmp+".txt")); fErase((dFileTmp+".txt")); fErase((eFileTmp+".txt"))

  SetKey(F6,NIL)
  SetKey(F7,NIL)

Return


*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Carga1H
Priva fConIte, fTrfCod, fVolNum, fFacNum, fFacfre
Priva n20, n40, nTN, nUn, TDid

  Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
  * ---------------------  Pago de Comisiones ALMUSA  --------------------- *
  If  fSgcTip= "A"     && Comision de ALMUSA
    aStr1 := {{"ESTADO","C", 1,0}, {"SERNUM","C", 6,0}, {"CONITE","C", 3,0},;
              {"TRFCOD","C", 2,0}, {"VOLNUM","C", 8,0}, {"FACNUM","C", 8,0},;
              {"TOT20" ,"N", 2,0}, {"TOT40" ,"N", 2,0}, {"TOTTN" ,"N", 9,3},;
              {"TOTUN" ,"N", 2,0}, {"TOTCOM","N",10,2}, {"FACFRE","D", 8,0}}
    aStr2 := {{"SERNUM","C", 6,0}, {"CONITE","C", 3,0}, {"CONTRT","C", 3,0},;
              {"CNTITE","C", 3,0}, {"CNTNUM","C",11,0}}
    aCampos := {"Estado+' '+Sernum+'-'+Padl(Val(ConIte),3,'0')+' '+Daritem(T_TARIFAS,1,TrfCod,'Left(Trfdes,11)')+' '+VolNum+' '+FacNum+' '+Dtoc(Facfre)+' '+Trans(Tot20,'99')+' '+Trans(Tot40,'99')+' '+Trans(TotTN,'9999.999')+'  '+Trans(TotUn,'99')+' '+Trans(TotCom,'9999.99')"}
    cHead   := " Servicio  Tarifario    Volante  Factura  Emision  C2 C4 Toneladas Un Importe"
    cHead_x := "Servicio;Tarifario;Volante;Factura;Emision;C2;C4;Toneladas;Un;Importe"
    cLine   := "Sernum+'-'+Padl(Val(ConIte),3,'0')+' '+Daritem(T_TARIFAS,1,TrfCod,'Left(Trfdes,12)')+' '+VolNum+' '+FacNum+' '+Dtoc(Facfre)+' '+Trans(Tot20,'99')+' '+Trans(Tot40,'99')+' '+Trans(TotTN,'9,999.999')+' '+Trans(TotUn,'99')+' '+Trans(TotCom,'99,999.99')"
    cLine_x := "Sernum+'-'+Padl(Val(ConIte),3,'0')+';'+Daritem(T_TARIFAS,1,TrfCod,'allTrim(Trfdes)')+';'+VolNum+';'+FacNum+';'+Dtoc(Facfre)+';'+Trans(Tot20,'99')+';'+Trans(Tot40,'99')+';'+Trans(TotTN,'9,999.999')+';'+Trans(TotUn,'99')+';'+Trans(TotCom,'99,999.99')"
    cTitle  := "COMISIONES ALMUSA PENDIENTE"
    Tg      := 0

    ChkFiltro="!Empty(FacNum)"
    dbCreate(cFileTmp,aStr1);    dbCreate(dFileTmp,aStr2)
    NetUse(cFiletmp,,.F.)
      Index On SerNum+ConIte To &cFileTmp
    NetUse(dFiletmp,,.F.)
      Index On SerNum+ConIte+ConTrt+CntIte To &eFileTmp
      Index On SerNum+CntNum To &dFileTmp
      dbSetIndex(eFileTmp)
    @ 10, 01 Say "S  Servicio  Tarifario   Volante  Factura  Emision  C2 C4 Toneladas Un Importe" Color C_INTENSO

    // Carga de Bl's a Temporal
    dbSelect(M_CONOCIMIENTO,4);    dbSeek(Space(6)+"1")
    _ConCom=" "
    While Empty(SgcNum) .And. !Eof()
      If ConSit='A'
          dbSkip();    Loop
      EndIf
      If _ConCom <> ConCom
        caC20  = Daritem(T_COMISIONES,1,ConCom ,'ComC20')
        caC40  = (T_COMISIONES)->ComC40
        caSTO  = (T_COMISIONES)->ComSto
        lUni   = !Empty( (T_COMISIONES)->ComVei2 )
        caVEI  = iif ( lUni, (T_COMISIONES)->ComVei2,(T_COMISIONES)->ComVei)
        _ConCom=ConCom
      Endif
      *  Recauda Informacion
      fSerNum = SerNum;    fConIte = ConIte;    fTrfCod = TrfCod
      fVolNum = Daritem(M_TRATOS,1,fSerNum+fConIte,'VolNum')
      fFacNum = If(Empty(fVolNum), Space(8), Daritem(M_FACTURAS,1,fVolNum,'FacNum'))
      fFacfre:= If(Empty(fFacNum),Ctod(""),(M_FACTURAS)->Facfre)
      *------------------------------------------------------
      n20:=n40:=nTN:=nUN:=0
      dbSelect(M_TARJAS,1);    dbSeek(fSerNum+fConIte)
      While Sernum+ConIte = fSerNum+fConIte .And. !Eof()
        If TarClb="CTN"
          tKey = Sernum+Conite+Contrt+MerIte
          dbSelect(M_CONTENEDOR,1);    dbSeek(tKey)
          If Empty(CntFca) .And. !Existe(dFiletmp,1,SerNum+CntNum)
            if(CntTam="20", n20++, n40++)
            dbSelect(dFiletmp)
            If Recordadd()
              Repla SerNum With (M_CONTENEDOR)->SerNum; Repla ConIte With (M_CONTENEDOR)->ConIte
              Repla ConTrt With (M_CONTENEDOR)->ConTrt; Repla CntIte With (M_CONTENEDOR)->CntIte
              Repla CntNum With (M_CONTENEDOR)->CntNum
            EndIf
          EndIf
          Select(M_TARJAS)
        ElseIf TarClb="VEI"
          nUN=nUN+iif(lUni,1,(TarPes/1000))
        Else
          nTN=nTN+(TarPes/1000)
        Endif
        dbSkip()
      End
      *------------------------------------------------------
      If (n20+n40+nTN+nUN) != 0
        If !lUni
          nTN+=nUN;  nUN=0
        EndIf
        dbSelect(cFiletmp);    dbAppend()
        Repla SerNum With fSerNum,  ConIte With fConIte, TrfCod With fTrfCod
        Repla VolNum With fVolNum,  FacNum With fFacNum, Facfre With fFacfre
        Repla Tot20 With n20, Tot40 With n40, TotTN With nTN, TotUN With nUN
        Repla TotCom With ( (n20*caC20)+(n40*caC40)+(nTN*caSTO)+(nUn*caVEI) )
        Tg += TotCom
      EndIf
      dbSelect(M_CONOCIMIENTO)
      dbSkip()
    End

  * --------------------- Pago de Comisiones TERCEROS --------------------- *
  ElseIf fSgcTip == "T"     && Comision de ALMUSA
    aStr  := {{"ESTADO","C", 1,0}, {"SERNUM","C", 6,0}, {"CONITE","C", 3,0},;
              {"TRFCOD","C", 2,0}, {"VOLNUM","C", 8,0}, {"FACNUM","C", 8,0},;
              {"TOTCOM","N",10,2}, {"FACFRE","D", 8,0}, {"COMCOD","C", 2,0},;
              {"CONHJO","C",25,0}, {"CONCON","C",60,0}, {"TRFDES","C",22,0}}

    aCampos := {"Estado+' '+Sernum+'-'+Padl(Val(ConIte),3,'0')+' '+TrfDes+' '+VolNum+' '+FacNum+' '+Dtoc(Facfre)+' '+Trans(TotCom,'999,999.99')"}
    cHead   := " Servicio            Tarifario         Volante  Factura  Emision  Importe"
    cHead_x := "Servicio;Tarifario;Conocimiento Hijo;Consignatario;Volante;Factura;Emision;Importe"
    cLine   := "Sernum+'-'+Padl(Val(ConIte),3,'0')+' '+Left(TrfDes,27)+' '+VolNum+' '+FacNum+' '+Dtoc(Facfre)+' '+Trans(TotCom,'999,999.99')"
    cLine_x := "Sernum+'-'+Padl(Val(ConIte),3,'0')+';'+allTrim(TrfDes)+';'+allTrim(ConHjo)+';'+allTrim(ConCon)+';'+VolNum+';'+FacNum+';'+Dtoc(Facfre)+';'+Trans(TotCom,'999,999.99')"
    cTitle  := "COMISIONES TERCEROS PENDIENTE"
    Tg      := 0
    fCambio := Daritem(T_DOCUMENTOS,1,"N",'DocFec'); eFiletmp:=Left(Filetmp("ntx"),8)

    ChkFiltro:= "!Empty(FacNum)"
    dbCreate(cFileTmp,aStr)
    NetUse(cFiletmp,,.F.)
    Index On SerNum+ConIte To &cFileTmp
    Index On Trfdes To &eFiletmp
    Set Index To &cFileTmp, &eFiletmp
    DbSetOrder(1); nNumInd:= 2
    @ 10, 03 Say "S  Servicio            Tarifario    Volante  Factura  Emision  Importe" Color C_INTENSO

    // Carga de Valores a Temporal
    DbSelect(M_ORDEN_TRAB, 9); oOrdsrv:= "X"
    aComcod:= {"0","1"}
    For oI:= 1 To Len(aComcod)
        If DbSeek(oOrdsrv+aComcod[oI])
           While oOrdsrv+aComcod[oI] == OrdSrv+If(Empty(Comcod),"0","1") .and. Empty(SgcNum) .and. !eof()
              *  Recauda Informacion
              fVolNum:= VolNum;    fFacNum:= FacNum; fTotCom:= 0; fComcod:= Comcod

              lComEmpty:= Empty(fComcod) // Variable logica para grabar el codigo de comisionista en ATAM09

              fVolFre:= DarItem(M_VOLANTES,1,fVolNum,"VolFre")
              fFacfre:= DarItem(M_FACTURAS,2,fFacNum,"Facfre")
              fFacTcv:= (M_FACTURAS)->(TcaVve)

              While oOrdsrv+aComcod[oI] == OrdSrv+If(Empty(Comcod),"0","1") .and. Empty(SgcNum) .and. fVolnum+fFacnum+fComcod == Volnum+FacNum+Comcod  .and. !eof()
                 fTotCom+= If(Ordmnd == "S",nRound(OrdImp/fFacTcv,9,2),OrdImp)      // 14/08/24
                 DbSkip()
              End

              DbSelect(M_TRATOS, 3)
              DbSeek(fVolNum)
              fSerNum:= Sernum; fConite:= ConIte
              fTrfcod:= Daritem(M_CONOCIMIENTO,1,fSernum+fConite,'Trfcod')
              gConHjo:= (M_CONOCIMIENTO)->ConHjo
              gConCon:= (M_CONOCIMIENTO)->ConCon

              If Empty(fComcod)
                 fComcod:= (M_CONOCIMIENTO)->(Comcod)                                     // 04/03/20
              EndIf

              *- Verificar si comisionista esta asociado a una tarifa de SERVICIO INTEGRADO
              lServInt:= Existe(T_TARIFA_SERV,1,"1ST"+fTrfcod)

              nDctoCom:= PORDESCOM; lPorDesVar:= .F.                         // 16/06/23
              If ( uPos:= Ascan( PORDESVAR, {|aVal| aVal[1] == fComCod}) ) > 0   // 16/06/23
                 lPorDesVar:= .T.
                 nDctoCom+= PORDESVAR[uPos][2]                                   // 16/06/23
              EndIf                                                              // 16/06/23
              fTotCom*= If( (fComCod $ EXCDESCOM) .Or. (lServInt .and. !lPorDesVar), 1, ((100-nDctoCom)/100) )       // 14/08/24

              If fVolFre < fCambio
                 fTrfDes:= Daritem(T_TARIFAS,1,fTrfCod,'Left(Trfdes,22)')
              Else
                 fTrfDes:= Daritem(T2_TARIFAS,1,fTrfCod,'Left(Trfdes, 8)')
                 uClicod:= DarItem(M_VOLANTES,1,fVolnum,"Clicod")
                 If fSerNum < SERNUM_DL
                   uComcod:= DarItem2(M_CLIENTES,1,uClicod,"Comcod")
                 Else
                 *-uComcod:= Daritem(M_CONOCIMIENTO,1,fSerNum+fConIte,'ComCod')
                   uComcod:= fComcod
                 EndIf
                 fTrfDes+= " - "+DarItem2(T2_COMISIONES,1,"1"+uComcod,"Left(Comdes,15)")
              EndIf
              Select(cFiletmp)
              DbAppend()
              Repla SerNum With fSerNum, ConIte With fConIte, TrfCod With fTrfCod
              Repla VolNum With fVolNum, FacNum With fFacNum, Facfre With fFacfre
              Repla TotCom With fTotCom, TrfDes With fTrfDes
              If !lComEmpty               // Grabar solo si se cuenta con codigo de comisionista
                 Repl Comcod With uComcod
              EndIf
              repl ConHjo with gConHjo, ConCon with gConCon
              DbCommit()
              Tg += TotCom
              Select(M_ORDEN_TRAB)
           End
        EndIf
    Next

  * ---------------------  Pago de Descarga ENAPU --------------------- *
  ElseIf  fSgcTip= "D"     && Descarga ENAPU
    SetKey(F3,NIL)
    aStr  := {{"ESTADO"  ,"C", 1,0}, {"CONITE"  ,"C", 3,0}, {"CONMDR","C",18,0},;
              {"CONCON"  ,"C",14,0}, {"CONC20"  ,"N", 2,0}, {"CONC40","N", 2,0},;
              {"CONP20"  ,"N", 2,0}, {"CONP40"  ,"N", 2,0}, {"CONR20","N", 2,0}, {"CONR40","N", 2,0},;
              {"CONVEI"  ,"N", 7,2}, {"CONSTO"  ,"N", 8,2}, {"TOTCOM","N", 9,2},;
              {"CONC20_2","N", 2,0}, {"CONC40_2","N", 2,0}, {"CONCHC","N", 2,0}}
    aCampos := {"' '+Estado+' '+ConIte+' '+ConMdr+' '+ConCon+' '+Trans(ConC20,'99') + iif(CONP20=0,' ','*') + iif(CONR20=0,' ','*')+' '+Trans(ConC40,'99')+iif(CONP40=0,' ','*') + iif(CONR40=0,' ','*')+' '+Trans(ConVEI,'9999.99')+' '+Trans(ConSTO,'99999.99')+' '+Trans(TotCom,'99,999.99')+ iif(CONCHC=0,' ','*')"}
    Tg      := 0
    ChkFiltro=".T."; fSgcImp:= 0; nT20:= nT40:= 0
    aCnt    := {}
    dbCreate(cFileTmp,aStr);    NetUse(cFiletmp,,.F.)
    Index On ConIte To &cFileTmp
    @ 10, 02 Say "S Ite    Conocimiento    Consignatario  20pr 40pr Rodante  Bultos    Total  H" Color C_INTENSO

    // Carga de Bl's a Temporal
    _TDid = "0" + DarItem(M_SERVICIO,1,fSerNum,"SerOri")
    eC20 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "20", 'TseImp')
    eC40 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "40", 'TseImp')
    eVEI = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "VE", 'TseImp')
    eSTO = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "ST", 'TseImp')
    eP20 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "P2", 'TseImp')
    eP40 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "P4", 'TseImp')
    eIMO = "#21011,#31920,#51821,#61522,#81716,#91214"
    eR20 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "R2", 'TseImp')
    eR40 = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "R4", 'TseImp')
    eCHC = Daritem(T_TARIFA_SERV,1,"E" +_TDid+ "HC", 'TseImp')

    dbSelect(M_TRATOS,1);    dbSeek(fSerNum)

    While SerNum=fSerNum .And. !Eof()
      If !Empty(Daritem(M_CONOCIMIENTO,1,SerNum+ConIte,'SgcDes'))
        dbSkip();    Loop
      EndIf
      fConMdr = (M_CONOCIMIENTO)->(Left(ConMdr,18))
      fConCon = (M_CONOCIMIENTO)->(Left(ConCon,18))
      fConIte = ConIte
      nC20:= nC40:= nVEI:= nSTO:= nP20:= nP40:= nI20:= nI40:= nR20:= nR40:=0; nC20_2:= nC40_2:= nCHC:=0
      If ConTrt="STO"
         If DarItem(M_MERCADERIA,1,fSernum+Conite+Contrt,"Merclb+Merclm") # "BULVEI"  // CCHT 12/08/04
            nSto+=(ConTpr/1000)
         Else
            nVei+=(ConTpr/1000)
         EndIf
      ElseIf ConTrt="VEI"
         nVei+=(ConTpr/1000)
      Else
        dbSelect(M_CONTENEDOR,1);    dbSeek(fSerNum+fConIte)
        While SerNum=fSerNum .And. ConIte=fConIte .And. !Eof()
          If(CntTam == "20",nC20_2++,nC40_2++)
          If CntBre=1 .And. aScan(aCnt,CntNum)=0
            aAdd(aCnt,CntNum)
            iif(CntTam="20",nC20++,nC40++)
            if CntTpo="P"
              If _TDid = "01" .or. _TDid = "03" && Aplica Tarifa por IMO -> DPW y APM
                If CntTam="20"
                  nI20+=Daritem( T_TARIFA_SERV, 1, "I0"+CntImo, 'TseFc2')
                Else
                  nI40+=Daritem( T_TARIFA_SERV, 1, "I0"+CntImo, 'TseFc4')
                Endif
              Else
                iif(CntTam="20",nP20++,nP40++)
              Endif
            Endif
            iif(CntClb="HC",nCHC++,)
            iif(CntCne="S" ,iif(CntTam="20",nR20++,nR40++),)
            IIf(Cnttam == "20",nT20++,nT40++)
          EndIf
          dbSkip()
        End
      EndIf
      dbSelect(cFiletmp);    dbAppend()
      Repla ConIte   with fConIte, ConMdr   with fConMdr, ConCon with fConCon
      Repla ConC20   with nC20   , ConC40   with nC40, ConVEI with nVei
      Repla ConR20   with nR20   , ConP20   with nP20 + if( nI20!=0, 1, 0)
      Repla ConR40   with nR40   , ConP40   with nP40 + if( nI40!=0, 1, 0)
      Repla ConSTO   with nSto   , TotCom   with ( (nC20*eC20)+(nC40*eC40) + (nP20*eP20)+(nP40*eP40) + nI20 +nI40 + (nR20*eR20)+(nR40*eR40) + (nCHC*eCHC) + (nVEI*eVEI)+(nSTO*eSTO)) * IGV
      Repla ConC20_2 with nC20_2 , ConC40_2 with nC40_2
      Repla ConCHC   with nCHC
      Repla Estado   with "*"
      DbCommit()
      fSgcImp+= TotCom
      Select(M_TRATOS)
      dbSkip()
    End

*********

  Endif
  Mensaje(); Keyb Chr(19)
  dbSelect(cFiletmp,8);    dbGotop()
  ShowTecla({"Esc","F2","F3","F5","Space","F7","F8",If(fSgctip=="T","F9","")},;
            {"Salir","Crea","Edita","Busca","Sel","Print","Pend",If(fSgctip=="T","Orden","")})
  dbEdit(11,01,18,78,aCampos,"CtrlKey1H",,"","",,"")
  Scroll(10,01,18,78)

  (cFileTmp)->(dbClosearea())
  (dFileTmp)->(dbClosearea())
  fErase((cFileTmp+".dbf"));  fErase((cFileTmp+".ntx"))
  fErase((dFileTmp+".dbf"));  fErase((dFileTmp+".ntx"))
  fErase((eFileTmp+".ntx"))
Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CuentaBul(cKey, n20, n40, nTN, lModo)
  Local nArea := Select()
  dbSelect(M_TARJAS,1);    dbSeek(cKey)
  n20=0;    n40=0;    nTN=0
  While Sernum+ConIte = cKey .And. !Eof()
    If TarClb="CTN"
      xKey = Sernum+Conite+Contrt+MerIte
      dbSelect(M_CONTENEDOR,1);    dbSeek(xKey)
      If lModo  &&  Impresion
        If &cCampo="S"
          if(CntTam="20",n20++, n40++)
        EndIf
      Else      &&  Por Facturar
        If Empty(CntFca) .And. !Existe(dFiletmp,1,SerNum+CntNum)
          if(CntTam="20",n20++, n40++)
          dbSelect(dFiletmp)
          If Recordadd()
            Repla SerNum With (M_CONTENEDOR)->SerNum
            Repla ConIte With (M_CONTENEDOR)->ConIte
            Repla ConTrt With (M_CONTENEDOR)->ConTrt
            Repla CntIte With (M_CONTENEDOR)->CntIte
            Repla CntNum With (M_CONTENEDOR)->CntNum
          EndIf
        EndIf
      EndIf
      Select(M_TARJAS)
    Else
      nTN=nTN+(TarPes/1000)
    Endif
    dbskip()
  End
  Select(nArea)
Return


*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CtrlKey1H(Modo, nCam)
  Local nMod := Modo, nKey := LastKey(), nReturn := 1
  Local nRecno := nAlert := 0
  If Str(nMod,1) $ "12" ; Tone(300,1) ; Return( nReturn )
  ElseIf Chr(nKey) $ Chr(ARROW_DOW)+Chr(ARROW_UPP)+Chr(PGUP)+;
         Chr(PGDN)+Chr(30)+Chr(31)+Chr(19)
    If fSgctip == "D"
       @20,41 Say Str(nT20,3)+" /"+Str(nT40,3) Color C_INTENSO
       @08,64 Say "Manif ¯"
       @08,72 Say Str(ConC20_2,2)+"/"+Str(ConC40_2,2) Color "I"
    EndIf
    @ 20, 64 Say fSgcImp Picture "9,999,999.99" Color C_INTENSO
  ElseIf nKey == BARSPACE .And. &ChkFiltro
    Repl Estado with If( Empty(Estado),"*"," ")
    DbCommit()
    nRecno = RecNo(); fScgImp:= 0
    Sum TotCom To fSgcImp For Estado="*"
    dbGoto(nRecNo)
    __Keyboard(Chr(19))
  ElseIf nKey == F2 .And. !Empty(fSgcImp)
    If Graba1H()
       DbGoTop(); fSgcimp:= 0
    EndIf
    Keyb Chr(19)
  ElseIf nKey == F3
    Cambia1H()
    Keyb Chr(19)
  ElseIf nKey == F4 .And. fSgcTip= "T" .and. (Empty(Facnum) .Or. Left(Facnum,1) == "T")
    nAlert := MultiBox("¨ Desea retirar comisiones aun no facturadas del Volante "+VolNum+"?"," Confirme ",{" Si "," No "},C_TABLA)
    if nAlert=1
      cKey = "P"+VolNum
      dbSelect(M_ORDEN_TRAB, 2)
      dbSeek(cKey)
      While OrdSit+VolNum == cKey .And. !Eof()
        If OrdSrv == "X" .And. Recordlock()
           Repl SgcNum With "Retiro", Imgflg With Flag(Imgflg,.F.)
           dbCommit(); dbUnlock()
        EndIf
        dbSkip()
      end
      dbSelect(cFiletmp);    dbDelete()
      dbSkip()
    endif
  ElseIf nKey == F5
    FindOrden()
*-ElseIf nKey == F6
*-  Lista()
  ElseIf nKey == F7
    PrintSGC(Spac(6)); Keyb Chr(19)
  *-fSgcNum := Space(6); fSendto:= "2"
  *-ShowTecla({"Esc"}, {"Salir"})
  *-Window(11,25,16,56, " Impresion de SGC ")
  *-@13,27 Say "Enviar a ¯" Get fSendto In Sendt2 Show 15
  *-@14,27 Say "Numero   ¯" Get fSgcNum In SgcNum ;
  *-       View SgcNum+" "+ViewDes()+" "+Left(SgcDes,20)+" "+Tran(SgcImp,"999,999.99") Ret SgcNum Valid chkSgcNum()
  *-SetCursor(ON);    Read;    SetCursor(OFF)
  *-If Lastkey() != ESC
  *-   Imprime1H(fSgcNum,.F.)
  *-EndIf
  *-Window()  ;  ShowTecla()
  ElseIf nKey == F8
     If fSgcTip$"AT"
        fSendto:= "2"
        Window(11,25,15,56, " Comisiones ")
        ShowTecla({"Esc"}, {"Salir"})
        @13,27 Say "Enviar a ¯" Get fSendto In Sendto Show 15
        SetCursor(ON); Read; SetCursor(OFF)
        If Lastkey() <> ESC
           Print1HA()
        EndIf
        Window(); Showtecla()
     ElseIf fSgcTip = "D"
        Print1HB()
     Endif
     SetLastkey(0)
  ElseIf nKey == F9 .and. fSgcTip == "T"
    Reordena(); Keyb Chr(19)
    nReturn:= 2
  ElseIf nKey == ESC
    nAlert := MultiBox("¨ Desea Salir de Solicitud de Giro de Cheques ?"," Confirme ",{" Si "," No "},C_TABLA)
    nReturn := If(nAlert != 1, 1, 0)
  Endif
Return ( nReturn )


*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Cambia1H()
  Local nArea := Select(), fSgcNum, fSgcCon
  ShowTecla({"Esc"}, {"Salir "})
  Window(08,15,18,65, " Modificacion de Concepto ")
  dbSelect(M_CHEQUES,1)
  While .T.
     fSgcNum := Space(6);  fSgcCon := Space(60)
     @10,17 Say "Solicitud ¯" Get fSgcNum Pict "999999" Valid ChkChg1H(@fSgcNum)
     @11,17 Say "Destinat  ¯"
     @12,17 Say "Concepto  ¯"
     @16,17 Say "Importe   ¯"
     SetCursor( ON ) ; Read ; SetCursor( OFF)
     If LastKey()=27
       Exit
     Else
       If dbseek(fSgcNum,1) .And. Recordlock()
          fSgcCon:= SgcCon

          fSgcde1:= SubS(Sgcdes, 1,35)
          fSgcde2:= SubS(Sgcdes,36,35)
          fSgcde3:= SubS(Sgcdes,71)

          @11,29 Say DarItem(T_SGCRUC,1,Sgcruc,'Sgcnom') Color "I"
          @12,29 Get fSgcde1 In Sgcdes
          @13,29 Get fSgcde2 In Sgcdes
          @14,29 Get fSgcde3 In Sgcdes
          @15,29 Get fSgcCon In SgcCon
          @16,29 Say SgcImp Pict "99,999.99"
          SetCursor( ON ) ; Read ; SetCursor( OFF)
          If Lastkey()!=27
             Replace SgcCon With fSgcCon, Sgcdes With fSgcde1+fSgcde2+fSgcde3
             Repl Imgflg With Flag(Imgflg,.F.)
             dbCommit();    dbUnlock()
          Endif
          @ 13,29 CLEAR TO 16,63
       Endif
     EndIf
  End
  Select(nArea)
  Window() ; ShowTecla()
Return

Procedure ChkChg1H(fSgcNum)
Local lAns:=.F.
  If !Empty(fSgcNum)
    fSgcNum:=Padl(Val(fSgcNum),6,'0')
    lAns:=.T.
  Endif
Return lAns
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Graba1H()
  Local nArea := Select(), lGraba:= .F.
  Priv fSgcNum, fSgcRuc, fSgcigv, fSgcDes, fSgcCon
  cTmp := " Solicitud de Giro de Cheque " + GenCodigo("I", FALSE)
  ShowTecla({"Esc"}, {"Salir "})
  Window(08,15,18,63, cTmp)

  fSgcigv:= "N"; fSgcRuc:= Space(11); fSgcDes:= Space(105); fSgcImp2:= fSgcImp
  fSgcde1:= Space(35); fSgcde2:= Space(35); fSgcde3:= Space(35)

  If fSgctip # "D"
     fSgcCon:= Space(60)
  Else
     fSgcCon:= Rtrim(fSernav2)+' S:'+fSernum+' MC:'+Rtrim(fSernma)
     fSgcCon+= Spac(60-Len(fSgcCon))
  EndIf

  @10,17 Say "RUC      ¯" Get fSgcRuc In SgcRuc Show 15 Valid GenRuc()
  @11,17 Say "Agre.IGV ¯" Get fSgcigv In Sgcigv Show 2 When fSgctip $ "A.T" Valid Existe(TAB_GENERAL,1,'78'+fSgcIGV) .And. chkIGV()
  @12,17 Say "Concepto ¯" Get fSgcde1 In SgcDes
  @13,17 Say "         ¯" Get fSgcde2 In SgcDes
  @14,17 Say "         ¯" Get fSgcde3 In SgcDes
  @15,17 Say Spac(10) Get fSgcCon In SgcCon
  @16,17 Say "Base Imp ¯" Get fSgcImp Pict "99,999.99" When fSgcTip$"D"
  SetCursor( ON );    Read;    SetCursor( OFF)
  If Lastkey() != ESC
    If MultiBox("¨ Generar Pago ?"," Confirme ",{" Si "," No "},C_TABLA) == 1
      fSgcNum := GenCodigo("I", TRUE); lGraba:= .T.
      t20:= t40:= tSto:= tVei:= 0

      * Cancelar Comisiones
      dbSelect(cFileTmp,8);    dbGoTop()
      While !Eof()
        If Estado != "*"
          dbSkip();    Loop
        EndIf

        * -------------------- Cancelar Comision Almusa -------------------- *
        If fSgcTip == "A"
          cKey = SerNum + ConIte
          dbSelect(M_CONOCIMIENTO,1)
          If DbSeek(cKey) .And. Recordlock()
            Repl SgcNum With fSgcNum, Imgflg With Flag(Imgflg,.F.)
            dbCommit();    dbUnlock()
          EndIf
          dbSelect(cFiletmp)
          fSerNum=SerNum;    fConIte=ConIte  // Cancela contenedores ligados
          dbSelect(dFiletmp,2);    dbSeek(fSerNum+fConIte)
          While SerNum=fSerNum .And. ConIte=fConIte .And. !Eof()
            fConTrt=ConTrt;    fCntIte=CntIte;    fCntNum=CntNum
            dbSelect(M_CONTENEDOR,1);  dbSeek(fSerNum+fConIte+fConTrt+fCntIte)
            If RecordLock()
              Repla CntFca With "S", Imgflg With Flag(Imgflg,.F.)
              dbCommit();    dbUnlock()
            Endif
            dbSeek(fSerNum)
            While SerNum=fSerNum .And. !Eof()
              If CntNum=fCntNum .And. Empty(CntFca) .And. RecordLock()
                 Replace CntFca With "L", Imgflg With Flag(Imgflg,.F.)
                 dbCommit();    dbUnlock()
              Endif
              dbSkip()
            Enddo
            Select(dFiletmp)
            dbSkip()
          Enddo

        * ------------------- Cancelar Comision Terceros ------------------- *
        ElseIf fSgcTip == "T"    && Terceros
          cKey:= "F"+VolNum;    cKey2:= FacNum
          cKey3:= If(Empty(Comcod),".T.","Comcod == '"+Comcod+"'")
          DbSelect(M_ORDEN_TRAB, 2)
          DbSeek(cKey)
          While OrdSit+VolNum == cKey .and. !Eof()
          *-If OrdSrv == "X" .And. Empty(SgcNum) .And. FacNum == cKey2 .And. Recordlock()
            If OrdSrv == "X" .And. Empty(SgcNum) .And. FacNum == cKey2 .and. &cKey3 .And. Recordlock()
               Repl SgcNum With fSgcNum, Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
            DbSkip()
          End

        * ------------------- Descarga de ENAPU ------------------- *
        ElseIf fSgcTip == "D"    && Descarga ENAPU
          t20+=Conc20;    t40+=Conc40;    tSto+=ConSto;    tVei+=ConVei
          cKey:= fSernum + ConIte
          dbSelect(M_CONOCIMIENTO,1)
          If dbSeek(cKey) .And. Recordlock()
             Replace SgcDes With fSgcNum, Imgflg With Flag(Imgflg,.F.)
             dbCommit();    dbUnlock()
          EndIf
        EndIf

        dbSelect(cFiletmp);    dbDelete()
        dbSkip()
      End

      * Generando el Pago
      DbSelect(M_CHEQUES)
      If Recordadd()
         fSgcDes:= fSgcde1+fSgcde2+fSgcde3
         Repl SgcNum With fSgcNum, SgcTip With fSgcTip
         Repl SgcRuc With fSgcRuc, Sgcigv With fSgcigv
         Repl SgcDes With fSgcDes
         Repl SgcCon With fSgcCon, SgcImp With fSgcImp
         Repl SgcFre With Date(),  Imgflg With Flag(Imgflg)
         Repl SgcHre With Left(Time(),5)
         If fSgcTip == "D"
            Repl SgcImp2 With fSgcImp2
            Repl SgcRef With ( Alltrim(Str(t20))+";"+Alltrim(Str(eC20))+;
                          ";"+ Alltrim(Str(t40))+";"+ Alltrim(Str(eC40))+;
                          ";"+ Alltrim(Str(tSto))+";"+ Alltrim(Str(eSto))+;
                          ";"+ Alltrim(Str(tVei))+";"+ Alltrim(Str(eVei)))
         EndIf
         DbCommit(); DbUnlock()
      EndIf

      PrintSGC(fSgcnum)

    EndIf
  EndIf
  Select(nArea)
  Window() ; ShowTecla()

Return(lGraba)


*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Imprime1H(fSgcNum, lMode)
  Local nArea:= Select(),   cFiletxt:=Filetmp(),  nItem:=1, lTope:=41, nPag:= 0, nLon:= 160, cFilePDF
  Priva fTot20, fTot40, fTotTN
  aTitulos := {"Contenedor(es) '20","Contenedor(es) '40","Mercaderia Rodante","Mercaderia Suelta","Ajuste Dif.Peso"}

  DbSelect(M_CHEQUES,1);  dbSeek(fSgcNum)
  Print_On(cFiletxt)

  jSgcIgv:= SgcIgv; jSgcfre:= Sgcfre; jSgchre:= Sgchre
  jSgcImp:= nRound( If(jSgcIgv == 'N',SgcImp,if(jSgcIgv == 'S',SgcImp*0.92,SgcImp) * IGV),9,2 )
  jSgcruc:= Sgcruc; jSgcdes:= Sgcdes; jSgccon:= Sgccon

  cTotal := Upper( Alltrim( NumToChar( Int(jSgcImp) ) ) ) + " y " + ;
            Right(Str(jSgcImp,9,2), 2) + "/100 " + iif( fSgcTip$"TD","U.S. DOLAR","NUEVOS SOLES")
  Trans(jSgcImp,"999,999.99")

  CabImpH1(++nPag,lMode)

  // -- Detalle del Cargo
  If SgcTip == 'A'          && Almusa
    ? "Referencia    : Item   Servicio  Volante  Factura  20 40  Toneladas Importe "
    dbSelect(M_CONOCIMIENTO,4);   dbSeek(fSgcNum)
    _ConCom:= " "
    While SgcNum == fSgcNum .And. !Eof()
      If nItem > lTope .and. fSendto == "2"
         ? Repl('-', nLon)
         ? PadC("***** Continua *****",nLon)
         Eject; CabImpH1(++nPag,lMode); lTope+= 44
         ? "Referencia    : Item   Servicio  Volante  Factura  20 40  Toneladas Importe "
      EndIf
      If _ConCom <> ConCom
        ca20:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" 20", 'TseImp')
        ca40:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" 40", 'TseImp')
        caTN:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" MS", 'TseImp')
        _ConCom:= ConCom
      Endif
      Key1:= SerNum+ConIte
      dbSelect(M_TARJAS,1);    dbSeek(Key1)
      n20:=0;    n40:=0;    nTN:=0
      While Sernum+ConIte == Key1 .And. !Eof()
        If TarClb == "CTN"
          Key2:= Sernum+Conite+Contrt+MerIte
          dbSelect(M_CONTENEDOR,1);    dbSeek(Key2)
          If CntFca == "S"
             If(CntTam == "20",n20++, n40++)
          EndIf
          Select(M_TARJAS)
        Else
          nTN+= (TarPes/1000)
        Endif
        dbSkip()
      End
      Select(M_CONOCIMIENTO)
      fOrdImp:= (n20*ca20)+(n40*ca40)+(nTN*caTN)
      fVolNum:= Daritem(M_TRATOS,1,SerNum+ConIte,'VolNum')
      fFacNum:= Daritem(M_FACTURAS,1,fVolNum,'FacNum')
      ? Space(17)+ Tran(nItem++,"99")+"   "+Sernum+"-"+Padl(Val(ConIte),3,'0')+" "+fVolNum+" "+ fFacNum +" "+Tran(n20,"99")+" "+Tran(n40,"99")+" "+Trans(nTN,"9,999.999")+ " "+Tran(fOrdImp,"99,999.99")+ If(jSgcIgv!='N',' ('+AllTrim(Trans(nRound( if(jSgcIgv=='S',fOrdImp*0.92,fOrdImp)*IGV ,9,2),"9,999,999.99"))+')' ,'')
      dbSkip()
    End

  ElseIf SgcTip == "T"           && Terceros
  *-? "Referencia    : Item   Servicio  Volante   Factura    Emision  Importe "
    ? " Item Serv-Item Conocimiento Hijo         Consignatario                            Volante    Factura    Emision   Importe"

    DbSelect(M_ORDEN_TRAB, 5)
    DbSeek("X"+fSgcNum)
    While OrdSrv+SgcNum == "X"+fSgcNum .And. !Eof()
      If nItem > lTope .and. fSendto == "2"
         ? Repl('-', nLon)
         ? PadC("***** Continua *****",nLon)
         Eject; CabImpH1(++nPag,lMode); lTope+= 44
       *-? "Referencia    : Item   Servicio  Volante   Factura    Emision  Importe "
         ? " Item Serv-Item Conocimiento Hijo         Consignatario                            Volante    Factura    Emision   Importe"
      EndIf

      fVolNum:= VolNum; fFacnum:= Facnum; fOrdImp:= 0; fComcod:= Comcod
      cKey   := Daritem(M_FACTURAS,2,fFacnum,"Sernum+Conite")
      fFacTcv:= (M_FACTURAS)->Tcavve
      oFacfre:= (M_FACTURAS)->Facfre

      While OrdSrv+SgcNum+FacNum+Comcod == "X"+fSgcNum+fFacNum+fComcod .And. !Eof()
         fOrdImp+= If(Ordmnd == "D",Ordimp,nRound(Ordimp/fFacTcv,9,2)) // 03/03/09
         dbSkip()
      End

      fTrfcod:= Daritem(M_CONOCIMIENTO,1,cKey,'Trfcod')
      If Empty(fComcod)
         fComCod:= (M_CONOCIMIENTO)->Comcod
      EndIf
      lServInt:= Existe(T_TARIFA_SERV,1,"1ST"+fTrfcod)

      nDctoCom:= PORDESCOM; lPorDesVar:= .F.                                               // 16/06/23
      If ( uPos:= Ascan( PORDESVAR, {|aVal| aVal[1] == fComCod}) ) > 0   // 16/06/23
         lPorDesVar:= .T.
         nDctoCom+= PORDESVAR[uPos][2]                                   // 16/06/23
      EndIf                                                              // 16/06/23
      fOrdImp*= If( (fComCod $ EXCDESCOM) .Or. (lServInt .and. !lPorDesVar), 1, ((100-nDctoCom)/100) )       // 14/08/24

      oDocser:= oIDFE:= ""
      FmtSerie(T_DOCUMENTOS,"M",@oDocser,@oIDFE)

    *-? Space(17) +Tran(nItem++,"99")+"   " +cKey + " " +fVolNum+ " " +oIDFE+oDocser+"-"+SubS(fFacNum,2)+" "+Dtoc(oFacfre)+" "+Tran(fOrdImp,"99,999.99")+ If(jSgcIgv!='N',' ('+AllTrim(Trans(nRound( if(jSgcIgv=='S',fOrdImp*0.92,fOrdImp)*IGV,9,2 ),"9,999,999.99"))+')' ,'')
      ? " "+Tran(nItem++,"9999")+" "+cKey+" "+(M_CONOCIMIENTO)->ConHjo+" "+Left((M_CONOCIMIENTO)->Concon,40)+" "+fVolNum+ " " +oIDFE+oDocser+"-"+SubS(fFacNum,2)+" "+Dtoc(oFacfre)+" "+Tran(fOrdImp,"99,999.99")+ If(jSgcIgv!='N',' ('+AllTrim(Trans(nRound( if(jSgcIgv=='S',fOrdImp*0.92,fOrdImp)*IGV,9,2 ),"9,999,999.99"))+')' ,'')

    End

  ElseIf SgcTip == "D"           && Descarga
    n:= SgcImp-SgcImp2
    fSgcRef:= SgcRef
    ? "Referencia    :"
    For i:= 1 To 4
      nBul=Val(Extrae(@fSgcRef, ";"))
      nTar=Val(Extrae(@fSgcRef, ";"))
      If !Empty(nBul)
         ? Space(16)+ Trans(nBul,"999,999.99")+ " "+ Padl(aTitulos[i],18)+ Trans(nBul*nTar,"999,999.99")
      EndIf
    Next
    ? Space(27) + Padl(aTitulos[5],18)+ Trans(n, "999,999.99")

  Endif
*-lTope := iIf( nItem>14, 47, 15)

  If fSendto == "2"
     For i:= nItem To lTope;  ?;  Next
     ? Space(10)+Repli("-",25)+Space(10)+Repli("-",25)
     ? Space(18)+"Requerido"+Space(24)+"Autorizado"
     Eject
  EndIf

  Print_Off()

  If fSendto <> "2"
     cFilePDF:= Filetmp2('txt',PATH_XLS)
     cFilePDF:= if((M_CHEQUES)->SgcTip == "T","w"+SubS(cFilePDF,2),cFilePDF)
     FileCopy(cFileTxt,PATH_XLS+cFilePDF)
     uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
     FClose(uF)
  Else
     ViewFile(cFileTxt,nLon+20,5,1,22,78)
  EndIf

  Ferase( cFileTxt );  SetLastKey(0)
  Select(M_CHEQUES)

  Select(nArea)

Return

Function chkSgcNum()
  fSgcNum = Padl(Val(fSgcNum),6,'0')
Return Existe(M_CHEQUES,1,fSgcNum)


Function Extrae(cCadena,cChar)
  nPos = At(cChar,cCadena)
  If nPos=0
    cTmp = cCadena
    cCadena = ""
  Else
    cTmp = SubStr(cCadena,1,nPos-1)
    cCadena = SubStr(cCadena,nPos+1)
  EndIf
Return cTmp


Function ChkSer1H(nInd,cBusca)
  If Empty(fSernum)
     fSernum := DarItem(M_SERVICIO,nInd,cBusca,"Padl(Val(Sernum),6,'0')")
     fSernav2:= DarItem(TAB_GENERAL,1,'03'+(M_SERVICIO)->Sernav, 'Left(Grlids,20)')
     @08,48 Say fSernav2
  EndIf
Return Existe(M_SERVICIO,nInd,cBusca)


Procedure Print1HA
  Local nRec:=Recno(),   cLst:=Filetmp(),    nLin:=0,    nPag:=1

  Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
  Print_On(cLst)
  DbGoTop()
  While !eof()
    If nLin == 0
       If fSendto == "2"
          ? "ALMUSA - DEPOSITO TEMPORAL         " + Space(28) + "PAGINA: " + PadL(nPag,8)
          ? PadC(cTitle,79)
          ? Space(63) + "FECHA : " + Dtoc(Date())
          ? Replicate("-",79);    ? cHead;    ? Replicate("-",79);    nLin=6
       Else
          ? DS_EMPRESA
          ? cTitle
          ? cHead_x
       Endif
    EndIf
    ?  If(fSendto == "2",&cLine,&cLine_x)

    nLin++
    If nLin == 58 .and. fSendto == "2"
       ? Replicate("-",79);     Eject;    nLin=0;    nPag++
    Endif
    dbskip()
  End

  If fSendto == "2"
     ? Replicate("-",79)
     ? Padl("Total US$ ",62)+Trans(Tg,"9,999,999.99")
     Eject
  Else
     ? "Total US$;;;;;;;"+Trans(Tg,"9,999,999.99")
  EndIf
  dbGoto(nRec)

  Print_Off(); Mensaje()
  If fSendto == "1"
     CreaXls(PATH_XLS,cLst,200)
  Else
     ViewFile(cLst,100,5,1,22,78)
  EndIf
  Ferase( cLst ); SetLastKey(0)
Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Print1HB
  Local nArea:=Select(),   cLst:=Filetmp(),    nLin:=56,    nPag:=1
  Local cKey,    cFiltro

  cFiltro=DarItem(T_FILTROS,1,'01','FLTVAL')
  Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
  Print_On(cLst)
  dbSelect(M_CONOCIMIENTO,5);    dbGoTop()

  While Empty(SgcDes) .And. !Eof()
    if DarItem(M_SERVICIOS,1,SerNum, 'SerNav') $ cFiltro
      cKey = SerNum
      While Sernum=cKey .And. !Eof()
        dbSkip()
      End
      Loop
    endif
    if nLin=56
      if nPag != 1
        ? repli("-",70);   Eject
      endif
      ? Padr(Upper(DS_EMPRESA),30) + Space(24) + "PAGINA: " + PadL(nPag++,8)
      ? PadC("Descargas Pendientes de Pago",70)
      ? Space(54) + "FECHA : " + Dtoc(Date())
      ? repli("-",70)
      ? "Servicio Llegada       Nave            Manifiesto Bl Fa"
      ? repli("-",70)
      nLin = 5
      *-----------------------------------------------------------------------
      *01234567890123456789012345678901234567890123456789012345678901234567890
      *Servicio Llegada       Nave            Manifiesto Bl Fa
      * 999999  99/99/99 xxxxxxxxx.xxxxxxxxx.  99999999  99 99
    endif
    cKey := SerNum; nPen:= 0; nAnu:=0
    While Empty(SgcDes) .And. SerNum=cKey .And. !Eof()
      iif (ConSit="A", nAnu++, nPen++)
      dbSkip()
    End
    If nPen <> 0
      fSerNum:= DarItem(M_SERVICIOS,1,cKey, 'SerNum')
      fSerNav:= (M_SERVICIOS)->SerNav
      fSerFlg:= (M_SERVICIOS)->SerFlg
      fSerNma:= (M_SERVICIOS)->SerNma
      fSerCrr:= (M_SERVICIOS)->SerCrr
      ? " " + fSerNum + "  " + dtoc(fSerFlg) + " " + DarItem(TAB_GENERAL,1,'03'+fSernav, 'Left(Grlids,20)') + "  " + fSerNma + " " + Trans(fSerCrr-nAnu,'99') + " " + Trans(fSerCrr-nPen-nAnu,'99')
      nLin++
    EndIf
    cKey = SerNum
  End
  ? Replicate("-",76)
  Eject
  Select(nArea)
  Print_Off(); Mensaje()
  ViewFile(cLst, 90,5,1,22,78)
  Ferase( cLst );  SetLastKey(0)
Return(.T.)


Function chkIGV()
  r=row()
  c=col()
  a:= nRound( If(fSgcIgv == 'N',fSgcImp,if(fSgcIgv == 'S',fSgcImp*0.92,fSgcImp) * IGV),9,2 )
  @16,42 Say  a Pict "@R Total = 99,999.99"
  setpos(r,c)
Return(.T.)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Lista(lNoComi)
   Local Getlist:= {}, cSetCursor:= SetCursor()
   Local nSele:= Select(), nIndi:= IndexOrd()
   Local nGoto:= Recno(), lWhile:= .T., cTitle
   Local bSetF4:= SetKey(F4,NIL), nGoTDD:= (DICC_DATOS)->(Recno())

   bSetF6 := SetKey(F6,NIL); bSetF7:= SetKey(F7,NIL)
   lNoComi:= If(lNoComi == NIL,.T.,lNoComi)

   Window(11,19,18,60," SGC "+If(lNoComi,"Generadas","Comisionistas")+" ")
   Showtecla({"Esc"},{"Salir"})
   _Fecini:= _Fecfin:= Date(); fSendto:= "2"; ffSgctip:= If(lNoComi," ","T")
   While lWhile
      @13,21 Say "Enviar a ¯" Get fSendto In Sendto Show 15
      @14,21 Say "Tipo     ¯" Get ffSgctip In Sgctip Show 15 When lNoComi
      @15,21 Say "R.U.C    ¯" Get _Sgcruc In Sgcruc Show 15 Valid Existe(T_SGCRUC,1,_Sgcruc) .Or. Empty(_Sgcruc)
      @16,21 Say "Del      ¯" Get _Fecini Pict "@D" Valid !Empty(_Fecini)
      @16,45 Say "Al  ¯" Get _Fecfin Pict "@D" Valid _Fecfin >= _Fecini .Or. Lastkey() == ARROW_UPP
      SetCursor(ON); Read; SetCursor(cSetCursor)
      If Lastkey() # ESC
         cChr:= If(fSendto == "2"," ",";")
         ViewLista(lNoComi)
      Else
         lWhile:= .F.
      EndIf
   End
   Window(); Showtecla()
   DbSelect(nSele,nIndi)
   DbGoto(nGoto)
   SetKey(F6,bSetF6); SetKey(F7,bSetF7)
   SetKey(F4,bSetF4)
   (DICC_DATOS)->(DbGoto(nGoTDD))

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure ViewLista(lNoComi)
   Local cFiletxt:= Filetmp(), nTotal, nLine:= 1, nPage:= 0
   Local cCondi:= "Sgctip == ffSgctip"+If(!Empty(_Sgcruc)," .and. Sgcruc == _Sgcruc","")
   Local nSumaTotal:= 0
   Priva nMontoS:= 0, nMontoD:= 0

   DbSelect(M_CHEQUES,2)
   DbSeek(Dtos(_Fecini),.T.)
   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
   Print_On(cFiletxt)
   CabLista(++nPage,lNoComi)
   While Dtos(Sgcfre) <= Dtos(_Fecfin) .and. !eof()
      If &cCondi
         If lNoComi
            nTotal:= nRound(If(Sgcigv == 'N',Sgcimp,if(Sgcigv == 'S',Sgcimp*0.92,Sgcimp)*IGV),9,2)
            nSumaTotal+= nTotal

            If fSendto <> "2"
               ? Dtoc(Sgcfre)+" - "+Sgchre+cChr+Sgcnum+cChr+Sgcruc+cChr+Left(Sgcdes,60)+cChr+If(fSendto == "2"," ","")+Sgccon+cChr+If(fSendto == "2"," ","")+Tran(nTotal,'@R 999,999.99')
            Else
               ? " "+Dtoc(Sgcfre)+" - "+Sgchre+cChr+Sgcnum+cChr+Sgcruc+cChr+Left(Sgcdes,40)+cChr+If(fSendto == "2"," ","")+Sgccon+cChr+If(fSendto == "2"," ","")+Tran(nTotal,'@R 999,999.99')
            EndIf

         Else
            ViewComi(Sgcnum)
         EndIf
      EndIf
      DbSkip()
   End

   If lNoComi
      If fSendto == "2"
         ? Repl('-', nLon+8)
         ? Spac(141)+Tran(nSumaTotal,'@R 999,999.99')
      Else
         ? ";;;;;"+Tran(nSumaTotal,'@R 999,999.99')
      EndIf
   Else
      If fSendto == "2"
         ? Repl('-', nLon+71)
      EndIf
      ? "TOTAL US$"+cChr+Tran(nMontoD,'@R 999,999.99')
      ? "TOTAL S/ "+cChr+Tran(nMontoS,'@R 999,999.99')
   EndIf

   Print_Off(); Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLon+140)
   Else
      ViewFile(cFileTxt,nLon+140,05,01,22,78,.F.,.T.)
   EndIf

   Ferase(cFiletxt)
Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CabLista(nPage,lNoComi)

   If fSendto == "2"
      ? Upper(DS_EMPRESA)
      ? "SOLICITUDES "+If(lNoComi,"GENERADAS","COMISIONISTAS")
      ? Shortdate(_Fecini)+" al "+Shortdate(_Fecfin)
      If lNoComi
         ? "TIPO: "+DarItem(TAB_GENERAL,1,"44"+fSgcTip,"Upper(Grlids)")
      EndIf
      ? "RUC: "+_Sgcruc+" - "+DarItem(T_SGCRUC,1,_Sgcruc,"Sgcnom")

      If lNoComi
         ? "+----------------+------+-----------+-----------------------------------------+------------------------------------------------------------+-----------+"
         ? "|  Fecha y Hora  |Solic.|    RUC    |               Descripcion               |                           Concepto                         |Importe US$|"
         ? "+----------------+------+-----------+-----------------------------------------+------------------------------------------------------------+-----------+"
      Else
         ? "+------+----------------+--------------------+--------+-------------------------+--------------------+------------+-+------------+--------------------+--------------------+--------------------+---+---+-----------+"
         ? "| SGC  |     Fecha      |    Comisionista    |Volante |         BL Hijo         |   Consignatario    |Factura ALM |M|  Importe   |    Descripcion     |     Proveedor      |   Observaciones    |C20|C40|Ton        |"
         ? "+------+----------------+--------------------+--------+-------------------------+--------------------+------------+-+------------+--------------------+--------------------+--------------------+---+---+-----------+"
      EndIf
   Else
      ? Upper(DS_EMPRESA)
      ? "SOLICITUDES "+If(lNoComi,"GENERADAS","COMISIONISTAS")
      ? Shortdate(_Fecini)+";al;"+Shortdate(_Fecfin)
      If lNoComi
         ? "TIPO:;"+DarItem(TAB_GENERAL,1,"44"+fSgcTip,"Upper(Grlids)")
      EndIf
      ? "RUC:;"+_Sgcruc+" - "+DarItem(T_SGCRUC,1,_Sgcruc,"Sgcnom")

      If lNoComi
         ? "Fecha y Hora;Solic.;RUC;Descripcion;Concepto;Importe US$"
      Else
         ? "SGC;Fecha;Comisionista;Volante;BL Hijo;Consignatario;Factura ALM;M;Importe;Descripcion;Proveedor;Observaciones;C20;C40;Ton"
      EndIf
   EndIf

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure GenRuc()
   Local Getlist:= {}, nSele:= Sele(), nCursor:= SetCursor()
   Local fSgcnom:= Spac(35), lReturn:= Existe(T_SGCRUC,1,fSgcruc)

   If !lReturn
      Select(T_SGCRUC)
      Window(12,15,17,63," A¤adir RUC ")
      Showtecla({"Esc"},{"Salir"})
      @14,17 Say "R.U.C    ¯" Get fSgcruc In Sgcruc When .F.
      @15,17 Say "Descripc ¯" Get fSgcnom In Sgcdes
      SetCursor(ON); Read; SetCursor(nCursor)
      If Lastkey() <> ESC .and. RecordAdd()
         Repl Sgcruc with fSgcruc
         Repl Sgcnom With fSgcnom
         Repl Imgflg with Flag(Imgflg)
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
      Window(); Showtecla()
      Sele(nSele)
   EndIf

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure ViewDes()
Return(DarItem(T_SGCRUC,1,Sgcruc,'Left(Sgcnom,20)'))

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure FindOrden()
   Local cText:= Spac(18)  , lReturn:= .T.
   Local uSele:= Sele(), uIndi:= IndexOrd(), uGoto:= Recno()
   Local aAlias:= {"Servicio","Volante","Factura"}
   Local aCampo:= {"Sernum","Volnum","Facnum"}

   uClave:= Creatabla(aAlias)
   If uClave > 0
      ShowTecla({"Esc"}, {"Salir"})
      Window(19,50,22,77, " Buscar ")
      @20,52 Say "Clave     ¯ "+aCampo[uClave]
      @21,52 Say "Expresion ¯" Get cText Pict "@!S10"
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         Select(cFiletmp)
         DbGotop()
         While !eof()
            If (uNum:= at(allTrim(cText),&(aCampo[uClave]))) > 0
               Exit
            EndIf
            DbSkip()
         End
         If !(uNum > 0)
            Error(aAlias[uClave]+" no existe, verifique"); lReturn:= .F.
         Else
            uGoto:= Recno()
         EndIf
         DbSelect(uSele,uIndi)
         DbGoto(uGoto)
      EndIf
      Showtecla()
      Window()
   EndIf

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Reordena()
   Local nGoto:= Recno(), nOrd

   nOrd:= If(IndexOrd()+1 > nNumInd,1,IndexOrd()+1)
   DbSetOrder(nOrd)
   DbGotop()
   DbGoto(nGoto)

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CabImpH1(nPag,lMode)

  ? "ALMACENES MUNDO S.A." + Padl("Callao, "+ Fecha(jSgcfre),60)+" PG: "+Str(nPag,2)
  ? If(lMode,"",Padl("<< C O P I A >>",80))
  ? Padl("Hora : "+jSgchre,80," ")
  ? Padc("SOLICITUD DE GIRO DE CHEQUE " + fSgcNum,80)
  ? Padc("==================================",80)
  ?
  ? Space(52) + "+" + Repli("-",26) + "+"
  ? Padr("Sivase girar el siguiente Cheque",53) + "| Importe:  " + iif( fSgcTip$"TD","US$","S/.") +  Trans(jSgcImp,"999,999.99") + " |"
  ? Space(52) + "+" + Repli("-",26) + "+"
  ? "A la Orden de : " + DarItem(T_SGCRUC,1,jSgcruc,'Sgcnom')
  ? "Importe       : " + AllTrim(Trans(jSgcImp,"999,999.99")) + " (" + cTotal + ")"
  ? "Por Concepto  : " + SubS(jSgcdes, 1,35)
  ? "              : " + SubS(jSgcdes,36,35)
  ? "              : " + SubS(jSgcdes,71)
  ? Spac(16)+jSgccon

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure PrintSGC(mSgcnum)
   Local lMode:= Empty(mSgcnum)

   fSgcNum := mSgcnum; fSendto:= "2"
   ShowTecla({"Esc"}, {"Salir"})
   Window(11,25,16,56, " Impresion de SGC ")
   @13,27 Say "Enviar a ¯" Get fSendto In Sendt2 Show 15
   @14,27 Say "Numero   ¯" Get fSgcNum In SgcNum ;
          View SgcNum+" "+ViewDes()+" "+Left(SgcDes,20)+" "+Tran(SgcImp,"999,999.99") Ret SgcNum When lMode Valid chkSgcNum()
   SetCursor(ON);    Read;    SetCursor(OFF)
   If Lastkey() != ESC
      Imprime1H(fSgcNum,!lMode)
   EndIf
   Window()  ;  ShowTecla()

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure ViewComi(fSgcNum)

  jSgcIgv:= SgcIgv; jSgcfre:= Sgcfre; jSgchre:= Sgchre
  jSgcImp:= nRound( If(jSgcIgv == 'N',SgcImp,if(jSgcIgv == 'S',SgcImp*0.92,SgcImp) * IGV),9,2 )
  jSgcruc:= Sgcruc; jSgcdes:= Sgcdes; jSgccon:= Sgccon
  jSgcmnd:= If(SgcTip $ "TD","D","S")

  If SgcTip == 'A'          && Almusa
     DbSelect(M_CONOCIMIENTO,4)
     DbSeek(fSgcNum)
     _ConCom:= " "
     While SgcNum == fSgcNum .And. !eof()
        If _ConCom <> ConCom
           ca20:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" 20", 'TseImp')
           ca40:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" 40", 'TseImp')
           caTN:= Daritem(T_TARIFA_SERV,1,"C"+ ConCom +" MS", 'TseImp')
          _ConCom:= ConCom
        Endif
        Key1:= SerNum+ConIte
        DbSelect(M_TARJAS,1)
        DbSeek(Key1)
        n20:= 0; n40:= 0; nTN:= 0
        While Sernum+ConIte == Key1 .and. !eof()
           If TarClb == "CTN"
              Key2:= Sernum+Conite+Contrt+MerIte
              DbSelect(M_CONTENEDOR,1)
              DbSeek(Key2)
              If CntFca == "S"
                 If(CntTam == "20",n20++, n40++)
              EndIf
              Select(M_TARJAS)
           Else
              nTN+= (TarPes/1000)
           Endif
           DbSkip()
        End
        Select(M_CONOCIMIENTO)
        fConhjo := allTrim(Conhjo)
        fConcon := allTrim(Concon)
        fOrdImp := (n20*ca20)+(n40*ca40)+(nTN*caTN)
        fVolNum := Daritem(M_TRATOS,1,SerNum+ConIte,'VolNum')
        fFacNum := Daritem(M_FACTURAS,1,fVolNum,'FacNum')
        ffFactip:= Left(fFacnum,1)

        cDocser := ""; cIDFE:= ""
        ffDoccod:= If(ffFactip == "J","M",;
                   If(ffFactip == "0","4",;
                   If(ffFactip == "9","D",ffFactip)))

        FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)
        ffFacnum:= cIDFE+cDocser+"-"+SubS(fFacnum,2)
        fOrdimp := If(jSgcIgv <> "N",nRound(If(jSgcIgv == "S",fOrdimp*0.92,fOrdimp)*IGV ,9,2),fOrdimp)

        If fSendto <> "2"
           ?  fSgcnum+";"+Dtoc(jSgcfre)+" - "+jSgchre+";"+allTrim(jSgccon)+";"+fVolnum+";"+fConhjo+";"+fConcon+";"+ffFacnum+";"+jSgcmnd+";"+Tran(fOrdimp,'@R 9,999,999.99')+";"
           ?? allTrim(jSgcdes)+";"+allTrim(DarItem(T_SGCRUC,1,jSgcruc,'Sgcnom'))+";;"+Tran(n20,"@R 999")+";"+Tran(n40,"@R 999")+";"+Trans(nTN,"@R 999,999.999")
        Else
           ?  " "+fSgcnum+" "+Dtoc(jSgcfre)+" - "+jSgchre+";"+PadR(jSgccon,20)+" "+fVolnum+" "+PadR(fConhjo,25)+" "+PadR(fConcon,20)+" "+ffFacnum+" "+jSgcmnd+" "+Tran(fOrdimp,'@R 9,999,999.99')+" "
           ?? PadR(jSgcdes,20)+" "+PadR(DarItem(T_SGCRUC,1,jSgcruc,'Sgcnom'),20)+Spac(22)+Tran(n20,"@R 999")+" "+Tran(n40,"@R 999")+" "+Trans(nTN,"@R 999,999.999")
        EndIf

        cMonto := "nMonto"+jSgcmnd
        &cMonto+= fOrdimp

        DbSkip()
     End

  ElseIf SgcTip == "T"           && Terceros

     DbSelect(M_ORDEN_TRAB, 5)
     DbSeek("X"+fSgcNum)
     While OrdSrv+SgcNum == "X"+fSgcNum .And. !Eof()
        cKey    := Daritem(M_FACTURAS,2,FacNum,"SerNum+ConIte")
        fVolNum := VolNum; fFacNum:= FacNum; fOrdImp:= 0; fComcod:= Comcod
        fFacTcv := (M_FACTURAS)->Tcavve

        ffFactip:= Left(fFacnum,1)
        cDocser := ""; cIDFE:= ""
        ffDoccod:= If(ffFactip == "J","M",;
                   If(ffFactip == "0","4",;
                   If(ffFactip == "9","D",ffFactip)))

        FmtSerie(T_DOCUMENTOS,ffDoccod,@cDocser,@cIDFE)
        ffFacnum:= cIDFE+cDocser+"-"+SubS(fFacnum,2)

        While OrdSrv+SgcNum+FacNum+Comcod == "X"+fSgcNum+fFacNum+fComcod .And. !Eof()
           fOrdImp+= If(Ordmnd == "D",Ordimp,nRound(Ordimp/fFacTcv,9,2)) // 03/03/09
           dbSkip()
        End
        If Empty(fComcod)
           fComCod:= Daritem(M_CONOCIMIENTO,1,cKey,'ComCod')
        EndIf
        fTrfcod:= (M_CONOCIMIENTO)->Trfcod
        fConhjo:= allTrim((M_CONOCIMIENTO)->Conhjo)
        fConcon:= allTrim((M_CONOCIMIENTO)->Concon)
        lServInt:= Existe(T_TARIFA_SERV,1,"1ST"+fTrfcod)

        nDctoCom:= PORDESCOM; lPorDesVar:= .F.                                                // 16/06/23
        If ( uPos:= Ascan( PORDESVAR, {|aVal| aVal[1] == fComCod}) ) > 0    // 16/06/23
           lPorDesVar:= .T.
           nDctoCom+= PORDESVAR[uPos][2]                                    // 16/06/23
        EndIf                                                               // 16/06/23
        fOrdImp*= If( (fComCod $ EXCDESCOM) .Or. (lServInt .and. !lPorDesVar), 1, ((100-nDctoCom)/100) )        // 14/08/24

        fOrdimp:= If(jSgcIgv <> "N",nRound(If(jSgcIgv == "S",fOrdimp*0.92,fOrdimp)*IGV ,9,2),fOrdimp)

        If fSendto <> "2"
           ?  fSgcnum+";"+Dtoc(jSgcfre)+" - "+jSgchre+";"+allTrim(jSgccon)+";"+fVolnum+";"+fConhjo+";"+fConcon+";"+ffFacnum+";"+jSgcmnd+";"+Tran(fOrdimp,'@R 9,999,999.99')+";"
           ?? allTrim(jSgcdes)+";"+allTrim(DarItem(T_SGCRUC,1,jSgcruc,'Sgcnom'))+";;"+Tran(0,"@R 999")+";"+Tran(0,"@R 999")+";"+Trans(0,"@R 999,999.999")
        Else
           ?  " "+fSgcnum+" "+Dtoc(jSgcfre)+" - "+jSgchre+" "+PadR(jSgccon,20)+" "+fVolnum+" "+PadR(fConhjo,25)+" "+PadR(fConcon,20)+" "+ffFacnum+" "+jSgcmnd+" "+Tran(fOrdimp,'@R 9,999,999.99')+" "
           ?? PadR(jSgcdes,20)+" "+PadR(DarItem(T_SGCRUC,1,jSgcruc,'Sgcnom'),20)+Spac(22)+Tran(0,"@R 999")+" "+Tran(0,"@R 999")+" "+Trans(0,"@R 999,999.999")
        EndIf

        cMonto := "nMonto"+jSgcmnd
        &cMonto+= fOrdimp

     End

  Endif
  Select(M_CHEQUES)

Return
