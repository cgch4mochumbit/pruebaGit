*----------------------------------------------------------------------------*
*- SISTEMA     : TAL                                                        -*
*- UBICACION   : Otros                                                      -*
*- PROGRAMA    : Ta61.PRG                                                   -*
*- DESCRIPCION : Control de Contenedores por L¡nea.                         -*
*- AUTOR(ES)   : Carlos Chamochumbi Tejada.                                 -*
*- DURACION    : Del 03/03/98 al 03/03/98                                   -*
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta61()
  Local lContinue:= .T.
  Priva fCntnum, fCnttam, fCnttpo, fCntflv, fCntint, fCntsta
  Priva fCntfec, fCntfec, fCntnav, fServje, fSerflg, fSernum
  Priva fConlin, fReptip, fTipord, fFecini:= fFecfin:= Date()
  Priva cKey:= "Cntmvt+SubS(Cntnum,1,4)+Dtos(Cntfec)", cKey1:= ""
  Priva aFields:= aTitles:= aFiles:= aStruc:= aFiltro:= aFilter:= aHeads:= {}
  Priva fFile:= Filetmp('Dbf')
  Priva fNtx:= Left(fFile,8)+".Ntx", cFiltro, cFiltro1

  aHeads := {"SALDO ACTUAL DE CNT's EN DEPOSITO",;
             "SALDO ACTUAL DE CNT's EN IMPORTACION",;
             "CNT's NO DEVUELTOS A DEPOSITO",;
             "CNT's DISPONIBLES EN DEPOSITO",;
             "MOVIMIENTO DIARIO DE CNT's - IMPORTACION"}

  aFiltro:= {{1,2,3,7,5,6,8,11}, {1,2,3,7,8,11}, {1,2,3,7,8,11},;
             {1,2,3,7,5,6,4,8,11}, {1,2,3,7,8,9,10,11}}

  aFilter:= {{1,2,3,12,5,6,8,11}, {1,2,3,12,8,11}, {1,2,3,13,8,11},;
             {1,2,3,12,5,6,4,8,11}, {1,2,3,7,8,9,10,11}}

  aFields:= {"Tran(Cntnum,'@R !!!! 999999-9')", "PadC(Cnttam,4)",;
             "PadC(Cnttpo,4)", "Dtoc(Cntflv)", "PadC(Cntint,11)", "PadC(AllTrim(Cntsta),6)",;
             "Dtoc(Cntfec)", "Cntnav", "Servje", "Dtoc(Serflg)", "PadC(Sernum,8)", "Str(nConta,3)"}

  aTitles:= {PadC("Contenedor",13), "Tam.", "Tipo", PadC("Lavado",8),;
             "Interchange","Estado", PadC("Ing/Sal",8), PadC("Vapor",30), PadC("Viaje",8),;
             PadC("Llegada",8), "Servicio", PadC("Ingreso",8), PadC("Retiro",8), "Ord. "}

  aFiles:=  {M_SERVICIOS, M_CONOCIMIENTO, M_CONTENEDOR, M_RETIROS,;
             D_RETIROS, M_INGRESOS, M_CNT_VACIOS, H_CONTENEDOR,;
             M_FACTURAS, D_FACTURAS, T_LINEAS, TAB_GENERAL}

  aStruc:=  {{"Cntnum","C",11,0},{"Cnttam","C", 2,0},{"Cnttpo","C", 2,0},;
             {"Cntflv","D", 8,0},{"Cntint","C", 8,0},{"Cntsta","C", 6,0},;
             {"Cntfec","D", 8,0},{"Cntnav","C",30,0},{"Servje","C",10,0},;
             {"Serflg","D", 8,0},{"Sernum","C", 6,0},{"Cntmvt","C", 1,0}}

  DbCreate(fFile, aStruc)

  If !Aopen(aFiles) .Or. !Netuse(Left(fFile,8),,.F.)
     Aclose(aFiles); Ferase(fFile)
     Return
  EndIf

  (M_INGRESOS)->(DbSetfilter({|| Ingsit != "A" }))
  (M_RETIROS)->(DbSetfilter({|| Retsit != "A" }))
  (M_FACTURAS)->(DbSetfilter({|| Facsit != "A" }))

  Window(09,21,17,58, " Control de CNT x L¡nea ")
  Showtecla({"Esc"}, {"Salir"})
  @11,23 Say "L¡nea        ¯"
  @12,23 Say "Tipo         ¯"
  @13,23 Say "Orden        ¯"
  @14,23 Say "Fec. Inicial ¯"
  @15,23 Say "Fec. Final   ¯"

  While lContinue
    cFiltro:= cFiltro1:= "fConlin == Implin"
    @11,38 Get fConlin In Conlin Show 15
    @12,38 Get fReptip In Reptip Show 17
    @13,38 Get fTipord In Tipord Show 15
    @14,38 Get fFecini When fReptip == "5"
    @15,38 Get fFecfin When fReptip == "5" Valid fFecfin >= fFecini .And.;
                            fFecfin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor(ON); Read; SetCursor(OFF)
    If Lastkey() != ESC
       Mensaje("Generando Reporte", " Procesando ", C_ACCION)
       cKey1:= If(fReptip!='5',If(fTipord=='1',SubS(cKey,8,29),SubS(cKey,8,16)),;
                               If(fTipord=='1',SubS(cKey,1,23),cKey))
       Index On &cKey1 To (fNtx)
       If(fReptip!='5',Viewta61a(),Viewta61b())
       LisTa61(aFiltro[Val(fReptip)],aFilter[Val(fReptip)])
    Else
       lContinue:= .F.
    EndIf
  End
  Showtecla(); Window()
  Aclose(aFiles); (fFile)->(DbClosearea())
  Ferase(fFile); Ferase(fNtx)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure Viewta61a()
  Local fCntsit:= "1", nArea:= Select()

  cFiltro += If(fReptip $ '14','.And. !Empty(Emtfid).And.Empty(Emtfsd)',;
             If(fReptip == '2','.And. !Empty(Impfit).And.Empty(Impfst)',;
             If(fReptip == '3','.And. !Empty(Impfst).And.Empty(Emtfid)',)))

  cFiltro1:= If(fReptip!='4',cFiltro,'!Empty(fCntflv:=DARITEM(M_CNT_VACIOS,2,Cntsit+Cntnum,"Cntflv"))')

  DbSelect(H_CONTENEDOR, 2)
  DbSeek(fCntsit)
  While fCntsit == Cntsit .And. !Eof()
    If &cFiltro
       fCntnum:= Cntnum; fCnttam:= Cnttam; fCnttpo:= Cnttpo
       fCntint:= Daritem(M_CNT_VACIOS,2,fCntsit+fCntnum,"Cntint")
       fCntsta:= If(fReptip $ '14',If(Empty(Daritem(M_CNT_VACIOS,2,Cntsit+Cntnum,"Cntrep")), 'Ok', 'Da¤ado'),'')
       fCntfec:= If(fReptip $ '14',Emtfid,If(fReptip=='2',Impfit,Impfst))
       fCntnav:= Daritem(TAB_GENERAL,1,"03"+Impnav,"Grlids")
       fSernum:= Impser
       If &cFiltro1
          Select(Left(fFile,8))
          DbAppend()
          Repl Cntnum With fCntnum, Cnttam With fCnttam
          Repl Cnttpo With fCnttpo, Cntint With fCntint
          Repl Cntsta With fCntsta, Cntfec With fCntfec
          Repl Cntnav With fCntnav, Cntflv With If(fReptip=='4',fCntflv,Cntflv)
          Repl Sernum With fSernum
          DbCommit()
          Select(H_CONTENEDOR)
       EndIf
    EndIf
    DbSkip()
  End
  Select(nArea)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Viewta61b()
  Local nArea:= Select()
  Local fIngfre, fRetfre, fFacnum, fFacite, fPernum
  Local fRetnum, fConite, fContrt, fCntite

  *--------------------------------------------------------------------------*
  *- /* Ingreso de Contenedores */                                          -*
  *--------------------------------------------------------------------------*
  DbSelect(M_INGRESOS, 3)
  DbSeek(Dtos(fFecini),.T.)
  While Ingfre <= fFecFin .And. !Eof()
    fIngfre:= Ingfre; fSernum:= Sernum; fCntnum:= Cntnum
    DbSelect(M_CONTENEDOR, 2)
    If DbSeek(fSernum+Subs(fCntnum,5,7)+Subs(fCntnum,1,4))
       fConite:= Conite
       If fConlin == Daritem(M_CONOCIMIENTO,1,fSernum+fConite,"Conlin")
          fCnttam:= Cnttam; fCnttpo:= Cntclb
          DbSelect(M_SERVICIOS, 1)
          If DbSeek(fSernum)
             fCntnav:= Daritem(TAB_GENERAL,1,"03"+Sernav,"Grlids")
             fServje:= Servje; fSerflg:= Serflg
             AddNew(fIngfre, "I")
          EndIf
       EndIf
    EndIf
    Select(M_INGRESOS)
    DbSkip()
  End

  *--------------------------------------------------------------------------*
  *- /* Retiro de Contenedores */                                           -*
  *--------------------------------------------------------------------------*
  DbSelect(M_RETIROS,4)
  DbSeek(Dtos(fFecini),.T.)
  While Retfre <= fFecFin .And. !Eof()
    fRetfre:= Retfre; fPernum:= Pernum; fRetnum:= Retnum
    DbSelect(M_FACTURAS, 4)
    If DbSeek(fPernum)
       fFacnum:= Facnum; fSernum:= Sernum; fConite:= Conite
       If fConlin == Daritem(M_CONOCIMIENTO,1,fSernum+fConite,"Conlin")
          fContrt:= Contrt
          DbSelect(D_RETIROS, 1)
          If DbSeek(fRetnum)
             While fRetnum == Retnum .And. !Eof()
               fFacite:= Facite
               DbSelect(D_FACTURAS, 1)
               If DbSeek(fFacnum+fFacite)
                  fCntite:= Merite
                  DbSelect(M_CONTENEDOR, 1)
                  If DbSeek(fSernum+fConite+fContrt+fCntite)
                     fCntnum:= Cntnum; fCnttam:= Cnttam
                     fCnttpo:= Cntclb
                     DbSelect(M_SERVICIOS, 1)
                     If DbSeek(fSernum)
                        fCntnav:= Daritem(TAB_GENERAL,1,"03"+Sernav,"Grlids")
                        fServje:= Servje; fSerflg:= Serflg
                        AddNew(fRetfre, "S")
                     EndIf
                  EndIf
               EndIf
               Select(D_RETIROS)
               DbSkip()
             End
          EndIf
       EndIf
    EndIf
    Select(M_RETIROS)
    DbSkip()
  End
  Select(nArea)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure AddNew(fCntfec, fCntmvt)
  Select(Left(fFile,8))
  DbAppend()
  Repl Cntnum With fCntnum, Cnttam With fCnttam
  Repl Cnttpo With fCnttpo, Cntnav With fCntnav
  Repl Cntfec With fCntfec, Servje With fServje
  Repl Serflg With fSerflg, Sernum With fSernum
  Repl Cntmvt With fCntmvt
  DbCommit()
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure LisTa61(aFiltro, aFilter)
  Local cFileTxt:= FileTmp(), fCntmvt:= cCadena:= ""
  Local fCntnum, nCuenta:= nAcumula:= nSuma:= nC20:= nC40:= nI:= 0
  Priva cTitles:= ' '+aTitles[Len(aTitles)], cFields:= "' '+"+aFields[Len(aFields)]+"+'  '+"
  Priva nLine:= nLon:= 0, nPage:= 1

  For nI = 1 To Len(aFiltro)
      cTitles += aTitles[aFilter[nI]]+' '
      cFields += aFields[aFiltro[nI]]+"+' '+"
  Next

  nLon:= Len(cTitles)
  cFields:= Left(cFields,Len(cFields)-5)
  Print_On(cFileTxt)
  If fReptip $ '145'
     ? TypeLet(L_CONDENSADO)
  EndIf
  CabTa61()

  DbSelect(Left(fFile,8), 1)
  DbGoTop()

  While !Eof()
    fCntnum:= SubS(Cntnum,1,4); nConta:= nCuenta:= 0
    While fCntnum == SubS(Cntnum,1,4) .And. !Eof()
      nConta+=1; nCuenta+=1; nAcumula+=1; nSuma+=1
      If fReptip == '5' .And. fCntmvt != Cntmvt
         fCntmvt:= Cntmvt
         If Cntmvt == "S"
            If nSuma-1 > 0
               ? Space(5)+Typelet(L_NEGRITA)+'TOTAL INGRESOS : '+;
                 Tran(nSuma-1,'9,999')+Typelet(L_NEGRITA,.F.); ?
               nLine+=2; CheckLine(nLine)
            EndIf
            nSuma:= 1
         EndIf
         cCadena:= If(Cntmvt=='I','INGRESO ','SALIDA ')+'DE CONTENEDORES'
         ? Typelet(L_NEGRITA)+cCadena+Typelet(L_NEGRITA,.F.); ?
         nLine+=2; CheckLine(nLine)
      EndIf
      ? &cFields
      If(Cnttam=='20', nC20+=1, nC40+=1)
      nLine+=1; CheckLine(nLine)
      DbSkip()
    End
    ? Space(5)+Typelet(L_NEGRITA)+"TOTAL "+fCntnum+" : "+Str(nCuenta,3)+;
      " Cont. ( "+Str(nC20,3)+" de '20 / "+Str(nC40,3)+" de '40 )"+Typelet(L_NEGRITA,.F.)
    ?; nLine+=2; CheckLine(nLine); nC20:= nC40:= 0
  End
  If fReptip == '5' .And. nSuma > 0
     ? Space(5)+Typelet(L_NEGRITA)+'TOTAL SALIDAS  : '+;
       Tran(nSuma,'9,999')+Typelet(L_NEGRITA,.F.); ?
     nLine+=2; CheckLine(nLine)
  EndIf
  ? Typelet(L_NEGRITA)+' TOTAL GENERAL : '+Tran(nAcumula,'9,999')+Typelet(L_NEGRITA,.F.)
  ? Repl("-",nLon) ; ? Padc("***** Fin del Reporte *****",nLon)
  If fReptip $ '145'
     ? TypeLet(L_CONDENSADO,.F.)
  EndIf
  Eject; Print_Off(); Mensaje()
  Viewfile(cFiletxt,nlon+20,5,1,22,78,.T.,.T.)
  Ferase(cFiletxt); __DbZap()
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Checkline()
  If nLine > 48
     ? Repl("-",nLon); ? PadC("***** Continua *****",nLon)
     Eject; nLine:= 0; nPage+=1
     CabTa61()
  EndIf
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabTa61()
  Local cFecha:= "Del "+Dtoc(fFecini)+" Al "+Dtoc(fFecfin)
  Local nMargen:= nLon-Len(aHeads[Val(fReptip)])
  Local nLeft:= Int(nMargen/2)
  Local nRight:= Round(nMargen/2,0)

  ? Upper(DS_EMPRESA)+Space((nLon-17)-Len(DS_EMPRESA))+"PAGINA : "+Str(nPage,8)
  ? Space(nLeft)+aHeads[Val(fReptip)]+Space(nRight-17)+"FECHA  : "+Dtoc(Date())
    If fReptip != '5'
       ? "LINEA : "+Typelet(L_NEGRITA)+Daritem(TAB_GENERAL,1,"02"+fConlin,"Grlids")+Space((nLon-38)-17)+Typelet(L_NEGRITA,.F.)+"HORA   : "+Time()
    Else
       nMargen:= nLon-Len(cFecha)
       nLeft:= Int(nMargen/2)
       nRight:= Round(nMargen/2,0)
       ? Space(nLeft)+cFecha+Space(nRight-17)+"HORA   : "+Time()
       ? "LINEA : "+Typelet(L_NEGRITA)+Daritem(TAB_GENERAL,1,"02"+fConlin,"Grlids")+Typelet(L_NEGRITA,.F.)
    EndIf
  ? Repl('-',nLon)
  ? cTitles
  ? Repl('-',nLon)
Return
