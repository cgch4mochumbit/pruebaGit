*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : AL41                                                      *
* DESCRIPCION : Listado de Manifiesto                                     *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 06.07.96 al 06.07.96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta41
   Local lSeguir:= TRUE
   Priva fSernum, fContrt, aStr, cFileTmp, lPrimero := .T., fSendto:= "2", cChr, cChr2
   Priva aFiles := { M_SERVICIOS  ,M_CONOCIMIENTO,M_TRATOS   ,M_CONTENEDOR,;
                     M_FACTURAS, T_TARIFA_SERV,M_MERCADERIA  ,M_VEHICULOS,TAB_GENERAL }

   aStr :={ {"Contrt", "C", 3,0}, {"Conlin", "C", 3,0}, {"Puecod", "C", 6,0},;
            {"Conmdr", "C",25,0}, {"Conhjo", "C",25,0}, {"Conite", "C", 3,0},;
            {"Contpm", "N",12,3}, {"Contbm", "N", 7,0}, {"Conclb", "C", 3,0},;
            {"Contcn", "N", 4,0}, {"Condma", "C",90,0}, {"Concon", "C",60,0},;
            {"Volnum", "C", 8,0}, {"Concen", "C",25,0}, {"Conenv", "C", 1,0},;
            {"Contpo", "C", 2,0}, {"Concra_2", "C", 5,0}, {"Concra", "C", 5,0}}

   If !Aopen(aFiles)
      Aclose(aFiles); Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(09,16,15,64, " Listado de Manifiesto ")
   While lSeguir
      @11, 18 Say "Enviar a            ¯" Get fSendto In Sendt3 Show 19
      @12, 18 Say "Nro. de Servicio    ¯" Get fSernum In Sernum  View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg)  Ret Sernum  ;
              Alias M_SERVICIOS  Valid PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO, 1,fSernum )
      @13, 18 Say "Trato de Mercaderia ¯" Get fContrt In Contrt Show 19 ;
              Valid Empty(fContrt) .Or. Existe(TAB_GENERAL,1,'04'+fContrt)

      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         If lPrimero
            cFileDbf := FileTmp("DBF")
            cFiletmp := Left(cFileDbf, 8)
            DbCreate(cFiletmp, aStr)
            If !NetUse(cFiletmp,, FALSE)
               Loop
            EndIf
            DbCreateIndex(cFiletmp, "Contrt+Conlin+Puecod+Conmdr+Conhjo",;
                                 {|| Contrt+Conlin+Puecod+Conmdr+Conhjo } )
            lPrimero := .F.
         EndIf
         PrnTa41()
      Else
         lSeguir := FALSE
      EndIf
   Enddo

   If !lPrimero
      (cFiletmp)->( DbCloseArea() )
      Ferase( cFileDbf ) ; Ferase( cFiletmp+'.NTX')
   EndIf
   Window()  ;  ShowTecla()
   Aclose(aFiles)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa41()
    Local cFileTxt := FileTmp(), J, I
    Priva nPag:= 1, nLine:= 0, cNave, fServje, fSerflg, _Sernma, _Serori
    Priva cFiltro := "fSernum==Sernum" + If(!Empty(fContrt),;
                     ".And. fContrt==Contrt","") + ".And. !Eof()"
    Priva aTmp:= {"Fac","Dua"}, aFac, aDua, cFac, cDua, nLong:= 103

    Mensaje("Generando Reporte", " Procesando ", C_Accion)

    (M_SERVICIOS)->( DbSeek( fSernum ) )
    fServje := (M_SERVICIOS)->Servje
    fSerflg := (M_SERVICIOS)->Serflg
    _Sernma := (M_SERVICIOS)->Sernma
    _Serori := (M_SERVICIOS)->Serori
    cNave   := DarItem(TAB_GENERAL, 1,'03'+ (M_SERVICIOS)->Sernav, 'Grlids')
    cNave   := Padr(Rtrim(cNave) +" V."+ fServje +" ETA "+ Dtoc(fSerflg), 55)
    cChr    := If(fSendto <> "1"," ",";")
    cChr2   := If(fSendto <> "1"," ","")

    CargaTa41()
    Select( cFiletmp )
    DbGotop()  ;  Contrt1 := Contrt
    Print_On( cFileTxt )
    If fSendto <> "1"; ?? TypeLet(L_12_CPP); EndIf
    CabRep41()
    While !Eof()
       Contrt1 := Contrt
       lNoCtn  := Contrt1 $ "VEI.STO"
       While Contrt1 == Contrt .And. !Eof()
          fConlin := Conlin  ;  fPuecod := Puecod  ;  fConmdr := Conmdr; fConcra_2:= Concra_2
          _Concon := Concon  ;  _Volnum := Volnum  ;  _Concen := Concen
          ? AllTrim(fConmdr)+"-"+allTrim(fConcra_2)+' '+Left(allTrim(_Concon),25+If(lNoCtn,35,0))+' '+AllTrim(_Concen)
          While Contrt1+fConlin+fPuecod+fConmdr == Contrt+Conlin+Puecod+Conmdr .And. !Eof()
             fCondma := Alltrim(Left(Condma,30)) + Alltrim(Subs(Condma,31,30)) +;
                                                   Alltrim(Subs(Condma,61,30))

             fConite := Conite  ;  fContpm := Contpm  ; fConcra:= Concra
             fConclb := Conclb  ;  fContpo := Contpo  ; fConenv:= Conenv
             fConhjo := &(If(fSendto<>'1',"","allTrim(")+"Conhjo"+If(fSendto<>"1","",")"))
             fContbm := If(Contrt1=="VEI",Contcn,Contbm)
             nCnt    := 0 ; J:= 1
             fCondma := Padr(fCondma, 90)
             aCntdes := { { Space(36),.T. }, { Space(36),.T.},;
                          { Space(36),.T. }, { Space(36),.T.} }
             aCntsll := {}

             If Contrt1 != "VEI"
                (M_MERCADERIA)->( DbSeek( fSernum+fConite+Contrt1 ) )
                fMerdes := (M_MERCADERIA)->Merdes
                fConclb := (M_MERCADERIA)->Merclb
                fMertpo := (M_MERCADERIA)->Mertpo

                Select( M_CONTENEDOR )
                DbSeek( fSernum+fConite+Contrt1 )
                While fSernum+fConite+Contrt1 == Sernum+Conite+Contrt .And. nCnt<4 .And. !Eof()
                   aCntdes[++nCnt,1] := Padr(If(!Empty(Cntnur),Cntnur,Cntnum)+'-'+Cnttam+'-'+Rtrim(Cnttpo)+'-'+Rtrim(Cntclb)+'-'+Cntcne+If(Cntscn=="S","-SCANNER","")+If(!Empty(Cntimo),"-IMO",""), 36)

                   fCntsll:= allTrim(If(!Empty(Cntsll_2),Cntsll_2,Cntsll))
                   For _n:= 1 To MlCount(fCntsll,32)
                       aadd(aCntsll,{nCnt,Memoline(fCntsll,32,_n)})
                   Next
                   DbSkip()
                Enddo
             Else
                fMerdes := ""; fMertpo:= ""
                Select( M_VEHICULOS )
                DbSeek( fSernum+fConite+Contrt1 )
                While fSernum+fConite+Contrt1 == Sernum+Conite+Contrt .And. nCnt<4 .And. !Eof()
                   aCntdes[++nCnt,1] := Padr(If(!Empty(Veichr),Veichm,Veichr), 36)
                   DbSkip()
                Enddo
             EndIf

             cAuxsll1 := cAuxsll2 := cAuxsll3:= ""
             cAuxsll11:= cAuxsll22:= cAuxsll33:= ""

             If Empty(Subs(fCondma,  1,36))
                cAuxdma1 := aCntdes[J,1]
                If !Empty(aCntdes[J,1])
                   GetOthers(@cAuxsll1,@cAuxsll11,J)
                   aCntdes[J,2] := .F.   ;   J++
                EndIf
             Else
                cAuxdma1 := Subs(fCondma,  1,36)
             EndIf
             If Empty(Subs(fCondma, 37,36))
                cAuxdma2 := aCntdes[J,1]
                If !Empty(aCntdes[J,1])
                   GetOthers(@cAuxsll2,@cAuxsll22,J)
                   aCntdes[J,2] := .F.   ;   J++
                EndIf
             Else
                cAuxdma2 := Subs(fCondma, 37,36)
             EndIf
             If Empty(Subs(fCondma, 73,17))
                cAuxdma3 := aCntdes[J,1]
                If !Empty(aCntdes[J,1])
                   GetOthers(@cAuxsll3,@cAuxsll33,J)
                   aCntdes[J,2] := .F.   ;   J++
                Endif
             Else
                cAuxdma3 := Subs(fCondma, 73,17)
             EndIf

             If !lNoCtn
                ?? cChr+allTrim(Tran(fContbm,'9999999')) +' '+ DarItem(TAB_GENERAL,1,'07'+fConclb,'allTrim(Left(Grlids,15))')
                ?? cChr+allTrim(Left(fMerdes,20))+"  "+allTrim(Tran(fContpm/1000, '999,999.999')); CmbPage()
             Else
                CmbPage()
             EndIf

             ? cChr2+ fConite +' '+ fConhjo+'-'+fConcra+cChr+ cAuxdma1 +cChr
             If lNoCtn
                ?? Tran(fContbm,'9999999') +' '+ DarItem(TAB_GENERAL,1,'07'+fConclb,'allTrim(Left(Grlids,15))'); CmbPage()
             Else
                ?? cAuxsll1; CmbPage()
                For _n:= 1 To MlCount(cAuxsll11,32)
                    ? If(fSendto <> "1",Spac(70),";;")+Memoline(cAuxsll11,32,_n); CmbPage()
                Next
             EndIf
             ? If(fSendto<>"1",Space(7),cChr2)+ fConlin + '  '

             If fContpo <> "00"  // Normal
                If fSendto <> "1"; ?? TypeLet(L_NEGRITA)    ; EndIf
                ?? DarItem(TAB_GENERAL,1,"62"+fContpo,"Left(Grlids,10)")
                ?? "-"+DarItem(TAB_GENERAL,1,"75"+fConenv,"Left(Grlids,7)")
                If fSendto <> "1"; ?? TypeLet(L_NEGRITA,.F.); EndIf
             Else
                If fSendto <> "1"; ?? Spac(18)              ; EndIf
             EndIf

             ?? If(fSendto<>"1",Space( 3),cChr) + cAuxdma2 +cChr
             If lNoCtn
              *-?? Left(fMerdes,28); CmbPage()
                ?? &(If(fSendto<>"1","","Left(")+"fMerdes"+If(fSendto<>"1","",",28)")); CmbPage()
             Else
                ?? cAuxsll2; CmbPage()
                For _n:= 1 To MlCount(cAuxsll22,32)
                    ? If(fSendto<>"1",Spac(70),";;")+Memoline(cAuxsll22,32,_n); CmbPage()
                Next
             EndIf
             ? If(fSendto<>"1",Space(7),cChr2)+ fPuecod + 'V: '+_Volnum+If(fSendto<>"1",Space( 9),cChr)+ cAuxdma3 +cChr

             If lNoCtn
                ?? Tran(fContpm/1000, '999,999.999')
                ?? ' '+If(!Empty(fMertpo),Typelet(L_NEGRITA)+DarItem(TAB_GENERAL,1,"06"+fMertpo,"allTrim(Grlids)")+Typelet(L_NEGRITA,.F.),""); CmbPage()
             Else
                ?? cAuxsll3; CmbPage()
                For _n:= 1 To MlCount(cAuxsll33,32)
                    ? If(fSendto<>"1",Spac(70),";;")+Memoline(cAuxsll33,32,_n); CmbPage()
                Next
             EndIf

             For I:=1 To 4
                If !Empty(aCntdes[I,1]) .And. aCntdes[I,2]
                   ? If(fSendto<>"1",Space(33),cChr)+ aCntdes[I,1]+cChr

                   If Contrt1 <> "VEI"
                      _n:= Ascan(aCntsll, {|aVal| Str(aVal[1],4) == Str(I,4) })

                      ?? aCntsll[_n][2]; CmbPage()
                      While !(++_n > Len(aCntsll)) .and. Str(aCntsll[_n][1],4) == Str(I,4)
                         ? If(fSendto<>"1",Spac(70),";;")+aCntsll[_n][2]; CmbPage()
                      End
                   EndIf
                EndIf
             Next

             While fSernum+fConite+Contrt1 == Sernum+Conite+Contrt .And. !Eof()
                ? If(fSendto<>"1",Space(33),cChr)
                If Contrt1 <> "VEI"
                   ?? Padr(If(!Empty(Cntnur),Cntnur,Cntnum)+'-'+Cnttam+'-'+Rtrim(Cnttpo)+'-'+Rtrim(Cntclb)+'-'+Cntcne+If(Cntscn=="S","-SCANNER","")+If(!Empty(Cntimo),"-IMO",""), 36)+cChr

                   fCntsll:= allTrim(If(!Empty(Cntsll_2),Cntsll_2,Cntsll))
                   ?? Memoline(fCntsll,32,1); CmbPage()
                   For _n:= 2 To MlCount(fCntsll,32)
                       ? If(fSendto<>"1",Spac(70),";;")+Memoline(fCntsll,32,_n); CmbPage()
                   Next
                Else
                   ?? Padr(If(!Empty(Veichr),Veichm,Veichr), 36) +cChr+ Left(Veides,32); CmbPage()
                EndIf
                DbSkip()
             End

             If !Empty(_Volnum)
                cFac:= cDua:= ""; aFac:= {}; aDua:= {}
                GetFacDua(_Volnum)
                For jj:= 1 To Len(aTmp)
                    cAux:= "c"+aTmp[jj]
                    For ii:= 1 To MlCount(&cAux,54)
                        ? If(fSendto<>"1",Spac(11),cChr2)+Upper(aTmp[jj])+": "+Memoline(&cAux,54,ii)
                        CmbPage()
                    Next
                Next
             EndIf

             ?; CmbPage()

             Select( cFiletmp )
             DbSkip()
          Enddo
       Enddo

       If !Eof() .and. fSendto <> "1"
          ? Repl("-", nLong)  ;  Contrt1 := Contrt
          ? Padc("***** Continua *****", nLong)
          ? ; Eject  ;  nLine:=0  ;  nPag ++  ;  CabRep41()
       EndIf
    Enddo
    If fSendto <> "1"
       ? Repl('-', nLong)
       ? Padc("***** Fin del Reporte *****", nLong)
       Eject
       ?? TypeLet(L_RESET)
    EndIf
    Print_Off()  ;  Mensaje()

  *-If fSendto == "1"
  *-   CreaXls(PATH_XLS,cFileTxt,nLong+120)
  *-Else
  *-   ViewFile(cFileTxt, nLong+20,5,1,22,78)
  *-EndIf
  *-Ferase(cFileTxt)

    If fSendto == "3"
       cFilePDF:= Filetmp2('txt',PATH_XLS)
       FileCopy(cFileTxt,PATH_XLS+cFilePDF)
       uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
       FClose(uF)
    ElseIf fSendto == "1"
       CreaXls(PATH_XLS,cFileTxt,nLong+120)
    Else
       ViewFile(cFiletxt, nLong+20, 5,1,22,78,.T.,.T.)
    EndIf
    Ferase(cFiletxt)
    (cFiletmp)->( __DbZap() )

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabRep41()
   Local aSerori:= Split(DarItem(TAB_GENERAL,1,"70"+_Serori,"allTrim(Grlids)"),";")

   If fSendto <> "1"
      ?? Padr(Upper(DS_EMPRESA),30) + Space(46) + "PAGINA : "+ Padl(nPag,8)
      ? Space(25) + "LISTADO DE MANIFIESTO - "+Tran(_Sernma,'@R 9999-999999')+ Space(16)+ "FECHA  : "+ Dtoc(Date())
      ? 'SERVICIO : '+fSernum+" - "+PadR(aSerori[1],26)+Spac(30)+"HORA   : "+ Time()
      ? 'NAVE     : '+cNave + ' ' + "TRATO  : "+ fContrt
      ? '+-------------------------------+------------------------------------+--------------------------------+'
      ? '|              Nro.             |               MARCAS               |      CANT-CLASE-CONTENIDO      |'
      ? '|         P A R T I D A         |            CONTRAMARCAS            |              PESO              |'
      ? '+-------------------------------+------------------------------------+--------------------------------+'
   Else
      ?? Upper(DS_EMPRESA)
      ?  "LISTADO DE MANIFIESTO - "+Tran(_Sernma,'@R 9999-999999')
      ? 'SERVICIO : '+fSernum+" - "+PadR(aSerori[1],26)
      ? 'NAVE : '+cNave + ' ' + "TRATO : "+ fContrt

      ? 'Nro.;MARCAS;CANT-CLASE-CONTENIDO'
      ? 'P A R T I D A;CONTRAMARCAS;PESO'

   EndIf

Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaTa41()

    DbSelect( M_TRATOS,2 )
    DbSeek( fSernum + If(Empty(fContrt),'',fContrt) )
    While &cFiltro
        Contrt1 := Contrt  ;  fConite := Conite  ;  fContpm := Contpm
        fConclb := Conclb  ;  fContbm := Contbm  ;  fContcn := Contcn
        Contrt1 := Contrt  ;  fConite := Conite
        fConclb := Conclb  ;  fContcn := Contcn
        _Volnum := Volnum

        Select( M_CONOCIMIENTO )
        DbSeek( fSernum+fConite )
        fConlin := Conlin  ;  fPuecod := Puecod  ;  fConmdr := Conmdr; fConenv:= Conenv; fConcra_2:= Concra_2
        fConhjo := Conhjo  ;  fCondma := Condma  ;  _Concon := Concon; fContpo:= Contpo; fConcra  := Concra
        _Concen := DarItem(T_TARIFA_SERV,1,"N"+Concen+"N","Left(Tsedes,25)")

        Select( cFiletmp )
        DbAppend()
        Repl Contrt With Contrt1, Conlin With fConlin, Puecod With fPuecod
        Repl Conmdr With fConmdr, Conhjo With fConhjo, Conite With fConite
        Repl Contpm With fContpm, Conclb With fConclb, Contbm With fContbm
        Repl Contcn With fContcn, Condma With fCondma, Concon With _Concon
        Repl Volnum With _Volnum, Concen With _Concen, Contpo With fContpo
        Repl Conenv With fConenv, Concra_2 With fConcra_2, Concra With fConcra
        DbCommit()
        Select( M_TRATOS )
        DbSkip()
    Enddo

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetFacDua(fVolnum)
   Local nSele:= Sele()

   DbSelect(M_FACTURAS,1)
   DbSeek(fVolnum)
   While fVolnum == Volnum .and. !eof()
      If Facsit <> "0"
         If !(Ascan(aFac,Facnum) > 0)
            aadd(aFac,Facnum)
         EndIf
         If !(Ascan(aDua,Facpol) > 0)
            aadd(aDua,Facpol)
         EndIf
      EndIf
      DbSkip()
   End

   For jj:= 1 To Len(aTmp)
       aAux:= "a"+aTmp[jj]; cAux:= "c"+aTmp[jj]
       For ii:= 1 To Len(&aAux)
           If !Empty(&cAux)
              &cAux+= "-"
           EndIf
           &cAux+= &aAux[ii]
       Next
   Next
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CmbPage()
   If nLine++ > 48 .and. fSendto <> "1"
      ? Repl("-", nLong)
      ? Padc("***** Continua *****", nLong)
      ?; Eject  ;  nLine:=0  ;  nPag ++  ;  CabRep41()
   EndIf
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetOthers(cValue1,cValue2,J)
   Local _n:= 0

   _n:= Ascan(aCntsll, {|aVal| Str(aVal[1],4) == Str(J,4) })

   If _n > 0
      cValue1:= aCntsll[_n][2]
      While !(++_n > Len(aCntsll)) .and. Str(aCntsll[_n][1],4) == Str(J,4)
         cValue2+= aCntsll[_n][2]
      End
   EndIf

Return
