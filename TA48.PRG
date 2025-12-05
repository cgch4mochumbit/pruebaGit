*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : Ta48.prg                                                     *
* DESCRIPCION : Listado de liquidaci¢n de nave.                              *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* DURACION    : Del 09.07.96 al 09.07.96                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta48
   Priva fSernum, cNameTmp, cFileTmp := FileTmp("DBF"), lSeguir:= TRUE

   Priva aFiles := { M_SERVICIO, M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA, ;
                     M_CONTENEDOR, M_VEHICULOS, M_TARJAS, M_VOLANTES,    ;
                     M_FACTURAS, T_AGENCIAS, TAB_GENERAL  }

   Priva aDbf   := { {"Conite", "C", 3, 0}, {"Conmeh", "C",28, 0}, ;
                     {"Marcon", "C",28, 0}, {"Contrt", "C", 3, 0}, ;
                     {"Cntcha", "C",18, 0}, {"Cacope", "C",23, 0}, ;
                     {"Tarnum", "C", 7, 0}, {"Tarfre", "D", 8, 0}, ;
                     {"Tarbul", "C",10, 0}, {"Tarpes", "N",11, 3}, ;
                     {"Tarubi", "C", 3, 0}, {"Volnfd", "C",41, 0}, ;
                     {"Pernum", "C", 8, 0}, {"Perfre", "D", 8, 0}, ;
                     {"Factpm", "N",11, 3}, {"Factpr", "N",11, 3}  }

   cNameTmp := Left(cFileTmp, 8)     ;      DbCreate(cFileTmp, aDbf)

   If !Aopen(aFiles) .Or. !Netuse(cNameTmp,,FALSE)
      AClose(aFiles)   ;  Return
   EndIf

   Index On Conite To &cNameTmp

   ShowTecla({"Esc"}, {"Salir"}) ; Window(10,24,14,55," Liquidaci¢n de nave ")
   While lSeguir
      @12,27 Say "Nro. de Servicio  ¯" Get fSernum In Sernum View Sernum + ;
             ' ' + DarItem(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') + ;
             ' V: '+Servje+ ' ' + Dtoc(Serflg) Ret Sernum Alias M_SERVICIO ;
             Valid !Empty(fSernum) .And. Vis_Ok( @fSernum )

      SetCursor( ON )  ;  Read  ;  SetCursor( OFF )

      If Lastkey() <> ESC  ;  Rep48()
      Else     ;     lSeguir := FALSE
      EndIf
   EndDo
   Window()
   ShowTecla()
   Aclose(aFiles)
   ( cNameTmp )->( DbCloseArea() )
   Ferase(cFileTmp) ; Ferase(cNameTmp + ".ntx")
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep48
   Local cFilter, cFileTxt := FileTmp()
   Priva nLine := 0, nPag := nItem := 1 , fVolite := Space(3)
   Priva fAgecod := Space(4), fAgedes := Space(30), fPernum := Space(8)
   Priva fFacfre := fVolfre := Ctod(""), fFactpm := fFactpr := 0 , fFacsit := "1"

   cFilter := "Consit != 'A'"

   Mensaje("  Generando Reporte  ", " Procesando ", C_ACCION)

   DbSelect(M_SERVICIO, 1)
   fNomnav := If(DbSeek(fSernum) == .T.,'NAVE : ' + DARITEM(TAB_GENERAL,1, +;
                 "03" + Sernav,'Grlids') + ' ' + 'VIAJE : ' + Servje + ' ' +;
                 'FECHA DE LLEGADA : ' + Dtoc(Serflg), Space(82))

   DbSelect(M_CONOCIMIENTO, 1)  ;   DbSeek( fSernum )

   While Sernum == fSernum .And. !Eof()
      If &cFilter
         fConite := Conite   ;   fConlin := Conlin   ;   fPuecod := Puecod
         fConmdr := Conmdr   ;   fConhjo := Conhjo   ;   fCondma := Condma

         Select(cNameTmp)
         DbAppend()
         Repla Conmeh With fConmdr , Conite With fConite
         DbAppend()
         Repla Conmeh With '    ' + Padl(Alltrim(fConite),3,'0') +' '+ fConhjo
         Repla Marcon With Substr(fCondma, 1,28) , Conite With fConite
         DbAppend()
         Repla Conmeh With '    ' + fConlin
         Repla Marcon With Substr(fCondma,29,56) , Conite With fConite
         DbAppend()
         Repla Conmeh With '    ' + fPuecod
         Repla Marcon With Substr(fCondma,57,84) , Conite With fConite
         DbSkip(-3)

         DbSelect(M_TRATOS, 1)   ;   DbSeek(fSernum + fConite)

         While Sernum+Conite == fSernum+fConite .And. !Eof()
            fContrt := Contrt
            fContbm := If(fContrt == 'FCL'.Or.fContrt == 'VEI',Contcn,Contbm)
            fMerdes := If(fContrt == 'VEI', 'AUTOMOVILES', DARITEM          ;
                         (M_MERCADERIA,1,fSernum+fConite+fContrt, 'Merdes') )
            fContpm := Contpm  ;  fVolnum := Volnum
            If fContrt != 'VEI'
               fVolite := DARITEM(M_VOLANTES,1, fVolnum, 'Volite')
               fVolfre := (M_VOLANTES)->Volfre
               fAgecod := (M_VOLANTES)->Agecod
               fAgedes := DARITEM(T_AGENCIAS,1,fAgecod,'Agedes')
            EndIf

            Select(cNameTmp)

            If !Eof()
               Repla Contrt With fContrt
               Repla Cacope With Tran(fContbm,'9999999') + ' Blt'
               Repla Volnfd With fVolnum + If(Empty(fVolite),' ','-') + ;
               fVolite + ' ' + If(Empty(fVolnum),Space(8), Dtoc(fVolfre)) + ;
               ' ' + fAgedes
               DbSkip()
               If !Eof()
                  Repla Cacope With Left(fMerdes, 25)
               Else
                  DbAppend()
                  Repla Cacope With Left(fMerdes, 25) , Conite With fConite
               EndIf
               DbSkip()
               If !Eof()
                  Repla Cacope With Tran(fContpm, '9999,999.999')
               Else
                  DbAppend()
                  Repla Conite With fConite
                  Repla Cacope With Tran(fContpm, '9999,999.999')
               EndIf
               DbSkip(-2) ; nPos := Recno()
            Else
               DbAppend()
               Repla Contrt With fContrt
               Repla Cacope With Tran(fContbm,' 999999') + ' Blt'
               Repla Volnfd With fVolnum + If(Empty(fVolite),' ','-') + ;
               fVolite + ' ' + If(Empty(fVolnum),Space(8), Dtoc(fVolfre)) + ;
               ' ' + fAgedes
               Repla Conite With fConite
               DbAppend()
               Repla Cacope With Left(fMerdes, 25) , Conite With fConite
               DbAppend()
               Repla Conite With fConite
               Repla Cacope With Tran(fContpm, '9999,999.999')
               DbSkip(-2)  ; nPos := Recno()
            EndIf
            If     fContrt == 'FCL'            ;               TarFcls()
            ElseIf fContrt == 'STO'            ;               TarMrcs()
            ElseIf fContrt == 'VEI'            ;               TarVhls()
            ElseIf fContrt == 'LCL' .Or. fContrt == 'FL '  ;   TarCnts()
            EndIf
            Select(M_TRATOS)
         EndDo
         Select(M_CONOCIMIENTO)
      EndIf
      DbSkip()
   EndDo

   Print_On(cFileTxt)  ;  ?? Typelet(L_CONDENSADO)  ;  CabRep48()

   Select( cNameTmp )  ;  DbGotop()

   While !Eof()
      Conite1 := Conite
      While Conite == Conite1 .And. !Eof()
         ? Conmeh + ' ' + Marcon + ' ' + Contrt + ' ' + Cntcha + ' ' + ;
           Cacope + ' ' + Tarnum + ' ' + If(Empty(Tarfre),Space(8),Dtoc(Tarfre)) + ' ' + ;
           If(Empty(Tarbul), Space(10), Tran(Tarbul,'999999 999') ) + ' ' + ;
           If(Empty(Tarpes), Space(12), Tran(Tarpes,'9999,999.999')) + ' ' + ;
           Tarubi + ' ' + Volnfd + ' ' + Pernum +   ' '   + ;
           If(Empty(Perfre), Space(8),Dtoc(Perfre)) + ' ' + ;
           If(Empty(Factpm), Space(12), Tran(Factpm,'9999,999.999')) + ' ' + ;
           If(Empty(Factpr), Space(12), Tran(Factpr,'9999,999.999'))
         nLine++  ;  Control48()
         DbSkip()
      EndDo
      ? Repl("-",232) ; nLine++ ; Control48()
   EndDo
   ? Padc("***** Fin del Reporte *****", 232)
   ?? Typelet(L_CONDENSADO, FALSE)
   Eject  ;  Print_Off()  ;  Mensaje()
   ViewFile(cFileTxt,400,05,01,22,232)
   Zap      ;     Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TarFcls()
   DbSelect(M_CONTENEDOR, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum+Conite+Contrt == fSernum+fConite+fContrt
      fMerite := Cntite  ;    ProTarjas()
      Select(M_CONTENEDOR)   ;   DbSkip()
   EndDo
   Select(M_TRATOS)  ;  DbSkip()
   If Conite != fConite
      Select(cNameTmp)  ;  DbSkip(+3) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   Else
      Select(cNameTmp)  ;  DbSkip(+2) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TarMrcs()
   DbSelect(M_MERCADERIA, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum+Conite+Contrt == fSernum+fConite+fContrt
      fMerite := Merite  ;    ProTarjas()
      Select(M_MERCADERIA)   ;   DbSkip()
   EndDo
   Select(M_TRATOS)  ;  DbSkip()
   If Conite != fConite
      Select(cNameTmp)  ;  DbSkip(+3) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   Else
      Select(cNameTmp)  ;  DbSkip(+2) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TarCnts()
   DbSelect(M_MERCADERIA, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum+Conite+Contrt == fSernum+fConite+fContrt
      fMerite := fTarite := Merite   ;   ProTarjas()
      Select(M_MERCADERIA)           ;      DbSkip()
   EndDo
   Select(M_TRATOS)  ; DbSkip()
   If Conite != fConite
      Select(cNameTmp)  ;  DbSkip(+3) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   Else
      Select(cNameTmp)  ;  DbSkip(+2) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure TarVhls()
   DbSelect(M_VEHICULOS, 1)
   DbSeek(fSernum + fConite + fContrt)
   While Sernum+Conite+Contrt == fSernum+fConite+fContrt
      fMerite := Veiite  ; fVolite := Padl(Alltrim(Veiite),3,'0')
      fVolite := DARITEM(M_VOLANTES,1, fVolnum+fVolite, 'Volite')
      fVolfre := (M_VOLANTES)->Volfre
      fAgecod := (M_VOLANTES)->Agecod
      fAgedes := DARITEM(T_AGENCIAS,1,fAgecod,'Agedes')

      ProTarjas()
      Select(M_VEHICULOS)  ;  DbSkip()
   EndDo
   Select(M_TRATOS)  ; DbSkip()
   If Conite != fConite
      Select(cNameTmp)  ;  DbSkip(+3) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   Else
      Select(cNameTmp)  ;  DbSkip(+2) ; nPos2 := Recno()
      RemPernum() ; DbGoto(nPos2)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProTarjas()
   DbSelect(M_TARJAS, 1)
   If DbSeek(fSernum + fConite + fContrt + fMerite)
      While Sernum+Conite+Contrt+Merite == fSernum+fConite+fContrt+fMerite
         Procedimiento()  ;   Select(M_TARJAS)
         DbSkip()         ;  fTarite := Tarite
      EndDo
   Else  ;  Procedimiento()
   EndIf
Return
*----------------------------------------------------------------------------*


*----------------------------------------------------------------------------*
Procedure Procedimiento()
   If     fContrt == 'FL ' .Or. fContrt == 'LCL'
      Select(M_CONTENEDOR)
      DbSeek(fSernum + fConite + fContrt + fTarite)
      If Empty(Cntnur)     ;     fCntnum := Cntnum
      Else                 ;     fCntnum := Cntnur
      EndIf
      fCntnum := Tran(fCntnum,'@R 9999 9999999')
      Select(M_TARJAS)
   ElseIf fContrt == 'FCL'
      If (M_CONTENEDOR)->( Empty(Cntnur) )
         fCntnum := (M_CONTENEDOR)->Cntnum
      Else
         fCntnum := (M_CONTENEDOR)->Cntnur
      EndIf
      fCntnum := Tran(fCntnum,'@R 9999 9999999')
      fCnttre := (M_CONTENEDOR)->Cnttre
      fTarpes := Tarpes - fCnttre  ;  fTarclb := 'Cnt'
   ElseIf fContrt == 'VEI'
      If (M_VEHICULOS)->( Empty(Veichr) )
         fCntnum := (M_VEHICULOS)->Veichm
      Else
         fCntnum := (M_VEHICULOS)->Veichr
      EndIf
      fTarpes := Tarpes  ;  fTarclb := 'Vei'
   ElseIf fContrt == 'STO'
      fCntnum := Space(18)
   EndIf
   If fContrt == 'FL ' .Or. fContrt == 'LCL' .Or. fContrt == 'STO'
      fTarpes := Tarpes
      fTarclb := SubStr(Tarclb,1,1) + Lower(SubStr(Tarclb,2,2))
   EndIf

   fTarnum := If(fContrt == 'FCL' .Or. fContrt == 'VEI', Tarnum, Tarntd)
   fTarfta := If(fContrt == 'FCL' .Or. fContrt == 'VEI', Tarfta, Tarftd)
   fTarblt := Tran(Tarblt,'999999') + ' ' + fTarclb ;  fTarubi := tarubi

   Select( cNameTmp )

   If !Eof()
      Repla Cntcha With fCntnum , Tarnum With fTarnum
      Repla Tarfre With fTarfta , Tarbul With fTarblt
      Repla Tarpes With fTarpes , Tarubi With fTarubi
      If fContrt == 'VEI'
         Repla Volnfd With fVolnum + If(Empty( fVolite ), ' ', '-') + ;
         fVolite + ' ' + If(Empty(fVolite),Space(8), Dtoc(fVolfre)) + ;
         ' ' + fAgedes
      EndIf
      DbSkip()
   Else
      DbAppend()
      Repla Conite With fConite
      Repla Cntcha With fCntnum , Tarnum With fTarnum
      Repla Tarfre With fTarfta , Tarbul With fTarblt
      Repla Tarpes With ftarpes , Tarubi With fTarubi
      If fContrt == 'VEI'
         Repla Volnfd With fVolnum + If(Empty( fVolite ), ' ', '-') + ;
         fVolite + ' ' + If(Empty(fVolite),Space(8), Dtoc(fVolfre)) + ;
         ' ' + fAgedes
      EndIf
      DbSkip()
   EndIf
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Control48
   If nLine > 50
      If Conite == Conite1   ;  ? Repl("-",232)  ;   EndIf
      ? Padc("***** Contin£a *****",232)
      Eject   ;   nLine := 0   ;   nPag++   ;   CabRep48()
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep48
   ?Padr(Upper(NL_EMPRESA),40) + Space(175) + "PAGINA : " + Padl(nPag,8)
   ?Space(97) + "LIQUIDACION DE NAVE - " + 'Servicio ' + fSernum + Space(81) + "FECHA  : " + Dtoc(Date())
   ?fNomnav + Space(133) + "HORA   : " + Time()
   @04,00 Say Repli("-",232)
   ?Spac(8) + 'Conocimiento' + Spac(12) + 'Marcas y Contramarcas' + Spac(5)+;
    'Tra' + Spac(5) + 'CNT/CHASIS' + Spac(5) + 'Cantidad/Contenido/Peso'   +;
    ' ' + 'Tarjas' + '   ' + 'Fecha' + Spac(5) + 'Bultos' + Spac(6)       +;
    'Peso' + Spac(5) + 'Ubi' + ' ' + 'Volante' + Space(7) + 'Fecha' + Spac(7) +;
    'Agencia' + Spac(9) + 'P.Salida' + '  ' + 'Fecha' + '   ' + 'Peso Autor.' +;
    '  ' + 'Peso Ret.'
   @06,00 Say Repli("-",232)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure RemPernum
   DbGoto( nPos )    ;    fPersit := "1"
   DbSelect(M_FACTURAS, 1)  ;  DbGotop()

   Set Filter To Facsit == fFacsit

   DbSeek(fVolnum)
   While Volnum == fVolnum .And. !Eof()
      If Persit == fPersit
         fPernum := Pernum ; fFacfca := Facfca
         fFactpm := Factpm ; fFactpr := Factpr
         Select(cNameTmp)
         If !Eof()
            Repla Pernum With fPernum , Perfre With fFacfca
            Repla Factpm With fFactpm , Factpr With fFactpr
            DbSkip()
         Else  ;  DbAppend()
            Repla Conite With fConite
            Repla Pernum With fPernum , Perfre With fFacfca
            Repla Factpm With fFactpm , Factpr With fFactpr
            DbSkip() ; nPos2 := Recno()
         EndIf
         Select(M_FACTURAS)
      EndIf
      DbSkip()
   EndDo
   Set Filter To
   Select(cNameTmp)
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
*-Function Vis_Ok( fSernum )
*-   Priva lOkey := TRUE
*-   fSernum := Padl(Val(fSernum), 6,"0")
*-   If !Existe( M_SERVICIO, 1,fSernum )
*-      lOkey := FALSE
*-   EndIf
*-Return( lOkey )
