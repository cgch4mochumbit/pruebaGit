*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : Ta4G.prg                                                     *
* DESCRIPCION : Documento £nico de informaci¢n de manifiesto.                *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 29.08.97 al 29.08.97                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta4G
   Priva fSernum, cNameTmp, cFileTmp := FileTmp("DBF"), lSeguir:= TRUE
   Priva fSendto:= "2"

   Priva aFiles := { M_SERVICIOS, M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA, ;
                     M_CONTENEDOR, T_PUERTOS, TAB_GENERAL   }

   Priva aDbf   := { {"Conite", "C", 3, 0}, {"Conclm", "C", 2, 0}, ;
                     {"Codcnt", "C", 3, 0}, {"Condma", "C",23, 0}, ;
                     {"Puecod", "C", 6, 0}, {"Conmdr", "C",20, 0}, ;
                     {"Conhjo", "C",20, 0}, {"Concra", "C", 3, 0}, ;
                     {"Concon", "C",20, 0}, {"Merdes", "C",15, 0}, ;
                     {"Contbm", "N", 7, 0}, {"Contbr", "N", 7, 0}, ;
                     {"Contpm", "N",12, 2}, {"Contpr", "N",12, 2}, ;
                     {"Bulnok", "N", 5, 0}, {"Pesnok", "N", 6, 0}, ;
                     {"Bulflt", "N", 5, 0}, {"Bulsbr", "N", 5, 0}, ;
                     {"Pesflt", "N",10, 2}, {"Pessbr", "N",10, 2}  }

   cNameTmp := Left(cFileTmp, 8)     ;      DbCreate(cFileTmp, aDbf)

   If !Aopen(aFiles) .Or. !Netuse(cNameTmp,,FALSE)
      AClose(aFiles)   ;  Return
   EndIf

   Index On Conite To &cNameTmp

   ShowTecla({"Esc"}, {"Salir"}) ; Window(09,24,14,55," Informaci¢n de Manifiesto ")
   While lSeguir
      @11,27 Say "Enviar a  ¯" Get fSendto In Sendt2 Show 10
      @12,27 Say "Servicio  ¯" Get fSernum In Sernum View Sernum + ;
             ' ' + DARITEM(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') + ;
             ' V: '+Servje+ ' ' + Dtoc(Serflg) Ret Sernum Alias M_SERVICIO ;
             Valid !Empty(fSernum) .And. Vis_Ok( @fSernum )

      SetCursor( ON )  ;  Read  ;  SetCursor( OFF )

      If Lastkey() <> ESC  ;  Rep4G()
      Else     ;     lSeguir := FALSE
      EndIf
   EndDo
   Window()  ;  ShowTecla()
   Aclose(aFiles)  ;  ( cNameTmp )->( DbCloseArea() )
   Ferase(cFileTmp)    ;    Ferase(cNameTmp + ".ntx")
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep4G
   Local cFilter, lPrimer, cFiletxt := FileTmp()
   Priva fSeragm, fSernav, fSernma, fSerflg, fServje, fSerfud, fDesnav
   Priva fTerdes, fConite, fConclm, fCodcnt, fCondma, fPuecod, fConmdr, fAnitrt
   Priva fConhjo, fConcra, fConcon, fMerdes, fContrt, Conite1,  nRecno
   Priva fContbm := fContbr := fContbi := fContpm := fContpr := fContpi:= 0
   Priva fBulflt := fBulsbr := fPesflt := fPessbr := 0
   Priva nTotal1 := nTotal2 := nTotal3 := nTotal4 := nTotal9:= nTotal10:= 0
   Priva nTotal5 := nTotal6 := nTotal7 := nTotal8 := nLine := 0
   Priva nBulres := nPesres := 0, fBulnok := fPesnok := '    0', nPage := 1

   Mensaje(" Generando reporte "," Procesando ", C_ACCION)

   cFilter := "Consit != 'A'"

   DbSelect(M_SERVICIO, 1)

   If DbSeek(fsernum)
      fSeragm := DarItem(TAB_GENERAL,1,'25'+Seragm,'Grlids')
      fSernma := Tran(Sernma,'@R 9999-99999')
      fSerflg := Serflg  ;  fServje := Servje  ;  fSerfud := Serfud
      fDesnav := DARITEM(TAB_GENERAL,1,'03'+Sernav,'Upper(Grlids)')
      fTerdes := "A L M U S A"
   EndIf

   DbSelect(M_CONOCIMIENTO, 1)  ;   DbSeek(fSernum)

   While fSernum == Sernum .And. !Eof()
      If &cFilter
         fConite := Conite ; fConclm := Conclm ; fCondma := Condma
         fPuecod := Puecod
         fConmdr := Conmdr ; fConhjo := Conhjo ; fConcra := Concra
         fConcon := Concon ; lNoFoundFL:= .F.

         Dbselect(M_TRATOS, 1)  ;  DbSeek(fSernum+fConite)
         While fSernum+fConite == Sernum+Conite .And. !lNoFoundFL .And. !Eof()
            lNoFoundFL:= If(Contrt # "FL ",.T.,lNoFoundFL)
            DbSkip()
         End

         If lNoFoundFL
            Select(cNametmp) ;  DbAppend()

            Repla Conite With fConite               , Conclm With fConclm
            Repla Condma With SubStr(fCondma,1, 23) , Puecod with fPuecod
            Repla Conmdr With Substr(fConmdr,1, 20)
            Repla Conhjo With SubStr(fConhjo,1, 20) , Concra With fConcra
            Repla Concon With SubStr(fConcon,1, 20)
            DbAppend()
            Repla Conite With fConite
            Repla Condma With Substr(fCondma,24,46)
            Repla Conmdr With Substr(fConmdr,21,25)
            Repla Conhjo With Substr(fConhjo,21,25)
            Repla Concon With SubStr(fConcon,21,40)
            DbAppend()
            Repla Conite With fConite
            Repla Condma With Substr(fCondma,47,69)
            Repla Concon With SubStr(fConcon,41,60)
            DbAppend()
            Repla Conite With fConite
            Repla Condma With Substr(fCondma,70,90)
            Dbskip(-3)
            nRecno := Recno()
         EndIf

         Dbselect(M_TRATOS, 1)  ;  DbSeek(fSernum+fConite)

         fContrt := Contrt; fAnitrt:= ""
         If !(fContrt $ "STO VEI FL ")
            SeekCont()
         EndIf

         fCodcnt := If(!(fContrt $ "STO VEI FL "), 'CNT', Contrt)
         fMerdes := If(fContrt == 'VEI','AUTOMOVILES',DARITEM(M_MERCADERIA,1,fSernum+fConite+fContrt,'Merdes'))	

         While Sernum+Conite == fSernum+fConite .And. !Eof()
            If !(at(Contrt,fAnitrt) > 0)
               fAnitrt := fAnitrt + Contrt
            EndIf

            If Contrt == 'VEI'
               fContbm := fContbm + Contcn
               fContbr := fContbr + Contcr
            ElseIf Contrt # "FL "
               fContbm := fContbm + Contbm
               fContbr := fContbr + Contbr
            EndIf

            fContpm := fContpm + (Contpm-Conttm)
            fContpr := fContpr + (Contpr-Conttr)
            fContbi := fContbi + Contbi
            fContpi := fContpi + Contpi

            DbSkip()
         Enddo

         If fContrt # "FL "
            nBulres := fContbm - fContbr
            nPesres := fContpm - fContpr

            If nBulres > 0  ;  fBulflt := nBulres    ;   fBulsbr := 0
            Else            ;  fBulflt := 0 ; fBulsbr := Abs(nBulres)
            EndIf

            If nPesres > 0  ;  fPesflt := nPesres    ;   fPessbr := 0
            Else            ;  fPesflt := 0 ; fPessbr := Abs(nPesres)
            EndIf

            Select(cNameTmp)
            Repla Codcnt With SubS(fAnitrt,1,3)
            Repla Contbm With fContbm , Contbr With fContbr
            Repla Contpm With fContpm , Contpr With fContpr
            Repla Bulnok With fContbi , Pesnok With fContpi
            Repla Bulflt With fBulflt , Bulsbr With fBulsbr
            Repla Pesflt With fPesflt , Pessbr With fPessbr
            Repla Merdes With substr(fMerdes, 1,15)
            DbSkip()
            Repla Merdes With substr(fMerdes,16,30)
            Repla Codcnt With SubS(fAnitrt,4,3)
            DbSkip()
            Repla Codcnt With SubS(fAnitrt,7,3)
            DbSkip()
            Repla Codcnt With SubS(fAnitrt,10,3)

            nTotal1 := fContbm + nTotal1  ;  nTotal2 := fContbr + nTotal2
            nTotal3 := fContpm + nTotal3  ;  nTotal4 := fContpr + nTotal4
            nTotal5 := fBulflt + nTotal5  ;  nTotal6 := fBulsbr + nTotal6
            nTotal7 := fPesflt + nTotal7  ;  nTotal8 := fPessbr + nTotal8
            nTotal9 := fContbi + nTotal9  ;  nTotal10:= fContpi + nTotal10

            fContbi := fContpi := 0
            fContbm := fContbr := fContpm := fContpr := 0
            fBulflt := fBulsbr := fPesflt := fPessbr := 0
            nBulres := nPesres := 0
         EndIf

         Select(M_CONOCIMIENTO)
      EndIf
      DbSkip()
   EndDo

   Print_On(cFileTxt)  ;  ?? Typelet(L_CONDENSADO)  ;  CabRep4G()

   Select( cNameTmp )  ;  DbGotop()

   While !Eof()
      Conite1 := Conite ; lPrimer := TRUE
      While Conite1 == Conite .And. !Eof()
         ?' ' + Conclm + '  ' + Codcnt + ' ' + Condma + ' ' + Puecod + ' ' + ;
          Conmdr + ' ' + Conhjo + ' ' + Concra + ' ' + Concon + ' ' + Merdes + ' ' + ;
          If(Empty(Contbm), If(lPrimer,'      0', Space(7)),      Tran(Contbm,'999,999'))      + ' ' + ;
          If(Empty(Contbr), If(lPrimer,'      0', Space(7)),      Tran(Contbr,'999,999'))      + ' ' + ;
          If(Empty(Contpm), If(lPrimer,'        0.00', Space(12)),Tran(Contpm,'9,999,999.99')) + ' ' + ;
          If(Empty(Contpr), If(lPrimer,'        0.00', Space(12)),Tran(Contpr,'9,999,999.99')) + ' ' + ;
          If(Empty(Bulnok), If(lPrimer,'      0', Space(7)),      Tran(Bulnok,'999,999'))      + ' ' + ;
          If(Empty(Pesnok), If(lPrimer,'        0.00', Space(12)),Tran(Pesnok,'9,999,999.99')) + Spac( 9) +;
          If(Empty(Bulflt), If(lPrimer,'    0', Space(5)),      Tran(Bulflt,'9,999'))      + ' ' + ;
          If(Empty(Bulsbr), If(lPrimer,'    0', Space(5)),      Tran(Bulsbr,'9,999'))      + ' ' + ;
          If(Empty(Pesflt), If(lPrimer,'      0.00', Space(10)),Tran(Pesflt,'999,999.99')) + ' ' + ;
          If(Empty(Pessbr), If(lPrimer,'      0.00', Space(10)),Tran(Pessbr,'999,999.99'))
         nLine++  ; ContaLine()
         If lPrimer  ;  lprimer := FALSE  ;  EndIf
         DbSkip()
      EndDo
      If !Eof()
         ?Repl("-",233) ; nLine++  ;  ContaLine() ; lPrimer := TRUE
      EndIf
   EndDo

   ?Repl('-', 233)
   ?Space(113) + 'Totales ¯ ' + ;
    Tran(nTotal1,'999,999')      + ' ' + Tran(nTotal2 ,'999,999')      + ' ' + ;
    Tran(nTotal3,'9,999,999.99') + ' ' + Tran(nTotal4 ,'9,999,999.99') + ' ' + ;
    Tran(nTotal9,'999,999')      + ' ' + Tran(nTotal10,'9,999,999.99') + Spac( 9) + ;
    Tran(nTotal5,'9,999')        + ' ' + Tran(nTotal6 ,'9,999')       + ' ' + ;
    Tran(nTotal7,'999,999.99')   + ' ' + Tran(nTotal8 ,'999,999.99')
   ?Repl('-', 233)
   ?Padc("***** Fin del Reporte *****", 233)
   ??Typelet(L_CONDENSADO, FALSE)
   Eject ; Print_Off()  ; Mensaje()

   If fSendto == "3"
      cFilePDF:= "w"+SubS(Filetmp2('txt',PATH_XLS),2)
      Ferase(PATH_XLS+cFilePDF)
      FileCopy(cFileTxt,PATH_XLS+cFilePDF)
      uF:= FCreate(PATH_XLS+Left(cFilePDF,8)+".pd0")
      FClose(uF)
   Else
      ViewFile(cFileTxt,250,5,1,22,78)
   EndIf
   __DbZap()
   Ferase(cFileTxt)

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep4G()
   ?Space(94) + 'DOCUMENTO UNICO DE INFORMACION DEL MANIFIESTO' + Space(77) + 'P gina : ' + Padl(nPage, 8)
   ?Space(114) + '(DUIM)' + Space(96) + 'Fecha  : '+ Dtoc(Date())
   ?'Cia. Transportista        ¯ ' + Upper(fSeragm)+ Space(27) + 'Nombre del Medio de Transporte  ¯ ' + Padl(Upper(fDesnav),30) + Space(38) + 'Manifiesto Nø ¯ ' + fSernma
   ?'Fecha de llegada          ¯ ' + Dtoc(fSerflg) + Space(49) + 'Nø de Viaje                     ¯ ' + fServje + Space(58) + 'Almacen       ¯ ' + fTerdes
   ?'Fecha t‚rmino de descarga ¯ ' + Dtoc(fserfud) + Space(49) + 'Cant. Documentos de Transporte  ¯ ' + Space(68) + 'Servicio      ¯ ' + fSernum
   ?'+---+---+-----------------------+------+--------------------+--------------------+---+--------------------+---------------+---------------+-------------------------+----------------------------+---------------------------------+----+'
   ?'|Cod|Cod| Marcas y Contramarcas |C¢digo|    Documento de    |    Documento de    |Num|    Consignatario   |   Contenido   |    Bultos     |          Peso           |    Bultos en mal estado    |   Bultos faltos y/o sobrantes   |Obse|'
   ?'|Con|Tip|   Nro de contenedor   |Puerto|     Transporte     |     Transporte     |Det|                    |               +---------------+-------------------------+-------+------------+-------+---------------------------------|rvac|'
   ?'|Tip|Env|                       |Aerop.|        Madre       |        Hijo        |Adu|                    |               | Manif | Recep |   Manif.   |   Recep.   |Bultos |    Peso    |Acta de|Bult.|Bult.|  Peso    |  Peso    |ion |'
   ?'|Man|Emb|                       |Embarq|                    |                    |   |                    |               |       |       |            |            |       |            |Invent.|Falt.|Sobr.|  Falt.   |  Sobr.   |    |'
   ?'+---+---+-----------------------+------+--------------------+--------------------+---+--------------------+---------------+-------+-------+------------+------------+-------+------------+-------+-----+-----+----------+----------+----+'
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ContaLine()
   If nLine > 46
      If Conite1 == Conite  ;   ? Repl('-', 233)   ;  EndIf
      ?Padc('***** Continua *****', 233)
      Eject   ;   nLine := 0   ;   nPage++   ;   CabRep4G()
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure SeekCont()
   DbSelect(M_CONTENEDOR, 1)
   If DbSeek(fSernum+fConite+fContrt)
      Select(cNameTmp)
      While !Empty(Condma)
         DbSkip()
      EndDo
   EndIf

   Select(M_CONTENEDOR)

   While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
      fCntnum := Cntnum
      Select( cNameTmp )
      If !Eof()
         Repla Condma With Tran(fCntnum,'@R 9999 999999-9')
      Else
         DbAppend()
         Repla Conite With fConite
         Repla Condma With Tran(fCntnum,'@R 9999 999999-9')
      EndIf
      DbSkip()
      Select(M_CONTENEDOR)
      DbSkip()
   EndDo
   Select( cNameTmp )   ;   DbGoto( nRecno )
   Select(M_TRATOS)
Return

