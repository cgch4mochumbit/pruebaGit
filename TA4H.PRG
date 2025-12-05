*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : Ta4H.prg                                                     *
* DESCRIPCION : Nueva relaci¢n Detallada de Descarga.                        *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* DURACION    : Del 29.08.97 al 29.08.97                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 09/04/08 al 09/04/08                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta4h
   Local lSeguir := TRUE
   Priva fSernum, fTipcon, cNomTmp, lEnvioAduana, fNavDes, nnI, fSerori, fSernma
   Priva cFilTmp := FileTmp("DBF"), cFilCnt := Filetmp("DBF"), cHdr1, cGuia, aHdr1, aGuia
   Priva fSendto, cChr

   Priva aFiles := { M_SERVICIO, M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA,   ;
                     M_CONTENEDOR, M_VEHICULOS, T_TERMINALES, M_CON_VACIOS,;
                     M_CNT_VACIOS, H_CONTENEDOR, TAB_GENERAL }
   Priva aTitle := { "( Contenedores )", "( Carga Suelta )", "( Vehiculo )" }
   Priva aDbf   := { {"Sitprn","C", 1, 0} , {"Contpd","C", 1, 0} , ;
                     {"Contas","C", 5, 0} , {"Totcnt","N", 7, 0} , ;
                     {"Totblt","N", 7, 0} , {"Totvei","N", 7, 0} , ;
                     {"Ordnum","C", 6, 0} , {"Conexp","C", 6, 0} , ;
                     {"Confex","D", 8, 0} }

   Priva aCnt   := { {"TCONHJO","C", 25, 0}, {"TCNTNUM","C", 11, 0},;
                     {"TCNTTAM","C",  2, 0}, {"TCNTPBM","N", 12, 3},;
                     {"TCNTSLL","C", 15, 0}, {"TCNTCLB","C",  3, 0},;
                     {"TCNTTPO","C",  2, 0}, {"TCNTCNE","C",  1, 0},;
                     {"TCNTSCN","C",  1, 0}, {"TCONCON","C", 60, 0},;
                     {"TCNTIMO","C",  1, 0}}

   Priva aCondiCon:= {".T.",".T.","Atam02->Contpo == '10'","Atam02->Contpo <> '10'","Atam02->Contpo <> '10'"}
   Priva aCondiCnt:= {".T.","Cnttpo == 'P '","Cnttpo <> 'P '","Cnttpo <> 'P ' .and. (Cntclb $ 'FR .OT ')","Cnttpo <> 'P ' .and. !(Cntclb $ 'FR .OT ')"}
   Priva aTipoMerc:= {"","PELIGROSA","ANTICIPADA","SOBREDIMENSIONADA",""}
   Priva EsAPM:= "fSerori == '3' .and. !lEnvioAduana"

   cNomTmp := Left(cFilTmp, 8)  ;  DbCreate(cFilTmp, aDbf)
   cCntTmp := Left(cFilCnt, 8)  ;  DbCreate(cFilCnt, aCnt)

   If !Aopen(aFiles) .Or. !Netuse(cNomTmp,,FALSE) .Or. !Netuse(cCntTmp,,FALSE)
      AClose(aFiles)   ;  Return
   EndIf

   Index On SubStr(tCntNum,5,7) To &cCntTmp
   Select( cNomTmp )
   Index On Contpd+Contas+Ordnum To &cNomTmp

   ShowTecla({"Esc"},{"Salir"}) ; Window(10,24,15,55," Impresi¢n de Formatos ")
   While lSeguir
      @12,27 Say "Nro. de Servicio  ¯" Get fSernum In Sernum View Sernum +  ;
             ' ' + DARITEM(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') +  ;
             ' V: '+Servje+ ' ' + Dtoc(Serflg)+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,10)');
             Ret Sernum Alias M_SERVICIO ;
             Valid !Empty(fSernum) .And. Vis_Ok( @fSernum )
      @13,27 Say "Tipo Conocimiento ¯" Get fTipcon In Tipcon

      SetCursor( ON )  ;  Read  ;  SetCursor( OFF )

      If Lastkey() <> ESC
        fNavDes = DARITEM(M_SERVICIO,1,fSerNum, 'SerNav')
        fSernma:= (M_SERVICIO)->Sernma
        fNavDes = DARITEM(TAB_GENERAL,1,"03"+ fNavDes, 'Left(Grlids,30)')
        fSerori:= (M_SERVICIO)->Serori

        Rep4H()
      Else     ;     lSeguir := FALSE
      EndIf
   EndDo
   Window()  ;  ShowTecla()  ;  Aclose(aFiles)
   ( cNomTmp )->( DbCloseArea() )
   ( cCntTmp )->( DbCloseArea() )
   Ferase(cFilTmp) ;  Ferase(cNomTmp + '.NTX')
   Ferase(cFilCnt) ;  Ferase(cCntTmp + '.NTX')
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep4H
   Priva fConite, fContpd, fContas, fContrt, nRecno, Contpd1, Contas1, fDestas
   Priva Terdes1, fTotcnt :=  fTotblt :=  fTotvei := 0,  aCampos, aArray:= {}
   Priva aConte := {}, fOrdnum, fConexp, fConfex, fAuxnum
   If fTipcon == 'I'
      DbSelect(M_CONOCIMIENTO, 1)  ;  DbSeek(fSernum)

      While fSernum == Sernum .And. !Eof()
         If Consit != 'A'
            fConite := Conite ; fContpd := Contpd ; fContas := Contas
            fOrdnum := Ordnum ; fConexp := Conexp ; fConfex := Confex
            DbSelect(M_TRATOS, 1) ; DbSeek(fSernum+fConite)

            While fSernum+fConite == Sernum+Conite .And. !Eof()
               fContrt := Contrt
               If     fContrt != 'STO' .And. fContrt != 'VEI' ; fTotcnt := CntConta()
               ElseIf fContrt == 'STO'                        ; fTotblt := Contbm
               ElseIf fContrt == 'VEI'                        ; fTotvei := Contcn
               EndIf
               DbSkip()
            EndDo

            Select( cNomTmp )

            If DbSeek(fContpd + fContas+fOrdnum)
               fTotcnt := fTotcnt + Totcnt
               fTotblt := fTotblt + Totblt
               fTotvei := fTotvei + Totvei
               Repl Totcnt With fTotcnt , Totblt With fTotblt
               Repl Totvei With fTotvei      ;     DbCommit()
               Aadd(aArray[Recno()], fConite)
            Else
               DbAppend()
               Repl Confex With fConfex
               Repl Ordnum With fOrdnum , Conexp With fConexp
               Repl Contpd With fContpd , Contas With fContas
               Repl Totcnt With fTotcnt , Totblt With fTotblt
               Repl Totvei With fTotvei      ;     DbCommit()
               Aadd(aArray,{})
               Aadd(aArray[Recno()], fConite)
            EndIf
            fTotcnt := fTotblt := fTotvei := 0
            Select(M_CONOCIMIENTO)
         EndIf
         DbSkip()
      EndDo
      fTotcnt := Len(aConte)
   Else
      DbSelect(M_CON_VACIOS, 1)  ;  DbSeek(fSernum)
      While fSernum == Sernum .And. !Eof()
         If Consit != 'A'
            fConite := Conite ; fContpd := Contpd ; fContas := Contas
            DbSelect(M_CNT_VACIOS, 1) ; DbSeek(fSernum+fConite)
            While fSernum+fConite == Sernum+Conite .And. !Eof()
               fTotcnt++
               DbSkip()
            EndDo

            Select( cNomTmp )

            If DbSeek(fContpd + fContas)
               fTotcnt := fTotcnt + Totcnt
               Repl Totcnt With fTotcnt   ;   DbCommit()
               Aadd(aArray[Recno()], fConite)
            Else  ;  DbAppend()
               Repl Contpd With fContpd , Contas With fContas
               Repl Totcnt With fTotcnt      ;     DbCommit()
               Aadd(aArray,{})
               Aadd(aArray[Recno()], fConite)
            EndIf
            fTotcnt := 0
            Select(M_CON_VACIOS)
         EndIf
         DbSkip()
      EndDo
   EndIf

   aCampos := {"' '+Sitprn+'  '+Contpd+' '+" + ;
               "Contas+' '+Conexp+' '+Dtoc(Confex)+'  '+Tran(Totcnt,'9999,999') + " + ;
               "' '+Tran(Totblt,'9,999,999')+' '+Tran(Totvei,'9999,999')+' '+Ordnum+' '"}

   Select( cNomTmp )  ;  DbGotop()  ;  Window(8,7,18,72," Servicio : "+fSernum)

   ShowTecla({"Esc","Enter","F5","F7","F8"},{"Salir","(Des)Marcar","Preliminar","Imprimir","Envio a Aduanas"})
   @9, 8 Say '   T Puert N.Aut. Fec.Aut.  Nro.CTN   Nro.BUL  Nro.VEI  Orden'
   @10,7 Say 'Ã' + Repl('Ä' ,64) + '´' Color C_INTENSO

   DbEdit(11,8,17,71, aCampos, "CtrCursor",,"","",,"")
   Zap       ;       ShowTecla()      ;       Window()
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CtrCursor(nMod, nCam)
   Priva nKey := Lastkey()
   Priva cCondi:= "'"+Chr(nKey)+"' == "+If(nKey == F8,"'"+Chr(F8)+"' .and. fTipcon+Contpd == 'ID'","'"+Chr(F5)+"'"), nResult := 1

   If     nMod == 0       ; nResult := 1
   ElseIf nMod == 1 .Or. nMod == 2  ;  Tone(300)

   ElseIf nKey == ESC   ;   nResult := 0

   ElseIf nKey == ENTER
      Repl Sitprn With If(Empty(Sitprn), 'û', ' ')
      Dbcommit()           ;          nResult := 2

 *-ElseIf &cCondi .and. Totcnt+Totblt+Totvei > 0 .and. GetAut(.T.)
   ElseIf &cCondi .and. Totcnt+Totblt+Totvei > 0
      fTotcnt := Totcnt ; fTotblt := Totblt  ; fTotvei := Totvei; lGenEnvio:= .F.
      Contpd1 := Contpd ; Contas1 := Contas  ; nRecno := Recno()
      fAuxnum:= fOrdnum:= Ordnum; fConexp := Conexp; fConfex:= Confex
      lEnvioAduana:= nKey == F8; fSendto:= "2"; cChr:= " "
      If lEnvioAduana
         If Val(fConexp) > 0
            Error("Orden "+fOrdnum+" ya esta numerada, verifique")
         Else
            If !Empty(fOrdnum)
               If Multibox("¨ Reenviar orden "+fOrdnum+" a la Aduana ?",;
                           " Confirme ",{" Si "," No "},C_TABLA) == 1
                  ProViewFile(); lGenEnvio:= .T.
               EndIf
            Else
               ProViewFile(); lGenEnvio:= .T.
            EndIf
            If lGenEnvio
               If Len(aHdr1) > 0 .and. Len(aGuia) > 0
                  MultiBox("Transferencia realizada", " Mensaje ", {" Ok "}, C_TABLA)
               Else
                  Error("Error al momento de generar archivos a la Aduana, verifique")
               EndIf
            EndIf
         EndIf
      Else
         ProViewFile()
      EndIf
      nResult:= 2
 *-ElseIf nKey == F7 .And. !Empty(Sitprn) .And. Totcnt+Totblt+Totvei > 0 .and. GetAut(.T.)
   ElseIf nKey == F7 .And. !Empty(Sitprn) .And. Totcnt+Totblt+Totvei > 0
      fTotcnt := Totcnt ; fTotblt := Totblt ;  fTotvei := Totvei
      Contpd1 := Contpd ; Contas1 := Contas ;  nRecno := Recno()
      fAuxnum:= fOrdnum:= Ordnum  ; fConexp := Conexp  ; fConfex:= Confex
      lEnvioAduana:= .F.
      ProPrntFile()
      Repl Sitprn With ' '
      Dbcommit()      ;        nResult := 2
   EndIf
Return( nResult )
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function Conver( cChar )
Return(If(cChar=='I','Indirecta',If(cChar=='D','Directa  ',Space(9))))
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProViewFile()
   Local cFiltxt := FileTmp()

   Mensaje(" Generando Documentos ", " Procesando ", C_ACCION)

   aGuia:= {}
   If !lEnvioAduana; Print_On( cFiltxt ); EndIf
   Form1()

   If fTotcnt > 0
      oF:= 1+If(&EsAPM,4,0)
      oI:= 1+If(&EsAPM,1,0)

      For nnI:= oI To oF
          Form3()
      Next
   EndIf

   If fTotblt > 0 ;   Form4()  ;  EndIf
   If fTotvei > 0 ;   Form5()  ;  EndIf
   If !lEnvioAduana; Print_Off(); EndIf
   Mensaje()
   If !lEnvioAduana
      Viewfile(cFiltxt,160,5,1,22,78)
      Ferase( cFiltxt )
   Else
      fTipo_Envio:= ""
      aHdr1:= Split(cHdr1,Chr(ENTER))
    *-aGuia:= Split(cGuia,Chr(ENTER))

      Print_On(PATH_TA+"MAILBOX\Envctr01.txt")
      ?? COD_TER+Dtos(Date())+Str(Len(aHdr1),6)+Spac(30)+PadR(CASILLA+COD_TER,16)
      ?? CLAVE+Spac( 6)+TIPO_OPER+Spac(27)+CEMPSOFT; ?
      ?? COD_TER+Dtos(Date())+Str(Len(aGuia),6)+Spac(30)+PadR(CASILLA+COD_TER,16)
      ?? CLAVE+Spac( 6)+TIPO_OPER+Spac(27)+CEMPSOFT
      Print_Off()

      Print_On(PATH_TA+"MAILBOX\Duimguia.txt")
      For _m:= 1 To Len(aGuia)
          aTmp:= Split(aGuia[_m],";")
          If Empty(fTipo_Envio)
             fTipo_Envio:= aTmp[Len(aTmp)]
          Else
             If fTipo_Envio <> "3"
                fTipo_Envio:= If(fTipo_Envio <> aTmp[Len(aTmp)],"3",fTipo_Envio)
             EndIf
          EndIf
          For _n:= 1 To Len(aTmp)
              ?? aTmp[_n]
          Next
          ?
      Next
      Print_Off()

      Print_On(PATH_TA+"MAILBOX\Duimhdr1.txt")
      For _m:= 1 To Len(aHdr1)
          aTmp:= Split(aHdr1[_m],";")
          aTmp[17]:= fTipo_Envio
          aTmp[9]:= Str(Len(aGuia),3)
          For _n:= 1 To Len(aTmp)
              ?? aTmp[_n]
          Next
          ?
      Next
      Print_Off()

   EndIf
   Select( cNomTmp )
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProPrntFile()
   Local cFiltxt := FileTmp(), nCopias := 9, nFormat := ' ', lSeguir := TRUE

   ShowTecla({"Esc"},{"Salir"})  ;  Window(09,23,17,56, ' Numero de copias ')

   While lSeguir
      fSendto:= "1"
      @11,25 Say "Enviar a  ¯" Get fSendto In Sendto Show 15 When .F.
      @12,25 Say 'Autorizac ¯'
      @12,37 Say fConexp+' - '+Dtoc(fConfex) Color C_INTENSO
      @13,25 Say 'Orden     ¯'
      @13,37 Say fOrdnum Color "I"
      @14,25 Say 'Formato   ¯' Get nFormat In Numfor Show 15
      @15,25 Say 'Nø Copias ¯' Get nCopias Pict '9999' Valid nCopias > 0

      SetCursor( ON )  ; Read ; SetCursor( OFF )

      If Lastkey() == ESC ; lSeguir := FALSE
      Else
         cChr:= If(fSendto == "2",' ',';')
         If (nFormat=='3' .And. fTotcnt=0) .Or.;
            (nFormat=='4' .And. fTotblt=0) .Or.;
            (nFormat=='5' .And. fTotvei=0)
            Error('No existe Informaci¢n, verifique por favor.')
         Else
            Mensaje(" Generando Documentos ", " Procesando ", C_ACCION)

            Print_On( cFiltxt )
            If     nFormat == '1'   ; Form1()
            ElseIf nFormat == '2'   ; Form1()
            ElseIf nFormat == '3'

            oF:= 1+If(&EsAPM,4,0)
            oI:= 1+If(&EsAPM,1,0)

            For nnI:= oI To oF
                Form3()
            Next

            ElseIf nFormat == '4'   ; Form4()
            ElseIf nFormat == '5'   ; Form5()
            EndIf
            Print_Off()   ;   Mensaje()

            If fSendto == "1"
               CreaXls(PATH_XLS,cFilTxt,180)
            Else
               If Upper(DIS_SAL) <> "TXT"
                  PrintFile(cFiltxt, nCopias); Ferase( cFiltxt )
               EndIf
            EndIf

         EndIf
      EndIf
   EndDo
   Window()          ;       ShowTecla()
   Select( cNomTmp )
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Form1()
   Local Titulo1, Titulo2, Titulo3, Titulo4, Titulo5
   Local Titulo6, Titulo7, Titulo8, Titulo9, TituloA
   Local Destpd1, Destpd2, fTersal, fTerdes, fSerflg, fSernma
   Local fNumcnt, fNumblt, fNumvei, Terdes1, Codter1, fDesagm, Desagm1
   Public fDesnav
   DbSelect(M_SERVICIO, 1)  ;  DbSeek( fSernum )

   Destpd1 := If(Contpd1 == 'D', 'X', ' ')
   Destpd2 := If(Contpd1 == 'I', 'X', ' ')
   fTersal := DARITEM(T_TERMINALES,1, Contas1, 'Taldes')
   Codter2 := Contas1
   fTerdes := 'Almacenes Mundo S.A.'
   fDesnav := DARITEM(TAB_GENERAL,1,'03' + Sernav,'Padr(Upper(Grlids),28)')
   fSerflg := Padr(Fecha(Serflg),28) ; fSernma := Padr(Tran(Sernma,'@R 9999-99999'),28)
   fDesagm := DARITEM(TAB_GENERAL,1,'25' + Seragm,'Grlids')

   Select( cNomTmp )

   fNumcnt := Padr(Alltrim(Padl(Upper(NumToChar(Totcnt)),23)) + '(' + Alltrim(Str(Totcnt)) + ')', 28)
   fNumblt := Padr(Alltrim(Padl(Upper(NumToChar(Totblt)),23)) + '(' + Alltrim(Str(Totblt)) + ')', 28)
   fNumvei := Padr(Alltrim(Padl(Upper(NumToChar(Totvei)),23)) + '(' + Alltrim(Str(Totvei)) + ')', 28)

   Terdes1 := 'ALMACENES MUNDO S.A.'
   Codter1 := '3306'
   Desagm1 := Upper(fDesagm)

   If !lEnvioAduana
      If fSendto == "2"
         ?? Typelet(L_CONDENSADO,.T.)
         ? ; ? ; ? ; ?
         ? Padl("Servicio ¯ " + fSernum,118 )
         ? "+"+Repl("-",29)+"+"+Repl("-",43)+"+"+Repl("-",44)+"+"
         ? "|"+Space(6)+"DESCARGA DIRECTA"+Space(7)+"|"+Space(15)+"VøBø DETALLE"+Space(16)+"|REGISTRO DE ADUANAS"+Space(25)+"|"
         ? "|"+Space(12)+"+---+"+Space(12)+"|"+Space(43)+"|"+Space(44)+"|"
         ? "|"+Space(12)+"| "+Destpd1+" |"+Space(12)+"|"+Space(43)+"|NUMERO: "+fConexp+Space(30)+"|"
         ? "+"+Repl("-",29)+"+"+Space(43)+"|"+Space(44)+"|"
         ? "|"+Space(5)+"DESCARGA INDIRECTA"+Space(6)+"|"+Space(43)+"|FECHA: "+Dtoc(fConfex)+Space(29)+"|"
         ? "|"+Space(12)+"+---+"+Space(12)+"|"+Space(43)+"|"+Space(44)+"|"
         ? "|"+Space(12)+"| "+Destpd2+" |"+Space(12)+"|"+Space(43)+"|"+Space(44)+"|"
         ? "+"+Repl("-",29)+"+"+Repl("-",15)+"+"+Repl("-",12)+"+"+Repl("-",14)+"+"+Repl("-",29)+"+"+Repl("-",14)+"+"
         ? "|"+Padr("TERMINAL DE ALMACENAMIENTO SALIDA",45)+"|"+Padr("CODIGO",12)+"|"+Padr("TERMINAL DE ALMACENAMIENTO DESTINO",44)+"|"+Padr("CODIGO",14)+"|"
         ? "|"+Padr(fTersal,45)+"|"+Padr(CodTer2,12)+"|"+Padr(fTerdes,44)+"|" +Padr(CodTer1,14)+"|"
         ? "+"+Repl("-",45)+"+"+Repl("-",12)+"+"+Repl("-",15)+"+"+Repl("-",28)+"+"+Repl("-",14)+"+"
         ? "|"+Padr("NOMBRE DE LA NAVE",45)+"|"+Padr("FECHA DE LLEGADA",28)+"|"+Padr("NUMERO DE MANIFIESTO",43)+"|"
         ? "|"+Padr(fDesnav,45)+"|"+Padr(fSerflg,28)+"|" +Padr(fSernma,43)+"|"
         ? "+"+Repl("-",45)+"+"+Repl("-",28)+"+"+Repl("-",43)+"+"
         ? "|"+Padr("NøDE CONTENEDORES LLENOS",45)+"|"+Padr("NøDE BULTOS",28)+"|"+Padr("NøDE VEHICULOS",43)+"|"
         ? "|"+Padr(fNumcnt,45)+"|"+Padr(fNumblt,28)+"|" +Padr(fNumvei,43)+"|"
         ? "+"+Repl("-",45)+"+"+Repl("-",12)+"+"+Repl("-",15)+"+"+Repl("-",43)+"|"
         ? "|"+Padr("DECLARANTE:",58)+"|"+Padr("AUTORIZACION:",59)+"|"
         ? "|"+Padr("INFORMACION PROPORCIONADA POR LA AGENCIA MARITIMA",58)+"|"+Space(59)+"|"
         ? "|"+Padr(Desagm1,58)+"|"+Space(59)+"|"
         ? "|"+Space(58)+"|"+Space(59)+"|"
         ? "|"+Padl("--------------------   ",58)+"|"+Padl("--------------------   ",59)+"|"
         ? "|"+Padl("       Firma           ",58)+"|"+Padl("       Firma           ",59)+"|"
         ? "+"+Repl("-",58)+"+"+Repl("-",59)+"+"
         ? "+"+Repl("-",118)+"+"
         ? "|"+Padr("CONTROL DE RETIRO:",118)+"|"
         ? "+"+Repl("-",14)+"+"+Repl("-",13)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",44)+"+"
         ? "|"+Padc("SECCION TPC",14)+"|"+Padc("FECHA",13)+"|"+Padc("CANTIDAD DE",14)+"|"+Padc("N DE",14)+"|"+Padc("N DE BULTOS",14)+"|"+Padc("SELLO Y FIRMA DEL CONTROL PARCIAL",44)+"|"
         ? "|"+Padc("TURNO/SERV",14)+"|"+Space(13)+"|"+Padc("NOTA TARJA",14)+"|"+Padc("CONTENED.",14)+"|"+Padc("/VEHICULOS",14)+"|"+Space(44)+"|"
         For i = 1 to 5
         ? "+"+Repl("-",14)+"+"+Repl("-",13)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",44)+"+"
         ? "|"+Space(14)+"|"+Space(13)+"|"+Space(14)+"|"+Space(14)+"|"+Space(14)+"|"+Space(44)+"|"
         ? "|"+Space(14)+"|"+Space(13)+"|"+Space(14)+"|"+Space(14)+"|"+Space(14)+"|"+Space(44)+"|"
         Next
         ? "+"+Repl("-",14)+"+"+Repl("-",13)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",14)+"+"+Repl("-",44)+"+"
         ? "|"+Padr("DILIGENCIA FINAL DE SALIDA",118)+"|"
         ? "|"+Space(118)+"|"
         for i = 1 to 3
         ? "|  "+Repl(".",114)+"  |"
         Next
         ? "|"+Space(118)+"|"
         ? "|"+Padl("---------------------------------  ",118)+"|"
         ? "|"+Padl("  Firma y Sello oficial Aduanas    ",118)+"|"
         ? "+"+Repl("-",118)+"Ù"
         ?? Typelet(L_CONDENSADO,.F.)
         Eject
      EndIf
   Else
      cHdr1:= cGuia:= ""
      Select(M_SERVICIO)
      If Empty(fOrdnum) .and. Recordlock()
         Repl Sercrd with Sercrd+1, Imgflg with Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
         fOrdnum:= PadL(Val(Sernum),5,'0')+Str(Sercrd,1)
         (cNomTmp)->Ordnum:= fOrdnum
      EndIf
      cHdr1:= Seradu+";"+Str(Year(Serfre),4)+";"+fOrdnum+";17;1;"+Spac( 8)+";"+Seragm+";"
      cHdr1+= Spac(75)+";"+Spac( 3)+";"+Spac(13)+";"+Seradu+";"+Left(Sernma,4)+";"
      cHdr1+= PadL(allTrim(SubS(Sernma,5)),5,'0')+";"+COD_TER+";"+Left(fDesnav,25)+";"+Spac(22)+";"
      cHdr1+= " ;"+Spac(22)+Chr(ENTER)
      Select( cNomTmp )
   EndIf

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Form3()
   Priva nLine := 0, nPage := nIte := 1, Conite1
   Priva fCntnum, fConhjo, fCntpbm, fCnttam, fContrt, Contrt1, fCntclb, fCntimo
   Priva fConcon, fCnttpo, fCntcne, fCntscn

   (cCntTmp)->(__DbZap())

   For I := 1 To Len(aArray[nRecno])
      Conite1 := aArray[nRecno][I]
      If fTipcon == 'I'
         fConhjo := DARITEM(M_CONOCIMIENTO,1,fSernum+Conite1,'allTrim(Conhjo)')
         fConcon := allTrim((M_CONOCIMIENTO)->Concon)
         If (M_CONOCIMIENTO)->Ordnum == fAuxnum .and. &(aCondiCon[nnI])
            SaveOrdnum()
            DbSelect(M_TRATOS, 1)    ; DbSeek(fSernum+Conite1)
            While fSernum+Conite1 == Sernum+Conite .And. !Eof()
               fContrt := Contrt
               If fContrt != 'STO' .And. fContrt != 'VEI'
                  DbSelect(M_CONTENEDOR, 1) ; Dbseek(fSernum+Conite1+fContrt)
                  While fSernum+Conite1+fContrt == Sernum+Conite+Contrt .And. !Eof()
                     If &(aCondiCnt[nnI])
                        fCntnum := Cntnum ; fCntpbm := Cntpbm
                        fCnttam := Cnttam ; Contrt1 := Contrt; fCntimo:= Cntimo
                        fCntsll := If(!Empty(Cntsll_2),Cntsll_2,Cntsll) ; fCntclb := Cntclb
                        fCnttpo := Cnttpo ; fCntcne := Cntcne; fCntscn:= Cntscn

                        If lEnvioAduana
                           cGuia:= ""
                           cGuia+= Left(cHdr1,19)+" ;"+PadR(allTrim(fConhjo),25,' ')+";"
                           cGuia+= Left((M_CONOCIMIENTO)->Concra,3)+";"+Left((M_CONOCIMIENTO)->Puecod,5)+";"
                           cGuia+= Spac(10)+";"+Spac(15)+";"+Spac(105)+";"
                           cGuia+= PadR(allTrim(fCntnum),50)+";"+Spac(120)+";"
                           cGuia+= PadR("Tm: "+fCnttam+", Pbm: "+Tran(fCntpbm,'@R 999,999.999')+" Prec: "+fCntsll,70)+";"
                           cGuia+= Spac(351)+";09;   ;1"
                           aadd(aGuia,cGuia)
                        EndIf

                        Select(cCntTmp)
                        If RecordAdd()
                           Repl tConHjo with fConHjo, tCntNum with fCntNum
                           Repl tCntTam with fCntTam, tCntpbm with fCntpbm
                           Repl tCntsll with fCntsll, tCntclb with fCntclb
                           Repl tCntimo with fCntimo, tConcon With fConcon
                           Repl tCnttpo With fCnttpo, tCntcne With fCntcne
                           Repl tCntscn With fCntscn
                           DbCommit(); DbUnlock()
                        EndIf
                        DbSelect(M_CONTENEDOR)
                     EndIf
                     DbSkip()
                  EndDo
                  Select(M_TRATOS)
               EndIf
               DbSkip()
            EndDo
         EndIf
      Else
         fConhjo := DARITEM(M_CON_VACIOS,1,fSernum+Conite1,'Conmdr')
         DbSelect(M_CNT_VACIOS, 1)  ;  DbSeek(fSernum+Conite1)
         While fSernum+Conite1 == Sernum+Conite .And. !Eof()
            fCntnum := Cntnum ; fCntpbm := Cnttar; fCntclb := Cnttpo
            fCnttam := Cnttam ; Contrt1 :=  'EMT'
            PrintDetalle()
            DbSkip()
         EndDo
      EndIf
   Next

   If !lEnvioAduana .and. (cCntTmp)->(RecC()) > 0
      Select(cCntTmp);    dbGotop()
      If fSendto == "2"
         ?? Typelet(L_DRAFT,.T.)
      EndIf
      Head4h(3)
      Do While !Eof()
        If fSendto == "2"
           ?'+---+-------------------------+-------------+---+--+-----------+---------------+---+'
           ?'|' + Padl(nIte,3) + '|' + tConhjo + '| ' + tCntnum + ' |' + tCntclb + '|' + tCnttam + '|'+ Tran(tCntpbm,'999,999.99')+ ' |'+ tCntsll +'| '+ If(!Empty(tCntimo),"S"," ") +' |'
        Else
           ? Padl(nIte,3)+cChr+tConhjo+cChr+tConcon+cChr+tCntnum+cChr+tCntclb+cChr+tCnttam+cChr+Tran(tCntpbm,'999999.99')+cChr+tCntsll+cChr+If(!Empty(tCntimo),"S"," ")+cChr+tCnttpo+cChr+tCntcne+cChr+tCntscn
        EndIf
        nLine+=2 ; nIte++
        If fSendto == "2" .and. nLine > 44
           Eject  ; nLine := 0 ; nPage++ ;  Head4h(3)
        EndIf
        dbSkip()
      Enddo
      If fSendto == "2"
         ?'+---+-------------------------+-------------+---+--+-----------+---------------+---+'
         Eject
      EndIf
   EndIf

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrintDetalle()
   If fSendto == "2"
      ?'+---+-------------------------+-------------+---+--+-----------+---------------+---+'
      ?'|' + Padl(nIte,3) + '|' + fConhjo + '| ' + fCntnum + ' | '+ tCntclb + '|' + fCnttam + '|'+ Tran(fCntpbm,'999,999.99')+ ' |'+ tCntsll +'| '+ If(!Empty(tCntimo),"S"," ") +' |'
   Else
      ? Padl(nIte,3)+cChr+tConhjo+cChr+tCntnum+cChr+tCntclb+cChr+tCnttam+cChr+Tran(tCntpbm,'999999.99')+cChr+tCntsll+cChr+If(!Empty(tCntimo),"S"," ")
   EndIf
   nLine := nLine+2 ; nIte++
   If fSendto == "2" .and. nLine > 44
      Eject  ; nLine := 0 ; nPage++ ;  Head4h(3)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Head4h(nForm)
   ? PadR(Upper(DS_EMPRESA),25)+Spac( 9)
   ?? 'A N E X O  I'
   If fSendto == "2"
      ?'Servicio ¯ ' + fSernum + Padc(aTitle[nForm-2],47) + 'PAGINA : ' + Padl(nPage, 5)
      ?'+--------------------------------------+---------------------------------------+'
      ?'|NAVE:' + fNavDes +              '   |REGISTRO ADUANAS:                      |'
      ?'|                                      |                                       |'
      ?'|RELACION CARGA DETALLADA              |NUMERO: '+fConexp+Spac(25)+'|'
      ?'|'+If(nForm=3,PadR(aTipoMerc[nnI],38),Spac(38))+'|                                       |'
      ?'|                                      |FECHA : '+Dtoc(fConfex)+Spac(23)+'|'
      ?'+--------------------------------------+---------------------------------------+'
   Else
      ?'Servicio:'+cChr + fSernum +cChr+ aTitle[nForm-2]
      ?'Manifiesto:'+cChr+fSernma
      ?'NAVE:'+cChr+ fNavDes +cChr+'REGISTRO ADUANAS:'
      ?'RELACION CARGA DETALLADA'+cChr+cChr+'NUMERO:'+cChr+fConexp
      ? If(nForm=3,aTipoMerc[nnI],"")
      ? cChr+cChr+'FECHA:'+cChr+Dtoc(fConfex)
   EndIf

   If nForm=3
      If fSendto == "2"
         ?'+---+-------------------------+-------------+---+--+-----------+---------------+---+'
         ?'|Nro|     B.L/Guia Aerea      | CONTENEDOR  |TP |TM|   PESO    |   PRECINTOS   |IMO|'
      Else
         ?'Nro'+cChr+'B.L/Guia Aerea'+cChr+'Consignatario'+cChr+'Contenedor'+cChr+'Tipo'+cChr+'Tam'+cChr+'Peso'+cChr+'Precintos'+cChr+'IMO'+cChr+'T.Mer'+cChr+'CE'+cChr+'Scan'
      EndIf
   ElseIf nForm=4
      If fSendto == "2"
         ?'+---+---------------------+-----------------------------+--------+-------------+'
         ?'|Nro|   B.L/Guia Aerea    |     MARCAS/CONTRAMARCAS     |CANTIDAD|    PESO     |'
      Else
         ?'Nro'+cChr+'B.L/Guia Aerea'+cChr+'MARCAS/CONTRAMARCAS'+cChr+'CANTIDAD'+cChr+'PESO'
      EndIf
   ElseIf nForm=5
      If fSendto == "2"
         ?'+---+--------------------+---------------------+------------------+------------+'
         ?'|Nro|   B.L/Guia Aerea   | MARCAS/CONTRAMARCA  |      CHASIS      |   PESO     |'
      Else
         ?'Nro'+cChr+'B.L/Guia Aerea'+cChr+'MARCAS/CONTRAMARCA'+cChr+'CHASIS'+cChr+'PESO'
      EndIf
   Endif
Return



*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Form4()
   Local Conite1, fHjo, fContrt, fTrt, fPes, fCan, fMar
   Local aCampos  := { {"Hjo","C", 20, 0} , {"Trt","C", 3, 0} , ;
                       {"Pes","N",10, 2 } , {"Can","N", 5, 0} , ;
                       {"Mar","C",28, 0 }   }
   Priva nLine := 0, nPage := nIte := 1, cNameTmp, cFileTmp := FileTmp("DBF")

   cNameTmp := Left(cFiletmp,8)   ;   DbCreate(cFiletmp, aCampos)

   If !Netuse(cNameTmp,,FALSE)  ;  Return  ;  EndIf

   Index On Trt To &cNameTmp

   For I := 1 To Len(aArray[nRecno])
      Conite1 := aArray[nRecno][I]
      fHjo := DARITEM(M_CONOCIMIENTO,1,fSernum+Conite1,'Conhjo')
      If (M_CONOCIMIENTO)->Ordnum == fAuxnum .Or. Empty(fAuxnum)
         SaveOrdnum()
       *-fMar := (M_CONOCIMIENTO)->ConDma
         DbSelect(M_TRATOS, 1)  ;  DbSeek(fSernum+Conite1)

         While fSernum+Conite1 == Sernum+Conite .And. !Eof()
            fContrt := Contrt
            If fContrt == 'STO'
               DbSelect(M_MERCADERIA, 1) ; Dbseek(fSernum+Conite1+fContrt)
               While fSernum+Conite1+fContrt == Sernum+Conite+Contrt .And. !Eof()
                  fTrt := Contrt ; fPes := Merpes
                  fCan := Merblt
                *-fMar := Padl(Merdes, 18)
                  fMar := Merdes+Merdes_2

                  If lEnvioAduana
                     cGuia:= ""
                     cGuia+= Left(cHdr1,19)+" ;"+PadR(allTrim(fHjo),25,' ')+";"
                     cGuia+= Left((M_CONOCIMIENTO)->Concra,3)+";"+Left((M_CONOCIMIENTO)->Puecod,5)+";"
                     cGuia+= Spac(10)+";"+Str(fCan,15,3)+";"+Spac(105)+";"
                     cGuia+= Spac(50)+";"+Spac(120)+";"
                     cGuia+= PadR(allTrim(fMar),70)+";"
                     cGuia+= Spac(351)+";99;"+If(Merclm <> "VEI",Merclb,Merclm)+";2"
                     aadd(aGuia,cGuia)
                  EndIf

                  Select( cNameTmp )  ; DbAppend()

                  Repla Hjo With fHjo
                  Repla Trt With fTrt    ,    Pes With fPes
                  Repla Can With fCan    ,    Mar With fMar
                  DbCommit()
                  Select(M_MERCADERIA)
                  DbSkip()
               EndDo
            EndIf
            Select(M_TRATOS)
            DbSkip()
         EndDo
      EndIf
   Next

   If !lEnvioAduana
      Select( cNameTmp )  ;  DbGotop()  ;  Head4h(4)
      While !Eof()
          If fSendto == "2"
             ?'+---+---------------------+-----------------------------+--------+-------------+'
             ?'|'+Padl(nIte,3) + '| '+Hjo + '| '+Mar + '|  '+Tran(Can,'99,999') + '| '+Tran(Pes,'9,999,999.99') + '|'
          Else
             ? Padl(nIte,3)+cChr+Hjo+cChr+Mar+cChr+Tran(Can,'99999')+cChr+Tran(Pes,'9999999.99')
          EndIf
          nLine := nLine + 2 ; nIte++
          If fSendto == "2" .and. nLine > 44
             ?'+---+---------------------+-----------------------------+--------+-------------+'
             Eject  ; nLine := 0 ; nPage++ ;  Head4h(4)
          EndIf
          DbSkip()
      EndDo
      If fSendto == "2"
         ?'+---+---------------------+-----------------------------+--------+-------------+'
         Eject
      EndIf
   EndIf
   ( cNameTmp )->( DbCloseArea() )
   Ferase( cFileTmp ) ; Ferase(cNameTmp + '.NTX')
Return


Procedure Form5()
   Local Conite1, fHjo, fContrt, fTrt, fPes, fCan, fMar, aVei:= {}, nVei:= 0
   Local aCampos  := { {"Hjo","C", 20, 0} , {"Trt","C", 3, 0} , ;
                       {"Pes","N", 10, 2} , {"Can","N", 5, 0} , ;
                       {"Mar","C", 18, 0} , {"Des","C",21, 0}  }
   Priva nLine := 0, nPage := nIte := 1, cNameTmp, cFileTmp := FileTmp("DBF")

   cNameTmp := Left(cFiletmp,8)   ;   DbCreate(cFiletmp, aCampos)

   If !Netuse(cNameTmp,,FALSE)  ;  Return  ;  EndIf

   Index On Trt To &cNameTmp

   For I := 1 To Len(aArray[nRecno])
      Conite1 := aArray[nRecno][I]
      fHjo := DARITEM(M_CONOCIMIENTO,1,fSernum+Conite1,'Conhjo')
      If (M_CONOCIMIENTO)->Ordnum == fAuxnum .Or. Empty(fAuxnum)
         SaveOrdnum()
         fDes := (M_CONOCIMIENTO)->ConDma
         DbSelect(M_TRATOS, 1)  ;  DbSeek(fSernum+Conite1)

         While fSernum+Conite1 == Sernum+Conite .And. !Eof()
            fContrt := Contrt
            If fContrt == 'VEI'
               DbSelect(M_VEHICULOS, 1) ; Dbseek(fSernum+Conite1+fContrt)
               While fSernum+Conite1+fContrt == Sernum+Conite+Contrt .And. !Eof()
                  fTrt := Contrt ; fPes := Veipbm ; fCan := 1; fMar := Veichm
                  * fDes := VeiDes

                  If lEnvioAduana
                     If ascan(aVei,allTrim(fHjo)+Left((M_CONOCIMIENTO)->Concra,3)) > 0
                        nVei+= fCan
                     Else
                        aadd(aVei,allTrim(fHjo)+Left((M_CONOCIMIENTO)->Concra,3))
                        nVei:= fCan
                     EndIf
                  EndIf

                  Select( cNameTmp )  ; DbAppend()

                  Repla Hjo With fHjo , Trt With fTrt,  Des With fDes
                  Repla Pes With fPes , Can With fCan , Mar With fMar
                  DbCommit()
                  Select(M_VEHICULOS)
                  DbSkip()
               EndDo

               If lEnvioAduana
                  cGuia:= ""
                  cGuia+= Left(cHdr1,19)+" ;"+PadR(allTrim(fHjo),25,' ')+";"
                  cGuia+= Left((M_CONOCIMIENTO)->Concra,3)+";"+Left((M_CONOCIMIENTO)->Puecod,5)+";"
                  cGuia+= Spac(10)+";"+Str(nVei,15,3)+";"+Spac(105)+";"
                  cGuia+= Spac(50)+";"+Spac(120)+";"
                  cGuia+= PadR(allTrim(Str(nVei,5))+" VEHICULO(S)",70)+";"
                  cGuia+= Spac(351)+";07;   ;2"
                  aadd(aGuia,cGuia)
               EndIf

            EndIf
            Select(M_TRATOS)
            DbSkip()
         EndDo
      EndIf
   Next

   If !lEnvioAduana
      Select( cNameTmp )  ;  DbGotop()  ;  Head4h(5)

      While !Eof()
          If fSendto == "2"
             ?'+---+--------------------+---------------------+------------------+------------+'
             ?'|'+Padl(nIte,3) + '|'+Hjo + '|'+Des +'|'+Mar +'|'+Tran(Pes,'9,999,999.99') + '|'
          Else
             ? Padl(nIte,3)+cChr+Hjo+cChr+Des+cChr+Mar+cChr+Tran(Pes,'9999999.99')
          EndIf
          nLine := nLine + 2 ; nIte++
          If fSendto == "2" .and. nLine > 44
             ?'+---+--------------------+---------------------+------------------+------------+'
             Eject  ; nLine := 0 ; nPage++ ;  Head4h(5)
          EndIf
          DbSkip()
      EndDo
      If fSendto == "2"
         ?'+---+--------------------+---------------------+------------------+------------+'
         Eject
      EndIf
   EndIf
   ( cNameTmp )->( DbCloseArea() )
   Ferase( cFileTmp ) ; Ferase(cNameTmp + '.NTX')

Return


*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CntConta()
   Local nReturn := 0, fConte
   DbSelect(M_CONTENEDOR, 1) ; DbGotop()
   DbSeek(fSernum+fConite+fContrt)
   While fSernum+fConite+fContrt == Sernum+Conite+Contrt .And. !Eof()
      fConte := Cntnum
      If ASCAN(aConte, fConte) == 0
         Aadd(aConte, fConte)
         nReturn++
      EndIf
      DbSkip()
   EndDo
   Select(M_TRATOS)
Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function OutDecimal(n,f)
Return(n*f)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure SaveOrdnum()
   If lEnvioAduana .and. Empty(fAuxnum) .and. (M_CONOCIMIENTO)->(Recordlock())
      (M_CONOCIMIENTO)->Ordnum:= fOrdnum
      (M_CONOCIMIENTO)->Imgflg:= Flag((M_CONOCIMIENTO)->Imgflg,.F.)
      (M_CONOCIMIENTO)->(DbCommit()); (M_CONOCIMIENTO)->(DbUnlock())
   EndIf
Return
