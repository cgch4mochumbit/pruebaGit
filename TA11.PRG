*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA11                                                      *
* DESCRIPCION : Registro de Manifiesto                                    *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 03/07/96 al 03/07/96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada, Alberto Sandoval Ruiz          *
* DURACION    :                                                           *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#DEFINE IADD '0'
#DEFINE ICHG '1'
#DEFINE CRLF Chr(13)+Chr(10)

#Include "Atlantis.ch"
Procedure Ta11
   Priva lContinuar:=.T., aStr1, aStr2, lPrimero:= .T., lNewMani, fOrdnum, fOrdpol
   Priva cFtmp1, cFtmp2, cFiltmp1, cFiltmp2, lNoUpdate, fSeragm, lUpdflg, oScr
   Priva fSernum, fSernav, fServje, fSerflg, fSerfud, fSernma, fSeradu, uConlin, fSerori, fSerhud, uConagc, fSerlyd
   Priva lDesglose, lConsulta:= (CD_USUARIO $ CD_CONSULTA), nTarsel, T_NUMERA, eFacnum
   Priva fCnttrt:= "FL FCL.LCL"
   Priva aCondi:= {"fContrt == 'FCL' .and. !Empty(Merite)",;
                   "fContrt+Cntite == 'STOS'",;
                   "fContrt == 'FCL' .and. !Empty(Conite_2)"}

   Priva aFiles := { T_DUASXMERC  ,M_GASTOS    ,M_SERVICIOS  ,M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA,;
                     M_CONTENEDOR ,M_VEHICULOS ,T_PUERTOS    ,T_DOCUMENTOS, T_TARIFA_SERV,;
                     M_TARJAS     ,T_TERMINALES,M_INGRESOS   ,T_TARIFAS, T2_TARIFAS,;
                     T_NUMERACION ,M_DESGLOSE  ,H_CONTENEDOR ,T_AGENTES,TAB_GENERAL,;
                     T_NUM3R4C1ON, M_FACTURAS  ,M_VOLANTES  ,T2_COMISIONES,T_COMISIONES }

   Priva oDamnum, oDamcnl, oDamtpd, oDamfnm, oDamflv, C_DAMFNM:= "w+/b", C_DAMFLV:= "g+/b"

   If lDEP_AUT
      aadd(aFiles,T_BLOQUEO_DOC)
   EndIf

   aStr1:={ {"Merite"  , "C", 3,0}, {"Mertpo", "C", 1,0}, {"Merblt", "N", 6,0},;
            {"Merclb"  , "C", 3,0}, {"Merclm", "C", 3,0}, {"Merdes", "C",30,0},;
            {"Merpes"  , "N",12,3}, {"Mervol", "N",10,3}, {"Cntite", "C", 3,0},;
            {"Merdes_2", "C",30,0}, {"Conite_2", "C", 3,0}, {"Cntnum_2", "C",11,0},;
            {"Mercbr  ", "C", 2,0}, {"Damnum", "C",15,0}, {"Damcnl", "C", 1,0},;
            {"Damtpd"  , "C", 2,0}, {"Damfnm", "D", 8,0}, {"Damflv", "D", 8,0},;
            {"Merflg"  , "C", 1,0}}

   aStr2:={ {"Cntite  ", "C", 3,0}, {"Cntnum", "C",11,0}, {"Cnttam"  , "C", 2,0},;
            {"Cntclb  ", "C", 2,0}, {"Cntcne", "C", 1,0}, {"Cnttpo"  , "C", 1,0},;
            {"Cntsll  ", "C",95,0}, {"Cntblt", "N", 6,0}, {"Cntpbm"  , "N",10,3},;
            {"Cntvlm  ", "N",10,3}, {"Cntclm", "C", 3,0}, {"Cntdes"  , "C",30,0},;
            {"Cntdfl  ", "N", 2,0}, {"Cntubi", "C", 3,0}, {"Merpre"  , "N",12,3},;
            {"Merite  ", "C", 3,0}, {"Cntflg", "C", 1,0}, {"Cntslr"  , "C", 6,0},;
            {"Cntscn  ", "C", 1,0}, {"Conite_2","C", 3,0},{"Cntdes_2", "C",30,0},;
            {"Cntnur  ", "C",11,0}, {"Cntimo", "C", 1,0} ,{"Entsll  ", "C",12,0},;
            {"Cntsll_2", "C",95,0}, {"Damnum", "C",15,0}, {"Damcnl", "C", 1,0},;
            {"Damtpd"  , "C", 2,0}, {"Damfnm", "D", 8,0}, {"Damflv", "D", 8,0},;
            {"Cntiso"  , "C", 4,0}, {"Merflg"  , "C", 1,0}}

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   (T_TARIFAS )->(DbSetFilter({|| Clisit == ACTIVO }))
   (T2_TARIFAS)->(DbSetFilter({|| Clisit == ACTIVO }))
   (M_FACTURAS)->(DbSetFilter({|| Facsit <> "0" } ))

   If lDEP_AUT
      (T_BLOQUEO_DOC )->(DbSetFilter({|| Blqtpo == "D" }))
   EndIf

   SetKey(F3, {|| LookForMM(5,3)})
   SetKey(F6, {|| LookForDUA(5,3)})
   SetKey(F9, {|| LookForBL(5,3)})
   ShowTecla({"Esc","F3","F6","F9"}, {"Salir","Busca x Manif.","Buscar x DAM","Buscar x BL"})
   Window(04,01,22,78, " Control de Manifiestos ",,FALSE)
   @05, 03 Say "Servicio    ¯" + Space(35)+"Aduana ¯"
   @06, 03 Say "Nave        ¯" + Space(27)+"LYD ¯"+Spac(10)+"Viaje ¯"
   @07, 03 Say "Llegada     ¯" + Space(35)+"F.Desc ¯"
   @08, 03 Say "Ag.Maritimo ¯" + Space(35)+"Manif. ¯"
   @09, 03 Say "Orden       ¯" + Space(14)+"DUA ¯"+Spac(14)+"Numer ¯"+Spac(10)+"Tipo ¯"
   @10, 01 Say "Ã"+Padc(" Conocimientos ",76,"Ä")+"´" Color C_Intenso
   @11, 02 To 21, 77 Color C_Intenso
   @12, 04 Say "Ite Lin Pto    Conocimiento Hijo       SIN Tp " +;
               "Consignatario  Exp.  TrT " + Chr(31) Color C_Intenso
   While lContinuar
      fSernum := Space(6); lDesglose:= NIL
      @06,17 Clear To 06,40
      Scroll(06,49,06,56)
      Scroll(06,66,06,76)
      @07,17 Clear To 08,50
      @05,60 Clear To 05,77
      @07,60 Clear To 08,77
      @13,04 Clear To 20,75
      Scroll(09,17,09,28); Scroll(09,36,09,47)
      Scroll(09,57,09,65); Scroll(09,73,09,76)

      @05,17 Get fSernum In Sernum View Sernum +' '+;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
             ' V: '+ Servje +' '+ Dtoc(Serflg)+' '+Sernma+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,10)');
             Ret Sernum Alias M_SERVICIOS ;
             Valid ChkServicio( @fSernum )

      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         @05, 17 Say fSernum Color C_Intenso
         GetTa1101()
         If lNewMani .And. Lastkey() <> ESC .and. !lConsulta
            nAlt := MultiBox("¨ Crear servicio ?", " Confirme ",;
                            {" Si ", " No "}, C_Tabla)

            DbSelect(M_SERVICIOS, 1)
            If nAlt == 1 .And. RecordAdd()
               fSernum := GenCodigo("1", TRUE)
               Repl Sernum With fSernum, Sernav With fSernav, Servje With fServje
               Repl Serflg With fSerflg, Serfud With fSerfud, Sernma With fSernma
               Repl Seradu With fSeradu, Seragm With fSeragm, Imgflg With Flag(Imgflg)
               Repl Serfre With Date() , Serori With fSerori, Serhud With fSerhud
               Repl Serlyd With fSerlyd
               DbCommit()  ;  DbUnlock()
               ProcTa11()
            Endif
         ElseIf Lastkey() <> ESC
            ProcTa11()
         EndIf
      Else
         lContinuar := FALSE
      EndIf
   Enddo

   If !lPrimero
      (cFiltmp1)->( DbCloseArea() )   ;   Ferase( cFtmp1 )
      (cFiltmp2)->( DbCloseArea() )   ;   Ferase( cFtmp2 )
   EndIf
   Aclose( aFiles )  ;  Window()  ;  ShowTecla()
   SetKey(F3,NIL)
   SetKey(F6,NIL)
   SetKey(F9,NIL)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa11()
   Priva cAuxLine := Space(3), cAuxPuer := Space(6)

   aView1 := {"Conite +' ' + Conlin +' '+ Puecod +' '+ Left(Conhjo,22) +" +;
              "If(Conmdr != Conhjo, '*',' ') +' '+" +;
              "Conisa+Coninf+Connav+Condua  +' '+ Contpo+' '+Left(Concon,12) +' '+ ConExp +' '+" +;
              "DarItem(M_TRATOS,1, Sernum+Conite, 'Contrt') +" +;
              "iIf(Empty(TrfCod),'?',' ')+Consit" }

   aView2 := {"Merite +'   '+ If(Merblt>0, Tran(Merblt,'999,999'),Space(7)) +'   '+"+;
              "Merclb +'   '+ Left(Merdes,28) +' '+Tran(SubS(Damnum,6)+Damcnl+Damtpd,'@R 99-99-999999-!99')+' '" }
   aView3 := {"Cntite +'  '+ Tran(Cntnum,'@R XXXX-9999999') +'  '+" +;
              "Cnttam +' '+ Cnttpo +'   '+ Cntscn+' '+Left(If(!Empty(Cntsll_2),Cntsll_2,Cntsll),6)  +'  '+" +;
              "If(Cntblt>0, Tran(Cntblt,'999,999'), Space(7))+' '+Cntubi+' '+Tran(SubS(Damnum,6)+Damcnl+Damtpd,'@R 99-99-999999-!99')+' '+Cntflg+' '" }
   aView4 := {"Cntite +'   '+ Left(If(!Empty(Cntsll_2),Cntsll_2,Cntsll),18) +' '+ Tran(Cntpbm, '999,999.99') +'  '+"+;
              "Tran(Cntvlm, '999,999.99') + Space(3)+' '+Tran(SubS(Damnum,6)+Damcnl+Damtpd,'@R 99-99-999999-!99')+' ' " }

   Mensaje("Espere un momento por favor", " Procesando ", C_Accion)

   If lPrimero
      cFtmp1 := FileTmp("DBF")  ;  cFiltmp1 := Left(cFtmp1, 8)
      cFtmp2 := FileTmp("DBF")  ;  cFiltmp2 := Left(cFtmp2, 8)
      DbCreate(cFiltmp1, aStr1) ;  DbCreate(cFiltmp2, aStr2)
      lPrimero := .F.

      If !NetUse(cFiltmp1,, FALSE) .Or. !NetUse(cFiltmp2,, FALSE)
         Return
      EndIf
   EndIf

   Mensaje()
   DbSelect( M_CONOCIMIENTO )
   If !lConsulta
      If lNoUpdate
      ShowTecla({"Esc","Enter","Tab","F5","F7","F3","F9",If(lDEP_AUT,"F10",""),If(&lADMI3,"F12","")},;
                {"Salir","Edita","Det","NT","Carta","Gto","Vol",If(lDEP_AUT,"DAMs Aso",""),If(&lADMI3,"Autoliq.","")})
      Else
      ShowTecla({"Esc", "Tab", "+","F5","F7","F9",If(lDEP_AUT,"F10",""),"F11",If(&lADMI3,"F12","")},;
                {"Salir","Det", "Desglose","NT","Carta","Vol",If(lDEP_AUT,"DAMs Aso",""),"Cmb Orden",If(&lADMI3,"Autoliq.","")})
      EndIf
   Else
      ShowTecla({"Esc","Enter","Tab","F7"},{"Salir","Ver","Det","Carta"})
   EndIf
   bFunct  := { |x, y| CtrTa11(x, y) }
   bFiltro := { || fSernum == Sernum }
   bSet  := SetKey(F3,"")
   bSetF6:= SetKey(F6,"")
   bSetF9:= SetKey(F9,"")
   Browsing(13,04,20,75, aView1,, bFunct,"","", fSernum, bFiltro)
   SetKey(F3,bSet)
   SetKey(F6,bSetF6)
   SetKey(F9,bSetF9)
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa11(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1, fConfex
   Priva lViewCono := If(lNoUpdate .Or. Contci=="S" .Or. Consit=="A", .T.,.F.)

   If nModo == 0 .and. lDesglose <> NIL
      If lDesglose
          Keyb Chr(ESC)
      EndIf
   ElseIf Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(19)
      ffConhjo:= Conhjo
      T_NUMERA:= T_NUMERACION
      fOrdnum:= DarLastItem(T_NUMERA,3,fSernma+ffConhjo,"Ordnum")
      If Empty(fOrdnum)
         T_NUMERA:= T_NUM3R4C1ON
         fOrdnum:= DarLastItem(T_NUMERA,3,fSernma+ffConhjo,"Ordnum")
      EndIf

      If Empty((T_NUMERA)->Ordpol)
         nnSele:= Sele(); llFound:= .F.
         Select(T_NUMERA)
         nnGoto:= Recno()
         While fSernma+ffConhjo == Sernma+Conhjo .and. !bof()
            If !Empty(Ordpol)
               fOrdnum:= Ordnum
               llFound:= .T.; Exit
            EndIf
            DbSkip(-1)
         End

         If !llFound
            DbGoto(nnGoto)
         EndIf
         Select(nnSele)
      EndIf
      fOrdpol:= (T_NUMERA)->Ordpol

      @09,17 Say Tran(fOrdnum,'@R 9999-999999') Color If(Empty(Conatl),C_INTENSO,"6+/B")
      @09,36 Say Tran(fOrdpol,'@R 9999-999999') Color If(Empty(Conatl),C_INTENSO,"6+/B")
      @09,57 Say Dtoc((T_NUMERA)->Ordfnm) Color If(Empty(Conatl),C_INTENSO,"6+/B")
      @09,73 Say (T_NUMERA)->Conenv Color If(Empty(Conatl),C_INTENSO,"6+/B")
      //
   ElseIf nKey == INSERT .And. !lNoUpdate .and. !lConsulta
      If Ta11Partida("1")
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Else
         Keyb Chr(19)
      Endif
   ElseIf nKey == ENTER
      If !Empty(Conite)
         Ta11Partida("2")
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == DEL
      If !Empty(Conite) .And. !lNoUpdate .and. !lConsulta
         If DeleteCono()
         Endif
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == TAB
      If !Empty(Conite)
         uConlin:= Conlin; uConagc:= Conagc; lDesglose:= .F.; Ta11Tratos()
      Else
         Tone(125,0)
      EndIf
   ElseIf nKey == F3 .and. &lADMIN
      nResult:= Gastos()
      Keyb Chr(19)
   ElseIf nKey == F7 .and. !Empty(Conite)
      cFileHtm:= Left(Filetmp(),8)+".htm"
      cHtml:= Memoread(PATH_PTL+Rtrim(Contas)+".htm")
      If !Empty(cHtml)
         cHtml:= StrTran(cHtml,"<#SERNUM#>",fSernum)
         cHtml:= StrTran(cHtml,"<#DATE#>",Fecha(Date()))
         cHtml:= StrTran(cHtml,"<#TALDES#>",DarItem(T_TERMINALES,1,Rtrim(Contas),"Taldes"))
         cHtml:= StrTran(cHtml,"<#ATTE#>",DarItem(TAB_GENERAL,1,"93"+Rtrim(Contas),allTrim("Grlids")))
         cHtml:= StrTran(cHtml,"<#NAVDES#>",DarItem(TAB_GENERAL,1,"03"+fSernav,allTrim("Grlids")))
         cHtml:= StrTran(cHtml,"<#SERFLG#>",Dtoc(fSerflg))
         cHtml:= StrTran(cHtml,"<#SERNMA#>",Rtrim(Tran(fSernma,'@R 9999-999999')))
         Print_On(PATH_XLS+cFileHtm)
         ?? cHtml
         Print_Off()
         LF_Ferase(PATH_XLS+fSernum+Rtrim(Contas)+".htm")
         LF_Frename(PATH_XLS+cFileHtm,PATH_XLS+fSernum+Rtrim(Contas)+".htm")
         nn:= LF_Fcreate(PATH_XLS+fSernum+Rtrim(Contas)+".pd0")
         Fclose(nn)
         Ferase(PATH_XLS+cFileHtm)
      EndIf
   ElseIf nKey == F5 .and. !Empty(Conite)
      NT2Box()
   ElseIf nKey == F10 .and. lDEP_AUT
      BlqBrowse()
      Keyb Chr(19)
   ElseIf nKey == F11 .and. !Empty(fOrdnum)
      _Opc:= 0
      While !(_Opc > 0)
         _Opc:= Multibox("¨ Cambiar Orden "+Tran(fOrdnum,'@R 9999-999999')+" ?","Confirme",{" No "," Si "},C_TABLA)
      End
      If _Opc > 1
         nSele:= Sele()
         fOrdnew:= GenCodigo("W",.T.)
         DbSelect(T_NUMERA,2)
         While DbSeek(fOrdnum) .and. Recordlock()
            If !Empty(Ordpol)
               Repl Ordnum_2 With Ordnum
               Repl Ordpol_2 With Ordpol, Ordfnm_2 With Ordfnm
               Repl Ordpol With "", Ordfnm With Ctod('')
            EndIf
            Repl Ordnum With Str(Year(Date()),4)+fOrdnew
            If Right(T_NUMERA,1) == "5"
               Repl Ordtik With ""
            EndIf
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         End
         Multibox("El nuevo numero de orden es "+Tran(Str(Year(Date()),4)+fOrdnew,'@R 9999-999999')," Aviso ",,C_TABLA)
         Select(nSele)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == BARSPACE .And. Consit != "A" .and. !lConsulta
      cGet:= " "
      fConexp := Conexp; fConfex:= Confex; oOrdnum:= Ordnum
      ShowTecla({"Esc"}, {"Salir"})
      Window(11,23,17,56, " Informacion Aduana ")
      @13,25 Say "Expediente    ¯" Get fConexp Valid Empty(fConexp) .Or. ChkNumExp(@fConexp)
      @14,25 Say "Fecha         ¯" Get fConfex
      @15,25 Say "Orden         ¯" Get oOrdnum
      If !lNoUpdate
         SetCursor(ON); Read; SetCursor(OFF)
         If Lastkey() != ESC .And. RecordLock()
            Repl Conexp With fConexp, Confex With fConfex
            Repl Ordnum With oOrdnum, Audpak With Packet()
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit() ; DbUnlock()
         EndIf
      Else
         Clear Gets
         @0,85 Get cGet
         Read
      EndIf
      Window()  ;  ShowTecla()
      Keyb Chr(19)

   ElseIf nKey == F12 .And. Consit != "A" .and. !lConsulta .and. &lADMI3
      aCda:= Split(alltrim(Conatl),CRLF); lCda:= .T.; nCda:= 1

      If Len(aCda) > 0
         Window(12,21,18,58," Autoliquidaciones "); Showtecla({"Esc","Ins","Enter","Del"},{"Salir","A¤ade","Edita","Borra"})
         While lCda
            Achoice(13,22,17,57,aCda,,"CdaChoice",nCda)
            Scroll(13,22,17,57)
         End
         Window(); Showtecla()
      Else
         AddCda()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F6 .And. &lADMI3
      If !Empty(Conite)
         Ta11Comision()
      Else
         Tone(125,0)
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F9
      ViewVolnum()
      Keyb Chr(19)
   ElseIf nKey == F8
      GetTa1101()
      If Lastkey() != ESC
         Select( M_SERVICIOS )
         If RecordLock()
            If !lNoUpdate .and. !lConsulta
               Repl Sernav With fSernav, Servje With fServje, Serflg With fSerflg
               Repl Serfud With fSerfud, Sernma With fSernma, Seradu With fSeradu
               Repl Seragm With fSeragm, Serhud With fSerhud, Serlyd With fSerlyd
            EndIf
            RepL Serori With fSerori, Imgflg With Flag(Imgflg,.F.)
            DbCommit()  ;  DbUnlock()
         EndIf
         Select( M_CONOCIMIENTO )
      EndIf
      Keyb Chr(19)
   ElseIf Chr(nKey) == "+" .and. Existe(M_TRATOS,1,Sernum+Conite+"FL ");
                           .and. !lNoUpdate .and. !lConsulta
      If Ta11Aniadir()
         Keyb Chr(CTRL_PGDN)
         nResult:= 2
      Endif
   ElseIf nKey == ESC
      If lDesglose <> NIL
         If !lDesglose
            nAlt := MultiBox("¨ Salir de Manifiesto ?", " Confirme ",;
                              {" Si ", " No "}, C_Tabla)
            If nAlt == 1
               nResult := 0
            EndIf
         Else
            nResult := 0
            Keyb fSernum
         EndIf
      Else
         nAlt := MultiBox("¨ Salir de Manifiesto ?", " Confirme ",;
                           {" Si ", " No "}, C_Tabla)
         If nAlt == 1
            nResult := 0
         EndIf
      EndIf

      If nResult == 0 .and. !Empty(PATH_TLS)
         GetGoto(M_CONOCIMIENTO)
         DbSelect(M_CONOCIMIENTO,1)
         DbSeek(fSernum); oMED:= 0
         DbEval({|| If(Conlin == "MED" .and. Empty(fSerlyd),oMED+= 1,) },,{|| fSernum == Sernum },,,.T.)
         GetGoto()

         If oMED > 0
            Error(" Servicio "+fSernum+" debe tener codigo de LYD asociado a Nave para linea MED, verifique")
            nResult:= 2; SetLastKey(0)
         EndIf
      EndIf

   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta11Partida( cModoTrt )
    Priva fConlin, fPuecod, fConmdr, fConhjo, fConemb, fConcon, lInser:= .F.
    Priva fConnot, Condma1, Condma2, fConisa, fConinf, fConnav, fContpo, cGet := " ", fUbicod, fCondua
    Priva fConclm, fContas, fContpd, fPuecod_1, fPuecod_2, Conobs1, Conobs2, fConcen, fConagc, fTsccod
    Priva fConenv, fConcra, fConcra_2, fConftd, fConhtd
    Priva fAuxhjo, fAuxcra, fContfs, fConths

    If cModoTrt == "2"
       fConlin  := Conlin   ; fPuecod  := Puecod  ;  fConmdr := Conmdr ; fConcra_2:= Concra_2
       fAuxhjo  := fConhjo  := Conhjo   ; fConemb  := Conemb  ;  fConcon := Concon ; fAuxcra:= fConcra:= Concra
       fConnot  := Connot   ; fConite  := Conite  ;  fConisa := Conisa ; fTsccod:= Tsccod
       fConinf  := Coninf   ; fConnav  := Connav  ;  nPointer:= Recno(); fContpo:= Contpo; fCondua:= Condua
       fConclm  := Conclm   ; fContas  := Contas  ;  fContpd := Contpd ; fConagc:= Conagc
       fPuecod_1:= Puecod_1 ; fPuecod_2:= Puecod_2;  fConcen := Concen ; fUbicod:= Ubicod; fConenv:= Conenv
       Condma1 := Subs(Condma,  1,45); fConftd:= Conftd; fContfs:= Contfs
       Condma2 := Subs(Condma, 46,45); fConhtd:= Conhtd; fConths:= Conths
       Conobs1 := Subs(Conobs,  1,45)
       Conobs2 := Subs(Conobs, 46,45)
    Else
       fConlin := Conlin    ;  fPuecod := Puecod     ; nPointer := 0
       fConftd := Ctod("")  ;  fConhtd := Spac( 4)
       fContfs := Ctod("")  ;  fConths := Spac( 6)
       Condma1 := Condma2 := Space(45)               ; fConclm  := fConcen:= fContpo:= Space(2)
       Conobs1 := Conobs2 := Spac(45)                ; fUbicod  := " "; fConagc:= Conagc
       fConisa := fConinf := fConnav:= fCondua:= "N" ; lViewCono:= .F.
       fContpd := Space(1); fTsccod:= Spac( 4)
       obj:= Split(DarItem(TAB_GENERAL,1,"70"+fSerori,"Rtrim(Grlids)"),";")
       fContas := obj[2]+" "
       fPuecod_1:= fPuecod_2:= "PECLL "; fConenv:= " "
       nItemsCon := ( M_SERVICIOS )->Sercrr + 1
       fAuxhjo := Spac(Len(Conhjo)); fAuxcra:= Spac(Len(Concra))
    EndIf

    cPad := Ltrim(If(cModoTrt=="1", Padl(nItemsCon,3), fConite)) +' '
    ShowTecla({"Esc"}, {"Salir "})
    Window(03,10,24,69, " Conocimiento "+ cPad,,FALSE )
    @04,12 Say "Agente de Carga     ¯" Get fConagc In Ageco2 Show 10 Key "1" Ret Agecod;
                                       Valid Existe(T_AGENTES,1,"1"+fConagc) .Or. Empty(fConagc)
  *-@05,50 Say "Tsc ¯" Get fTsccod In Tsccod Valid Existe(TAB_GENERAL,1,"67"+fTsccod) .Or. Empty(fTsccod)
  *-@05,50 Say "BL Ori¯" Get fTsccod In Tsccod When .F.
    @04,50 Say "Canal ¯" Get fConenv In Conenv Show 7 Valid Existe(TAB_GENERAL,1,"75"+fConenv) .Or. Empty(fConenv)
    @05,12 Say "Linea               ¯" Get fConlin In Conlin Show 26
    @06,12 Say "Puerto de Embarque  ¯" Get fPuecod In Pueco1 Show 23 Ret Puecod
    @07,12 Say "Puerto de Descarga  ¯" Get fPuecod_1 In Pueco1 Show 23 Ret Puecod
    @08,12 Say "Puerto de Destino   ¯" Get fPuecod_2 In Pueco1 Show 23 Ret Puecod
    @09,12 Say "Conocimiento Madre  ¯" Get fConmdr In Conmdr
    @09,60 Say "¯" Get fConcra_2 In Concra Valid !Empty(fConcra_2)
    @10,12 Say "Conocimiento Hijo   ¯" Get fConhjo In Conhjo ;
                                       Valid ChkConoHjo( cModoTrt )
    @10,60 Say "¯" Get fConcra In Concra Valid !Empty(fConcra)

    @11,12 Say "Tarja al Detalle    ¯" Get fConftd In Tarfta When ChkFtd()
    @11,43 Get fConhtd In Tarhai When .F.
    @12,12 Say "Embarcador          ¯" Get fConemb In Conemb
    @13,12 Say "Consignatario       ¯" Get fConcon In Concon ;
                                       Valid DupNotific()
    @14,12 Say "Notificar A         ¯" Get fConnot In Connot
    @15,12 Say "Cob Ext Nav  ¯" Get fConcen In Concen Key "N" Ret Tsecod Show 14;
           Valid Empty(fConcen) .Or. Existe(T_TARIFA_SERV,1,"N"+fConcen)
    @15,54 Say "T.Desp¯" Get fContpo In Contpo Show 4
    @16,12 Say "Sen/Inf/Nav/DAM¯  . . . "

    If &lADMIN .Or. &lADMI2
       @16,29 Get fConisa In Conisa
    Else
       @16,29 Say " " Color "I"
    EndIf

    If &lADMIN
       @16,31 Get fConinf In Coninf
       @16,33 Get fConnav In Connav
       @16,35 Get fCondua In Connav
    Else
       @16,31 Say " " Color "I"
       @16,33 Say " " Color "I"
       @16,35 Say " " Color "I"
    EndIf

    @16,37 Say "C.Merc¯" Get fConclm In Conclm Show 5
    @16,54 Say "T.Desc¯" Get fContpd In Contpd Show 5
    @17,12 Say "Terminal Sal.¯" Get fContas In Contas Show 10 Ret Talcod View "Taldes+'-'+Talcod"

    @17,45 Get fContfs In Contfs When &lADMIN
    @17,54 Get fConths In Conths When &lADMIN .and. !Empty(fContfs) Valid !Empty(fConths) .and. ChkTfs()

    @18,12 Say "Marca / Contramarca :" Color C_Intenso
    @18,44 Say "Ubicacion    ¯" Get fUbicod In Ubicod Show 7
    @19,12 Get Condma1 Pict "@!"
    @20,12 Get Condma2 Pict "@!"
    @21,12 Say "Observaciones :" Color C_Intenso

    If &lADMIN .Or. &lADMI2
       @22,12 Get Conobs1 Pict "@!"
       @23,12 Get Conobs2 Pict "@!"
    Else
       @22,12 Say Spac(45) Color "I"
       @23,12 Say Spac(45) Color "I"
    EndIf

    If !lConsulta
       If lViewCono
          Clear Gets
          If lUpdflg .and. (&lADMIN .Or. &lADMI2)
             @15,62 Get fContpo In Contpo Show 4
             @16,29 Get fConisa In Conisa
             If &lADMIN
                @16,31 Get fConinf In Coninf
                @16,33 Get fConnav In Connav
                @16,35 Get fCondua In Connav
             EndIf
             @17,45 Get fContfs In Contfs When &lADMIN
             @17,54 Get fConths In Conths When &lADMIN .and. !Empty(fContfs) Valid !Empty(fConths) .and. ChkTfs()
             @18,59 Get fUbicod In Ubicod Show 7
             @22,12 Get Conobs1 Pict "@!"
             @23,12 Get Conobs2 Pict "@!"

             SetCursor( ON )
             Read
             SetCursor( OFF)
             If Lastkey() != ESC .And. RecordLock()
                Repl Conisa With fConisa, Coninf With fConinf
                Repl Connav With fConnav, Ubicod With fUbicod, Condua With fCondua
                Repl Conobs With Conobs1+Conobs2, Contpo With fContpo
                Repl Contfs With fContfs, Conths With fConths
                Repl Imgflg With Flag(Imgflg,.F.)
                DbCommit() ; DbUnlock()
                Pdf2Box( )
             EndIf
          Else
             @0,85 Get cGet   ;   Read
          EndIf
       Else
          SetCursor( ON )
          Read
          SetCursor( OFF)
       EndIf
       If Lastkey() != ESC .And. !lViewCono
          If If(cModoTrt == "1", RecordAdd(), RecordLock())
             If cModoTrt == "1"
                If (M_SERVICIOS)->( RecordLock() )
                   nItemsCon := (M_SERVICIOS)->Sercrr + 1
                   (M_SERVICIOS)->Sercrr := nItemsCon
                   (M_SERVICIOS)->Imgflg := Flag((M_SERVICIOS)->Imgflg,.F.)
                   (M_SERVICIOS)->( DbUnlock() )
                EndIf
                Repl Sernum With fSernum, Conite With Padl(nItemsCon,3)
                Repl Confre With Date()
             EndIf
             Repl Conlin   With fConlin  , Puecod   With fPuecod, Conmdr With fConmdr
             Repl Conhjo   With fConhjo  , Conemb   With fConemb, Concon With fConcon
             Repl Connot   With fConnot  , Conisa   With fConisa, Coninf With fConinf
             Repl Connav   With fConnav  , Conclm   With fConclm, Contas With fContas
             Repl Contpd   With fContpd  , Condma   With Condma1+Condma2
             Repl Concen   With fConcen  , Ubicod   With fUbicod, Contpo With fContpo
             Repl Conobs   With Conobs1+Conobs2, Conagc With fConagc, Tsccod With fTsccod
             Repl Puecod_1 With fPuecod_1, Puecod_2 With fPuecod_2  , Condua With fCondua
             Repl Conenv   With fConenv  , Concra_2 With fConcra_2  , Concra With fConcra
             Repl Conftd   With fConftd  , Conhtd   With fConhtd
             Repl Contfs   With fContfs  , Conths   With fConths
             If Empty(ConCom);     Repl ConCom With "0";   EndIf
             Repl Imgflg With If(cModoTrt == "1", Flag(Imgflg), Flag(Imgflg,.F.))




             cAuxLine := fConlin   ;   cAuxPuer := fPuecod  ;  lInser := .T.
             DbCommit() ; DbUnlock()
             Pdf2Box( )
          EndIf
       EndIf
    Else
       Clear Gets
       @0,85 Get cGet   ;   Read
    EndIf
    Window() ; ShowTecla()

Return( lInser )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta11Tratos()
    Local nArea   := Select(), cScr01, cPadtrt
    Priva cTitGe1 := "Ite Tp Bultos Clb Clm Tc        Descripci¢n           Peso       Volumen  "
    Priva cTitGe2 := "Item  Contenedor  Tm Tp Ce Tpc Sc ISO    Prec. Manif    Prec. Recib  Condic"
    Priva cTitGe21:= "Entid              Bultos         DF/Lin    Mot.Avi     IMO"
    Priva cTitGe3 := "Item        Chasis          Peso       Volumen   Clb      Descripci¢n     "
    Priva lVentanas, lTratos := .T., fContrt  , nTblt , nTpeso, nTvolu, fConCpc
    Priva nVentana, nMaxWin, fConite := Conite, nItemB, nItemC, nItemV
    Priva nTpeso2, nTblt2, nTvolu2, aCntite, aItems

    If !RecordLock()
       Return
    EndIf

    ShowTecla({"Esc"}, {"Salir "})
    Window(05,04,21,75, If(lViewCono, " Consulta de Detalle", " Detalle "))
    @06,06 Say "Trato  ¯                      Ctrl ¯"
    @07,06 Say "Bultos ¯          Peso ¯              Vol ¯"
    @08,04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
    cScr01 := SaveScreen(07,04,21,75)
    While lTratos
       Select( M_TRATOS )  ;  cPadtrt := ""
       DbSeek( fSernum+fConite )
       DbEval({|| cPadtrt += Rtrim(Contrt)+'/' },,{|| fSernum+fConite==Sernum+Conite },,,.T.)

       RestScreen(07,04,21,75, cScr01)
       fContrt := Space(3)  ;  lVentanas := .T.  ; fConCpc := Space(1)
       nVentana:= 1         ;  nItemB := nItemC := nItemV := 0
       nTblt := nTpeso := nTvolu := 0
       nTblt2:= nTpeso2:= nTvolu2:= 0; aCntite:= {}; aItems:= {}
       @06,60 Say Padl(Left(cPadtrt, Len(cPadtrt)-1), 14) Color C_Intenso
       @06,15 Get fContrt In Contrt Show 15
       SetCursor( ON )
       Read
       SetCursor( OFF)
       If Lastkey() != ESC
          If !lConsulta
             If lViewCono
                ShowTecla({"Esc","Enter","Tab","F3"},{"Salir","Editar","Alternar","Aviso Inv."})
             Else
                ShowTecla({"Esc", "Ins", "Enter", "Del", "Tab","F3","F6"},;
                          {"Salir ", "A¤ade", "Edita", "Borra", "Alterna","Aviso Inv.","Tareas"})
             EndIf
          Else
             ShowTecla({"Esc","Enter"},{"Salir","Editar"})
          EndIf
          CargaTrtCono()
          DisplTrtCono()

        *-oScr:= SaveScreen(06,05,06,74)

          While lVentanas
             Ta11Win01()
             If Lastkey() == ESC .And. !lViewCono .and. !lDesglose .and. !lConsulta
                nAlt := MultiBox("¨ Grabar detalle de Trato ?",;
                                 " Confirme ", { " Si ", " No "}, C_Tabla)
                If nAlt == 1
                   SaveTrtCono()  ;  lVentanas := .F.
                ElseIf nAlt == 2
                   lVentanas := .F.
                EndIf
             ElseIf Lastkey() == ESC
                lVentanas := .F.
                Keyb Chr(ESC)
             EndIf
          Enddo
          ShowTecla()
       Else
          lTratos := .F.
       EndIf
    Enddo
    Select(nArea)
    If !lConsulta
       Repl Audpak With Packet(), Imgflg With Flag(Imgflg,.F.)
    EndIf
    DbCommit()  ;  DbUnlock()
    Window() ; ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta11Win01()
    Priva lExitBrow := TRUE, cAuxFile, nV := nVentana, nMaxWin, cTitGet, nGet
    Priva aSelect := { { cFiltmp1, cFiltmp2 }, { cFiltmp2, cFiltmp1 },;
                       { cFiltmp1 }, { cFiltmp2 } }, cCmp

    Priva aXY     := { { { 10,06,14,73 }, { 17,06,20,73 } },;
                       { { 10,06,15,73 }, { 20,06,20,73 } },;
                       { { 10,06,17,73 } }, { { 10,06,17,73 } } }

    If fContrt $ "LCL FL "
       cAuxFile := aSelect[1, nVentana]   ;   nT := 1   ;  nMaxWin := 2
       If nVentana == 1
          aView    := Aclone(aView2)      ;   nGet := 1
          cTitGet  := cTitGe1             ;   cCmp := "Merite"
       Else
          aView    := Aclone(aView3)      ;   nGet := 2
          cTitGet  := cTitGe2             ;   cCmp := "Cntite"
       EndIf
    ElseIf fContrt == "FCL"
       cAuxFile := aSelect[2, nVentana]   ;   nT := 2   ;  nMaxWin := 2
       If nVentana == 1
          aView    := Aclone(aView3)      ;   nGet := 2
          cTitGet  := cTitGe2             ;   cCmp := "Cntite"
       Else
          aView    := Aclone(aView2)      ;   nGet := 1
          cTitGet  := cTitGe1             ;   cCmp := "Merite"
       EndIf
    ElseIf fContrt == "STO"
       cAuxFile := aSelect[3, nVentana]   ;   nT := 3   ;  nMaxWin := 1
       aView    := Aclone(aView2)         ;   nGet := 1
       cTitGet  := cTitGe1                ;   cCmp := "Merite"
    ElseIf fContrt == "VEI"
       cAuxFile := aSelect[4, nVentana]   ;   nT := 4   ;  nMaxWin := 1
       aView    := Aclone(aView4)         ;   nGet := 3
       cTitGet  := cTitGe3                ;   cCmp := "Cntite"
    EndIf

    *- amarillo = seleccionado
    *- blanco = Tiene numeracion
    *- verde    Tiene levante

    gColor:= "rg+/b,rg+/bg,w+/b,w+/bg,g+/b,g+/bg"
    gCondi:= "If(!Empty(Merflg),{3,4},If(!Empty(Damnum),If(!Empty(Damflv),{7,8},If(!Empty(Damfnm),{5,6},{1,2}))))"

  *-bError := ErrorBlock({ |oError| Quiebra(oError) })
    Select( cAuxFile )
    DbGotop()
    bFunct  := { |x, y| FunWin01(x, y) }
    @07,14 Say Tran(If(fContrt=="VEI", nItemV, nTblt), '999,999') Color C_Intenso
    @07,30 Say Tran(nTpeso,'9,999,999.999') Color C_Intenso
    @07,50 Say Tran(nTvolu,'9,999.999') Color C_Intenso
    oScr:= SaveScreen(06,05,06,74)
    Br0wsing(aXy[nT,nV,1], aXy[nT,nV,2], aXy[nT,nV,3], aXy[nT,nV,4], aView,, bFunct,"","",,,gColor,gCondi)
    RestScreen(06,05,06,74,oScr)
  *-Errorblock( bError )

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function FunWin01(nModo, oObj)
    Local nKey:= Lastkey(), nResult:= 1, nArea

    If nModo ==  0 .and. !lConsulta
       CntDesglose()
       If lDesglose
          Keyb Chr(ESC)
       ElseIf nKey == INSERT  .And. !lViewCono
          Keyb Chr(INSERT)
       EndIf
    ElseIf Chr(nKey) $ Chr(19)+Chr( 4)+Chr(24)+Chr( 5)+Chr(31)+Chr(30)+Chr( 3)+Chr(18)
       CntDesglose()
    ElseIf nKey == INSERT .And. !lViewCono .and. !lConsulta
       If (nGet==1 .And. fContrt=="FCL" .And. nItemB<1) .Or.;
          (nGet!=1 .And. fContrt=="FCL") .Or. (fContrt!="FCL")

          If MttoTratos( .T. )
             Keyb Chr(CTRL_PGDN)+Chr(INSERT)
             nResult  := 2
          EndIf
       Else
          Clear Type ; Keyb Chr(65)
       EndIf
    ElseIf nKey == ENTER .And. !Empty(&cCmp)
       lViewAuxi:= lViewCono
       If !lViewCono
          lViewCono:= &(aCondi[1]) .and. nVentana < nMaxWin
       EndIf
       MttoTratos( .F. )
       lViewCono:= lViewAuxi
    ElseIf nKey == F3 .And. !(fContrt $ "VEI.STO") .and. !lConsulta
       Begin Sequence
          If !Empty(Cntubi)
             GenActa(); nResult:= 2
          EndIf
          Recover Using oError
       End
    ElseIf nKey == F8 .And. fContrt = "STO" .and. !lConsulta
       @06,51 Get fConCpc In Concpc Show 5
       SetCursor( ON )
       Read
       SetCursor( OFF)
       If Lastkey() != ESC
         nArea := Select()
         Select( M_TRATOS )
         if DbSeek( fSernum+fConite+fContrt ) .and. Recordlock()
           Replace (M_TRATOS)->ConCpc With fConCpc
           Replace (M_TRATOS)->ConEst With "1"
           DbCommit()  ;  DbUnlock()
         EndIf
         Select(nArea)
       EndIf
    ElseIf nKey == DEL   .And. !Empty(&cCmp) .And. !lViewCono .and. !lConsulta
       If &(aCondi[1]) .and. nVentana < nMaxWin
          Error(Cntnum+" asociado a STO item "+Merite)
       Else
          If DelItemTrt()
             nResult  := 2
          EndIf
       EndIf
    ElseIf nKey == TAB .And. nMaxWin > 1 .and. !lConsulta
       nVentana := If(nVentana<nMaxWin, nMaxWin, 1)
       nResult  := 0
    ElseIf nKey == BARSPACE .and. fContrt == "FCL" .and. !Empty(&cCmp) .and.;
           nVentana < nMaxWin .and. !lViewCono .and. !lConsulta
     *-If &(aCondi[1])
     *-   Error(Cntnum+" asociado a STO item "+Merite)
     *-ElseIf !(Merpre > 0)
       If !(Merpre > 0)
          Error(Cntnum+" aun no ha ingresado, verifique")
       Else
          If (k:= Ascan(aCntite,Cntite)) > 0
             aDel(aCntite,k)
             aSize(aCntite,Len(aCntite)-1)
          Else
             aadd(aCntite,Cntite)
          EndIf

          nTpeso2+= Merpre*If(!Empty(Cntflg),-1,1)
          nTblt2 += Cntblt*If(!Empty(Cntflg),-1,1)
          nTvolu2:= nRound(nTpeso2/1000,10,3)

          Repl Cntflg With If(!Empty(Cntflg),"","*")
          DbCommit()
       EndIf
       Keyb Chr(19)
    ElseIf nKey == F6 .and. Len(aCntite) > 0 .and. !lConsulta
       If SelecTarea()
          lDesglose:= .T.
          nResult:= 2
       Else
          Keyb Chr(19)
       EndIf

    ElseIf nKey == -20 .and. !lConsulta .and. !lViewCono      // CTRL_F1
       If (k:= Ascan(aItems,Recno())) > 0
          aDel(aItems,k)
          aSize(aItems,Len(aItems)-1)
       Else
          aadd(aItems,Recno())
       EndIf
       Repl Merflg With If(!Empty(Merflg),"","*")
       DbCommit()
       Keyb Chr(19)
    ElseIf nKey == -28 .and. Len(aItems) > 0  // CTRL_F9
       nResult:= If(oPutDam(),2,nResult)
       Keyb Chr(19)
    ElseIf nKey == -29 .and. RecC() > 0  // CTRL_F10
       nResult:= If(oPutDam(.F.),2,nResult)
       Keyb Chr(19)
    ElseIf nKey == ESC
        nResult := 0
    EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function MttoTratos( lModo )
    Local fMerite, fMertpo, fMerblt, fMerclb, fMerclm, fMerdes, fCntclb, fCntsll_2, fCntimo, fMercbr
    Local fMerpes, fMervol, fCntite, fCntnum, fCnttam, fCnttpo, fCntsll, fCntscn, fEntsll, fCntiso
    Local fCntblt, fVeiite, fVeichm, fVeipbm, fVeivlm, fVeiclb, fVeides, fCntubi:= Spac( 3), fCntslr
    Local fCntdfl, fCntcne := "N", nAuxBlt := 0, nAuxPes := 0, nAuxVol := 0
    Local lExito:= .F., cGet:= " "

    fCntsl1:= fCntsl2:= fCntsl3:= fCntsl4:= fCntsl5:= fCntsl6:= " "
    fEntsl1:= fEntsl2:= fEntsl3:= fEntsl4:= fEntsl5:= fEntsl6:= "  "
    ShowTecla({"Esc"}, {"Salir"})
    Window(19,01,22+If(nGet == 2,1,0),78,,,FALSE)
    @20,03 Say cTitGet Color C_Intenso

    If     nGet == 1
       If !lModo
          fMertpo := Mertpo   ;   fMerblt := Merblt   ;   fMerclb := Merclb
          fMerclm := Merclm   ;   fMerdes := Merdes+Merdes_2
          fMerpes := Merpes   ;   fMercbr := Mercbr
          fMervol := Mervol   ;   nAuxBlt := Merblt   ;   nAuxPes := Merpes
          nAuxVol := Mervol
       EndIf
       fMerblt := If(fContrt=="FCL", nTblt, If(lModo,0,fMerblt))
       fMerite := If(lModo, Padl(nItemB+1,3), Merite)
       @21, 03 Say fMerite Color C_Intenso
       @21, 07 Get fMertpo In Mertpo When fContrt != "FCL"
       @21, 09 Get fMerblt In Merblt When fContrt != "FCL"
       @21, 17 Get fMerclb In Merclb
       @21, 21 Get fMerclm In Merclm
       @21, 25 Get fMercbr In Mercbr When fContrt == "STO"
       @21, 28 Get fMerdes In Merde2
       @21, 54 Get fMerpes In Merpes
       @21, 66 Get fMervol In Mervol When fContrt != "FCL" .and. !Existe(M_FACTURAS,5,fSernum+fConite+fContrt)
    ElseIf nGet == 2
       @22,08 Say cTitGe21 Color C_INTENSO
       If !lModo
          fCntnum:= Cntnum; fCnttam:= Cnttam; fCnttpo:= Cnttpo; fCntscn:= Cntscn
          fCntsll:= Cntsll; fCntblt:= Cntblt; nAuxBlt:= Cntblt
          fCntclb:= Cntclb; fCntcne:= Cntcne; fCntdfl:= Cntdfl; fEntsll:= Entsll
          fCntubi:= Cntubi; fCntslr:= Left(Cntslr,6); fCntiso:= Cntiso
          fCntsll_2:= Cntsll_2; fCntimo:= Cntimo; qq:= 1
          For q:= 1 To 6
              &("fCntsl"+Str(q,1)):= SubS(fCntslr,q ,1)
              &("fEntsl"+Str(q,1)):= SubS(fEntsll,qq,2); qq+= 2
          Next
       EndIf
       fCntite:= If(lModo, Padl(nItemC+1,3), Cntite)
       @21, 03 Say fCntite Color C_Intenso
       @21, 08 Get fCntnum In Cntnum Valid If(lModo .and. Existe(M_CONTENEDOR,5,fSernum+fCntnum),;
                                     CntInfLig(fCntnum,@fCnttam,@fCnttpo,@fCntclb,;
                                                       @fCntcne,@fCntscn,@fCntsll,;
                                                       @fCntslr,@fCntsll_2,@fCntdfl,;
                                                       @fCntubi,@fCntimo,@fEntsll,@fCntiso),.T.)
       @21, 21 Get fCnttam In Cnttam
       @21, 24 Get fCntclb In Cntclb
       @21, 28 Get fCntcne In Cntcne When fCntclb=="RF"
       @21, 31 Get fCnttpo In Cnttpo When fContrt=="FCL"
       @21, 35 Get fCntscn In Connav When fContrt=="FCL"
     *-@21, 37 Get fCntsll In Cntsll   When fCntclb <> "FR" Valid !Empty(fCntsll)
     *-@21, 54 Get fCntsll_2 In Cntsll When fCntclb <> "FR"
       @21, 37 Get fCntiso In Cntiso When (M_CONOCIMIENTO)->Conlin == "MED"
       @21, 42 Get fCntsll In Cntsll   Valid !Empty(fCntsll)
       @21, 57 Get fCntsll_2 In Cntsll
       *- Condicion de Precintos
       @21, 72 Get fCntsl1 In Auxslr Ret Grlicd When !Empty(fCntsll)
       @21, 73 Get fCntsl2 In Auxslr Ret Grlicd When !Empty(fCntsl1);
               Valid Existe(TAB_GENERAL,1,"66"+fCntsl2) .Or. Empty(fCntsl2)
       @21, 74 Get fCntsl3 In Auxslr Ret Grlicd When !Empty(fCntsl2);
               Valid Existe(TAB_GENERAL,1,"66"+fCntsl3) .Or. Empty(fCntsl3)
       @21, 75 Get fCntsl4 In Auxslr Ret Grlicd When !Empty(fCntsl3);
               Valid Existe(TAB_GENERAL,1,"66"+fCntsl4) .Or. Empty(fCntsl4)
       @21, 76 Get fCntsl5 In Auxslr Ret Grlicd When !Empty(fCntsl4);
               Valid Existe(TAB_GENERAL,1,"66"+fCntsl5) .Or. Empty(fCntsl5)
       @21, 77 Get fCntsl6 In Auxslr Ret Grlicd When !Empty(fCntsl5);
               Valid Existe(TAB_GENERAL,1,"66"+fCntsl6) .Or. Empty(fCntsl6)

     *-@21, 60 Get fCntblt In Cntblt
     *-@21, 68 Get fCntdfl In Cntdfl When fCntclb=="RF"
     *-@22, 17 Get fCntubi Pict "@!" When AddActas(@fCntubi)
     *-@22, 31 Get fCntsll_2 In Cntslx When .F.
     *-@22, 60 Get fCntimo In Cntimo Show 15 When Rtrim(fCnttpo) == 'P'

       *- Entidad que coloca Precinto
       @22, 14 Get fEntsl1 In Auxent Ret Grlicd When !Empty(fCntsll)
       @22, 16 Get fEntsl2 In Auxent Ret Grlicd When !Empty(fEntsl1);
               Valid Existe(TAB_GENERAL,1,"88"+fEntsl2) .Or. Empty(fEntsl2)
       @22, 18 Get fEntsl3 In Auxent Ret Grlicd When !Empty(fEntsl2);
               Valid Existe(TAB_GENERAL,1,"88"+fEntsl3) .Or. Empty(fEntsl3)
       @22, 20 Get fEntsl4 In Auxent Ret Grlicd When !Empty(fEntsl3);
               Valid Existe(TAB_GENERAL,1,"88"+fEntsl4) .Or. Empty(fEntsl4)
       @22, 22 Get fEntsl5 In Auxent Ret Grlicd When !Empty(fEntsl4);
               Valid Existe(TAB_GENERAL,1,"88"+fEntsl5) .Or. Empty(fEntsl5)
       @22, 24 Get fEntsl6 In Auxent Ret Grlicd When !Empty(fEntsl5);
               Valid Existe(TAB_GENERAL,1,"88"+fEntsl6) .Or. Empty(fEntsl6)
       @22, 34 Get fCntblt In Cntblt
       @22, 49 Get fCntdfl In Cntdfl When fCntclb=="RF"
       @22, 60 Get fCntubi Pict "@!" When AddActas(@fCntubi)
       @22, 68 Get fCntimo In Cntimo Show 7 Key "81"+fSerori Ret SubS(Grlicd,2) When Rtrim(fCnttpo) == 'P'

     *-@22, 53 Get fCntsll_2 In Cntsll
     *-@22, 74 Get fCntimo In Cntimo Show 15 When Rtrim(fCnttpo) == 'P'
     *-@22, 63 Get fCntimo In Cntimo Show 2 When Rtrim(fCnttpo) == 'P'
    Else
       If !lModo
          fVeichm := Cntsll   ;   fVeipbm := Cntpbm   ;   fVeivlm := Cntvlm
          fVeiclb := Cntclm   ;   fVeides := Cntdes+Cntdes_2
          nAuxPes := Cntpbm
          nAuxVol := Cntvlm
       EndIf
       fVeiite := If(lModo, Padl(nItemV+1,3), Cntite)
       @21, 03 Say fVeiite Color C_Intenso
       @21, 09 Get fVeichm In Veichm
       @21, 28 Get fVeipbm In Veipbm
       @21, 40 Get fVeivlm In Veivlm
       @21, 52 Get fVeiclb In Veiclb
       @21, 56 Get fVeides In Merde2

    EndIf

    If !lConsulta
       If lViewCono
          Clear Gets
          @0,85 Get cGet
          Read
       Else
          SetCursor(ON)
          Read
          SetCursor(OFF)
       EndIf
    Else
       Clear Gets
       @0,85 Get cGet
       Read
    EndIf

    If Lastkey() != ESC .And. !lViewCono .and. !lConsulta
       If nGet == 1
          If lModo
             DbAppend()
             Repl Merite With fMerite     ;    nItemB ++
          EndIf
          Repl Mertpo With fMertpo, Merblt   With fMerblt, Merclb With fMerclb
          Repl Merclm With fMerclm, Merdes   With Left(fMerdes,30)
          Repl Merpes With fMerpes, Merdes_2 With SubS(fMerdes,31)
          Repl Mervol With fMervol
          Repl Mercbr With fMercbr
          nTblt  += If(fContrt=="FCL",0, ( fMerblt - nAuxBlt ))
          nTpeso += ( fMerpes - nAuxPes )
          nTvolu += ( fMervol - nAuxVol )
       ElseIf nGet == 2
          If lModo
             DbAppend()
             Repl Cntite With fCntite     ;    nItemC ++
          EndIf
          Repl Cntnum With fCntnum, Cnttam With fCnttam, Cnttpo With fCnttpo
          Repl Cntsll With fCntsll, Cntblt With fCntblt, Cntclb With fCntclb
          Repl Cntcne With fCntcne, Cntdfl With fCntdfl, Cntubi With fCntubi
        *-Repl Cntscn With fCntscn, Cntsll_2 With fCntsll_2
          Repl Cntscn With fCntscn
          Repl Cntimo With fCntimo, Cntiso With fCntiso
          fCntslr:= fEntsll:= ""
          For q:= 1 To 6
              fCntslr+= &("fCntsl"+Str(q,1))
              fEntsll+= &("fEntsl"+Str(q,1))
          Next
          Repl Cntslr With fCntslr, Entsll With fEntsll

          nTblt  += If(fContrt=="FCL", ( fCntblt - nAuxBlt ),0)
       Else
          If lModo
             DbAppend()
             Repl Cntite With fVeiite     ;    nItemV ++
          EndIf
          Repl Cntsll With fVeichm, Cntpbm With fVeipbm, Cntvlm With fVeivlm
          Repl Cntclm With fVeiclb, Cntdes With Left(fVeides,30)
          Repl Cntdes_2 With SubS(fVeides,31)
          nTpeso += ( fVeipbm - nAuxPes )
          nTvolu += ( fVeivlm - nAuxVol )
       EndIf
       lExito := .T.
    EndIf
    @07,14 Say Tran(If(fContrt=="VEI", nItemV, nTblt), '999,999') Color C_Intenso
    @07,30 Say Tran(nTpeso,'9,999,999.999') Color C_Intenso
    @07,50 Say Tran(nTvolu,'9,999.999') Color C_Intenso
    Window()  ;  ShowTecla()

Return( lExito )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelItemTrt()
   Local lExito := .F., nAlt, nReg


   If !Existe(M_TARJAS,1,fSernum+fConite+fContrt)
      nAlt := MultiBox("¨ Eliminar Item " +Ltrim(&cCmp)+ " ?"," Confirme ",;
                      {" Si ", " No "}, C_Tabla)
      If nAlt == 1
         If nGet == 1
            nItemB --         ;  nTblt  -= Merblt
            nTpeso -= Merpes  ;  nTvolu -= Mervol
          ElseIf nGet == 2
            nItemC --
            nTblt  -= If(fContrt=="FCL", Cntblt, 0)
          Else
            nItemV --         ;  nTpeso -= Cntpbm
            nTvolu -= Cntvlm
          EndIf

         DbDelete()   ;   DbSkip()   ;   lExito := .T.
         If Eof()
            DbSkip(-1)
         Else
            nReg := Recno()
            While !Eof()
               Repl &cCmp With Padl(Val(&cCmp)-1, 3)
               DbSkip()
            Enddo
            DbGoto( nReg )
         EndIf

         @07,23 Say Tran(If(fContrt=="VEI", nItemV, nTblt), '999,999') Color C_Intenso
         @07,38 Say Tran(nTpeso,'9,999,999.999') Color C_Intenso
         @07,58 Say Tran(nTvolu,'9,999.999') Color C_Intenso

      Endif
   Else
      Error("Mercader¡a se encuentra Tarjada")
   EndIf

Return( lExito )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DisplTrtCono()
    Local cTitle1 := "Item  Bultos   Clase           Descripci¢n          "
    Local cTitle2 := "Item  Contenedor  Tam Tpc Sc Sello    Bultos        "
    Local cTitle3 := "Item        Chasis          Peso       Volumen      "

    If fContrt $ "LCL FL "
       @09, 06 Say cTitle1 Color C_Intenso
       @15, 04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
       @16, 06 Say cTitle2 Color C_Intenso
       Select( cFiltmp2 )
       DbGotop()   ;  nF:= 17
       While nF<=20 .And. !Eof()
          @nF++, 06 Say Cntite +'   '+ Tran(Cntnum,'@R XXXX-9999999') +'  '+;
                        Cnttam +' '+ Cnttpo +'   '+ Cntscn+' '+Left(If(!Empty(Cntsll_2),Cntsll_2,Cntsll),6)  +'   '+;
                        If(Cntblt>0, Tran(Cntblt,'999,999'), Space(7))+' '+Cntubi+' '+Tran(SubS(Damnum,6)+Damcnl+Damtpd,'@R 99-99-999999-!99')+' '+Cntflg
          DbSkip()
       Enddo
    ElseIf fContrt == "FCL"
       @16,04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
       @17,06 Say "DAM numerada" Color C_DAMFNM
       @17,19 Say "DAM con levante" Color C_DAMFLV

       @09, 06 Say cTitle2 Color C_Intenso
       @18, 04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
       @19, 06 Say cTitle1 Color C_Intenso
       Select( cFiltmp1 )
       @20, 06 Say Merite +'   '+ If(Merblt>0, Tran(Merblt,'999,999'),;
               Space(7))  +'   '+ Merclb +'   '+ Merdes
    ElseIf fContrt == "STO"
       @18,04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
       @19,06 Say "DAM numerada" Color C_DAMFNM
       @19,19 Say "DAM con levante" Color C_DAMFLV
       @09, 06 Say cTitle1 Color C_Intenso
       @06, 51 Say fConCpc
    ElseIf fContrt == "VEI"
       @18,04 Say "Ã" +Repl("Ä",70)+ "´" Color C_Intenso
       @19,06 Say "DAM numerada" Color C_DAMFNM
       @19,19 Say "DAM con levante" Color C_DAMFLV
       @09, 06 Say cTitle3 Color C_Intenso
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetTa1101()

   ShowTecla({"Esc"}, {"Salir"})
   @05, 60 Get fSeradu In Seradu Show 7 When WhenCab()
   @06, 17 Get fSernav In Sernav Show 20 When WhenCab()
   @06, 49 Get fSerlyd In Serlyd When Whencab() .and. fSernav <> "VTE" Valid Empty(fSerlyd) .Or. Existe(TAB_GENERAL,1,"T2"+fSerlyd)
   @06, 66 Get fServje In Servje When WhenCab()
   @07, 17 Get fSerflg In Serflg When WhenCab()
   @07, 60 Get fSerfud In Serfud When WhenCab()
   @07, 69 Get fSerhud In Tarhai When WhenCab() .and. !Empty(fSerfud);
           Valid If(fSernum >= "012271",TimeValid(PosIns(fSerhud,":",3)),.T.)
 *-@08, 17 Get fSeragm In Seragm Show 27 When WhenCab()
   @08, 17 Get fSeragm In Ageco2 Show 27 Key If(fSernav == "VTE","3","2") Ret Agecod When WhenCab()
   @08, 60 Get fSernma In Sernma When WhenCab();
           Valid Val(Left(fSernma,4)) == Year(date())     .Or.;
                 Val(Left(fSernma,4)) == Year(date()) - 1 .Or.;
                 Val(Left(fSernma,4)) == Year(date()) + 1 .Or. Empty(fSernma)
   @08, 72 Get fSerori In Serori Show 4
   SetCursor( ON )
   Read
   SetCursor( OFF)
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkServicio( fSernum )
    Local lOkey:= .T.

    If Empty( fSernum )
       lNewMani := .T.      ;   lUpdflg := .F.
       fSernav := Space(03) ;   fServje := Space(10)  ;   lNoUpdate := .F.
       fSeragm := Space(04) ;   fSerflg := fSerfud := Ctod(""); fSerhud:= Spac( 4)
       fSernma := Space(10) ;   fSernum := GenCodigo("1", FALSE)
       fSerori := "0"       ;   fSerlyd := Spac( 8)
    Else
       GetAut()
       fSernum := Padl(Val(fSernum),6,'0')
       DbSelect(M_SERVICIOS, 1)
       If DbSeek( fSernum )
          fSernav := Sernav   ;   fServje := Servje   ;   fSerhud := Serhud
          fSerflg := Serflg   ;   fSerfud := Serfud   ;   fSerori := Serori
          fSernma := Sernma   ;   fSeradu := Seradu   ;   fSeragm := Seragm; fSerlyd:= Serlyd
          lNoUpdate:= lUpdflg := If(Empty(Serexp), .F.,.T.)
          lNewMani := .F.     ;   Clear Type          ;   Keyb Chr( PGDN )
       Else
          Error("Numero de Servicio no existe")  ;  lOkey:= .F.
       EndIf
    EndIf

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkConoHjo( cModo )
    Local lOkey:= .T., nReg := Recno()

    DbSelect( M_CONOCIMIENTO, 2)
    fConhjo := If(Empty(fConhjo), fConmdr, fConhjo)
    fConcra := If(Empty(fConhjo), fConcra_2, fConcra)
    If cModo == "1"
       If DbSeek( " "+fSernum+fConlin+fPuecod+fConmdr+fConhjo )
          Error("Nro. de Conocimiento ya fue ingresado")  ;  lOkey:= .F.
       EndIf
    Else
       If DbSeek( " "+fSernum+fConlin+fPuecod+fConmdr+fConhjo ) .And. nPointer != nReg
          Error("Nro. de Conocimiento ya fue ingresado")  ;  lOkey:= .F.
       EndIf
    Endif
    DbGoto( nReg )
    DbSelect( M_CONOCIMIENTO, 1)

Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function DupNotific()
    If Empty(fConnot)
       fConnot := fConcon   ;  Getlist[7]:Display()
    EndIf
Return( .T. )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CargaTrtCono()

    (cFiltmp1)->( __DbZap() )
    (cFiltmp2)->( __DbZap() )

    If fContrt $ "LCL FL  FCL STO"
       fConCpc = DarItem(M_TRATOS,1, fSernum+fConite+fContrt, 'ConCpc')
       Select( M_MERCADERIA )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()

          oGetDamnum(fSernum+fConite+fContrt+Merite)

          Select( cFiltmp1 )
          DbAppend()
          Repl Merite   With (M_MERCADERIA)->Merite, Mertpo With (M_MERCADERIA)->Mertpo
          Repl Merblt   With (M_MERCADERIA)->Merblt, Merclb With (M_MERCADERIA)->Merclb
          Repl Merclm   With (M_MERCADERIA)->Merclm, Merdes With (M_MERCADERIA)->Merdes
          Repl Merdes_2 With (M_MERCADERIA)->Merdes_2
          Repl Merpes With (M_MERCADERIA)->Merpes, Mervol With (M_MERCADERIA)->Mervol
          Repl Mercbr   With (M_MERCADERIA)->Mercbr

          If !Empty(oCntite:= DarItem(M_DESGLOSE,3,fSernum+fConite+(M_MERCADERIA)->Merite,"Cntite")) .Or.;
             !Empty(oCntite:= DarItem(M_DESGLOSE,1,fSernum+fConite+(M_MERCADERIA)->Merite,"Cntite"))
             Repl Cntite   With oCntite
             Repl Conite_2 With (M_DESGLOSE)->Conite
             Repl Cntnum_2 With DarItem(M_CONTENEDOR,1,fSernum+(M_DESGLOSE)->Conite+"FCL"+oCntite,"If(!Empty(Cntnum_2),Cntnum_2,Cntnur)")
          EndIf

          Repl Damnum With oDamnum, Damcnl With oDamcnl, Damtpd With oDamtpd
          Repl Damfnm With oDamfnm, Damflv With oDamflv
          DbCommit()

          Select( M_MERCADERIA )  ;  nItemB ++  ;  nTvolu += Mervol
          nTblt += If(fContrt=="FCL",0,Merblt)  ;  nTpeso += Merpes
          DbSkip()
       Enddo
    EndIf

    If fContrt $ "LCL FL  FCL"
       Select( M_CONTENEDOR )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()

          oGetDamnum(fSernum+fConite+fContrt+Cntite)

          Select( cFiltmp2 )
          DbAppend()
          Repl Cntite With (M_CONTENEDOR)->Cntite, Cntnum With (M_CONTENEDOR)->Cntnum
          Repl Cnttam With (M_CONTENEDOR)->Cnttam, Cnttpo With (M_CONTENEDOR)->Cnttpo
          Repl Cntsll With (M_CONTENEDOR)->Cntsll, Cntblt With (M_CONTENEDOR)->Cntblt
          Repl Cntclb With (M_CONTENEDOR)->Cntclb, Cntcne With (M_CONTENEDOR)->Cntcne
          Repl Cntdfl With (M_CONTENEDOR)->Cntdfl, Cntubi With (M_CONTENEDOR)->Cntubi
          Repl Cntslr With (M_CONTENEDOR)->Cntslr, Cntscn With (M_CONTENEDOR)->Cntscn
          Repl Cntnur With (M_CONTENEDOR)->Cntnur, Entsll With (M_CONTENEDOR)->Entsll
          Repl Cntsll_2 With (M_CONTENEDOR)->Cntsll_2
          Repl Cntimo With (M_CONTENEDOR)->Cntimo
          Repl Cntiso With (M_CONTENEDOR)->Cntiso

          If fContrt == "FCL"
             Repl Merpre With (M_CONTENEDOR)->Cntpre-(M_CONTENEDOR)->Cnttre
             Repl Merite With DarItem(M_DESGLOSE,2,fSernum+fConite+Cntite,"Merite")
             Repl Conite_2 With If(!Empty((M_DESGLOSE)->Conite_2),(M_DESGLOSE)->Conite_2,(M_DESGLOSE)->Conite)
          EndIf

          Repl Damnum With oDamnum, Damcnl With oDamcnl, Damtpd With oDamtpd
          Repl Damfnm With oDamfnm, Damflv With oDamflv
          DbCommit()

          Select( M_CONTENEDOR )  ;  nItemC ++
          nTblt+= If(fContrt=="FCL",Cntblt,0)
          DbSkip()
       Enddo
    EndIf

    If fContrt == "VEI"
       Select( M_VEHICULOS )
       DbSeek( fSernum+fConite+fContrt )
       While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()

          oGetDamnum(fSernum+fConite+fContrt+Veiite)

          Select( cFiltmp2 )
          DbAppend()
          Repl Cntite   With (M_VEHICULOS)->Veiite, Cntsll With (M_VEHICULOS)->Veichm
          Repl Cntpbm   With (M_VEHICULOS)->Veipbm, Cntvlm With (M_VEHICULOS)->Veivlm
          Repl Cntclm   With (M_VEHICULOS)->Veiclb, Cntdes With (M_VEHICULOS)->Veides
          Repl Cntdes_2 With (M_VEHICULOS)->Veides_2

          Repl Damnum With oDamnum, Damcnl With oDamcnl, Damtpd With oDamtpd
          Repl Damfnm With oDamfnm, Damflv With oDamflv
          DbCommit()

          Select( M_VEHICULOS )   ;  nItemV ++
          nTpeso += Veipbm        ;  nTvolu += Veivlm
          DbSkip()
       Enddo
    EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure SaveTrtCono()
     Local nMaxCnt, nPromCnt, cAuxClb

     Select( cFiltmp1 )
     DbGotop()  ;  cAuxClb := Merclb
     While !Eof()
        If cAuxClb != Merclb
           cAuxClb := "BUL"   ;  Exit
        EndIf
        DbSkip()
     Enddo

     Select( M_TRATOS )
     lFound := DbSeek( fSernum+fConite+fContrt )
     If If(lFound, RecordLock(), RecordAdd())
        If !lFound
           Repl Sernum With fSernum, Conite With fConite
           Repl Contrt With fContrt, Confre With Date()
        EndIf
        Repl Contpm With nTpeso, Contvm With nTvolu, Contbm With nTblt
        Repl Contcn With If(fContrt=="VEI", nItemV, nItemC)
        Repl Conclb With cAuxClb
        Repl Contbr With If(fContrt $ "FL FCL" .And. Contbr>0, nTblt, Contbr)
        Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg) )

        If     fContrt == "FCL" .And. nItemC == 0
               DbDelete()  ;  nItemB := 0
        ElseIf fContrt == "VEI" .And. nItemV == 0
               DbDelete()
        ElseIf !(fContrt $ "FCL VEI") .And. nItemB == 0
               DbDelete()  ;  nItemC := 0
        EndIf
        DbUnlock()

        If fContrt $ "LCL FL  FCL STO"
           Select( cFiltmp1 )
           DbGotop()
           While !Eof()
              fMerite := Merite  ;  fMertpo := Mertpo  ;  fMerblt := Merblt
              fMerclb := Merclb  ;  fMerclm := Merclm  ;  fMerdes := Merdes+Merdes_2
              fMerpes := Merpes  ;  fMervol := Mervol  ;  fMercbr := Mercbr

              fDamnum:= Damnum; fDamcnl:= Damcnl; fDamtpd:= Damtpd
              fDamfnm:= Damfnm; fDamflv:= Damflv

              If fContrt == "STO"
                 GrabaDamMerc(fSernum,fConite,fContrt,fMerite)
              EndIf

              Select( M_MERCADERIA )
              lFound := DbSeek( fSernum+fConite+fContrt+fMerite )
              If If(lFound, RecordLock(), RecordAdd())
                 If !lFound
                    Repl Sernum With fSernum, Conite With fConite
                    Repl Contrt With fContrt, Merite With fMerite
                 EndIf
                 Repl Mertpo With fMertpo, Merblt With fMerblt
                 Repl Merclb With fMerclb, Merclm With fMerclm
                 Repl Merdes   With Left(fMerdes,30)
                 Repl Merdes_2 With SubS(fMerdes,31)
                 Repl Merpes With fMerpes, Mervol With fMervol
                 Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg) )
                 Repl Mercbr With fMercbr
                 DbCommit()  ;  DbUnlock()
              EndIf

              Select( cFiltmp1 ) ;  DbSkip()
           Enddo

           Select( M_MERCADERIA )
           If DbSeek(fSernum+fConite+fContrt+Padl(nItemB+1,3))
              While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
                 If RecordLock()
                    Repl Imgflg With Flag(Imgflg,.F.)
                    DbDelete() ; DbUnlock()
                 EndIf
                 DbSkip()
              Enddo
           EndIf
        EndIf

        If fContrt $ "LCL FL  FCL"
           Select( cFiltmp2 )
           DbGotop()  ;  nMaxCnt:= 0
           DbEval({|| nMaxCnt+=If(Cnttam=='20',1,2)},,{|| !Eof() },,,.T.)
           nPromCnt := Round(nTpeso/nMaxCnt, 3)

           DbGotop()
           While !Eof()
              fCntite:= Cntite; fCntnum:= Cntnum; fCnttam:= Cnttam; fCntscn:= Cntscn
              fCnttpo:= Cnttpo; fCntsll:= Cntsll; fCntblt:= Cntblt
              fCntclb:= Cntclb; fCntcne:= Cntcne; fCntdfl:= Cntdfl
              fCntsll_2:= Cntsll_2; fCntimo:= Cntimo; fCntiso:= Cntiso
              fCntpbm:= Round(If(fCnttam='20', nPromCnt, 2*nPromCnt),3)
              fCnttma:= If(fCnttam='20', 2200,4000)   ;  fCntubi := Cntubi
              fCntslr:= Cntslr; fEntsll:= Entsll

              fDamnum:= Damnum; fDamcnl:= Damcnl; fDamtpd:= Damtpd
              fDamfnm:= Damfnm; fDamflv:= Damflv

              GrabaDamMerc(fSernum,fConite,fContrt,fCntite)

              Select( M_CONTENEDOR )
              lFound := DbSeek( fSernum+fConite+fContrt+fCntite )
              If If(lFound, RecordLock(), RecordAdd())
                 If !lFound
                    Repl Sernum With fSernum, Conite With fConite
                    Repl Contrt With fContrt, Cntite With fCntite
                 EndIf
                 Repl Cntite With fCntite, Cntnum With fCntnum
                 Repl Cnttam With fCnttam, Cnttpo With fCnttpo
                 Repl Cntsll With fCntsll, Cntblt With fCntblt
                 Repl Cntpbm With fCntpbm, Cnttma With fCnttma
                 Repl Cntclb With fCntclb, Cntcne With fCntcne
                 Repl Cntdfl With fCntdfl, Cntubi With fCntubi
                 Repl Cntslr With fCntslr, Cntscn With fCntscn
               *-Repl Cntsll_2 With fCntsll_2
                 Repl Cntimo With fCntimo, Entsll With fEntsll
                 Repl Cntiso With fCntiso
                 Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg))
                 DbCommit()  ;  DbUnlock()

                 If !Empty(Cntnur)
                    CmbUbi(fSernum+Cntnur,fCntubi,fConite)
                 EndIf

              Endif

              Select( cFiltmp2 )   ;   DbSkip()
           Enddo

           Select( M_CONTENEDOR )
           If DbSeek(fSernum+fConite+fContrt+Padl(nItemC+1,3))
              While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
                 If RecordLock()
                    Repl Imgflg With Flag(Imgflg,.F.)
                    DbDelete() ; DbUnlock()
                 EndIf
                 DbSkip()
              Enddo
           EndIf
        EndIf

        If fContrt == "VEI"
           Select( cFiltmp2 )
           DbGotop()
           While !Eof()
              fVeiite := Cntite  ;  fVeichm := Cntsll  ;  fVeiclb := Cntclm
              fVeipbm := Cntpbm  ;  fVeivlm := Cntvlm  ;  fVeides := Cntdes+Cntdes_2

              fDamnum:= Damnum; fDamcnl:= Damcnl; fDamtpd:= Damtpd
              fDamfnm:= Damfnm; fDamflv:= Damflv

              GrabaDamMerc(fSernum,fConite,fContrt,fVeiite)

              Select( M_VEHICULOS )
              lFound := DbSeek( fSernum+fConite+fContrt+fVeiite )
              If If(lFound, RecordLock(), RecordAdd())
                 If !lFound
                    Repl Sernum With fSernum, Conite With fConite
                    Repl Contrt With fContrt, Veiite With fVeiite
                 EndIf
                 Repl Veiite With fVeiite, Veichm With fVeichm
                 Repl Veipbm With fVeipbm, Veivlm With fVeivlm
                 Repl Veiclb With fVeiclb, Veides With Left(fVeides,30)
                 Repl Veides_2 With SubS(fVeides,31)
                 Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg))
                 DbCommit()  ;  DbUnlock()
              EndIf

              Select( cFiltmp2 )   ;   DbSkip()
           Enddo

           Select( M_VEHICULOS )
           If DbSeek(fSernum+fConite+fContrt+Padl(nItemV+1,3))
              While fSernum+fConite+fContrt==Sernum+Conite+Contrt .And. !Eof()
                 If RecordLock()
                    Repl Imgflg With Flag(Imgflg,.F.)
                    DbDelete() ; DbUnlock()
                 EndIf
                 DbSkip()
              Enddo
           EndIf
        EndIf

     EndIf
     DbCommitAll()

     getInfoTal(fSernum+fConite+fContrt,"T","I")  // Generar JSON

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DeleteCono()
    Local lExito := .T., fConite := Conite, nArea := Select()

    ShowTecla({"Esc"}, {"Salir"})
    If !Existe(M_TARJAS, 1, fSernum+fConite)
       If Consit != "A"
          nAlt := MultiBox("! Al eliminar el conocimiento todo su detalle se perdera",;
                   " Precauci¢n ", {" Ok "}, C_Error)
          If nAlt=1
          nAlt := MultiBox("¨ Eliminar conocimiento " + Ltrim(fConite)+ " ?",;
                           " Confirme ", {" Si ", " No "}, C_Tabla)

          If nAlt=1 .And. RecordLock() .And.;
                          (M_TRATOS    )->( FileLock() ) .And.;
                          (M_MERCADERIA)->( FileLock() ) .And.;
                          (M_CONTENEDOR)->( FileLock() ) .And.;
                          (M_VEHICULOS )->( FileLock() ) .and.;
                          (T_DUASXMERC )->( FileLock() )

             Repl Consit With "A", Audpak With Packet()
             Repl Imgflg With Flag(Imgflg,.F.)

             *-------------------- DAMs   ---------------------*
             DbSelect(T_DUASXMERC, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)
                DbDelete()  ;  DbSkip()
             Enddo

             *-------------------- Tratos ---------------------*
             DbSelect(M_TRATOS, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)
                DbDelete()  ;  DbSkip()
             Enddo
             *------------------- Mercaderia ------------------*
             DbSelect(M_MERCADERIA, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)
                DbDelete()  ;  DbSkip()
             Enddo
             *------------------- Contenedor ------------------*
             DbSelect(M_CONTENEDOR, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)
                DbDelete()  ;  DbSkip()
             Enddo
             *------------------- Vehiculos -------------------*
             DbSelect(M_VEHICULOS, 1)
             DbSeek( fSernum+fConite )
             While fSernum+fConite == Sernum+Conite .And. !Eof()
                Repl Imgflg With Flag(Imgflg,.F.)
                DbDelete()  ;  DbSkip()
             Enddo

             DbCommitAll()  ;  DbUnlockAll()
          EndIf
          EndIf
       EndIf
    Else
       Error("Mercaderia tiene tarja, verifique")
    EndIf
    ShowTecla()  ;  Select( nArea )

Return( lExito )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*

Procedure Flag( fImgflg, lRepl )
  Local cValor
  lRepl  := If( lRepl == NIL, TRUE, lRepl )
  cValor := If( lRepl, IADD, If( !Empty( fImgflg ), fImgflg, ICHG ) )
Return( cValor )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*

Function PadLCero( cVar, nLon )
    Local lOkey:= .T.
    &cVar := Padl(Val(&cVar),nLon,'0')
Return( lOkey )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta11Aniadir()
   Local nHijos:= 0, lReturn:= .F., nArea:= Sele(), nI:= 0
   Local aErrFL:= {}, aCntFL:= {}, cBuscar:= Sernum+Conite+"FL "

   DbSelect(M_CONTENEDOR,1)
   DbSeek(cBuscar)
   While cBuscar == Sernum+Conite+"FL " .and. !eof()
      Aadd(aCntFL,Sernum+Cntnum)
      DbSkip()
   End
   DbSelect(M_INGRESOS,5)
   For nI:= 1 To Len(aCntFL)
      If !DbSeek(aCntFL[nI]) .Or. EndSeek(aCntFL[nI]) .And. Ingsit == "A"
         Aadd(aErrFL,nI)
      EndIf
   Next

   If (Len(aErrFL) > 0)
      Error("Contenedor(es) no ha(n) pasado por balanza")
   Else
      Select(M_CONOCIMIENTO)
      Window(10,20,15,59," Generar LCL ")
      Showtecla({"Esc"},{"Salir"})

      @12,22 Say "BL Madre ¯ "+Conmdr
      @13,22 Say "Hijos #  ¯" Get nHijos Pict "@K 999" Valid nHijos > 0
      SetCursor(ON); Read; SetCursor(OFF)
      If Lastkey() # ESC
         Mensaje("Espere un Momento, Por favor"," Procesando ",C_ACCION)
         GenBLhijos(nHijos); lReturn:= .T.
         Mensaje()
      EndIf
      Window(); Showtecla()
   EndIf
   Sele(nArea)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GenBLhijos(nHijos)
   Local nLoop:= nI:= nJ:= 0
   Local aName02:= {}, aName05:= {}, aTmp05:= {}

   _Buscar:= Sernum+Conite+"FL "
   _Sernum:= Sernum; _Conite:= Conite
   Afields(aTempo2:= Array(FCount()))
   For nI:= 4 to Len(aTempo2)
       Aadd(aName02,&(aTempo2[nI]))
   Next

   DbSelect(M_CONTENEDOR)
   DbSeek(_Buscar)
   While _Buscar == Sernum+Conite+Contrt .and. !eof()
      Afields(aTempo5:= Array(FCount())); aTmp05:= {}
      For nI:= 4 to Len(aTempo5)-10
        Aadd(aTmp05,&(aTempo5[nI]))
      Next
      Aadd(aName05,aTmp05)
      DbSkip()
   End

   While (++nLoop <= nHijos)
      nItehjo:=(M_SERVICIO)->Sercrr+1

      Sele(M_CONOCIMIENTO)
      If Recordadd()
         Repl Sernum   With _Sernum, Conite With Padl(nItehjo,3)
         Repl Conite_2 With _Conite
         For nI:= 1 To Len(aName02)
             Repl &(aTempo2[nI+3]) With aName02[nI]
         Next
       *-Repl Conenv With "3"
         Repl Imgflg With Flag(Imgflg)
         DbCommit(); DbUnlock()
      EndIf

      Sele(M_CONTENEDOR)
      For nI:= 1 To Len(aName05)
          If Recordadd()
             Repl Sernum With _Sernum, Conite With Padl(nItehjo,3)
             Repl Contrt With "LCL"
             For nJ:= 1 To Len(aName05[nI])
                 Repl &(aTempo5[nJ+3]) With aName05[nI][nJ]
             Next
             Repl Imgflg With Flag(Imgflg)
             DbCommit(); DbUnlock()
          EndIf
      Next

      Sele(M_SERVICIO)
      If Recordlock()
         Repl Sercrr With nItehjo, Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
   End

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure LookForMM(nF,nC)
   Local Getlist:= {}, lWhile:= .T., dSernma:= Spac(10), dServia:= " "
   Local bSet := SetKey(F3,""), bSave:= SaveScreen(nF,01,nF,79)
   Local bSet2:= SetKey(F4,""), jGoto:= (DICC_DATOS)->(Recno())
   Local bSet3:= SetKey(F6,""), bSet4:= SetKey(F9,"")
   Local nSele:= Sele(), nIndi:= IndexOrd()
   Local cCondi

   While lWhile
      @nF, nC Say "Manifiesto  ¯"
      @nF, nC+14 Get dServia In Servia
      @nF, nC+15 Get dSernma In Sernm1 Ret Sernma
      Read
      If Lastkey() # ESC
         cCondi:= If(dServia == "T","Sernav == 'VTE'",".T.")
         DbSelect(M_SERVICIOS,3)
         If DbSeek(dSernma)
            While dSernma == Sernma .and. !eof()
               If &cCondi
                  Keyb Chr(13)
                  fSernum:= Sernum; lWhile:= .F.; Exit
               EndIf
               DbSkip()
            End
            If Empty(fSernum)
               Error("Manifiesto no es terrestre, verifique")
            EndIf
         Else
            Error("Numero de Manifiesto no existe, verifique")
         EndIf
      Else
         lWhile:= .F.; (DICC_DATOS)->(DbGoto(jGoto))
      EndIf
   End
   RestScreen(nF,01,nF,79,bSave)
   SetKey(F3,bSet)
   SetKey(F4,bSet2)
   SetKey(F6,bSet3)
   SetKey(F9,bSet4)
   DbSelect(nSele,nIndi)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta11Comision()
    Local nArea := Select(), cTmp, lView, cPad:= " "
    Local fVolnum:= "", fVolfre:= Date(), cBuscar:= Sernum+Conite
    Local fAuxcod, nSele
    Priva fComcod, fComc20, fComc40, fComsto, fComvei, fCliruc, fComglo
    Priva fConTrf, fConCom, lEdit
    Priva fConc20, fConc40, fConsto, fConvei, fConvei2, fCondes

    ShowTecla({"Esc"}, {"Salir "})
    If fVolfre >= fNET
       fTrfcod:= Trfcod; fAuxcod:= fComcod:= Comcod; fConcom:= Concom
       lView  := Existe(M_FACTURAS,5,cBuscar)
       cTmp   := If(lView, " Consulta ", " Asignacion ")

       fComc20:= DarItem(T2_COMISIONES,1,"1"+fComcod,"Comc20")
       fComc40:= (T2_COMISIONES)->Comc40
       fComsto:= (T2_COMISIONES)->Comsto
       fComvei:= (T2_COMISIONES)->Comvei

       fConc20 := DarItem(T_COMISIONES,1,fConcom,"Comc20")
       fConc40 := (T_COMISIONES)->Comc40
       fConsto := (T_COMISIONES)->Comsto
       fConvei := (T_COMISIONES)->Comvei
       fConvei2:= (T_COMISIONES)->Comvei2
       fCondes := (T_COMISIONES)->Comdes

       Window(10,10,19,69,cTmp+"(Item " + AllTrim(ConIte) + ") ")
       @12,12 Say "Comisionista    ¯" Get fComcod In Comcod Key "1" Show 30 Valid VerCom(@fAuxcod,fComcod)
       @13,12 Say "C20:"+Str(fComc20,7,2)+" C40:"+Str(fComc40,7,2)+" "+;
                  "STO:"+Str(fComsto,6,2)+" VEI:"+Str(fComvei,6,2)
       @14,12 Say "Trf Asoc ¯" Get fTrfcod In Trfco2 Ret Trfcod Show 30
       @15,12 Say "Com Almu ¯" Get fConcom Pict "@!" When .F.
       @15,25 Say fCondes
       @16,12 Say "C20:"+Str(fConc20,7,2)+" C40:"+Str(fConc40,7,2)+" "+;
                  "STO:"+Str(fConsto,6,2)+" VEI:"+Str(fConvei,6,2)
       @17,12 Say "VEI2:"+Str(fConvei2,6,2)
       If lView
          Clear Gets
          @0,80 Get cPad
          Read
       Else
          SetCursor(ON); Read; SetCursor(OFF)
       EndIf
       If !lView .and. Lastkey() # ESC
          nAlt := MultiBox("¨ Grabar Tarifas ?", " Confirme ", {" Si ", " No "}, C_Tabla)
          If nAlt == 1
             If Recordlock()
                Repl Trfcod With fTrfcod, Concom With fConcom
                Repl Comcod With fComcod, Imgflg With Flag(Imgflg,.F.)
                Repl Audpak With Packet()
                DbCommit(); DbUnlock()

                nSele:= sele()
                dbSelect(M_TRATOS,1)
                dbSeek(cBuscar)
                while cBuscar == serNum+conIte .and. !eof()
                   getInfoTal(cBuscar+conTrt,"T","I")  // Generar JSON
                   dbSkip()
                end
                select(nSele)

             EndIf
          EndIf
       EndIf
       Window()
    Else
       fTrfCod=TrfCod; fConCom=ConCom
       lView = Existe(M_FACTURAS,5,cBuscar)
       cTmp := iif(lView, " Consulta ", " Asignacion ")

       fTrfCod=TrfCod;    fConCom=ConCom
       Window(11,12,16,59, cTmp + "(Item " + AllTrim(ConIte) + ") " )
       @13,15 Say "Plan Tarifario  ¯ " Get fTrfCod In TrfCod Show 20
       @14,15 Say "Comision Almusa ¯ " Get fConCom In Concom Show 10 Ret ComNum
       If lView
          Clear Gets;  Inkey(0)
       Else
          SetCursor( ON )
          Read
          SetCursor( OFF)
       EndIf
       If !lView .And. Lastkey() != ESC
          nAlt := MultiBox("¨ Grabar Tarifas ?", " Confirme ", {" Si ", " No "}, C_Tabla)
          If nAlt == 1 .and. Recordlock()
             Repl TrfCod With fTrfCod, ConCom With fConCom
             Repl Imgflg With Flag(Imgflg,.F.)
             Repl Audpak With Packet()
             DbCommit(); DbUnlock()
          EndIf
       Endif
       Window()
    EndIf

    Select(nArea)
    ShowTecla()

Return

Function TieneVol()
   Local nArea := Select()
   Local lRespuesta := .F.
   Local cKey:=Sernum+ConIte

   DbSelect(M_TRATOS,1)
   dbSeek( cKey )
   While (Sernum+ConIte)==cKey .And. !Eof()
      If !Empty(VolNum)
         lRespuesta := .T.
      Endif
      dbSkip()
   Enddo
   Select(nArea)
Return (lRespuesta)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ViewVolnum()
   Local cBuscar:= Sernum+Conite, cGlosa:= ""
   Local fContrt, cTmp, nSele:= Sele(), aGlosa, x:= 1

   DbSelect(M_TRATOS,1)
   If DbSeek(cBuscar)
      While cBuscar == Sernum+Conite .and. !eof()
         cTmp:= " "+Contrt+": V: "+Volnum; fContrt:= Contrt
         DbSelect(M_FACTURAS,5)
         If DbSeek(cBuscar+fContrt)
            While cBuscar+fContrt == Sernum+Conite+Contrt .and. !eof()
               If Facsit # "0"
                  cGlosa+= cTmp+" F: "+Facnum+" "+Facmnd+" "+Tran(Factot,'@R 9,999,999.99')+";"
               EndIf
               DbSkip()
            End
            If Empty(cGlosa)
               cGlosa+= cTmp+";"
            EndIf
         Else
            cGlosa+= cTmp+";"
         EndIf
         Select(M_TRATOS)
         DbSkip()
      End
      cGlosa:= Left(cGlosa,Len(cGlosa)-1)
      aGlosa:= Split(cGlosa,";")
      Window(10,15,16,65," Volantes y Facturas ")
      Showtecla({"Esc"},{"Salir"})
      aChoice(11,16,15,64,aGlosa,,"Navi2gate",x)
      Window(); Showtecla()
   Else
      Error("Conocimiento no tiene Volante")
   EndIf
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Gastos()
   Local aField:= {"' '+Gstite+' '+Left(Gstcon,30)+' '+Gstmnd+' '+Tran(Gstimp,'@R 999,999.99')+' '"}
   Local bFunct:= {|x,y| CtrGastos(x,y)}, bFiltr:= {|| Sernum == fSernum}
   Local nSele := Sele()

   Window(06,16,21,65," Detalle de Gastos ")
   Showtecla({"Esc","Ins","Enter","Del"},{"Salir","A¤ade","Edita","Borra"})
   @07,18 Say "It Glosa                          M   Importe" Color C_INTENSO
   @19,16 Say "Ã"+Repl("Ä",48)+"´" Color C_INTENSO
   @20,18 Say "TOTALES :  S/.         0.00  US$         0.00" Color C_INTENSO

   DbSelect(M_GASTOS,1); RefreshTot()
   Browsing(08,17,18,64, aField,, bFunct,"","", fSernum, bFiltr)
   Window(); Showtecla()
   Select(nSele)

Return(1)


*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrGastos(nMod,oObj)
   Local nKey:= Lastkey(), nReturn:= 1

   If nKey == INSERT
      If AddGasto(.T.)
         nReturn:= 2; Keyb Chr(30)
      Else
         Keyb Chr(19)
      EndIf
   ElseIf nKey == ENTER .and. !Empty(Gstite)
      nReturn:= If(AddGasto(.F.),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(Gstite)
      nReturn:= If(DelGasto(),2,nReturn)
      If fSernum # Sernum
         oObj:Refreshall(); oObj:Gotop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC
      nReturn:= 0
   EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure AddGasto(lAdd)
   Local dGstfre, dGstite:= 0, dGstcon, dGstmnd, dGstimp, lReturn:= .F.
   Local nGoto:= Recno(), cTitle:= " "+If(lAdd,"A¤adir","Editar")+" Item # "

   If lAdd
      DbSeek(fSernum)
      DbEval({|| dGstite++ },,{|| fSernum == Sernum },,,.T.)
      dGstite++
      DbGoto(nGoto)
   Else
      dGstite:= Val(Gstite)
   EndIf
   dGstfre:= If(lAdd,Date(),Gstfre)
   dGstcon:= If(lAdd,Spac(50),Gstcon)
   dGstmnd:= If(lAdd," ",Gstmnd)
   dGstimp:= If(lAdd,  0,Gstimp)

   Window(08,19,15,62,cTitle+Str(dGstite,2)+" ")
   Showtecla({"Esc"},{"Salir"})

   @10,21 Say "Fecha   ¯" Get dGstfre Pict "@D" Valid !Empty(dGstfre)
   @11,21 Say "Glosa   ¯" Get dGstcon Pict "@!S30" Valid !Empty(dGstcon)
   @12,21 Say "Moneda  ¯" Get dGstmnd In Canmc1 Show 10
   @13,21 Say "Importe ¯" Get dGstimp Pict "@K 999,999.99" Valid dGstimp > 0
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      If If(lAdd,Recordadd(),Recordlock())
         Repl Sernum With fSernum, Gstite With Str(dGstite,2)
         Repl Gstfre With dGstfre
         Repl Gstcon With dGstcon, Gstmnd With dGstmnd
         Repl Gstimp With dGstimp, Imgflg With Flag(Imgflg,If(!lAdd,.F.,.T.))
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf

   Window(); Showtecla()
   If lReturn
      RefreshTot()
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure DelGasto()
   Local lReturn:= .F., nGoto

   If Multibox("¨ Eliminar item # "+Gstite+" ?"," Confirme ",;
              {" No "," Si "},C_TABLA) == 2
      If Recordlock()
         Dbdelete(); DbUnlock()
      EndIf
      DbSkip(); nGoto:= Recno()
      While fSernum == Sernum .and. !eof()
         If Recordlock()
            Repl Gstite With Str(Val(Gstite)-1,2)
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         DbSkip()
      End
      DbGoto(nGoto)
      RefreshTot(); lReturn:= .T.
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure RefreshTot()
   Local nGoto:= Recno()
   Local nTotSol:= nTotDol:= 0

   DbSeek(fSernum)
   DbEval({|| nTotSol+= If(Gstmnd == "S",Gstimp,0),;
              nTotDol+= If(Gstmnd == "D",Gstimp,0)},,{|| fSernum == Sernum },,,.T.)
   DbGoto(nGoto)
   @20,33 Say Tran(nTotSol,'@R 9,999,999.99') Color C_INTENSO
   @20,51 Say Tran(nTotDol,'@R 9,999,999.99') Color C_INTENSO

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure VerCom(fAuxcod,fComcod)
   Local nC:= Col(), nF:= Row(), lExiste, fTrfdes

   lExiste:= Existe(T2_COMISIONES,1,"1"+fComcod)
   If lExiste .and. fAuxcod <> fComcod
      fAuxcod:= fComcod
      fComc20:= DarItem(T2_COMISIONES,1,"1"+fComcod,"Comc20")
      fComc40:= (T2_COMISIONES)->Comc40
      fComsto:= (T2_COMISIONES)->Comsto
      fComvei:= (T2_COMISIONES)->Comvei
      fTrfcod:= (T2_COMISIONES)->Trfcod
      fTrfdes:= DarItem(T2_TARIFAS,1,fTrfcod,"Trfdes")
      fConcom:= (T2_COMISIONES)->Concom

      fConc20 := DarItem(T_COMISIONES,1,fConcom,"Comc20")
      fConc40 := (T_COMISIONES)->Comc40
      fConsto := (T_COMISIONES)->Comsto
      fConvei := (T_COMISIONES)->Comvei
      fConvei2:= (T_COMISIONES)->Comvei2
      fCondes := (T_COMISIONES)->Comdes
      Aeval(Getlist, { |x| x:Display()})

      @13,12 Say "C20:"+Str(fComc20,7,2)+" C40:"+Str(fComc40,7,2)+" "+;
                 "STO:"+Str(fComsto,6,2)+" VEI:"+Str(fComvei,6,2)
      @14,26 Say fTrfdes
      @15,25 Say fCondes
      @16,12 Say "C20:"+Str(fConc20,7,2)+" C40:"+Str(fConc40,7,2)+" "+;
                 "STO:"+Str(fConsto,6,2)+" VEI:"+Str(fConvei,6,2)
      @17,12 Say "VEI2:"+Str(fConvei2,6,2)
   EndIf
   SetPos(nF,nC)

Return(lExiste)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Function Navi2gate(nModo,nAct,nIni)
   Local nKey:= Lastkey(), nReturn:= 2

   If nModo == 1                             //*------->  Top
      Tone(300,1)
   ElseIf nModo == 2                         //*------->  Bottom
      Tone(300,1)
   Else
      If Chr(nKey) == Chr(ESC)
         nReturn:= 0
      EndIf
   EndIf
Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure AddActas(fCntubi)
   Local nGoto   := (TAB_GENERAL)->(Recno())
   Local nSele   := Sele(), cColor:= SetColor()
   Local cFiletmp:= Left(Filetmp('dbf'),8), fGrlcod:= "63"
   Local aStru   := { {"Grlicd","C", 1,0},;
                      {"Grlids","C",30,0},;
                      {"Grlsel","C", 1,0} }
   Local bFuncti := {|x,y| CtrTmp(x,y)}
   Local aCampos := {"' '+Grlicd+' '+Left(Grlids,27)+' '+Grlsel+' '"}
   Priva fAuxubi := allTrim(fCntubi)

   DbCreate(cFiletmp, aStru)
   If !NetUse(cFiletmp,,.F.)
      Return
   EndIf

   DbSelect(TAB_GENERAL,1)
   DbSeek(fGrlcod)
   While fGrlcod == Grlcod .and. !eof()
      Select(cFiletmp)
      DbAppend()
      Repl Grlicd with (TAB_GENERAL)->Grlicd
      Repl Grlids with (TAB_GENERAL)->Grlids
      If (TAB_GENERAL)->(AllTrim(Grlicd)) $ fAuxubi
         Repl Grlsel with "*"
      EndIf
      DbCommit()
      Sele(TAB_GENERAL)
      DbSkip()
   End

   Select(cFiletmp); DbGotop(); nL2:= 06+RecC()
   Window(05,37,nL2,75," Aviso de Inventario",C_TABLA)
   Showtecla({"Esc"},{"Salir"})
   SetColor(C_TABLA); Keyb Chr(19)
   Browsing(06,38,nL2-1,74,aCampos,,bFuncti,"","")
   fCntubi:= fAuxubi
   Window(); Showtecla()
   SetColor(cColor)
   (TAB_GENERAL)->(DbGoto(nGoto))
   DbClosearea()
   Ferase(cFiletmp+".dbf")
   Select(nSele)

Return(.T.)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CtrTmp(nMod,oObj)
   Local nKey:= Lastkey(), nReturn:= 1

   If Str(nMod,1) $ "12"
      Tone(300,1)
   ElseIf nKey == BARSPACE
      Repl Grlsel With If(!Empty(Grlsel),"","*")
      DbCommit()
      If Empty(Grlsel)
         fAuxubi:= StrTran(fAuxubi,Grlicd,"")
      Else
         fAuxubi+= Grlicd
      EndIf
      Keyb Chr(19); nReturn:= 2
   ElseIf Chr(nKey) $ Chr(ENTER)+Chr(ESC)
      fAuxubi:= PadR(fAuxubi,3," "); nReturn:= 0
      SetLastkey(0)
   EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure GenActa()
   Local nSele   := Sele(), nGoto:= Recno()
   Local cFiletxt:= fSernum+allTrim(fConite)+".htm"
   Local cHtml   := Memoread(PATH_PTL+"acta.htm")
   Local aDeta   := {"Cntnur","Cnttam","Cntclb","Cnttpo","uCntblt","allTrim(Cntsll)","allTrim(Cntsll_2)","uIngfre","uCntubi"}
   Local fFecha, fHora, _n:= 0
   Local _nIndi  := (M_CONTENEDOR)->(IndexOrd()), _nGoto:= (M_CONTENEDOR)->(Recno())
   Local _cBuscar:= fSernum+Cntnur, _cItem, aActinv:= {}
   Local _nIndi2 := (M_CONOCIMIENTO)->(IndexOrd()); _nGoto2:= (M_CONOCIMIENTO)->(Recno())

   fFecha:= DarItem(M_CONTENEDOR,5,_cBuscar,"Stod(Left(Cntaiv,8))")
   fHora := SubS((M_CONTENEDOR)->Cntaiv,9)

   (M_CONTENEDOR)->(DbSetOrder(_nIndi))
   (M_CONTENEDOR)->(DbGoto(_nGoto))

   Window(10,24,15,55," Aviso de Inventario ")
   Showtecla({"Esc"},{"Salir"})
   @12,27 Say "Fecha ¯" Get fFecha Pict "@D" Valid !Empty(fFecha)
   @13,27 Say "Hora  ¯" Get fHora  Pict "@R 99:99" Valid !Empty(fHora)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      DbSelect(M_CONTENEDOR,5)
      DbSeek(_cBuscar)
      While _cBuscar == Sernum+Cntnur .and. !eof()
         If Recordlock()
            Repl Cntaiv With Dtos(fFecha)+fHora
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         _cItem:= Conite+";"+DarItem(M_CONOCIMIENTO,1,Sernum+Conite,"Conmdr")+";"
         _cItem+= (M_CONOCIMIENTO)->Conhjo+";"+(M_CONOCIMIENTO)->Concon+";"
         _cItem+= DarItem(M_MERCADERIA,1,Sernum+Conite,"Merdes+allTrim(Merdes_2)")
         aadd(aActinv,_cItem)
         DbSkip()
      End
      DbSelect(M_CONTENEDOR,_nIndi)
      DbGoto(_nGoto)

      DbSelect(M_CONOCIMIENTO,_nIndi2)
      DbGoto(_nGoto2)

      Select(nSele)
      uConite:= uConmdr:= uConhjo:= uValue4:= uValue5:= ""
      _aValue:= {"uConite","uConmdr","uConhjo","uValue4","uValue5"}; aValue4:= {}; aValue5:= {}

      For _j:= 1 To Len(aActinv)
          _aCampo:= Split(aActinv[_j],";")
          For _x:= 1 To Len(_aCampo)-2
              _cValue:= &(_aValue[_x])
              If !Empty(_cValue)
                 _cValue+= ","
              EndIf
              _cValue+= allTrim(_aCampo[_x])
              &(_aValue[_x]):= _cValue
          Next
       Next

       For _j:= 1 To Len(aActinv)
           _aCampo:= Split(aActinv[_j],";")
           For _x:= 4 To Len(_aCampo)
               _cValue:= &("aValue"+Str(_x,1))
               If !(Ascan(_cValue,allTrim(_aCampo[_x])) > 0)
                  aadd(_cValue,allTrim(_aCampo[_x]))
                  &("aValue"+Str(_x,1)):= _cValue
               EndIf
           Next
       Next

       For _j:= 1 To 2
           _cValue:= &("uValue"+Str(_j+3,1))
           _aValue:= &("aValue"+Str(_j+3,1))
           For _x:= 1 To Len(_aValue)
               If !Empty(_cValue)
                  _cValue+= ","
               EndIf
               _cValue+= allTrim(_aValue[_x])
           Next
           &("uValue"+Str(_j+3,1)):= _cValue
       Next

      cHtml:= StrTran(cHtml,"<#SERNUM#>",fSernum)
      cHtml:= StrTran(cHtml,"<#CONITE#>",uConite)
      cHtml:= StrTran(cHtml,"<#SERADU#>",DarItem(TAB_GENERAL,1,"13"+fSeradu,"Grlids"))
      cHtml:= StrTran(cHtml,"<#SERNAV#>",DarItem(TAB_GENERAL,1,'03'+fSernav,"Grlids"))
      cHtml:= StrTran(cHtml,"<#SERVJE#>",fServje)
      cHtml:= StrTran(cHtml,"<#SERFLG#>",Dtoc(fSerflg))
      cHtml:= StrTran(cHtml,"<#SERFUD#>",Dtoc(fSerfud))
    *-cHtml:= StrTran(cHtml,"<#SERAGM#>",DarItem(TAB_GENERAL,1,'25'+fSeragm,"Grlids"))
      cHtml:= StrTran(cHtml,"<#SERAGM#>",DarItem(T_AGENTES,1,If(fSernav=="VTE","3","2")+fSeragm,"Agedes"))
      cHtml:= StrTran(cHtml,"<#SERNMA#>",fSernma)
      cHtml:= StrTran(cHtml,"<#CONLIN#>",DarItem(TAB_GENERAL,1,'02'+uConlin,"Grlids"))
      cHtml:= StrTran(cHtml,"<#CONAGC#>",DarItem(T_AGENTES,1,"1"+uConagc,"Agedes"))
      cHtml:= StrTran(cHtml,"<#CONMDR#>",uConmdr)
      cHtml:= StrTran(cHtml,"<#CONHJO#>",uConhjo)
      cHtml:= StrTran(cHtml,"<#CONCON#>",uValue4)

      Select(cFiltmp1); DbGotop()
      cHtml:= StrTran(cHtml,"<#MERDES#>",uValue5)

      Select(cFiltmp2)
      DbGotop(); dHtml:= ""
      While !Eof()
       *-If !Empty(Cntubi)
         If SubS(_cBuscar,7) == Cntnur
            uCntubi:= ""; uCad:= allTrim(Cntubi); uCntblt:= allTrim(Str(Cntblt,6))
            For u:= 1 To Len(uCad)
                If !Empty(uCntubi)
                   uCntubi+= " / "
                EndIf
                uCntubi+= DarItem(TAB_GENERAL,1,"63"+SubS(uCad,u,1),"Grlids")
            Next
            uIngfre:= DarItem(M_INGRESOS,6,fSernum+Cntnur,"Dtoc(Ingfre)")

            dHtml+= "<tr"+If(_n++ % 2 == 0," class='linea'","")+">"
            For _u:= 1 To Len(aDeta)
                dHtml+= "<td>"+&(aDeta[_u])+"</td>"
            Next
            dHtml+= "</tr>"
         EndIf
         DbSkip()
      End
      cHtml:= StrTran(cHtml,"<#DETALLE#>",dHtml)
      cHtml:= StrTran(cHtml,"<#FECHA_HORA#>",Fecha(fFecha)+" a las "+Tran(fHora,'@R 99:99'))

      Print_On(PATH_XLS+cFileTxt)
      ?? cHtml
      Print_Off()
      cLFN:= "Aviso_"+fSernum+"_"+PadL(Val(fConite),3,'0')+"_"
      cLFN+= DarItem(TAB_GENERAL,1,'02'+uConlin,"allTrim(Grlids)")+"_"
      cLFN+= Dtos(fFecha)+"_"+fHora
      cLFN:= StrTran(cLFN," ","_")

      LF_Ferase(PATH_XLS+cLFN+".htm")
      LF_Frename(PATH_XLS+cFileTxt,PATH_XLS+cLFN+".htm")
      nnH:= LF_FCreate(PATH_XLS+cLFN+".pd0")
      FClose(nnH)
      Ferase(PATH_XLS+cFileTxt)
   EndIf

   Select(nSele)
   DbGoto(nGoto)
   Window(); Showtecla()
   Keyb Chr(19)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure SelecTarea()
   Local Getlist:= {}, nSele:= Sele()
   Local gCntnum:= DarItem(M_CONTENEDOR,1,fSernum+fConite+fContrt+aCntite[1],"Cntnur")
   Local cGlosa:= ""
   Priva lTarea:= .F., fCntalq:= Spac(11), fCntfal:= Ctod("")

   nTarsel:= " "
   Window(11,15,17,62," Tareas a Realizar "+If(!(Len(aCntite) > 1),"- "+gCntnum,""))
   Showtecla({"Esc"},{"Salir"})
   @13,17 Say "Tarea   ¯ " Get nTarsel In Tarsel Show 15 Valid ValTarsel(nTarsel)
 *-@14,17 Say "CNT alq ¯ " Get fCntalq In Cntalq Ret Grlicd Key "96" When nTarsel == "1" Valid Empty(fCntalq) .Or. (Existe(TAB_GENERAL,1,"96"+fCntalq) .and. ChkCntAlq()) // 29/08/2018
   @14,17 Say "CNT alq ¯ " Get fCntalq In Cntalq Ret Grlicd Key "96" When nTarsel <> "3" Valid ChkCntAlq() // 29/08/2018
   @15,17 Say "Fec alq ¯ " Get fCntfal Pict "@D" When !Empty(fCntalq) .and. Existe(TAB_GENERAL,1,"96"+fCntalq) Valid !Empty(fCntfal)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      cGlosa:= If(!Empty(fCntalq)," y alquiler de cnt "+allTrim(fCntalq)+" con fecha "+Dtoc(fCntfal),"")
      If Multibox("¨ Procesar "+DarItem(TAB_GENERAL,1,"65"+nTarsel,"Rtrim(Grlids)")+cGlosa+" ?"," Confirme ",;
               {" No "," Si "},C_TABLA) > 1
         Do &("Tarea"+nTarsel)
      EndIf
   EndIf
   Window(); Showtecla()
   Sele(nSele)

Return(lTarea)

*----------------------------------------------------------------------------*
*-                                                                          -*
*- Devolucion de CNT a naviera / Separacion de bultos desde CNT             -*
*----------------------------------------------------------------------------*
Procedure Tarea1(lSepara)
   Local i:= 0, dContrt:= "STO", nItem:= nItem2:= 0
   Local dCnttps, dCnttre, dCntnur, dCntpre, dNewpre, dCntblt, dNewbre
   Local dAuxite:= fConite

   lSepara:= If(lSepara == NIL,.F.,lSepara)
   lTarea:= .T.
   Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
   DbSelect( M_TRATOS,1 )

   If lSepara
      EndSeek(fSernum)
      dAuxite:= PadL(Val(Conite)+1,3)
   EndIf

   lFound := DbSeek( fSernum+dAuxite+dContrt ); eFacnum:= ""
   If If(lFound, RecordLock(), RecordAdd())
      If !lFound
         Repl Sernum With fSernum, Conite With dAuxite
         Repl Contrt With dContrt, Confre With Date()
      EndIf
      Repl Contpm With Contpm+nTpeso2, Contvm With Contvm+nTvolu2, Contbm With Contbm+nTblt2
      Repl Contpr With Contpr+nTpeso2, Contbr With Contbr+nTblt2
      If lSepara
         Repl Confcd With "C", Conclb With dMerclb
      Else
         eFacnum:= DarItem(M_FACTURAS,5,fSernum+dAuxite+"FCL","Facnum")  // 13.01.16
         If !Empty(eFacnum)                                              // 13.01.16
            Repl Confcd With "C"                                         // 13.01.16
         EndIf                                                           // 13.01.16
      EndIf
      Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg) )
      DbCommit(); DbUnlock()
   EndIf

   If lSepara

      oGoto_:= (M_SERVICIO)->(Recno())
      oIndi_:= (M_SERVICIO)->(IndexOrd())

      DbSelect(M_SERVICIO,1)
      If DbSeek(fSernum) .and. Recordlock()
         Repl Sercrr With Val(dAuxite)
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      DbSetOrder(oIndi_)
      DbGoto(oGoto_)

      Select(M_CONOCIMIENTO)
      _nGoto:= Recno()
      _aNom := Array(Fcount())
      For _i:= 1 To Len(_aNom)
          _aNom[_i]:= &(Field(_i))
      Next

      If RecordAdd()
         Repl Sernum With fSernum, Conite With dAuxite
         For _i:= 3 To Len(_aNom)
             If Field(_i) == "IMGFLG"
                Repl Imgflg With Flag(Imgflg)
             Else
                Repl &(Field(_i)) With _aNom[_i]
             EndIf
         Next
         DbCommit()
      EndIf
      DbGoto(_nGoto); Rlock()

   EndIf

   DbSelect( M_MERCADERIA,1 )
   lFound:= EndSeek( fSernum+dAuxite+dContrt )
   nItem := Str(If(lFound,Val(Merite)+1,1),3)
   If Recordadd()
      Repl Sernum With fSernum, Conite With dAuxite
      Repl Contrt With dContrt, Merite With nItem
      Repl Merblt With nTblt2 , Mertpo With "N", Merclm With "MER"
      Repl Merpes With nTpeso2, Mervol With nTvolu2, Merbre With nTblt2
      Repl Merpre With nTpeso2, Mercbr With ""
      If lSepara
         Repl Merclb With dMerclb, Merdes With SubS(dMerdes,1,30)
         Repl Merdes_2 With SubS(dMerdes,31)
         Repl Mertpo With dMertpo
      EndIf
      Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg) )
      DbCommit(); DbUnlock()
   EndIf

   DbSelect( M_TARJAS,1 )
   lFound:= EndSeek( fSernum+dAuxite+dContrt+nItem )
   nItem2:= Str(If(lFound,Val(Tarite)+1,1),3)
   If Recordadd()
      Repl Sernum With fSernum, Conite With dAuxite
      Repl Contrt With dContrt, Merite With nItem
      Repl Tarite With nItem2 , Tarblt With nTblt2, Tarfre With Date()
      Repl Tarpes With nTpeso2, Tarfst With "P"
      If lSepara
         Repl Tarfcd With "S" , Tarclb With dMerclb
      Else
         If !Empty(eFacnum)
            Repl Tarfcd With "S"
         EndIf
      EndIf
      Repl Imgflg With If(lFound, Flag(Imgflg,.F.), Flag(Imgflg) )
      DbCommit(); DbUnlock()
   EndIf

   For i:= 1 To Len(aCntite)
       DbSelect(M_CONTENEDOR,1)
       If DbSeek(fSernum+fConite+fContrt+aCntite[i]) .and. Recordlock()
          dCntpre:= Cntpre; dCnttre:= Cnttre; dCntnur:= Cntnur
          dCntblt:= Cntblt; dCntpbm:= Cntpbm
          dCnttps:= If(lSepara,nTpeso2,Cntpre-Cnttre)
          dCnttbs:= If(lSepara,nTblt2 ,Cntblt)

          dNewpre:= If(lSepara,((Cntpre-Cnttre)-nTpeso2)+Cnttre,0)
          dNewpma:= If(lSepara,Cntpbm-nTpeso2,0)
          dNewbre:= If(lSepara,Cntblt-nTblt2,0)

          Repl Cntpre With dNewpre  , Cntblt With dNewbre
        *-Repl Cntpbm With dNewpma  , Cntnum_2 With fCntalq
        *-Repl Cntnum_2 With fCntalq, Cntfal With If(!lSepara,fCntfal,Ctod("")) // 29/08/2018
          Repl Cntnum_2 With fCntalq, Cntfal With fCntfal                       // 29/08/2018
          Repl Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()

          DbSelect(M_TARJAS,1)
          If DbSeek(fSernum+fConite+fContrt+aCntite[i]) .and. Recordlock()
             Repl Tarpes With dNewpre
             If !lSepara
                Repl Tarfst With "C"
                Repl Tarfcd With "S", Tarfca With "S"
                Repl Tarfce With "S", Tarfcn With "S"
             EndIf
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf

          DbSelect(M_TRATOS,1)
          If DbSeek(fSernum+fConite+fContrt) .and. Recordlock()
           *-Repl Contpm With (Contpm-dCntpbm)+dNewpma
             Repl Contpr With (Contpr-dCntpre)+dNewpre
             Repl Contbr With (Contbr-dCntblt)+dNewbre
             Repl Contbm With (Contbm-dCntblt)+dNewbre
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf

          If lSepara                           // 07/03/25
             DbSelect(T_DUASXMERC,1)
             If DbSeek(fSernum+fConite+fContrt+aCntite[i])
                oDamnum_:= Damnum; oDamcnl_:= Damcnl
                oDamtpd_:= Damtpd; oDamfnm_:= Damfnm
                oDamflv_:= Damflv
                If Recordadd()
                   Repl Sernum With fSernum,  Conite With dAuxite
                   Repl Contrt With dContrt,  Merite With nItem
                   Repl Damnum With oDamnum_, Damcnl With oDamcnl_
                   Repl Damtpd With oDamtpd_, Damfnm With oDamfnm_
                   Repl Damflv With oDamflv_, Imgflg With Flag(Imgflg)
                   DbCommit(); DbUnlock()
                EndIf
             EndIf
          EndIf

        *-DbSelect(M_MERCADERIA,1)
        *-If DbSeek(fSernum+fConite+fContrt) .and. Recordlock()
        *-   Repl Merpes With Merpes-dCnttps
        *-   Repl Merblt With (Merblt-dCntblt)+dNewbre
        *-   Repl Imgflg With Flag(Imgflg,.F.)
        *-   DbCommit(); DbUnlock()
        *-EndIf

        *--------------  14-10-2024 -------------------------*
        *-If !lSepara                                          Ya no se coloca la fecha de salida para una CTN
        *-   DbSelect(H_CONTENEDOR,3)                          devuelto, indicado por hgutierrez.
        *-   If DbSeek(fSernum+dCntnur) .and. Recordlock()     Lo colocara balanza al momento de retirar el CTN
        *-      Repl Impfst With Date()
        *-      Repl Cntsit With "0"
        *-      Repl Imgflg With Flag(Imgflg,.F.)
        *-      DbCommit(); DbUnlock()
        *-   EndIf
        *-EndIf
        *----------------------------------------------------*

          Select(M_DESGLOSE)
          If Recordadd()
             Repl Sernum With fSernum, Conite With fConite
             Repl Merite With nItem  , Cntite With aCntite[i]
             Repl Cnttps With dCnttps, Imgflg With Flag(Imgflg)
             Repl Cnttbs With dCnttbs, Tarsel With nTarsel
             If lSepara                                       // 09.12.20
                Repl Conite_2 With dAuxite                    // 09.12.20
             EndIf                                            // 09.12.20
             Repl Conite_2 With If(lSepara,dAuxite,fConite)   // 09.12.20
             DbCommit(); DbUnlock()
          EndIf
       EndIf
   Next
   Mensaje()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure LookForDUA(nF,nC)
   Local Getlist:= {}, lWhile:= .T., dFacpol:= Spac(10)
   Local bSet := SetKey(F3,""), bSave:= SaveScreen(nF,01,nF,79)
   Local bSet2:= SetKey(F4,""), jGoto:= (DICC_DATOS)->(Recno())
   Local bSet3:= SetKey(F6,""), bSet4:= SetKey(F9,"")
   Local nSele:= Sele(), nIndi:= IndexOrd()

   While lWhile
      @nF, nC Say "DUA         ¯"
      @nF, nC+14 Get dFacpol In Facpol
      Read
      If Lastkey() # ESC
       *-(M_FACTURAS)->( DbSetFilter( {|| Facsit <> "0" } ) )
         DbSelect(M_FACTURAS,6)
         If DbSeek(dFacpol)
            Keyb Chr(13)
            fSernum:= Sernum; lWhile:= .F.
         Else
            Error("Numero de DUA no existe, verifique")
         EndIf
       *-(M_FACTURAS)->( DbClearFilter() )
      Else
         lWhile:= .F.; (DICC_DATOS)->(DbGoto(jGoto))
      EndIf
   End
   RestScreen(nF,01,nF,79,bSave)
   SetKey(F3,bSet)
   SetKey(F4,bSet2)
   SetKey(F6,bSet3)
   SetKey(F9,bSet4)
   DbSelect(nSele,nIndi)

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChkNumExp(fConexp)
  fConexp = Padl(Val(fConexp),6,'0')
Return (.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
*-Procedure DuasXAban()
*-   Local aField:= {"' '+Conite+' '+Contrt+' '+Facpol+' '+Dtoc(Facfnp)+' '"}
*-   Local bFunct:= {|x,y| CtrDuasXAban(x,y)}, bFiltr:= {|| Sernum == fSernum}
*-   Local nSele := Sele()
*-
*-   Window(06,24,19,56," DAMs asociandas ")
*-   Showtecla({"Esc","Ins","Enter","Del"},{"Salir","A¤ade","Edita","Borra"})
*-   @07,26 Say "Item Trt    DAM    F.Numerac " Color C_INTENSO
*-
*-   DbSelect(T_DUASXMERC,1)
*-   Browsing(08,25,18,55, aField,, bFunct,"","", fSernum, bFiltr)
*-   Window(); Showtecla()
*-   Select(nSele)
*-
*-Return(1)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure CtrDuasXAban(nMod,oObj)
*-   Local nKey:= Lastkey(), nReturn:= 1
*-
*-   If nKey == INSERT
*-      If AddDuasXAban(.T.)
*-         nReturn:= 2; Keyb Chr(30)
*-      Else
*-         Keyb Chr(19)
*-      EndIf
*-   ElseIf nKey == ENTER .and. !Empty(Conite)
*-      nReturn:= If(AddDuasXAban(.F.),2,nReturn)
*-      Keyb Chr(19)
*-   ElseIf nKey == DEL .and. !Empty(Conite)
*-      nReturn:= If(DelDuasXAban(),2,nReturn)
*-      If fSernum # Sernum
*-         oObj:Refreshall(); oObj:DbGotop()
*-      EndIf
*-      Keyb Chr(19)
*-   ElseIf nKey == ESC
*-      nReturn:= 0
*-   EndIf
*-
*-Return(nReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure AddDuasXAban(lAdd)
*-   Local cTitle:= If(lAdd," A¤ade"," Edita")+" Item ", lReturn:= .F.
*-   Local uConite, uContrt, uFacpol, uFacfnp, cAux
*-
*-   uConite:= If(lAdd,Spac( 3),Conite)
*-   uContrt:= If(lAdd,Spac( 3),Contrt)
*-   uFacpol:= If(lAdd,Spac(10),Facpol)
*-   uFacfnp:= If(lAdd,Ctod(''),Facfnp)
*-   cAux   := fSernum+uConite+uContrt
*-
*-   Window(10,26,17,54,cTitle)
*-   Showtecla({"Esc"},{"Salir"})
*-
*-   @12,28 Say "Conocim ¯" Get uConite In Conite Key fSernum View Conhjo+' '+DarItem(M_MERCADERIA,1,fSernum+Conite,'Merdes') Ret Conite;
*-                          Valid ChkConite(@uConite)
*-   @13,28 Say "Trato   ¯" Get uContrt In Contrt Show 10 Valid ChkTrt(fSernum+uConite+uContrt,cAux)
*-   @14,28 Say "Nro DUA ¯" Get uFacpol In Facpol
*-   @15,28 Say "F.Numer ¯" Get uFacfnp In Facfnp
*-   SetCursor(ON); Read; SetCursor(OFF)
*-   If Lastkey() <> ESC
*-      If If(lAdd,RecordAdd(),RecordLock())
*-         If lAdd
*-            Repl Sernum With fSernum
*-         EndIf
*-         Repl Conite With uConite, Contrt With uContrt
*-         Repl Facpol With uFacpol, Facfnp With uFacfnp
*-         Repl Imgflg With Flag(Imgflg,lAdd)
*-         DbCommit(); DbUnlock(); lReturn:= .T.
*-      EndIf
*-   EndIf
*-
*-   Window(); Showtecla()
*-
*-Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChkTrt(cBuscar,cAux)
   Local nSele:= Sele(), lReturn:= .F.

   If Existe(M_TRATOS,1,cBuscar)
      If (cBuscar <> cAux .and. !Existe(T_DUASXMERC,1,cBuscar)) .Or. cBuscar == cAux
         lReturn:= .T.
      Else
         Error(cBuscar+", ya existe, verifique")
      EndIf
   Else
      Error("Trato "+Right(cBuscar,3)+" no existe para este Conocimiento, verifique")
   EndIf
   Select(nSele)

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChkConite(uConite)
   uConite:= PadL(Val(uConite),3)
Return(Existe(M_CONOCIMIENTO,1,fSernum+uConite))

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
*-Procedure DelDuasXAban()
*-   Local lReturn:= .F.
*-
*-   If Multibox("¨ Eliminar "+Sernum+Conite+Contrt+", con DUA "+Facpol+" ?"," Confirme ",;
*-              {" No "," Si "},C_TABLA) == 2 .and. Recordlock()
*-      Repl Imgflg With Flag(Imgflg,.F.)
*-      DbCommit(); Dbdelete(); DbUnlock()
*-      lReturn:= .T.
*-   EndIf
*-
*-Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ValTarsel(nTarsel)
   Local lReturn:= .T., nIndi, nGoto
   Local ffConite

   If nTarsel == "2" .and. Len(aCntite) > 1
      Error("Marcar solo 1 CTN a la vez para separacion, verifique")
      lReturn:= .F.
   ElseIf nTarsel == "4"
      nIndi:= (M_CONTENEDOR)->(IndexOrd())
      nGoto:= (M_CONTENEDOR)->(Recno())

    *-ffConite:= DarLastItem(M_CONTENEDOR,2,fSernum+Subs(Cntnum,5,7)+Subs(Cntnum,1,4),"Conite")
      ffConite:= DarItem(M_CONTENEDOR,2,fSernum+Subs(Cntnum,5,7)+Subs(Cntnum,1,4),"Conite")
    *-If fConite <= ffConite

      If !Empty((M_CONOCIMIENTO)->Conite_2)
         Error(Cntnum+" ya ligado a Item "+allTrim((M_CONOCIMIENTO)->Conite_2)+", verifique")
         lReturn:= .F.
      ElseIf fConite == ffConite
         Error("Solo aplica a CNTs ligados en BLs destinos, verifique")
         lReturn:= .F.
      EndIf

      DbSelect(M_CONTENEDOR,nIndi)
      DbGoto(nGoto)

   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*- Separacion de bultos desde un contenedor                                 -*
*----------------------------------------------------------------------------*
Procedure Tarea2()
   Priva dMerclb, dMerdes, dMertpo

   dMerdes:= (cFilTmp1)->Merdes+(cFilTmp1)->Merdes_2
   dMerclb:= (cFilTmp1)->Merclb
   dMertpo:= Cnttpo

   Window(09,20,16,59," Separacion de Bultos - "+Cntnum+" ")
   @11,22 Say "Bultos ¯" Get nTblt2 In Merbl2
   @11,39 Get dMerclb In Merclb Show 10
   @12,22 Say "Peso   ¯" Get nTpeso2 In Merpes
   @13,22 Say "Volum. ¯" Get nTvolu2 In Mervol When ValVolu()
   @14,22 Say "Mercad ¯" Get dMerdes In Merde2
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC .and. Multibox("¨ Esta seguro de separar Blt: "+allTrim(Tran(nTblt2,"@R 999,999"))+;
                             " Peso: "+allTrim(Tran(nTpeso2,"@R 9,999,999.999"))+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
      Tarea1(.T.)
   EndIf
   Window(); Showtecla()

Return

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ValVolu()
   nTvolu2:= nRound(nTpeso2/1000,10,3)
Return(.F.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*- Divide un BL FCL en mas BL's                                          -*
*-------------------------------------------------------------------------*
Procedure Tarea3()
  Local cSerNum:= fSernum, cConIte:= fConite

  lTarea:= .T.
  Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
  DbSelect(M_TRATOS,1)
  If DbSeek(cSerNum+cConIte+fContrt)
     * Incrementando Item por Servicio
     dbSelect(M_SERVICIOS,1)
     If dbSeek(cSerNum) .And. RecordLock()
       cSerCrr = SerCrr + 1
       Replace SerCrr With cSerCrr, ImgFlg With Flag(Imgflg,.F.)
       DbCommit(); dbUnlock()
       DupRec( M_CONOCIMIENTO, 1, cSerNum+cConIte, {"ConIte:Str(cSerCrr,3)","ConIte_2:Right(ConIte,3)","ImgFlg:'0'"} )
       DupRec( M_TRATOS, 1, cSerNum+cConIte+fContrt, {"ConIte:Str(cSerCrr,3)","ImgFlg:'0'"})
       DupRec( M_MERCADERIA, 1, cSerNum+cConIte+fContrt, {"ConIte:Str(cSerCrr,3)","ImgFlg:'0'"})
       For ii:= 1 to Len(aCntIte)
         MovFCL (cSerNum, cConIte, aCntIte[ii], Str(cSerCrr,3), Str(ii,3))
       Next
       RenFCL(cSerNum, cConIte)
       ChkFCL(cSerNum, cConIte)
       ChkFCL(cSerNum, Str(cSerCrr,3))
     EndIf
  Endif
  Mensaje()

Return

*--------------------------------------------------------------------------*
*  DupRec : Duplica un determinado registro                                *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure DupRec( cAlias, cIndex, cKey, cMacros)
  Local i:= 0

  dbSelect(cAlias, cIndex)
  If dbSeek(cKey)
    aNom:=Array(fCount());  aInf:=Array(fCount())
    aFields(aNom)
    For i = 1 To Len(aNom)
      aInf[i] = &(aNom[i])
    Next
    For i=1 To Len(cMacros)
      aTmp = Split(cMacros[i],":")
      n = aScan(aNom,upper(aTmp[1]))
      v = aTmp[2]
      aInf[n] = &v
    Next
    dbAppend()
    For i = 1 To Len(aNom)
      If aNom[i] <> "VOLNUM"
         Replace &(aNom[i]) With aInf[i]
         DbCommit()
      EndIf
    Next
  EndIf
Return

*--------------------------------------------------------------------------*
*  MovFCL : Traslada un Item FCL de un bl a otro                           *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure MovFCL( cSerNum, cConIte, cCntIte, cConIte2, cCntIte2)
  dbSelect (M_CONTENEDOR, 1)
  If dbSeek( cSerNum+cConIte+fContrt+cCntIte) .And.  RecordLock()
    Replace ConIte With cConIte2, CntIte With cCntIte2, Imgflg With Flag(Imgflg,.F.)
    DbCommit(); DbUnlock()
    dbSelect (M_TARJAS, 1)
    If dbSeek( cSerNum+cConIte+fContrt+cCntIte) .And. RecordLock()
      Replace ConIte With cConIte2, MerIte With cCntIte2, Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()
    EndIf
  EndIf
Return

*--------------------------------------------------------------------------*
*  RenFCL : Renumera un Bl con FCL                                         *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure RenFCL( cSerNum, cConIte)
  dbSelect (M_CONTENEDOR, 1)
  If dbSeek( cSerNum+cConIte+fContrt)
    nItem=1
    While SerNum+ConIte+ConTrt = cSerNum+cConIte+fContrt .And. !Eof()
      If CntIte != Str(nItem,3) .And.  RecordLock()
        cCntIte=CntIte
        Replace CntIte With Str(nItem,3), ImgFlg With Flag(Imgflg,.F.)
        DbCommit(); DbUnlock()
        dbSelect (M_TARJAS, 1)
        If dbSeek( cSerNum+cConIte+fContrt+cCntIte) .And. RecordLock()
          Replace MerIte With Str(nItem,3), ImgFlg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()
        EndIf
        Select (M_CONTENEDOR)
      Endif
      nItem++;  dbSkip()
    End
  EndIf
Return


*--------------------------------------------------------------------------*
*  ChkFCL : Resetea los valores de un BL de FCL                            *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure ChkFCL( cSerNum, cConIte)
  dbSelect (M_CONTENEDOR, 1)
  If dbSeek( cSerNum+cConIte+fContrt)
    _CntBlt := _CntPbm := _CntBre := _CntPre := _CntTre :=0
    While SerNum+ConIte+ConTrt = cSerNum+cConIte+fContrt .And. !Eof()
      _CntBlt += CntBlt
      _CntPbm += CntPbm
      _CntBre += CntBre
      _CntPre += CntPre
      _CntTre += CntTre
      dbSkip()
    End
    dbSelect (M_TRATOS, 1)
    If dbSeek( cSerNum+cConIte+fContrt) .And.  RecordLock()
      Replace ConTbm With _CntBlt, ConTbr With _CntBlt
      Replace ConTcn With _CntBre, ConTcr With _CntBre
      Replace ConTpm With _CntPbm, ConTpr With _CntPre
      Replace ConTtr With _CntTre, Imgflg With Flag(Imgflg,.F.)
      DbCommit(); dbUnlock()
    EndIf
    dbSelect (M_MERCADERIA, 1)
    If dbSeek( cSerNum+cConIte+fContrt) .And.  RecordLock()
      Replace MerBlt With _CntBlt, MerPes With _CntPbm, Imgflg With Flag(Imgflg,.F.)
      DbCommit(); dbUnlock()
    EndIf
  EndIf
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure WhenCab()

   If lNoUpdate .Or. lConsulta
      KBDEMULATE(Chr(13))
   EndIf

Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CntDesglose()
   If !Empty(Conite_2)
      If fContrt == "STO"
         @06,15 Say "Ite    ¯ "
         @06,24 Say Conite_2+"  -  "+Cntnum_2 Color C_INTENSO
      ElseIf fContrt == "FCL"
         @06,44 Say "Ite   ¯ "
         @06,51 Say Conite_2+"-"+Merite Color C_INTENSO
      EndIf
   Else
      RestScreen(06,05,06,74,oScr)
   EndIf
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CmbUbi(cBuscar,fCntubi,fConite)
   Local nIndi:= IndexOrd(), nGoto:= Recno()

   DbSetOrder(5)
   DbSeek(cBuscar)
   While cBuscar == Sernum+Cntnur .and. !eof()
      If Conite <> fConite .and. Recordlock()
         Repl Cntubi With fCntubi
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
      DbSkip()
   End
   DbSetOrder(nIndi)
   DbGoto(nGoto)

Return

*-Static Procedure Quiebra(oError)
*-   Break oError
*-Return

Procedure ChkFtd()
   If fConhjo <> fConmdr .and. fConcra <> fConcra_2
      If fConhjo <> fAuxhjo .Or. fConcra <> fAuxcra
         fConftd:= Date() ; fConhtd:= StrTran(Left(Time(),5),":","")
         fAuxhjo:= fConhjo; fAuxcra:= fConcra
      EndIf
   ElseIf fConhjo+fConcra == fConmdr+fConcra_2 .and. !((T_NUMERA)->Conenv $ "0107.0108")
      fConftd:= Ctod("") ; fConhtd:= Space( 5)
   EndIf
Return(.F.)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChkCntAlq()
   Local lReturn:= .T.

   If Len(aCntite) > 1
      Error("Solo marque un CNT para alquiler, verifique")
      lReturn:= .F.
   EndIf

Return(lReturn)

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure ChkTfs()
   Local nSele  := Sele(), lReturn:= .T.
   Local fIngfre:= DarLastItem(M_INGRESOS,11,fSernum+fConite,"Ingfre")
   Local fInghre:= (M_INGRESOS)->Inghin

   If SubS(fConths, 1, 2) < "00" .Or. Subs(fConths, 1, 2) > "23" .Or.;
      SubS(fConths, 3, 2) < "00" .Or. SubS(fConths, 3, 2) > "59" .Or.;
      SubS(fConths, 5, 2) < "00" .Or. SubS(fConths, 5, 2) > "59"
      lReturn:= .F.
   Else
      fInghre+= If(!Empty(fInghre),"00","")
      If !Empty(fIngfre) .and. Dtos(fContfs)+fConths > Dtos(fIngfre)+fInghre
         Error("Salida de TAL origen es mayor a ultimo ingreso en nuestro almacen: "+Dtoc(fIngfre)+" "+Tran(fInghre,"@R 99:99:99")+", verifique")
         lReturn:= .F.
      EndIf
   EndIf
   Select(nSele)

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Function CdaChoice(nModo,nPos,nPos2)
   Local nKey:= Lastkey(), nReturn:= 2

   If     nModo == 1
      Tone(300,1); nCda:= 1
   ElseIf nModo == 2
      Tone(300,1); nCda:= Len(aCda)
   Else
      If nKey == ESC
         lCda:= .F.; nReturn:= 0
      ElseIf nKey == INSERT
         nReturn:= AddCda()
         Keyb Chr(19)
      ElseIf nKey == DEL .and. Len(aCda) > 0
         nReturn:= DelCda(nPos)
         lCda:= Len(aCda) > 0
         Keyb Chr(19)
      ElseIf nKey == ENTER .and. Len(aCda) > 0
         nCda:= nPos; aItemCda:= Split(aCda[nPos],";")
         AddCda(.F.,nCda); Keyb Chr(19)
      EndIf
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AddCda(lAdd,nPos)
   Local y, rConatl
   Local nReturn:= 2

   lAdd:= If(lAdd == NIL,.T.,lAdd)
   nPos:= If(lAdd == NIL,0,nPos)

   rOrdaux:= rOrdnum:= If(lAdd,Spac(10),aItemCda[1])
   rTscaux:= rTsccod:= If(lAdd,Spac( 4),aItemCda[2])
   rCdaaux:= rCdanum:= If(lAdd,Spac(20),aItemCda[3])

   Window(12,21,17,58, " Autoliquidacion "); Showtecla({"Esc"},{"Salir"})
   @14,23 Say "Orden ¯" Get rOrdnum In Candoc Valid ChkCda(rOrdnum,rOrdaux,1)
   @14,43 Say "Tsc ¯" Get rTsccod In Tscco2 When !Empty(rOrdnum) Valid ChkCda(rTsccod,rTscaux,2)
   @15,23 Say "C.D.A ¯" Get rCdanum Pict "@R 999-9999-99-999999-99-9-99" When !Empty(rOrdnum) Valid ChkCda(rCdanum,rCdaaux,3)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() != ESC .and. Recordlock()
      If lAdd
         Aadd(aCda,rOrdnum+";"+rTsccod+";"+rCdanum); nReturn:= 0
      Else
         aCda[nPos]:= rOrdnum+";"+rTsccod+";"+rCdanum
      EndIf
      Repl Conatl With Memovalue()
      Repl Audpak With Packet()
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit() ; DbUnlock()
   EndIf
   Window()  ;  ShowTecla()

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ChkCda(cCampo,cAuxi,n)
   Local y, lReturn:= .T.
   Local aItemCda:= {}

   If Empty(cCampo)
      lReturn:= .F.
   Else
      If cCampo <> cAuxi
         For y:= 1 To Len(aCda)
             aItemCda:= Split(aCda[y],";")
             If cCampo == aItemCda[n]
                Error(cCampo+" ya existe, verifique")
                lReturn:= .F.; Exit
             EndIf
         Next
      EndIf
   EndIf

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Memovalue()
   Local y, rConatl

   rConatl:= ""
   For y:= 1 To Len(aCda)
       If !Empty(rConatl)
          rConatl+= CRLF
       EndIf
       rConatl+= aCda[y]
   Next

Return(rConatl)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure DelCda(nPos)
   Local aItemCda:= Split(aCda[nPos],";")
   Local nReturn:= 2

   If Multibox("¨ Eliminar autoloquidacion "+aItemCda[3]+" ?",;
               " Confirme ",{" No "," Si "},C_TABLA) > 1 .and. Recordlock()
      aDel(aCda,nPos)
      aSize(aCda,Len(aCda)-1); nReturn:= 0

      Repl Conatl With Memovalue()
      Repl Audpak With Packet()
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit() ; DbUnlock()
   EndIf

Return(nReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure CntInfLig(fCntnum,fCnttam,fCnttpo,fCntclb,;
                            fCntcne,fCntscn,fCntsll,;
                            fCntslr,fCntsll_2,fCntdfl,;
                            fCntubi,fCntimo,fEntsll,fCntiso)

   Local q, qq, nSele:= Sele()
   Local nIndi2:= (M_CONTENEDOR)->(IndexOrd()), nGoto2:= (M_CONTENEDOR)->(Recno())

   fCnttam:= DarItem(M_CONTENEDOR,5,fSernum+fCntnum,"Cnttam")
   fCnttpo:= Left((M_CONTENEDOR)->Cnttpo,1); fCntclb:= Left((M_CONTENEDOR)->Cntclb,2)
   fCntcne:= (M_CONTENEDOR)->Cntcne; fCntscn:= (M_CONTENEDOR)->Cntscn
   fCntsll:= (M_CONTENEDOR)->Cntsll; fCntslr:= (M_CONTENEDOR)->(Left(Cntslr,6))
   fCntsll_2:= (M_CONTENEDOR)->Cntsll_2; fCntdfl:= (M_CONTENEDOR)->Cntdfl
   fCntubi:= (M_CONTENEDOR)->Cntubi; fCntimo:= (M_CONTENEDOR)->Cntimo
   fEntsll:= (M_CONTENEDOR)->Entsll; fCntiso:= (M_CONTENEDOR)->Cntiso

   qq:= 1
   For q:= 1 To 6
       &("fCntsl"+Str(q,1)):= SubS(fCntslr,q ,1)
       &("fEntsl"+Str(q,1)):= SubS(fEntsll,qq,2); qq+= 2
   Next

   DbSelect(M_CONTENEDOR,nIndi2)
   DbGoto(nGoto2)

   Select(nSele)

Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure LookForBL(nF,nC)
   Local Getlist:= {}, lWhile:= .T., dConmdr:= Spac(25)
   Local bSet := SetKey(F3,""), bSave:= SaveScreen(nF,01,nF,79)
   Local bSet2:= SetKey(F4,""), jGoto:= (DICC_DATOS)->(Recno())
   Local bSet3:= SetKey(F6,""), bSet4:= SetKey(F9,"")
   Local nSele:= Sele(), nIndi:= IndexOrd()
   Local nInd1:= (M_CONOCIMIENTO)->(IndexOrd())

   While lWhile
      @nF, nC Say "# BL        ¯"
      @nF, nC+14 Get dConmdr In Comref
      Read
      If Lastkey() # ESC
         Select(M_CONOCIMIENTO)
         DbSetOrder(8)
         If DbSeek(dConmdr)
            Keyb Chr(13)
            fSernum:= Sernum; lWhile:= .F.
         Else
            DbSetOrder(9)
            If DbSeek(dConmdr)
               Keyb Chr(13)
               fSernum:= Sernum; lWhile:= .F.
            Else
               Error("Numero de BL no existe, verifique")
            EndIf
         EndIf
         DbSetOrder(nInd1)
      Else
         lWhile:= .F.; (DICC_DATOS)->(DbGoto(jGoto))
      EndIf
   End
   RestScreen(nF,01,nF,79,bSave)
   SetKey(F3,bSet)
   SetKey(F4,bSet2)
   SetKey(F6,bSet3)
   SetKey(F9,bSet4)
   DbSelect(nSele,nIndi)

Return


*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Pdf2Box(cBox)
  Local cPath, lBox

  cBox:= Lower(If(cBox == NIL,"tal",cBox))
  lBox:= cBox == "tal"

  If (lBox .and. !Empty(PATH_BOX)) .Or. (!lBox .and. !Empty(PATH_BEX))
     cBox:= "Box_"+cBox
     cPath:= If(lBox,PATH_BOX,PATH_BEX)

     cDoc = fSernum + Padl(Val(Conite), 3, "0")
     cHtm = Memoread(PATH_PTL+cBox+".htm")
     cHtm = StrTran( cHtm, "#ser#", fSernum)
     cHtm = StrTran( cHtm, "#ite#", Conite )

     If lBox
        cHtm = StrTran( cHtm, "#blm#", fConmdr)
        cHtm = StrTran( cHtm, "#blh#", fConhjo)
     Else
        cHtm = StrTran( cHtm, "#blm#", fSerbkg)
        cHtm = StrTran( cHtm, "#blh#", fDamnum)
     EndIf

     Print_On( PATH_TMP + cBox+".htm")
     ? cHtm
     Print_Off()

     Print_On( PATH_TMP + cBox+".bat")
     ? "html2pdf.exe "+ PATH_TMP+cBox+".htm " + cPath+cDoc+".pdf"
     Print_Off()
     LF_Frename( PATH_TMP+cBox+".bat", PATH_TMP+cBox+".btk")
  EndIf

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure NT2Box( )
  Local nArea := Select(), xConIte

  xConIte=ConIte
  Print_On( PATH_TMP + "Box.htm")
  ? "<Html>"
  ? "<Head>" + MemoRead(PATH_PTL+"head.002") + "</Head>"
  ? "<Body>"

  Select( M_TRATOS )
  DbSeek( fSernum+xConite )
  While Sernum=fSerNum .and. ConIte=xConIte .and. !Eof()
  *-If ConTrt $ "FCL,LCL,FL"
    If Contrt $ fCnttrt
      Select( M_CONTENEDORES )
      DbSeek( fSernum+xConite )
      While Sernum=fSerNum .and. ConIte=xConIte .and. !Eof()
        If Alltrim(CntNur) == ""
          cIde = fSerNum+"-"+Padl(Val(Conite),2,"0")+"(C"+Padl(Val(CntIte),2,"0")+")"
        Else
          cIde = DarItem(M_INGRESOS,6,fSernum+Cntnur,"TarNum")
        Endif
        cHtm = MemoRead(PATH_PTL+"body.002")
        cHtm = StrTran( cHtm, "#ide#", cIde )
        cHtm = StrTran( cHtm, "#nav#", DarItem(TAB_GENERAL,1,'03'+(M_SERVICIOS)->Sernav, 'Left(Grlids,20)'))
        cHtm = StrTran( cHtm, "#via#", (M_SERVICIOS)->Servje )
        cHtm = StrTran( cHtm, "#fec#", dtoc( (M_SERVICIOS)->Serflg) )
        cHtm = StrTran( cHtm, "#bls#", (M_CONOCIMIENTO)->ConMdr )
        cHtm = StrTran( cHtm, "#man#", (M_SERVICIOS)->Sernma )
        cHtm = StrTran( cHtm, "#co1#", CntNum )
        cHtm = StrTran( cHtm, "#co2#", CntTam )
        cHtm = StrTran( cHtm, "#co3#", "Precinto :" +CntSll_2+ "<br>Tara :" + Trans(CntTre,"9,999"))
        ? cHtm
        dbSkip()
      End

    ElseIf ConTrt = "VEI"
      Select( M_VEHICULOS )
      DbSeek( fSernum+xConite )
      While Sernum=fSerNum .and. ConIte=xConIte .and. !Eof()
        If Alltrim(VeiChr) == ""
          cIde = fSerNum+"-"+Padl(Val(Conite),2,"0")+"(C"+Padl(Val(VeiIte),2,"0")+")"
        Else
          cIde = DarItem(M_INGRESOS,8,fSernum+VeiChr,"TarNum")
        Endif
        cHtm = MemoRead(PATH_PTL+"body.002")
        cHtm = StrTran( cHtm, "#ide#", cIde )
        cHtm = StrTran( cHtm, "#nav#", DarItem(TAB_GENERAL,1,'03'+(M_SERVICIOS)->Sernav, 'Left(Grlids,20)'))
        cHtm = StrTran( cHtm, "#via#", (M_SERVICIOS)->Servje )
        cHtm = StrTran( cHtm, "#fec#", dtoc( (M_SERVICIOS)->Serflg) )
        cHtm = StrTran( cHtm, "#bls#", (M_CONOCIMIENTO)->ConMdr )
        cHtm = StrTran( cHtm, "#man#", (M_SERVICIOS)->Sernma )
        cHtm = StrTran( cHtm, "#co1#", "S/M")
        cHtm = StrTran( cHtm, "#co2#", "01")
        cHtm = StrTran( cHtm, "#co3#", "Vehiculo<br>" +VeiChm )
        ? cHtm
        dbSkip()
      End

    ElseIf ConTrt = "STO"
      Select( M_MERCADERIA )
      If DbSeek( fSernum+xConite+"STO" )
          cHtm = MemoRead(PATH_PTL+"body.002")
          cHtm = StrTran( cHtm, "#ide#", fSerNum+"-"+Padl(Val(Conite),2,"0")+"(S"+Padl(Val(MerIte),2,"0")+")" )
          cHtm = StrTran( cHtm, "#nav#", DarItem(TAB_GENERAL,1,'03'+(M_SERVICIOS)->Sernav, 'Left(Grlids,20)'))
          cHtm = StrTran( cHtm, "#via#", (M_SERVICIOS)->Servje )
          cHtm = StrTran( cHtm, "#fec#", dtoc( (M_SERVICIOS)->Serflg) )
          cHtm = StrTran( cHtm, "#bls#", (M_CONOCIMIENTO)->ConMdr )
          cHtm = StrTran( cHtm, "#man#", (M_SERVICIOS)->Sernma )
          cHtm = StrTran( cHtm, "#co1#", "S/M")
          cHtm = StrTran( cHtm, "#co2#", Trans(MerBlt,"9,999"+"<BR>"+MerClb))
          cHtm = StrTran( cHtm, "#co3#", MerDes+MerDes_2 )
          ? cHtm
      EndIf
    EndIf

    Select( M_TRATOS )
    dbSkip()
  End
  Select( nArea )

  ? "</Body>"
  ? "</Html>"
  Print_Off()

  Print_On( PATH_TMP + "Box.bat")
  ? "html2pdf.exe "+ PATH_TMP+"Box.htm " + PATH_TMP+"nt.pdf"
  Print_Off()
  FileCopy( PATH_TMP+"Box.bat", PATH_TMP+"Box.btk")

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure oGetDamnum(cBuscar)
   oDamnum:= DarItem(T_DUASXMERC,1,cBuscar,"Damnum")
   oDamcnl:= (T_DUASXMERC)->Damcnl
   oDamtpd:= (T_DUASXMERC)->Damtpd
   oDamfnm:= (T_DUASXMERC)->Damfnm
   oDamflv:= (T_DUASXMERC)->Damflv
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure oPutDam(lAdd)
   Local nSele:= Sele(), cGet:= " ", nI, lReturn:= .F.
   Local fDamnum, fDamcnl, fDamtpd, fDamfnm, fDamflv

   lAdd:= If(lAdd == NIL,.T.,lAdd)

   fDamnum:= If(!lAdd,Damnum,Spac(15))
   fDamcnl:= If(!lAdd,Damcnl," ")
   fDamtpd:= If(!lAdd,Damtpd,"  ")
   fDamfnm:= If(!lAdd,Damfnm,Ctod(""))
   fDamflv:= If(!lAdd,Damflv,Ctod(""))

   Window(09,14,15,66," Dam asociada ")
   Showtecla({"Esc"},{"Salir"})

   @11,16 Say "DAM   ¯" Get fDamnum Pict "@R 999-9999-99-999999"
   @12,16 Say "Canal ¯" Get fDamcnl In Conenv Show 10 When !Empty(fDamnum) Valid Existe(TAB_GENERAL,1,"75"+fDamcnl) .Or. Empty(fDamcnl)
   @12,43 Say "T.Desp ¯" Get fDamtpd In Contpo Show 10 When !Empty(fDamnum)
   @13,16 Say "F.Num ¯" Get fDamfnm Pict "@D"  When !Empty(fDamnum)
   @13,43 Say "F.Lev. ¯" Get fDamflv Pict "@D" When !Empty(fDamfnm) Valid fDamflv >= fDamfnm .Or. Empty(fDamflv)
   If !lConsulta
      If lViewCono
         Clear Gets
         @0,85 Get cGet
         Read
      Else
         SetCursor(ON); Read; SetCursor(OFF)
         If Lastkey() <> ESC .and. Multibox("¨ Asociar DAM "+allTrim(fDamnum)+ " a items seleccionados ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
            If Empty(fDamnum)
               fDamcnl:= ""; fDamtpd:= ""
               fDamfnm:= Ctod(""); fDamflv:= Ctod("")
            EndIf

            If lAdd
               For nI:= 1 To Len(aItems)
                   DbGoto(aItems[nI])
                   Repl Damnum With fDamnum, Damcnl With fDamcnl
                   Repl Damtpd With fDamtpd, Damfnm With fDamfnm
                   Repl Damflv With fDamflv, Merflg With ""
                   DbCommit()
               Next
               aItems:= {}
            Else
               Repl Damnum With fDamnum, Damcnl With fDamcnl
               Repl Damtpd With fDamtpd, Damfnm With fDamfnm
               Repl Damflv With fDamflv
               DbCommit()
            EndIf
            lReturn:= .T.
         EndIf
      EndIf
   Else
      Clear Gets
      @0,85 Get cGet
      Read
   EndIf
   Window(); Showtecla()
   Select(nSele)

Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GrabaDamMerc(fSernum,fConite,fContrt,fMerite)
   Local nSele:= Sele(), lFound

   DbSelect(T_DUASXMERC,1)
   lFound:= DbSeek(fSernum+fConite+fContrt+fMerite)
   If If(lFound, RecordLock(), RecordAdd())
      If !lFound
         Repl Sernum With fSernum, Conite With fConite
         Repl Contrt With fContrt, Merite With fMerite
      EndIf
      Repl Damnum With fDamnum, Damcnl With fDamcnl
      Repl Damtpd With fDamtpd, Damfnm With fDamfnm
      Repl Damflv With fDamflv, Imgflg With Flag(Imgflg,!lFound)
      DbCommit(); DbUnlock()
   EndIf
   Select(nSele)

Return
