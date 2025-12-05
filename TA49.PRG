*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Reportes                                                     *
* PROGRAMA    ¯ TA49                                                         *
* DESCRIPCION ¯ Reporte de Servicios                                         *
* AUTOR(ES)   ¯ R.E.N.R.                                                     *
* DURACION    ¯ Del 99.99.99 al 99.99.99                                     *
* MODIFICADO  ¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 15.07.10 al 15.07.10                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta49
   Priva fContpo, fContpd, fSendto, cChr, fSerini:= "007861"
   Priva fFecini := fFecfin := Date(), lSeguir := TRUE, fSerfud, fSernum
   Priva aFile   := { M_CONTENEDOR, M_VEHICULOS, M_DESGLOSE, M_INGRESOS,;
                      T_TERMINALES, T_LIGADOS, M_SERVICIO, M_CONOCIMIENTO, TAB_GENERAL }

   If !Aopen( aFile )
      Aclose( aFile ) ; Return
   EndIf
   (M_INGRESOS)->( DbSetFilter( {|| Ingsit <> "A" } ) )

   ShowTecla({"Esc"}, {"Salir"}) ; Window(09,18,18,59," Listado de Servicios ")
   While lSeguir
      fContpd:= " "; fContpo:= "  "; fSendto:= "2"; fSernum:= Spac( 6)
      fContas:= Spac( 5)
      @11,20 Say "Enviar a ¯" Get fSendto In Sendto Show 20
      @12,20 Say "Servicio ¯" Get fSernum In Sernum View Sernum +' '+;
                              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
                              ' V: '+ Servje +' '+ Dtoc(Serflg)+' '+Sernma+' '+DarItem(TAB_GENERAL,1,'70'+Serori,'Left(Grlids,10)');
                              Ret Sernum Alias M_SERVICIOS ;
                              Valid Empty(fSernum) .Or. Vis_Ok( @fSernum )
      @13,20 Say "Tpo Desp ¯" Get fContpo In Contpo Show 20 When Empty(fSernum);
                              Valid Empty(fContpo) .Or. Existe(TAB_GENERAL,1,"62"+fContpo)
      @14,20 Say "Tpo Desc ¯" Get fContpd In Contpd Show 20 When Empty(fSernum);
                              Valid Empty(fContpd) .Or. Existe(TAB_GENERAL,1,"24"+fContpd)
      @15,20 Say "Terminal ¯" Get fContas In Contas Show 10 Ret Talcod View "Taldes+'-'+Talcod" When Empty(fSernum);
                              Valid Empty(fContas) .Or. Existe(T_TERMINALES,1,fContas)
      @16,20 Say "Del      ¯" Get fFecini When Empty(fSernum)
      @16,44 Say "Al   "      Get fFecfin When Empty(fSernum) Valid fFecfin >= fFecini .And. ;
             !Empty(fFecfin) .And. fFecfin <= Date() .Or. Lastkey() == ARROW_UPP

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC  ;   lSeguir := FALSE
      Else     ;    Rep49()
      EndIf
   EndDo
   Window()  ;  ShowTecla()
   Aclose( aFile )
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Rep49
   Local cFileTxt := FileTmp(), cNegIni:= cNegFin:= ""
   Priva nLine := 0, nPag := 1, nLen:= 153, aExp
   Priva cWhile := If(!Empty(fSernum),"fSernum == Sernum","Dtos(Serflg) <= Dtos(fFecfin)")
   Priva cFiltro:= "Consit <> 'A' "+If(!Empty(fContpd)," .and. fContpd == Contpd","")+;
                                    If(!Empty(fContpo)," .and. fContpo == Contpo","")+;
                                    If(!Empty(fContas)," .and. fContas == Contas","")

   Mensaje( "  Generando Reporte  ", " Procesando ", C_ACCION )

   cChr:= If(fSendto == "2"," ",";")

   Print_On( cFileTxt )
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)+Typelet(L_CONDENSADO)
      cNegIni:= TypeLet(L_NEGRITA)
      cNegFin:= TypeLet(L_NEGRITA,.F.)
   EndIf
   CabRep49()

   DbSelect(M_SERVICIO, 2-If(!Empty(fSernum),1,0))
   If !Empty(fSernum)
      DbSeek(fSernum)
   Else
      DbSeek(Dtos(fFecini), TRUE)
   EndIf
   While &cWhile .and. !Eof()
      fSernum:= Sernum; fSerfud:= Serfud

      If !Empty(fContas) .and. !ChkTal()
         DbSkip(); Loop
      EndIf

      ? If(fSendto == "2",' ','') + "S-"+Sernum + cChr+' ' + cNegIni+DarItem(TAB_GENERAL,1,'03'+Sernav,'Left(Grlids,20)')+cNegFin + cChr + Servje + cChr  + cNegIni+Dtoc(Serflg)+cNegFin+ ;
        cChr+ Sernma + cChr  + DarItem(TAB_GENERAL,1,'25'+Seragm,'Left(Grlids,20)')
      nLine++

      DbSelect(M_CONOCIMIENTO,1)
      DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If &cFiltro
            ?  If(fSendto == "2",'  ','')+Sgcdes+cChr+Conite+cChr+Conhjo+cChr+Left(Concon,30)+cChr+Contpo+cChr+Conexp+cChr+Dtoc(Confex)+cChr+Contpd+cChr
            ?? If(Contpd == "D",Fui(),Spac(14))+cChr+MerC()+cChr+DarItem(T_TERMINALES,1,Contas,"Taldes"); nLine++
         EndIf
         DbSkip()
      End
      Select(M_SERVICIO)

      If nLine > 48 .and. fSendto == "2"
         ? Repl("-", nLen) ; ? Padc("***** Contin£a *****", nLen)
         Eject   ;   nLine := 0   ;   nPag++   ;   CabRep49()
      EndIf

      DbSkip()
   EndDo
   If fSendto == "2"
      ? Repl('-', nLen)
      ? Padc("***** Fin del Reporte *****", nLen)
      ?? Typelet(L_CONDENSADO,.F.)+TypeLet(L_RESET)
      Eject
   EndIf
   Print_Off() ;  Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,cFileTxt,nLen+20)
   Else
      ViewFile(cFileTxt,nLen+20,05,01,22,80)
   EndIf
   Ferase(cFileTxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabRep49()

   If fSendto == "2"
      ? Padr(Upper(DS_EMPRESA),40) + Space(39) + "PAGINA : " + Padl(nPag, 8)
      ? Space(36) + "Listado de Servicios" + Space(23) + "FECHA  : " + Dtoc(Date())
      ? Space(34) + "Del " + Dtoc(fFecini) + " al " + Dtoc(fFecfin) + Space(21) + "HORA   : " + Time()
      If !Empty(fContpo)
        ? "TIPO DESPACHO: "+DarItem(TAB_GENERAL,1,"62"+fContpo,"Grlids")
      EndIf
      If !Empty(fContpd)
        ? "TIPO DESCARGA: "+DarItem(TAB_GENERAL,1,"24"+fContpd,"Grlids")
      EndIf
      If !Empty(fContas)
        ? "TERMINAL     : "+DarItem(T_TERMINALES,1,fContas,"Taldes")
      EndIf
      ?'---------------------------------------------------------------------------------------------------------------------------------------------------------'
      ?'Servicio        Nave          Viaje     Llegad Manifiesto    Agente Maritimo                     '
      ?'   SGC   Ite       Conocimiento                 Consignatario         Td Exped.  F.Exp   T Ultimo Ingreso CNT IMO VEI    STO            Terminal'
      ?'---------------------------------------------------------------------------------------------------------------------------------------------------------'
   Else
      ? DS_EMPRESA
      ? "Listado de Servicios"
      ? "Del;"+Dtoc(fFecini)+";al;"+Dtoc(fFecfin)
      If !Empty(fContpo)
        ? "Tipo Despacho:;"+DarItem(TAB_GENERAL,1,"62"+fContpo,"Grlids")
      EndIf
      If !Empty(fContpd)
        ? "Tipo Descarga:;"+DarItem(TAB_GENERAL,1,"24"+fContpd,"Grlids")
      EndIf
      If !Empty(fContas)
        ? "Terminal     :;"+DarItem(T_TERMINALES,1,fContas,"Taldes")
      EndIf
      ? "Servicio;Nave;Viaje;Legada;Manifiesto;Agente Maritimo"
      ? "SGC;Ite;Conocimiento;Consignatario;T.Desc;Exped;F.Exp;T.Desp;Ultimo Ingreso;CNT;IMO;VEI;STO;Terminal"
   EndIf

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GetNumExp(fSernum)
   Local nSele:= Sele()

   DbSelect(M_CONOCIMIENTO,1)
   DbSeek(fSernum)
   While fSernum == Sernum .and. !eof()
      If Consit <> "A" .and. Val(Conexp) > 0
         cBuscar:= Conexp+' '+Dtoc(Confex)+' '+Contpd
         If !(Ascan(aExp,cBuscar) > 0)
            aadd(aExp,cBuscar)
         EndIf
      EndIf
      DbSkip()
   End
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Fui()
   Local fIngnum, nSele:= Sele()
   Local fSernum:= Sernum
   Local fAuxite:= If(Empty(Conite_2),Conite,Conite_2)
   Local fF1:= fF2:= Spac( 8), fH1:= fH2:= "  :  ", cAux:= ""

   If fSernum >= fSerini
      DbSelect(M_INGRESOS,11)
      EndSeek(fSernum+fAuxite)
      fF1:= Dtos(Ingfre)
      fH1:= PosIns(Inghin,":",3)

      If !Empty(fIngnum:= DarItem(T_LIGADOS,2,fSernum+fAuxite,"Ingnum"))
         DbSelect(M_INGRESOS,1)
         If DbSeek(fIngnum)
            fF2:= Dtos(Ingfre)
            fH2:= PosIns(Inghin,":",3)
         EndIf
      ElseIf Existe(M_DESGLOSE,3,fSernum+fAuxite) // Separaciones
         fIngnum:= DarItem(M_DESGLOSE,3,fSernum+fAuxite,"Sernum+Conite+'FCL'+Cntite")
         fIngnum:= DarItem(M_CONTENEDOR,1,fIngnum,"Sernum+Cntnur")
         DbSelect(M_INGRESOS,6)
         If DbSeek(fIngnum)
            fF2:= Dtos(Ingfre)
            fH2:= PosIns(Inghin,":",3)
         EndIf
      EndIf
   Else
      DbSelect(M_INGRESOS,10)
      DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If !Empty(Cntnur+Veichr)
            If (DarItem(M_CONTENEDOR,5,fSernum+Cntnur,"Conite") == fAuxite .Or.;
               DarItem(M_VEHICULOS,3,fSernum+Veichr,"Conite") == fAuxite) .and.;
               Dtos(Ingfre)+PosIns(Inghin,":",3) > fF1+fH1
               fF1:= Dtos(Ingfre)
               fH1:= PosIns(Inghin,":",3)
            EndIf
         Else
            If Dtos(fSerfud)+"  :  " > fF1+fH1
               fF1:= Dtos(fSerfud)
               fH1:= "  :  "
            EndIf
         EndIf
         DbSkip()
      End
   EndIf
   cAux:= If(fF1+fH1 >= fF2+fH2,fF1+fH1,fF2+fH2)
   Select(nSele)

Return(Left(cAux,8)+"-"+SubS(cAux,9))

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure MerC()
   Local nSele:= Sele()
   Local fSernum:= Sernum
   Local fAuxite:= If(Empty(Conite_2),Conite,Conite_2)
   Local nC:= nV:= nB:= nIMO:= 0, cAux:= ""

   If fSernum >= fSerini
      DbSelect(M_INGRESOS,11)
      If DbSeek(fSernum+fAuxite)
         While fSernum+fAuxite == Sernum+Conite .and. !eof()
            If !Empty(Cntnur)
               nC++
               If !Empty(DarItem(M_CONTENEDOR,5,fSernum+Cntnur,"Cntimo"))
                  nIMO++
               EndIf
            ElseIf !Empty(Veichr)
               nV++
            Else
               nB+= Merblt
            EndIf
            DbSkip()
         End
      Else
         nB+= DarItem(M_DESGLOSE,3,fSernum+fAuxite,"Cnttbs")  // Separaciones
      EndIf
   Else
      DbSelect(M_INGRESOS,10)
      DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If !Empty(Cntnur+Veichr)
            If DarItem(M_CONTENEDOR,5,fSernum+Cntnur,"Conite") == fAuxite
               nC++
               If !Empty((M_CONTENEDOR)->Cntimo)
                  nIMO++
               EndIf
            ElseIf DarItem(M_VEHICULOS,3,fSernum+Veichr,"Conite") == fAuxite
               nV++
            EndIf
         Else
            nB+= Merblt
         EndIf
         DbSkip()
      End
   EndIf
   cAux:= Str(nC,3)+cChr+Str(nIMO,3)+cChr+Str(nV,3)+cChr+If(fSernum >= fSerini,Tran(nB,'@R 9,999,999'),If(nB > 0,PadL("*",9),Tran(nB,'@R 9,999,999')))

   Select(nSele)

Return(cAux)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure ChkTal()
   Local nSele:= Sele(), lReturn:= .F.

   DbSelect(M_CONOCIMIENTO,1)
   DbSeek(fSernum)
   While fSernum == Sernum .and. !eof()
      If !lReturn
         lReturn:= fContas == Contas
      EndIf
      DbSkip()
   End
   Select(nSele)

Return(lReturn)
