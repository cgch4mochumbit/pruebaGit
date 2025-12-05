*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Reportes                                                     *
* PROGRAMA    : TA4k                                                         *
* DESCRIPCION : Listado de Ingresos y Salidas.                               *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* DURACION    : Del 28.11.96 al 28.11.96                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA4k
  Priva fTiptic, fFecini := fFecfin := Date(), lSeguir := TRUE, fNroFol :=0

  Priva aFiles := { M_RETIROS, D_RETIROS, M_FACTURAS, D_FACTURAS, M_CONOCIMIENTO, ;
                    M_CONTENEDOR, M_VEHICULOS, M_MERCADERIA, M_INGRESOS,;
                    M_CLIENTES, M_SERVICIO, TAB_GENERAL }

  If !Aopen(aFiles)
     Aclose(aFiles)  ;  Return
  EndIf

  ShowTecla({"Esc"},{"Salir"}) ; Window(10,22,16,56," Registro de Actividades ")
  fTiptic := Space(01)
  While lSeguir
    @12,24 Say "Tipo  ¯" Get fTiptic In Tiptic Show 10
    @13,24 Say "Folio ¯" Get fNroFol Picture "@K 9,999"
    @14,24 Say "Del   ¯" Get fFecini
    @14,41 Say "Al  ¯"       Get fFecfin Valid fFecfin >= fFecini .And.  ;
                             !Empty(fFecfin) .And. fFecfin <= Date() .Or.;
                             Lastkey() == ARROW_UPP
    SetCursor( ON ) ; Read ; SetCursor( OFF )

    If Lastkey() == ESC   ;  lSeguir := FALSE
    Else
      If     fTiptic == "I"  ;  RegIng4K()
      ElseIf fTiptic == "S"  ;  RegSal4k()
      EndIf
    EndIf
  EndDo
  Window()       ;       ShowTecla()
  Aclose(aFiles)
Return


*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure RegIng4k
   Local cFileTxt := FileTmp()
   Priva C20 := C40 := STO := VEI := 0
   Priva nLine := 0, nPag, nAncho := 115
   nPag = if(fNroFol=0, 1, fNroFol)

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
   Print_On( cFileTxt )  ;  ?? TypeLet(L_CONDENSADO)  ;  CabIng4k()

   DbSelect(M_INGRESOS, 3)
   DbSeek(Dtos(fFecini), TRUE)
   While Ingfre <= fFecfin .And. !Eof()
     If IngSit = "S"
       fSernma = Daritem(M_SERVICIO,1,Sernum,"Left(SerNma,8)")
       If !Empty(CntNum)
         fConIte = Daritem(M_CONTENEDOR,2,Sernum+Subs(Cntnum,5,7)+Subs(Cntnum,1,4),"ConIte")
       Elseif !Empty(Veichm)
         fConIte = Daritem(M_VEHICULOS,2,Sernum+Cntnum,"ConIte")
       Else
         fConIte = "  1"
       Endif
       fConHjo = Daritem(M_CONOCIMIENTO,1,SerNum+fConIte,"ConHjo")
       ***If Empty(Merblt)
       ***   If Empty(Cntnum) .And. Empty(Cntnur)
       ***      fMerblt := Space(6)
       ***      fMerdes := If(Empty(Veichr),Veichm,Veichr) + Space(2)
       ***      VEI += (IngTpn/1000)
       ***   Else
       ***      fMerblt := Space(6)
       ***      fMerdes := If(Empty(Cntnur),Cntnum,Cntnur) + Space(9)
       ***      if( Daritem(M_CONTENEDOR,2,SerNum+SubStr(CntNum,5,7)+SubStr(CntNum,1,4),'CntTam')='20',C20++,C40++)
       ***   EndIf
       ***Else
       ***   fMerblt := Tran(Merblt,'999999')   ;   fMerdes := Merdes
       ***   STO += (IngTpn/1000)
       ***EndIf
       ***If     Ingsit == "S"  ;  fIngsit := " "
       ***ElseIf Ingsit == "I"  ;  fIngsit := "P"
       ***Else                  ;  fIngsit := "A"
       ***EndIf
       ***fInghin := Substr(Inghin,1,2) + ":" + Substr(Inghin,3,4) + ' '
       ***fInghsa := Substr(Inghsa, 1, 2) + ":" + Substr(Inghsa, 3, 4)
       ? Ingnum + ' ' + Dtoc(Ingfre) + ' ' + Substr(Inghsa, 1, 2) + ':' + Substr(Inghsa, 3, 4) + ' ' +;
         fSernma + ' ' + fConHjo + ' ' + Tran(MerBlt, '999,999')
       nLine++
       If nLine > 48
         ? Repl("-", nAncho) ; ? Padc("***** Contin£a *****", nAncho)
         Eject  ;  nLine := 0  ;  nPag++  ;  CabIng4k()
       EndIf

       ***? ' ' + Ingnum + ' ' + Dtoc(Ingfre) + '  ' + fInghin + '  ' + ;
       ***  fInghsa + '  ' + Sernum + ' ' + Ingpla + ' ' + Ingbre + '  ' + ;
       ***  fMerblt + ' ' + Left(fMerdes, 20) + ' ' + Tarnum + ' ' + ;
       ***  Tran(IngTpb, '9,999,999.99') + '  ' + Tran(Cnttre,'9999') + '  ' + ;
       ***  Tran(Ingtar,'999999') + ' ' + Tran(Ingtpn,'9,999,999.99') + ' ' +  ;
       ***  fIngsit + ' ' + IngGui
       ***nLine++
       ***If nLine > 48
       ***   ? Repl("-", 147) ; ? Padc("***** Contin£a *****", 147)
       ***   Eject   ;   nLine := 0   ;   nPag++    ;   CabRep4dA()
       ***EndIf
     EndIf
     DbSkip()
   EndDo
   ? Repl('-', nAncho)
   ? Padc("***** Fin del Reporte *****", nAncho)
*  ? " Cnt'20     =", Trans(C20,"9,999")
*  ? " Cnt'40     =", Trans(C40,"9,999")
*  ? " TN Suelta  =", Trans(STO,"999,999.99")
*  ? " TN Rodante =", Trans(VEI,"999,999.99")
   ?? TypeLet(L_CONDENSADO, FALSE)
   Eject  ;  Print_Off() ;  Mensaje()
   ViewFile(cFileTxt,210,05,01,22,140)
   Ferase(cFileTxt)
Return

Procedure CabIng4k
   If fNroFol=0
     ? Padr(Upper(DS_EMPRESA),nAncho-17) + "PAGINA : " + Padl(nPag, 8)
   Else
     ? Padr(Upper(DS_EMPRESA),nAncho-17) + Typelet(L_NEGRITA)+Typelet(L_DOBLE_ANCHO)+Typelet(L_DOBLE_ALTO) + Padl(nPag,4,'0') +Typelet(L_DOBLE_ALTO, FALSE)+Typelet(L_DOBLE_ANCHO, FALSE)+Typelet(L_NEGRITA, FALSE)
   EndIf
   ? PadC("REGISTRO DE INGRESO DE MERCADERIA",nAncho)
   ? Left(PadC("( Del " + ShortDate(fFecini) + " Al " + ShortDate(fFecfin) + " )",nAncho),nAncho-17) + "FECHA  : " + Dtoc(Date())
   ? Replicate("-",nAncho)
   ? " Ticket   Fecha   Hora  Manifi.   Documento de Transporte  Bultos     Tipo    Mercaderia          Peso Kg  Servicio"
   ? Replicate("-",nAncho)
Return


*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure RegSal4k
   Local cFileTxt := FileTmp()
   Priva C20 := C40 := STO := VEI := 0
   Priva nLine := 0, nPag, nAncho := 159
   nPag = if(fNroFol=0, 1, fNroFol)

   Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
   Print_On( cFileTxt )  ;  ?? TypeLet(L_CONDENSADO)  ;  CabSal4k()

   DbSelect(M_RETIROS, 4)
   DbSeek(Dtos(fFecini), TRUE)
   While RetFre <= fFecfin .And. !Eof()
     If RetSit = "S"
       fPerNum = PerNum
       fCliCod = Daritem(M_FACTURAS,4,fPerNum,"CliCod")
       fFacNum = (M_FACTURAS)->(FacNum)
       fSerNum = (M_FACTURAS)->(SerNum)
       fConIte = (M_FACTURAS)->(ConIte)
       fKey    = fSerNum + fConIte + (M_FACTURAS)->(ConTrt)
       fCliDes = Daritem(M_CLIENTES,1,fCliCod,"CliDes")
       fConHjo = Daritem(M_CONOCIMIENTO,1,fSerNum+fConIte,"ConHjo")
       fRetNum = RetNum
       DbSelect(D_RETIROS, 1)
       dbseek(fRetNum)
       cInf = (M_FACTURAS)->(ConTrt) + ":"
       IngTpn = 0
       While RetNum = fRetNum .And. !Eof()
         fMerIte = Daritem(D_FACTURAS,1,fFacNum+FacIte,"MerIte")
         If RetClb = "CTN"
           fCntNum = Daritem(M_CONTENEDOR,1,fKey+fMerIte,"CntNum")
           iif((M_CONTENEDOR)->(CntTam) = "20", C20++, C40++)
           IngTpn += Daritem(M_INGRESOS,5,fSerNum+fCntNum,"IngTpn")
           cInf += fCntNum
         elseif RetClb = "VEI"
           fVeiChm = Daritem(M_VEHICULOS,1,fKey+fMerIte,"VeiChm")
           IngTpn += Daritem(M_INGRESOS,7,fSerNum+fVeiChm,"IngTpn")
           Vei += (M_INGRESOS)->(IngTpn)
           cInf += fVeiChm
         else
           fMerBlt = Daritem(M_MERCADERIA,1,fKey+fMerIte,"MerBlt")
           IngTpn = (RetTbr * (M_MERCADERIA)->(MerPre)) / fMerBlt
           Sto += IngTpn
           cInf += Str(RetTbr,5) + " Blt "
         EndIf
         dbSkip()
       Enddo
       Select(M_RETIROS)

       ? RetNum + " " + Dtoc(RetFre) + " " + Substr(RetHsa, 1, 2) + ":" +;
         Substr(RetHsa, 3, 4) + " " + Left(fCliDes,19) + " " + fConHjo + " " +;
         (M_FACTURAS)->(FacRgp) + "-" + Left((M_FACTURAS)->(FacPol),8) + " " +;
         (M_FACTURAS)->(AgeCod) + " " + (M_FACTURAS)->(Facdsp) + " " + Tran(RetCif,"99,999,999.99") +  " " +;
         Tran(IngTpn, "999,999") + " " + Tran(RetTpn, "999,999") + " " +;
         (M_FACTURAS)->(SerNum) + "-" + PadL(AllTrim((M_FACTURAS)->(ConIte)),3,"0") + " " + Padr(cInf,25)
       nLine++
       If nLine > 48
          ? Repl("-", nAncho) ; ? Padc("***** Contin£a *****", nAncho)
          Eject  ;  nLine := 0  ;  nPag++  ;  CabSal4k()
       EndIf
     EndIf
     DbSkip()
   EndDo
   ? Repl('-', nAncho)
   ? Padc("***** Fin del Reporte *****", 147)
   ? " Cnt'20     =", Trans(C20,"9,999")
   ? " Cnt'40     =", Trans(C40,"9,999")
   ? " TN Suelta  =", Trans(STO/1000,"999,999.99")
   ? " TN Rodante =", Trans(VEI/1000,"999,999.99")
   ?? TypeLet(L_CONDENSADO, FALSE)
   Eject  ;  Print_Off() ;  Mensaje()
   ViewFile(cFileTxt,nAncho+20,05,01,22,80)
   Ferase(cFileTxt)
Return

Procedure CabSal4k
   If fNroFol=0
     ? Padr(Upper(DS_EMPRESA),nAncho-17) + "PAGINA : " + Padl(nPag, 8)
   Else
     ? Padr(Upper(DS_EMPRESA),nAncho-17) + Typelet(L_NEGRITA)+Typelet(L_DOBLE_ANCHO)+Typelet(L_DOBLE_ALTO) + Padl(nPag,4,'0') +Typelet(L_DOBLE_ALTO, FALSE)+Typelet(L_DOBLE_ANCHO, FALSE)+Typelet(L_NEGRITA, FALSE)
   EndIf
   ? PadC("REGISTRO DE SALIDA DE MERCADERIA",nAncho)
   ? Left(PadC("( Del " + ShortDate(fFecini) + " Al " + ShortDate(fFecfin) + " )",nAncho),nAncho-17) + "FECHA  : " + Dtoc(Date())
   ? Replicate("-",nAncho)
   ? " Ticket   Fecha   Hora  Consignatario       Documento de Transporte       DUA     Age. Despa.   Valor CIF   Pes.Ing Pes.Sal  Servicio    Mercaderia "
   ? Replicate("-",nAncho)
Return


