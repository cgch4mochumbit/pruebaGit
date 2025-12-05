*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA4C                                                      *
* DESCRIPCION : Listado de Permisos de Salida.                            *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 28.11.96 al 28.11.96                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA4C
  Priva lContinue := TRUE , nCol := 19 , nFil := 09
  Priva fFecini := fFecfin := Date()
  Priva fFileDbf := FileTmp("DBF"), fSendto:= "2", cChr
  Priva aStruc  := { { "TPERNUM","C",08,0 } , { "TAGEDES","C",30,0 } ,;
                     { "TPERFRE","D",08,0 } , { "TSERNUM","C",06,0 } ,;
                     { "TFACTBF","N",08,0 } , { "TFACTPM","N",12,2 } ,;
                     { "TRETTBR","N",06,0 } , { "TPERSIT","C",01,0 } ,;
                     { "TCONITE","C",03,0 } , { "TCLIDES","C",30,0 }}

  DbCreate( fFileDbf,aStruc )

  Priva aFile := { M_CLIENTES, M_FACTURAS, T_AGENCIAS, M_RETIROS , TAB_GENERAL }

  If !Aopen( aFile ).Or.!NetUse(PadL(fFileDbf,8),,FALSE)
     Aclose( aFile )  ;  Return
  EndIf

  Window(nFil,nCol,nFil+05,nCol+41, " Listado De Permisos de Salida ")
  ShowTecla({"Esc "}, {"Salir"})

  While lContinue
    @nFil+02,nCol+04 Say "Enviar a ¯" Get fSendto In Sendto Show 15
    @nFil+03,nCol+04 Say "Del      ¯" Get fFecIni
    @nFil+03,nCol+27 Say "Al ¯" Get fFecFin Valid fFecFin >= fFecIni .And.  ;
                          fFecFin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor( ON ) ; Read ; SetCursor( OFF)
    IIf( LastKey() == ESC , lContinue := FALSE, TotPer() )
  End
  Window() ; ShowTecla() ; ( fFileDbf )->( DbCloseArea() )  ; Ferase( fFileDbf )
  Aclose( aFile )

Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure TotPer
   Local fSernum, fPernum, fAgedes, fRettbr
   Local fFactbf, fFactpm, fPerfre, fPerSit

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   DbSelect(M_FACTURAS,8)
   DbSeek(Dtos(fFecini),.T.)
   While Dtos(Perfre) <= Dtos(fFecFin) .And. !Eof()
      fSernum:= Sernum; fConIte:= ConIte; fPernum:= Pernum
      fAgedes:= If(!Empty(Agecod),Daritem(T_AGENCIAS,1,Agecod,"Agedes"),Space(30))
      fClides:= DarItem(M_CLIENTES,1,Clicod,"Clides")
      fFactpm:= Factpm; fFactbf:= Factbf
      fPerfre:= Perfre; fRettbr:= 0

      DbSelect(M_RETIROS,3)
      DbSeek(fPernum)
      DbEval({|| fRettbr+= Rettbr },,{|| fPernum == Pernum },,,.T.)

      Select(M_FACTURAS)
      fPersit:= If(Facsit == "0",'A',If(fFactbf > fRettbr,'P',' '))

      DbSelect(PadL(fFileDbf,8))
      If Recordadd()
         Repl TPernum With fPernum, TAgedes With fAgedes, TClides With fClides
         Repl TPerfre With fPerfre, TSernum With fSernum, TConIte With fConIte
         Repl TFactbf With fFactbf, TFactpm With fFactpm
         Repl TRettbr With fRettbr, TPersit With fPersit
      EndIf

      Select(M_FACTURAS)
      DbSkip()
   End
   ViewPer()
 Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure ViewPer
   Local nLen:= 20+If(fSendto == "2",0,10)
   Priva fFiletxt := FileTmp() , nPag := 1 , nLin := 0 , nLong := 100
   Priva fTotCif  := 0

   cChr:= If(fSendto == "2",' ',';')

   DbSelect( PadL(fFileDbf,8) ) ; DbGoTop()
   Print_On( fFiletxt )
   If fSendto == "2"
      ?? TypeLet(L_12_CPP)
   EndIf
   CabPer()
   While !Eof()
      ? If(fSendto == "2",' ','')+TPernum+cChr+Dtoc(TPerfre)+cChr+Left(TAgedes,nLen)+cChr+Left(TClides,nLen)+cChr+TSernum+'-'+;
        TConIte+cChr+Tran(TFactpm,'9,999,999.99')+cChr+Tran(TFactbf,'999999')+cChr+;
        Tran(TRettbr,'999999')+cChr+TPersit
        nLin += 1
      If nLin > 48 .and. fSendto == "2"
         ? Repl('-', nLong)
         ? PadC("***** Continua *****",nLong)
         ? ; Eject ; nPag++ ; nLin := 0 ; CabPer()
      EndIf
      DbSkip()
   End
   If fSendto == "2"
      ? Repl('-', nLong)
      ? PadC("***** Fin del Reporte ****", nLong)
      ?? TypeLet(L_RESET)
      Eject
   EndIf
   Print_Off()  ;  Mensaje()

   If fSendto == "1"
      CreaXls(PATH_XLS,fFiletxt,180)
   Else
      ViewFile(fFiletxt,nLong+20,05,01,22,78)
   EndIf
   Ferase(fFiletxt) ; Zap
 Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabPer

   If fSendto == "2"
      ? PadR(DS_EMPRESA,35)+Space(28)+"PAGINA : "+PadL(nPag,8)
      ? Space(24)+"LISTADO DE PERMISOS DE SALIDA"+Space(10)+"FECHA  : "+Dtoc(Date())
      ? Space(25)+"Del "+Shortdate(fFecini)+" Al "+Shortdate(fFecfin)+Space(12)+"HORA   : "+Time()
      ? "+--------+--------+--------------------+--------------------+----------+------------+------+------+-+"
      ? "|Permiso | Fecha  |      Agencia       |   Consignatario    | Servicio |    Peso    |Bult. |Bult. |S|"
      ? "|        |        |                    |                    |          | Autorizado |Autor.|Retir.| |"
      ? "+--------+--------+--------------------+--------------------+----------+------------+------+------+-+"
   Else
      ? DS_EMPRESA
      ? "LISTADO DE PERMISOS DE SALIDA"
      ? "Del "+Shortdate(fFecini)+" Al "+Shortdate(fFecfin)
      ? "Permiso;Fecha;Agencia;Consignatario;Servicio;Peso Autor.;Bulto Autor.;Bulto Retir;S"
   EndIf

 Return
