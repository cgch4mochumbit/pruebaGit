*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : TA55                                                         *
* DESCRIPCION : Mantenimiento de Clientes                                    *
* AUTOR(ES)   : Raul E. Nieves Rodr¡guez                                     *
* DURACION    : Del 06.12.96 Al 06.12.96                                     *
* MODIFICADO  : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 24.08.00 Al 24.08.00                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA55
   Priva cExpresion := Space(30)
   Priva nF1 := 5, nC1 := 1, nF2 := 22, nC2 := 78, nOrden:= 1

   If !NetUse(TAB_GENERAL)  .Or. !NetUse(T2_TARIFAS) .Or. !NetUse(T_DOCUMENTOS) .Or.;
      !NetUse(T2_COMISIONES) .Or. !NetUse(M_CLIENTES)
      Return
   EndIf

   @nF1-01,nC1-01,nF1+18,nC1+78 Box Repli(Chr(177),9) Color C_INTENSO
   ShowTecla({"Esc", "Enter", "Ins", "Del", "F5", "F6", "F7"},;
             {"Salir","Modif.","Ingres.","Retirar","Buscar", "Ordenar", "Imprimir"})
   Window(nF1, nC1, nF2, nC2, " Mantenimiento de Clientes ",,FALSE)
   DispBox(nF1 ,nC1, nF2, nC1+24,1,C_INTENSO)
   @nF1 , nC1+24 Say "Â" Color C_INTENSO
   @nF2 , nC1+24 Say "Á" Color C_INTENSO
   @nF1+4 ,nC1+24 Say "Ã"+Repl('Ä',52)+'´' Color C_INTENSO
   @nF1+2 ,nC1+26 Say "C¢digo     ¯"
   @nF1+3 ,nC1+26 Say "Cliente    ¯"
   @nF1+5 ,nC1+26 Say "Direcci¢n  ¯"
   @nF1+6 ,nC1+26 Say "Tipo Doc.  ¯"
   @nF1+7 ,nC1+26 Say "RUC/DNI    ¯"
   @nF1+8 ,nC1+26 Say "Tel‚fono   ¯"
   @nF1+9 ,nC1+26 Say "Moneda     ¯"
   @nF1+10 ,nC1+26 Say "Correo CPE ¯"
   @nF1+11 ,nC1+26 Say "Credito a  ¯"
   @nF1+11 ,nC1+44 Say "dias para pago de CPE"
 *-If &lADMIN
 *-   @nF1+10,nC1+26 Say "Tarifa     ¯"
 *-   @nF1+11,nC1+26 Say "Comision   ¯"
 *-   @nF1+12,nC1+26 Say "Importes   ¯"
 *-EndIf
   Keyb Chr( 19 )
   Dbedit(nF1+1,nC1+2,nF2-1,nC1+23,{"Clicod+' '+Left(Clides,14)"},"CrtClientes",,"","")
   Window()      ;       ShowTecla()
   ( M_CLIENTES )->( DbCloseArea() )
   ( TAB_GENERAL)->( DbCloseArea() )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CrtClientes(nMod, nPos)
   Local nKey := Lastkey()
   If     Str(nMod,1,0) $ "12"   ;   Tone(250,0)
   ElseIf Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN)  +  Chr(30)   +   Chr(31)  +  Chr(19)
      @nF1+01,nC1+63 Say If(Clisit == "1", "   ACTIVO   ", "  INACTIVO  ") Color C_INTENSO
      @nF1+02,nC1+40 Say Clicod Color C_INTENSO
      @nF1+03,nC1+40 Say Left(Clides, 36) Color C_INTENSO
      @nF1+05,nC1+40 Say Left(Clidir, 36) Color C_INTENSO
      @nF1+06,nC1+40 Say Clitdc+' '+Daritem(TAB_GENERAL,1,'TD'+Clitdc,'Grlids') Color C_INTENSO
      @nF1+07,nC1+40 Say Cliruc Color C_INTENSO
      @nF1+08,nC1+40 Say Clitlf Color C_INTENSO
      @nF1+09,nC1+40 Say Climnd +' '+DarItem(TAB_GENERAL,1,'14'+Climnd,'Left(Grlids,20)') Color C_INTENSO
      @nF1+10,nC1+40 Say Left(Clicor, 36) Color C_INTENSO
      @nF1+11,nC1+40 Say Str(Clindp, 3) Color C_INTENSO
    *-If &lADMIN
    *-   @nF1+10,nC1+40 Say Trfcod +' '+Daritem(T2_TARIFAS,1,Trfcod,'Left(Trfdes,20)') Color C_INTENSO
    *-   @nF1+11,nC1+40 Say Comcod +' '+Daritem(T2_COMISIONES,1,"1"+Comcod,'Left(Comdes,20)') Color C_INTENSO
    *-   If (Comc20+Comc40+Comsto+Comvei) > 0
    *-      @nF1+12,nC1+40 Say "C20: "+Str(Comc20,5,2)+" C40: "+Str(Comc40,5,2) Color C_INTENSO
    *-      @nF1+13,nC1+40 Say "STO: "+Str(Comsto,5,2)+" VEH: "+Str(Comvei,5,2) Color C_INTENSO
    *-   Else
    *-      @nF1+12,nC1+40 Say Spac(34)
    *-      @nF1+13,nC1+40 Say Spac(34)
    *-   EndIf
    *-EndIf

   ElseIf nKey == INSERT
      InsCliente( TRUE )
      Return( DB_REFRESCAR )
   ElseIf nKey == ENTER .and. Clisit == ACTIVO
      If !Empty(Clicod)   ;   InsCliente( FALSE )
      Else                ;           Tone(250,0)
      EndIf
   ElseIf nKey == DEL
      If !Empty(Clicod)
         cMsg := If(Clisit == "1","Desactivar el C¢digo ?","Reactivar el C¢digo ?")
         nAlt := MultiBox(cMsg, " Confirme ", {" Si ", " No "}, C_Tabla)
         If nAlt == 1
            If RecordLock()
               Repl Clisit With If(Clisit == ACTIVO, INACTIVO, ACTIVO)
               Repl Imgflg With Flag(Imgflg,.F.)
            EndIf
         EndIf
         Keyb Chr(19)
      Else
         Tone(250,0)
      EndIf
   ElseIf nKey == F5 .Or. nKey == 252
      @Row(),nC1+2 Say Clicod + ' ' + Left(Clides,14) Color "I"
      If SearchCliente()
         Keyb Chr(19) + Chr(F5)
         Return( DB_REFRESCAR )
      EndIf
   ElseIf nKey = F6
      nOrden := CreaTabla({"Codigo      ","Descripci¢n ","RUC"+Spac( 9)},,IndexOrd())
      If nOrden > 0
         DbSetOrder(nOrden)
         Keyb Chr(19)
         Return(DB_REFRESCAR)
      EndIf
      Keyb Chr(19)
   ElseIf nKey = F7
      PrnCliente()
      Keyb Chr(19)
   ElseIf nKey = ESC
      Return(DB_CANCELAR)
   EndIf
Return(DB_CONTINUAR)
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function SearchCliente()
   Local nPos := Recno(), lOkey := FALSE, lSearch := TRUE, nIndex:=Indexord()

   ShowTecla( {"Esc"}, {"Salir"} )
   Window(18,48,21,77, " Buscar ")
   While lSearch
      @19, 50 Say "Clave     ¯"
      @20, 50 Say "Expresion ¯" Get cExpresion Pict "@!S15" Valid !Empty( cExpresion )

      SetCursor( ON )  ;  Read  ;  SetCursor( OFF )

      DbSetOrder(nOrden)
      If Lastkey() <> ESC
         If DbSeek(Alltrim(cExpresion),.T.)
            lOkey := TRUE  ;  lSearch := FALSE
         Else
            Error("La Clave ingresada no existe.")
         EndIf
      Else
         DbGoto( nPos ) ; lSearch := FALSE
         Keyb Chr(19)
      EndIf
   EndDo
   DbSetOrder( nIndex )
   Window()  ;   ShowTecla()
Return( lOkey )
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function InsCliente( lIngreso )      //TRUE - Ingreso  FALSE - Modificaci¢n
   Local fClicod, fClides, fClidir, fClitlf, fTrfcod, fClisit, fClimnd, fClicor, fClindp
   Local fAnesec, fAneubi, nIndex := Indexord(), nReg:=Recno(), lInsOkey := FALSE
 *-Local cCondi:= "Len(AllTrim(fCliruc)) == If(fClitdc == '1',11,8)"
   Priva fClitdc, fCliruc, fCliaux, fComcod

   @Row(), nC1+02 Say Clicod+' '+Left(Clides,14) Color "I"
   @nF1+1, nC1+63 Say If(lIngreso, "  INGRESO   ","MODIFICACION") Color C_INTENSO
   Set Order To 1
   If !lIngreso
      fClicod:= Clicod  ;  fClides:= Clides  ;  fClidir:= Clidir  ;  fClitdc:= Clitdc; fCliaux:= Cliruc
      fCliruc:= Cliruc  ;  fClitlf:= Clitlf  ;  fClisit:= Clisit  ;  fTrfcod:= Trfcod; fClimnd:= Climnd
      fComcod:= Comcod  ;  fClicor:= Clicor  ;  fClindp:= Clindp
      @nF1+2, nC1+40 Say fClicod Color C_INTENSO
   Else
      fClicod:= Space(6) ; fClides:= Spac(60); fClidir := Space(160) ; fCliruc:= fCliaux:= Space(11) ; fClitdc:= Clitdc
      fClitlf:= Space(10); fTrfcod:= "00"; fClimnd:= " "; fComcod:= "  "; fClicor:= Spac(200); fClindp:= 0
      fClicod:= GenCodigo("G",.F.)
      @nF1+07,nC1+48 Clear To nF1+15,nC1+50
      @nF1+02, nC1+40 Get fClicod Pict "@!" Color C_Intenso When .F.
   EndIf
   ShowTecla({"Esc"},{"Salir"})
   @nF1+3, nC1+40 Get fClides Pict "@!S36"
   @nF1+5, nC1+40 Get fClidir Pict "@!S36"
   @nF1+6, nC1+40 Get fClitdc In Clitdc Show
   @nF1+7, nC1+40 Get fCliruc Pict "@!" Valid Lastkey() == ARROW_UPP .Or. ChkRUC(fClitdc,fCliaux,fCliruc)
   @nF1+8, nC1+40 Get fClitlf
   @nF1+9, nC1+40 Get fClimnd In Canmc1 Show 20 Valid Empty(fClimnd) .Or. Existe(TAB_GENERAL,1,'14'+fClimnd)
   @nF1+10, nC1+40 Get fClicor Pict "@S36" Valid Empty(fClicor) .Or. TienEmail(fClicor)
   @nF1+11, nC1+40 Get fClindp Pict "@K 999" Valid fClindp >= 0
   SetCursor( ON )  ;  Read  ;   SetCursor( OFF)

   If Lastkey() <> ESC
    *-If !(&cCondi)
    *-   Error("RUC/DNI no valido, cliente no se grabara")
    *-   Keyb Chr(65)
    *-Else
         If If(lIngreso, RecordAdd(), RecordLock())
            If lIngreso
               Repl Clicod With GenCodigo("G",.T.), Clisit With ACTIVO
               Keyb Chr(30)+Chr( INSERT )
            Else
               Keyb Chr( 65 )
            EndIf
          *-Repl Trfcod With fTrfcod
            Repl Clides With fClides, Clidir  With fClidir, Clitdc With fClitdc
            Repl Cliruc With fCliruc, Clitlf  With fClitlf, Climnd With fClimnd
            Repl Clicor With fClicor, Clindp  With fClindp
            Repl Imgflg With If(lIngreso, Flag(Imgflg), Flag(Imgflg,.F.))
            DbUnlock()  ;  lInsOkey := TRUE
         EndIf
    *-EndIf
   Else
      Keyb Chr(19)
   EndIf
   Set Order To nIndex
   If !lInsOkey
      DbGoto( nReg )
   EndIf
   ShowTecla()
Return NIL
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function AnexoOkey(Clicod1)
   Local lOkey := TRUE
   If Empty(Clicod1)
      MultiBox("Ingrese el c¢digo del Cliente.", " MENSAJE ", {" Ok "}, C_Tabla)
      lOkey := FALSE
   ElseIf DbSeek(Clicod1)
      Error("C¢digo de Cliente ya existe, ingrese uno nuevo.")
      lOkey := FALSE
   EndIf
Return(lOkey)
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrnCliente()
   Local nReg := Recno(), cFileTxt := FileTmp()
   Priva nPag := 1, nLine := 0, nLonRep := 141

   Mensaje("Un Momento, Generando Documento"," Proceso ",C_ACCION)
   LastIndex := IndexOrd()
   Print_On( cFileTxt )
   DbSelect(M_CLIENTES, 2)  ;  DbGotop()

   ?? Typelet(L_CONDENSADO)      ;      CabCliente()
   While !Eof()
      ? '  '  + Clicod + '  ' + Left(Clides,30) + '  ' + Left(Clidir,30) + ;
        '   ' + Tran(Clitlf, '9-999999')+'     '+ ;
        '   ' + If(Clisit == ACTIVO, "ACTIVO", "INACT.")

      nLine ++
      If nLine > 48
         ? Repl('-', nLonRep)
         ? Padc("**** Continua ****",nLonRep)
         Eject ; nPag++; nLine:= 0
         CabCliente()
      EndIf
      DbSkip()
   EndDo
   ? Repl("-",nLonRep)
   ? Padc("**** Fin del Reporte ****",nLonRep)
   ?? Typelet(L_CONDENSADO, FALSE)
   Eject
   Print_Off() ; Mensaje()
   PrintFile(cFileTxt,1)
   Ferase(cFiletxt)
   DbSetOrder(LastIndex)
   DbGoto( nReg )
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CabCliente
   ? Padr(DS_EMPRESA, 40) + Space(53) + "PAGINA  ¯ " + Padl(nPag, 8)
   ? Space(39) + "MAESTRO DE CLIENTES" + Space(21) + "FECHA   ¯ " + Dtoc(Date())
   ? Space(80)+ "HORA    ¯ " + Time()
   ? '+--------+-------------------------------+-------------------------------+----------+-----+------+'
   ? '| CODIGO |          DESCRIPCION          |           DIRECCION           | TELEFONO | Trf |SITUA.|'
   ? '+--------+-------------------------------+-------------------------------+----------+-----+------+'
Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ChkRUC(fClitdc,fCliaux,fCliruc)
   Local lReturn:= .T.

   If fCliaux # fCliruc .and.  Existe(M_CLIENTES,3,fCliruc)
      Error(AllTrim(fCliruc)+" ya existe, verifique"); lReturn:= .F.
   ElseIf !(lReturn:= ChkNumeDoc(fClitdc,fCliruc))
      // Nada
   EndIf

Return(lReturn)
