*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : TA58                                                         *
* DESCRIPCION : Mantenimiento de Agencias de Aduanas                         *
* AUTOR(ES)   : Alfredo Cordova Arandia                                      *
* DURACION    : Del 23.05.97 Al 23.05.97                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA58
   Priva aFile := { M_CLIENTES, T_AGENCIAS, T_DESPACHADOR, TAB_GENERAL }

   If !Aopen(aFile)
      Aclose(aFile) ; Return
   EndIf

   ShowTecla({"Esc", "Ins", "Enter", "Del", "F5","Tab"},;
             {"Salir","A¤ade","Edita","(Des)Activa", "Busca","Detalle"})
   Window(6,2,22,77, " Mantenimiento de Agencias ",,FALSE)
   DispBox(6,2,22,22,1,C_Intenso)
   @06, 22 Say "Â" Color C_Intenso
   @22, 22 Say "Á" Color C_Intenso
   @13, 22 Say "Ã"+ Padc(" Despachadores ",54,'Ä') +'´' Color C_Intenso
   @08, 24 Say "C¢digo      ¯"
   @09, 24 Say "Raz¢n Social¯"
   @10, 24 Say "Direcci¢n   ¯"
   @11, 24 Say "Documento   ¯"+Spac(16)+"Cod.Cli ¯"
   @12, 24 Say "Correo CPE  ¯"
   @14, 24 Say "Carnet  Vcmto.     Apellidos y Nombres       DNI" Color C_Intenso
   @20, 22 Say "Ã"+ Repl("Ä",54) +'´' Color C_Intenso
   Select( T_AGENCIAS )
   Keyb Chr( 19 )
   Dbedit(7,4,21,20, {"Agecod+' '+Left(Agedes,12)"},"CrtAgencias",,"","")
   Window()  ;  ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CrtAgencias(nModo, nPos)
   Local nKey := Lastkey()

   If     Str(nModo,1,0) $ "12"   ;   Tone(250,0)
   ElseIf Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(19) + Chr(4)

          @07, 64 Say If(Agesit="1", "  ACTIVO    ","  INACTIVO  ") Color C_Intenso
          @08, 38 Say Agecod Color C_Intenso
          @09, 38 Say Agedes Color C_Intenso
          @10, 38 Say Left(Agedir,38) Color C_Intenso
          @11, 38 Say Clitdc+"-"+Ageruc Color C_Intenso
          @11, 63 Say Left(Agetlf,6) Color C_Intenso
          @12, 38 Say Left(Clicor,38) Color C_Intenso
          Scroll(15,23,19,76)
          nSele:= Sele(); cBuscar:= "1"+Agecod
          DbSelect(T_DESPACHADOR,1)
          DbSeek(cBuscar); nLine:= 0
          While cBuscar == Trasit+Agecod .and. !eof() .and. ++nLine <= 5
             @14+nLine,24 Say Tracod+'   '+Dtoc(Traffc)+' '+Left(Trades,27)+' '+Tradni
             DbSkip()
          End
          Select(nSele)
   ElseIf nKey == INSERT
          InsAgencia( TRUE ); Keyb Chr(19)
   ElseIf nKey == ENTER .and. Agesit == ACTIVO
          InsAgencia( FALSE); Keyb Chr(19)
   ElseIf nKey == F5
          If BuscaAgencia()
             Keyb Chr(19)
          EndIf
   ElseIf nKey == DEL  .And. !Empty(Agecod)
          cMsg := If(Agesit == "1","¨ Desactivar el C¢digo ?","¨ Reactivar el C¢digo ?")
          nAlt := MultiBox(cMsg, " Confirme ", {" Si ", " No "}, C_Tabla)
          If nAlt == 1 .And. RecordLock()
             Repl Agesit With If(Agesit == ACTIVO, INACTIVO, ACTIVO)
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit()  ;  DbUnlock()
          EndIf
          Keyb Chr(19)
   ElseIf nKey == TAB
          DespXAge("1"+Agecod); Keyb Chr(19)
   ElseIf nKey = ESC
      Return(DB_CANCELAR)
   EndIf
Return(DB_CONTINUAR)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function InsAgencia( lIngreso )      //TRUE - Ingreso  FALSE - Modificaci¢n
   Local fAgecod, fAgedes, fAgedir, fAgeruc, fClicod, fAgeapc, fClitdc, fClicor
   Local nReg:=Recno(), lInsOkey := FALSE

   @Row(), 4 Say Agecod +' '+ Left(Agedes,12) Color "I"
   @07, 64 Say If(lIngreso, " A¤adir "," Editar ") Color C_Intenso
   If !lIngreso
      fAgecod := Agecod  ;  fAgedes := Agedes  ;  fAgedir := Agedir; fClicor:= Clicor
      fAgeruc := Ageruc  ;  fClicod := Left(Agetlf,6)  ;  fAgeapc := Ageapc; fClitdc:= Clitdc
      @08, 38 Say fAgecod Color C_Intenso
   Else
      fAgecod := Space(4); fClicor:= Spac(200)
      @08, 38 Get fAgecod Pict "@!" Valid !Empty(fAgecod) .and. !Existe(T_AGENCIAS,1,fAgecod)
   EndIf
   ShowTecla({"Esc"},{"Salir"})
   @09, 38 Get fAgedes In Agedes
   @10, 38 Get fAgedir In Agedir
   @11, 38 Get fClitdc In Clitdc
   @11, 40 Get fAgeruc In Ageruc Valid Lastkey() == ARROW_UPP .Or. ChkNumeDoc(fClitdc,fAgeruc)
   @11, 63 Get fClicod In Clicod Valid Existe(M_CLIENTES,1,fClicod) .Or. Empty(fClicod)
   @12, 38 Get fClicor Pict "@S38" Valid Empty(fClicor) .Or. TienEmail(fClicor)
   SetCursor( ON ); Read; SetCursor( OFF)
   If Lastkey() <> ESC
      If If(lIngreso, RecordAdd(), RecordLock())
         If lIngreso
            Repl Agecod With fAgecod, Agesit With ACTIVO
         EndIf
         Repl Agedes With fAgedes, Agedir With fAgedir
         Repl Ageruc With fAgeruc, Clitdc With fClitdc
         Repl Clicor With fClicor, Agetlf With fClicod
         Repl Imgflg With Flag(Imgflg,lIngreso)
         DbCommit() ; DbUnlock()  ;  lInsOkey := TRUE
      EndIf
   EndIf
   DbGoto( nReg )  ;  ShowTecla()

Return( lInsOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function BuscaAgencia()
   Local nPos:= Recno(), lOkey:= FALSE, lSearch:= TRUE, cExpresion:= Space(30)

   ShowTecla({"Esc"}, {"Salir"})
   Window(18,47,21,76, " Buscar ")
   While lSearch
     @19, 49 Say "Clave     ¯"
     @20, 49 Say "Expresion ¯" Get cExpresion Pict "@!S15" Valid !Empty( cExpresion )
     SetCursor( ON )
     Read
     SetCursor( OFF )
     If Lastkey()<>ESC
        DbSetOrder( 1 )
        If DbSeek(Alltrim(cExpresion))
           lOkey := TRUE  ;  lSearch := FALSE
        ElseIf lOkey = FALSE
           DbSetOrder( 2 )
           If DbSeek(Alltrim(cExpresion))
              lOkey := TRUE  ;  lSearch := FALSE
           Else
              Error("La Clave ingresada no existe")
           Endif
        Endif
     Else
        DbGoto( nPos ) ; lSearch := FALSE
     Endif
   Enddo
   DbSetOrder( 1 )  ;  Window() ;  ShowTecla()
Return( lOkey )

*----------------------------------------------------------------------------*
*-                                                                          -*
*-                                                                          -*
*----------------------------------------------------------------------------*
Procedure CanItBeRuc(dNructrc,nLon)
   Local n:= 0, lReturn:= .T.

   If Len(allTrim(dNructrc)) < nLon
      Return(!lReturn)
   EndIf

   For n:= 1 To Len(dNructrc)
       If !IsDigit(SubS(dNructrc,n,1))
          lReturn:= .F.; Exit
       EndIf
   Next

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure DespXAge(cBuscar)
   Local nSele:= Sele()
   Local aCampos:= {"' '+Tracod+'   '+Dtoc(Traffc)+' '+Left(Trades,27)+' '+Tradni+' '"}
   Local bFunct:= { |x, y| CrtDespXAge(x, y) }
   Local bFiltro:= {|| cBuscar == Trasit+Agecod }

   DbSelect(T_DESPACHADOR,1)
   Keyb Chr(19)
   Showtecla({"Esc","Ins","Enter","Del","Tab"},{"Salir","A¤ade","Edita","Borra","Agencias"})
   Browsing(15,23,19,76, aCampos,,bFunct,"", " ",cBuscar,bFiltro)
   Showtecla()
   Select(nSele)

Return

Function CrtDespXAge(nModo, oObj)
   Local nKey:= Lastkey(), nReturn:= 1
   Local cBuscar

   If nKey == INSERT
      nReturn:= If(MttoDesp(),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == ENTER .and. !Empty(Tracod)
      nReturn:= If(MttoDesp(.F.),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == DEL .and. !Empty(Tracod) .and. Recordlock()
      cBuscar := Trasit+Agecod
      If Multibox("¨ Retirar a "+allTrim(Trades)+" ?"," Confirme ",{" No "," Si "},C_TABLA) > 1 .and. Recordlock()
         Repl Trasit With "0", Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock(); nReturn:= 2
         If cBuscar <> Trasit+Agecod
            oObj:Refreshall(); oObj:Gotop()
         EndIf
      EndIf
      Keyb Chr(19)
   ElseIf Chr(nKey) $ Chr(TAB)+Chr(ESC)
      nReturn:= 0; Keyb Chr(19)
   EndIf

Return(nReturn)

Procedure MttoDesp(lAdd)
   Local fTracod, fTrades, fTraffc, fTradni, lReturn:= .F.

   lAdd:= If(lAdd == NIL,.T.,lAdd)
   fTracod:= If(lAdd,Spac( 4),Tracod)
   fTrades:= If(lAdd,Spac(30),Trades)
   fTraffc:= If(lAdd,Ctod(''),Traffc)
   fTradni:= If(lAdd,Spac( 8),Tradni)

   Showtecla({"Esc"},{"Salir"})
   @20,23 Say Padc(If(lAdd,"A¤adir","Editar")+" despachador",54,"Ä") Color C_INTENSO
   @21,24 Get fTracod Pict "@!" When lAdd Valid !Empty(fTracod) .and. !Existe(T_DESPACHADOR,1,"1"+(T_AGENCIAS)->Agecod+fTracod)
   @21,31 Get fTraffc Pict "@D" Valid !Empty(fTraffc) .and. fTraffc >= Date()
   @21,40 Get fTrades Pict "@!S27" Valid !Empty(fTrades)
   @21,68 Get fTradni Pict "@!" Valid Empty(fTradni) .Or. CanItBeRuc(fTradni,8)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      If If(lAdd,Recordadd(),Recordlock())
         If lAdd
            Repl Agecod With (T_AGENCIAS)->Agecod
            Repl Tracod With fTracod, Trasit With "1"
         EndIf
         Repl Traffc With fTraffc, Trades With fTrades
         Repl Tradni With fTradni, Imgflg With Flag(Imgflg,lAdd)
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   @20,23 Say Repl("Ä",54) Color C_INTENSO
   Scroll(21,23,21,76); Showtecla()

Return(lReturn)
