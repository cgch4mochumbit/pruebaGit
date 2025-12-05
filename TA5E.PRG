*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : Ta5e                                                         *
* DESCRIPCION : Mantenimiento de Depositos Temporales                        *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 15.07.14 Al 15.07.14                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta5e
   Priva aFile := { T_TERMINALES, TAB_GENERAL }

   If !Aopen(aFile)
      Aclose(aFile) ; Return
   EndIf

   ShowTecla({"Esc", "Enter", "Ins", "Del", "F5"},;
             {"Salir ","Editar","A¤adir","Borrar", "Buscar"})
   Window(6,2,22,77, " Mantenimiento de Depositos Temporales ",,FALSE)
   DispBox(6,2,22,22,1,C_Intenso)
 *-@06, 22 Say "Â" Color C_Intenso
   @22, 22 Say "Á" Color C_Intenso
   @08, 24 Say "C¢digo      ¯"
   @09, 24 Say "Descripci¢n ¯"
   @10, 24 Say "R.U.C.      ¯"
   Select( T_TERMINALES )
   Keyb Chr( 65 )
   Dbedit(7,4,21,20, {"Talcod+' '+Left(Taldes,12)"},"CrtDT",,"","")
   Window()  ;  ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CrtDT(nModo, nPos)
   Local nKey := Lastkey()

   If     Str(nModo,1,0) $ "12"   ;   Tone(250,0)
   ElseIf Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(65)

          @08, 38 Say Talcod Color C_Intenso
          @09, 38 Say Left(Taldes,38) Color C_Intenso
          @10, 38 Say Talruc Color C_Intenso
   ElseIf nKey == INSERT
          InsDT( TRUE )
   ElseIf nKey == ENTER
          InsDT( FALSE)
   ElseIf nKey == F5
          If BuscaDT()
             Keyb Chr(65)
          EndIf
   ElseIf nKey == DEL  .And. !Empty(Talcod)
          nAlt := MultiBox("¨ Eliminar este Deposito Temporal ?", " Confirme ", {" Si ", " No "}, C_TABLA)
          If nAlt == 1 .And. RecordLock()
             Dbdelete()
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit()  ;  DbUnlock()
          EndIf
          Keyb Chr(65)
   ElseIf nKey = ESC
      Return(DB_CANCELAR)
   EndIf
Return(DB_CONTINUAR)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function InsDT( lIngreso )      //TRUE - Ingreso  FALSE - Modificaci¢n
   Local fAgecod:= Spac( 5), fAgedes:= Spac(30), fAgeruc
   Local nReg:=Recno(), lInsOkey := FALSE

   @Row(), 4 Say Talcod +' '+ Left(Taldes,11) Color "I"
   @07, 64 Say If(lIngreso, "A¥ADIR","EDITAR") Color C_Intenso
   If !lIngreso
      fAgecod:= Talcod; fAgedes:= Taldes; fAgeruc:= Talruc
      @08, 38 Say fAgecod Color C_Intenso
   Else
      @08, 38 Get fAgecod Pict "@!" Valid !Empty(fAgecod) .and. !Existe(T_TERMINALES,1,fAgecod)
   EndIf
   ShowTecla({"Esc"},{"Salir"})
   @09, 38 Get fAgedes Pict "@!S38"
   @10, 38 Get fAgeruc In Ageruc
   SetCursor( ON ); Read; SetCursor( OFF)
   If Lastkey() <> ESC
      If If(lIngreso, RecordAdd(), RecordLock())
         If lIngreso
            Repl Talcod With fAgecod
            Keyb Chr(30)+Chr( INSERT )
         Else
            Keyb Chr( 65 )
         EndIf
         Repl Taldes With fAgedes
         Repl Talruc With fAgeruc
         Repl Imgflg With Flag(Imgflg,lIngreso)
         DbCommit() ; DbUnlock()  ;  lInsOkey := TRUE
      EndIf
   Else
      Keyb Chr( 65 )
   EndIf
   DbGoto( nReg )  ;  ShowTecla()
   Scroll(07,64,07,70)
   Scroll(08,38,10,76)

Return( lInsOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function BuscaDT()
   Local nPos:= Recno(), lOkey:= FALSE, lSearch:= TRUE, cExpresion:= Space(30)

   ShowTecla({"Esc"}, {"Salir"})
   Window(18,47,21,76, " Buscar ")
   While lSearch
     @19, 49 Say "Clave     ¯"
     @20, 49 Say "Expresion ¯" Get cExpresion Pict "@!S15" Valid !Empty( cExpresion )
     SetCursor( ON ); Read; SetCursor( OFF )
     If Lastkey() <> ESC
        DbSetOrder( 1 )
        If DbSeek(Alltrim(cExpresion))
           lOkey := TRUE  ;  lSearch := FALSE
        ElseIf lOkey = FALSE
           DbSetOrder( 2 )
           If DbSeek(Alltrim(cExpresion),.T.)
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
