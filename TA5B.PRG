*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : TA5B                                                         *
* DESCRIPCION : Mantenimiento de Agentes de Carga / Maritimos                *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 23.07.09 Al 23.07.09                                     *
* MODIFICADO  : Del 28.11.19 Al 28.11.19                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA5B
   Priva aFile := { T_AGENTES, TAB_GENERAL }, fAgetip

   If !Aopen(aFile)
      Aclose(aFile) ; Return
   EndIf

   While !((nAge:= Multibox("¨ Que tabla desea editar ?"," Confirme ",{"Ag. de Carga","Ag. Maritimo","Emp.T.Terr.Inter"},C_TABLA)) > 0)
   End
   fAgetip:= Str(nAge,1)
   cCade:= DarItem(TAB_GENERAL,1,"SO"+fAgetip,"allTrim(Grlids)")

   ShowTecla({"Esc", "Enter", "Ins", "Del", "F5"},;
             {"Salir ","Editar","A¤adir","Borrar", "Buscar"})
   Window(6,2,22,77, " Mantenimiento de "+cCade,,FALSE)
   DispBox(6,2,22,22,1,C_Intenso)
   @06, 22 Say "Â" Color C_Intenso
   @22, 22 Say "Á" Color C_Intenso
   @08, 24 Say "C¢digo      ¯"
   @09, 24 Say "Descripci¢n ¯"
   @10, 24 Say "R.U.C.      ¯"

   DbSelect( T_AGENTES,1 )
   DbSeek(fAgetip)
   bFunct  := { |x, y| CtrAgentes(x, y) }
   bFiltro := { || fAgetip == Agetip }
   aView1  := {"Agecod+' '+Left(Agedes,12)"}
   Keyb Chr( 65 )
   Browsing(07,03,21,21, aView1,, bFunct,"","", fAgetip, bFiltro)
   Window()  ;  ShowTecla()
   Aclose( aFile )

Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CtrAgentes(nModo, oObj)
   Local nKey := Lastkey()

   If     Str(nModo,1,0) $ "12"   ;   Tone(250,0)
   ElseIf Chr(nKey) $ Chr(ARROW_DOW) + Chr(ARROW_UPP) + Chr(PGUP) + ;
                      Chr(PGDN) + Chr(30) + Chr(31) + Chr(65)

          @08, 38 Say Agecod Color C_Intenso
          @09, 38 Say Left(Agedes,38) Color C_Intenso
          @10, 38 say Ageruc Color C_Intenso
   ElseIf nKey == INSERT
          InsAgente( TRUE )
   ElseIf nKey == ENTER
          InsAgente( FALSE)
   ElseIf nKey == F5
          If BuscaAgente()
             Keyb Chr(65)
          EndIf
   ElseIf nKey == DEL  .And. !Empty(Agecod)
          nAlt := MultiBox("¨ Eliminar este Item ?", " Confirme ", {" No ", " Si "}, C_TABLA)
          If nAlt > 1 .And. RecordLock()
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); Dbdelete();  DbUnlock()
          EndIf
          If fAgetip <> Agetip
             oObj:Refreshall(); oObj:Gotop()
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
Function InsAgente( lIngreso )      //TRUE - Ingreso  FALSE - Modificaci¢n
   Local fAgecod:= Spac( 4), fAgedes:= Spac(60), fAgeruc
   Local nReg:=Recno(), lInsOkey := FALSE

   @Row(), 4 Say Agecod +' '+ Left(Agedes,12) Color "I"
   @07, 64 Say If(lIngreso, "A¥ADIR","EDITAR") Color C_Intenso
   If !lIngreso
      fAgecod:= Agecod; fAgedes:= Agedes; fAgeruc:= Ageruc
      @08, 38 Say fAgecod Color C_Intenso
   Else
      @08, 38 Get fAgecod Pict "@!" Valid !Empty(fAgecod) .and. !Existe(T_AGENTES,1,fAgetip+fAgecod)
   EndIf
   ShowTecla({"Esc"},{"Salir"})
   @09, 38 Get fAgedes Pict "@!S38"
   @10, 38 Get fAgeruc In Ageruc Valid If(fAgetip == "3",.T.,ValidRUC(fAgeruc))
   SetCursor( ON ); Read; SetCursor( OFF)
   If Lastkey() <> ESC
      If If(lIngreso, RecordAdd(), RecordLock())
         If lIngreso
            Repl Agecod With fAgecod, Agetip With fAgetip
            Keyb Chr(30)+Chr( INSERT )
         Else
            Keyb Chr( 65 )
         EndIf
         Repl Agedes With fAgedes
         Repl Ageruc With fAgeruc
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
Function BuscaAgente()
   Local nPos:= Recno(), lOkey:= FALSE, lSearch:= TRUE, cExpresion:= Space(30)

   ShowTecla({"Esc"}, {"Salir"})
   Window(18,47,21,76, " Buscar ")
   While lSearch
     @19, 49 Say "Clave     ¯"
     @20, 49 Say "Expresion ¯" Get cExpresion Pict "@!S15" Valid !Empty( cExpresion )
     SetCursor( ON ); Read; SetCursor( OFF )
     If Lastkey() <> ESC
        DbSetOrder( 1 )
        If DbSeek(fAgetip+allTrim(cExpresion))
           lOkey := TRUE  ;  lSearch := FALSE
        ElseIf lOkey = FALSE
           DbSetOrder( 2 )
           If DbSeek(fAgetip+allTrim(cExpresion),.T.)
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
