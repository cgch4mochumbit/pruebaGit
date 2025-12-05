*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   :                                                           *
* PROGRAMA    : TA56                                                      *
* DESCRIPCION : TABLA DE PUERTOS.                                         *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 06.12.96 al 06.12.96                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA56
  Local aFiles := { T_PUERTOS,TAB_GENERAL }
  Priva nCol   := 03 , nFil := 06, nOrden:= 1

  If !Aopen( aFiles )
     Aclose( aFiles )  ;  Return
  EndIf

  DbSelect( T_PUERTOS,1 )
  Window( nFil,nCol,nFil+15,nCol+73," Tabla de Puertos ")
  @08,08 Say "Pto Act      Descripci¢n                      Pto Ant   Estado" Color C_Intenso
  ShowTecla({"Esc","Ins","Enter","Del","F5","F6"},{"Salir","A¤ade",;
             "Edita","[Des]habilita","Buscar","Ordena"})
  SetLastKey(0)
  Declare aCampos  := {"Space(4)+PueCod+Space(6)+Puedes+Space(4)+Pueold+Space(3)+If(Puesit == '1', 'Activo  ','Inactivo')+Space(16)"}
  DbEdit(nFil+03,nCol+02,nFil+13,nCol+71,aCampos,"CtrPto01",,"","",,"")
  ShowTecla() ; Window() ; Aclose( aFiles )

 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
  Procedure CtrPto01( nMod, nCam )
    Local nKey := LastKey() , cMensaje := "" ; nReturn := 1
    If nMod == 1.Or.nMod == 2 ; Tone(300,1)  ; Return( nReturn )
    ElseIf nKey == INSERT
        nReturn:= If(Mttopto(.T.),2,1)
        Keyb Chr(19)
    ElseIf nKey == ENTER
        nReturn:= If(Mttopto(.F.),2,1)
        Keyb Chr(19)
*-  ElseIf nKey == F7
*-      ViewPto()
    ElseIf nKey == DEL .And. RecordLock()
      Repl Puesit With If(Puesit == "1","0","1")
      nReturn := 2
      DbCommit(); DbUnLock(); KeyB Chr(19)
    ElseIf nKey == ESC
      nReturn := 0
    ElseIf nKey == F5
       If Searchpto()
          Keyb Chr(65) + Chr(F5)
          Return( DB_REFRESCAR )
       EndIf
    ElseIf nKey = F6
       nOrden := CreaTabla({"Codigo      ","Descripci¢n "},,IndexOrd())
       If nOrden > 0
          DbSetOrder(nOrden)
          Keyb Chr(65)
          Return(DB_REFRESCAR)
       EndIf
       Keyb Chr(65)
    Endif
  Return ( nReturn )

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
*- Procedure ViewPto
*-   Local fFiletxt := FileTmp()
*-   Local nLin  := 0, nLong := 83
*-   Local nArea := Select(), nRecno := Recno(), nNtx := IndexOrd()
*-   Priva nPag  := 1
*-
*-   DbSetOrder(2) ; DbGoTop()
*-   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
*-   Print_On( fFiletxt ) ; CabPto()
*-   While !Eof()
*-      ? '   '+PueCod+' '+PueDes+' '+Pueold
*-      nLin += 1
*-      If nLin > 48
*-         ? Repl('-', nLong)
*-         ? PadC("***** Continua *****",nLong)
*-         ? ; Eject ; nPag++ ; nLin := 0 ; CabPto()
*-      EndIf
*-      DbSkip()
*-   End
*-   ? Repl('-', nLong)
*-   ? PadC("***** Fin del Reporte ****", nLong)
*-   Eject
*-   Print_Off() ; Mensaje()
*-   ViewFile(fFiletxt,87,05,01,22,78)
*-   Ferase(fFiletxt)
*-   DbSelect( nArea,nNtx) ; DbGoTo( nRecno )
*- Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
*- Procedure CabPto
*-   ? "ALMUSA - TERMINAL"
*-   ? "                 TABLA DE PUERTOS                 "
*-   ? "+--------+------------------------------+--------+"
*-   ? "|Pto.Act.|         Descripci¢n          |Pto.Ant.|"
*-   ? "+--------+------------------------------+--------+"
*- Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Mttopto(lAniade)
   Local fPuecod, fPuedes, fPueold, lReturn:= .F.

   fPuecod:= If(lAniade,Spac( 6),Puecod)
   fPuedes:= If(lAniade,Spac(30),Puedes)
   fPueold:= If(lAniade,Spac( 6),Pueold)

   Window(21,03,23,76," "+If(lAniade,"A¤adir ","Modificar ")+"Puerto ")
   @22,09 Get fPuecod In Puecod When lAniade Valid Newpto(fPuecod)
   @22,21 Get fPuedes Pict "@!" Valid !Empty(fPuedes)
   @22,55 Say fPueold Color C_Intenso
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      If If(lAniade,Recordadd(),Recordlock())
         Repl Puecod With fPuecod
         Repl Puedes With fPuedes
         If lAniade
            Repl Puesit With "1"
         EndIf
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   Window()

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Newpto(fPuecod)
   Local lReturn

   If (lReturn:= Existe(T_PUERTOS,1,fPuecod))
      Error("Puerto "+fPuecod+" ya existe")
      lReturn:= .F.
   Else
      lReturn:= .T.
   EndIf

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Function Searchpto()
   Local nPos := Recno(), lOkey := FALSE, lSearch := TRUE, nIndex:=Indexord()
   Local cExpresion:= Spac(40)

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
         Keyb Chr(65)
      EndIf
   EndDo
   DbSetOrder( nIndex )
   Window()  ;   ShowTecla()
Return( lOkey )
