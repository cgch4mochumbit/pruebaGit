*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   :                                                           *
* PROGRAMA    : TA5C                                                      *
* DESCRIPCION : TABLA DE Terminales                                       *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 21.09.10 al 21.09.10                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA5c
  Local aFiles := { T_TERMINALES,TAB_GENERAL }
  Priva nCol   := 03 , nFil := 06

  If !Aopen( aFiles )
     Aclose( aFiles )  ;  Return
  EndIf

  DbSelect( T_TERMINALES,1 )
  Window( nFil,nCol,nFil+15,nCol+73," Tabla de Depositos Temporales ")
  @08,08 Say "Codigo       Descripci¢n                               Estado" Color C_Intenso
  ShowTecla({"Esc","Ins","Enter","Del","F7"},{"Salir","Ingresar",;
             "Modificar","Eliminar/Restaurar","Imprimir"})
  SetLastKey(0)
  Declare aCampos  := {"Space(4)+Talcod+Space(6)+Taldes+Space(13)+If(Talsit == '1', 'Activo  ','Inactivo')+Space(16)"}
  DbEdit(nFil+03,nCol+02,nFil+13,nCol+71,aCampos,"Ctrtmp01",,"","",,"")
  ShowTecla() ; Window() ; Aclose( aFiles )

 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
  Procedure Ctrtmp01( nMod, nCam )
    Local nKey := LastKey() , cMensaje := "" ; nReturn := 1
    If nMod == 1.Or.nMod == 2 ; Tone(300,1)  ; Return( nReturn )
    ElseIf nKey == INSERT
        nReturn:= If(Mttotmp(.T.),2,1)
        Keyb Chr(19)
    ElseIf nKey == ENTER
        nReturn:= If(Mttotmp(.F.),2,1)
        Keyb Chr(19)
 *- ElseIf nKey == F7
 *-     Viewtmp()
    ElseIf nKey == DEL .And. RecordLock()
      Repl Talsit With If(Talsit == "1","0","1")
      nReturn := 2
      DbCommit(); DbUnLock(); KeyB Chr(19)
    ElseIf nKey == ESC
      nReturn := 0
    Endif
  Return ( nReturn )

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
*- Procedure Viewtmp
*-    Local fFiletxt := FileTmp()
*-    Local nLin  := 0, nLong := 83
*-    Local nArea := Select(), nRecno := Recno(), nNtx := IndexOrd()
*-    Priva nPag  := 1
*-
*-    DbSetOrder(2) ; DbGoTop()
*-    Mensaje("Generando Reporte", " Procesando ", C_ACCION)
*-    Print_On( fFiletxt ) ; Cabtmp()
*-    While !Eof()
*-       ? '   '+Talcod+'  '+Taldes+' '+Spac( 6)
*-       nLin += 1
*-       If nLin > 48
*-          ? Repl('-', nLong)
*-          ? PadC("***** Continua *****",nLong)
*-          ? ; Eject ; nPag++ ; nLin := 0 ; Cabtmp()
*-       EndIf
*-       DbSkip()
*-    End
*-    ? Repl('-', nLong)
*-    ? PadC("***** Fin del Reporte ****", nLong)
*-    Eject
*-    Print_Off() ; Mensaje()
*-    ViewFile(fFiletxt,87,05,01,22,78)
*-    Ferase(fFiletxt)
*-    DbSelect( nArea,nNtx) ; DbGoTo( nRecno )
*-  Return
*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
*- Procedure Cabtmp
*-    ? DS_EMPRESA
*-    ? PadC("DEPOSITOS TEMPORALES",50)
*-    ? "+--------+------------------------------+--------+"
*-    ? "| Codigo |         Descripci¢n          |        |"
*-    ? "+--------+------------------------------+--------+"
*-  Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Mttotmp(lAniade)
   Local fTalcod, fTaldes, lReturn:= .F.

   fTalcod:= If(lAniade,Spac( 5),Talcod)
   fTaldes:= If(lAniade,Spac(30),Taldes)

   Window(21,03,23,76," "+If(lAniade,"A¤adir ","Modificar ")+"Deposito Temporal ")
   @22,09 Get fTalcod Pict "@!" When lAniade Valid !Existe(T_TERMINALES,1,fTalcod)
   @22,21 Get fTaldes Pict "@!" Valid !Empty(fTaldes)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC
      If If(lAniade,Recordadd(),Recordlock())
         Repl Talcod With fTalcod
         Repl Taldes With fTaldes
         If lAniade
            Repl Talsit With "1"
         EndIf
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   Window()

Return(lReturn)
