*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   :                                                           *
* PROGRAMA    : Ta5g                                                      *
* DESCRIPCION : Tabla de Tarifa de Descarga                               *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    :                                                           *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta5g()
   Local aCampos:= {"' '+Trdcod+' '+GetTP()+' '+Trdmnd+' '+Str(Trdsto,7,2)+' '+Str(Trdc20,7,2)+' '+Str(Trdc40,7,2)+' '+Str(Trdvei,7,2)+' '+Str(Trdc20p,7,2)+' '+Str(Trdc40p,7,2)+' '+Trdflg+' '"}
   Local bFuncti:= {|x,y| Ctrta5g(x,y)}
   Local aFiles:= {TAB_GENERAL,T_TARIFA_DESC}
   Priva oCondi:= "", oGoto

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf
   DbSetFilter({|| Trdcod <> "ZZ" })

   DbSelect(T_TARIFA_DESC, 1)
   DbGoTop()
   Window(06,08,22,71," Tarifas de Descarga ")
   @20,08 Say "Ã" +Repl("Ä",62)+ "´" Color C_INTENSO
   @21,11 Say "DPWold" Color "bg+/b"
   @21,20 Say "APM Terminals" Color C_NORMAL

   @07,11 Say "Tf O.P M    STO     C20     C40     VEI    C20P    C40P   " Color C_INTENSO
   ShowTecla({"Esc","Enter","Barra","+/-","F9"},{"Salir","Edita","[Des]Marcar","Todos","Editar Seleccion"})
   Keyb Chr(19)

   *- amarillo = seleccionado
   *- verde    DPW

   gColor:= "rg+/b,rg+/bg,bg+/b,bg+/bg"
   gCondi:= "If(!Empty(Trdflg),{3,4},If(Serori == '1',{5,6},{1,2}))"

   Br0wsing(08,09,19,70,aCampos,,bFuncti,"","",,,gColor,gCondi)
   Clean()
   ShowTecla() ; Window()
   aClose(aFiles)

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CtrTa5g( nMod, oObj )
   Local nKey:= LastKey(), nReturn := 1

   If Str(nMod,1) $ "12"
      Tone(250,0)
   ElseIf nKey == ENTER
      nReturn:= If(Mttota5g(.F.),2,1)
      Keyb Chr(19)
   ElseIf Chr(nKey) $ Chr(43)+Chr(45) .and. !Empty(Trdcod)
      lTecMas:= nKey == 43
      oGoto:= Recno()

      If lTecMas
         If Empty(oCondi)
            oCondi:= Serori
         EndIf
      EndIf

      DbGoTop()
      While !eof()
        If oCondi == Serori .and. If(lTecMas,trdflg == " ",trdflg == CD_USUARIO)
           If Recordlock()
              Repl Trdflg With If(lTecMas,CD_USUARIO,""), Imgflg With Flag(Imgflg,.F.)
              DbCommit(); DbUnlock()
           EndIf
        EndIf
        DbSkip()
      End
      DbGoto(oGoto)

      If !lTecMas
         oCondi:= ""
      EndIf

      nReturn:= 2
      Keyb Chr(19)

   ElseIf nKey == BARSPACE .and. !Empty(Trdcod)
    *-If !Empty(Trdflg)
      If Trdflg <> " "
         If Trdflg <> CD_USUARIO
            Error("Item seleccionado por "+DarItem2(DICC_USUARIOS,1,Trdflg,"allTrim(Usunom)")+", verifique")
         Else
            If Recordlock()
               Repl trdflg With "", Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
            If !Existe(T_TARIFA_DESC,2,CD_USUARIO)
               oCondi:= ""
            EndIf
         EndIf
      Else
         If Empty(oCondi)
            oCondi:= Serori
         EndIf

         If oCondi <> Serori
            Error("Operador no corresponde con los items seleccionados, verifique")
         Else
            If Recordlock()
               Repl Trdflg With CD_USUARIO, Imgflg With Flag(Imgflg,.F.)
               DbCommit(); DbUnlock()
            EndIf
         EndIf
      EndIf
      nReturn:= 2
      Keyb Chr(19)
   ElseIf nKey == F9 .and. !Empty(Trdcod) .and. Existe(T_TARIFA_DESC,2,CD_USUARIO)
      nReturn:= If(oCmbValue(),2,nReturn)
      Keyb Chr(19)

   ElseIf nKey == ESC
     nReturn := 0
   Endif
Return ( nReturn )

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure MttoTa5g()
   Local _nRecno:= Recno(), _nIndi:= IndexOrd()
   Local _Trdsto, _Trdc20, _Trdc40, _Trdvei, _Trdc20p, _Trdc40p
   Local lReturn:= .F.

   _Trdsto:= Trdsto; _Trdc20:= Trdc20
   _Trdc40:= Trdc40; _Trdvei:= Trdvei; _Trdc20p:= Trdc20p; _Trdc40p:= Trdc40p

   Window(11,15,18,65," Editar ")
   Showtecla({"Esc"},{"Salir"})
   @13,17 Say "Operador  ¯"
   @13,29 Say DarItem(TAB_GENERAL,1,"70"+Serori,"Left(Grlids,3)") Color C_INTENSO
   @13,39 Say "Tarifa   ¯"
   @13,50 Say Trdcod+" - "+DarItem(TAB_GENERAL,1,"14"+Trdmnd,"Left(Grlids,7)") Color C_INTENSO
   @14,17 Say "Imp STO  ¯" Get _Trdsto In Trdimp
   @14,39 Say "Imp VEI  ¯" Get _Trdvei In Trdimp
   @15,17 Say "Imp C20  ¯" Get _Trdc20 In Trdimp
   @15,39 Say "Imp C40  ¯" Get _Trdc40 In Trdimp
   @16,17 Say "Imp C20P ¯" Color "GR+/B"
   @16,28 Get _Trdc20p In Trdimp
   @16,39 Say "Imp C40P ¯" Color "GR+/B"
   @16,50 Get _Trdc40p In Trdimp
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC .and. Multibox("¨ Grabar informacion ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
      If Recordlock()
         Repl Trdsto With _Trdsto, Trdc40 With _Trdc40
         Repl Trdc20 With _Trdc20, Trdvei With _Trdvei
         Repl Trdc20p With _Trdc20p, Trdc40p With _Trdc40p
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   Window(); Showtecla()

Return(lReturn)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure GetTp()
Return(DarItem(TAB_GENERAL,1,"70"+Serori,"Left(Grlids,3)"))

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure oCmbValue()
   Local nGoto:= Recno(), nIndi:= IndexOrd()
   Local nValue:= 0, oTrdmer, oCmp

   Window(11,15,17,65," Editar Valores ")
   Showtecla({"Esc"},{"Salir"})
   @13,17 Say "Operador  ¯"
   @13,29 Say DarItem(TAB_GENERAL,1,"70"+oCondi,"Left(Grlids,3)") Color C_INTENSO
   @14,17 Say "Tipo Merc ¯" Get oTrdmer In Trdmer Key "SU" Show 15
   @15,17 Say "Valor +/- ¯" Get nValue Pict "@R 9,999.99" Valid nValue <> 0
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC .and. Multibox("¨ Grabar informacion ?"," Confirme ",{" No "," Si "},C_TABLA) > 1
      DbSelect(T_TARIFA_DESC, 2)

      Mensaje("Espere un momento por favor"," Procesando ",C_ACCION)
      While DbSeek(CD_USUARIO)
         If Recordlock()
            If allTrim(oTrdmer) == "CTN"
               Repl Trdc20 With Trdc20+nValue
               Repl Trdc40 With Trdc40+nValue
               Repl Trdc20p With Trdc20p+nValue
               Repl Trdc40p With Trdc40p+nValue
            Else
               oCmp:= "Trd"+allTrim(oTrdmer)
               Repl &oCmp With &oCmp+nValue
             *-If Right(oTrdmer,3) $ "C20.C40"
             *-   oCmp:= "Trd"+oTrdmer+"p"
             *-   Repl &oCmp With &oCmp+nValue
             *-EndIf
            EndIf
            Repl Trdflg With "", Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
      End
      Mensaje()

   EndIf
   Window(); Showtecla()
   DbSetOrder(nIndi); DbGoto(nGoto); oCondi:= ""

Return(.T.)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure Clean()

   DbSelect(T_TARIFA_DESC, 2)
   While DbSeek(CD_USUARIO)
      If Recordlock()
         Repl Trdflg With "", Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock()
      EndIf
   End

Return
