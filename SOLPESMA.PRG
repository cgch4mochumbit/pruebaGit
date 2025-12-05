*----------------------------------------------------------------------------*
* SISTEMA    ¯ Terminal                                                      *
* UBICACION  ¯                                                               *
* PROGRAMA   ¯ Solpesma                                                      *
* DESCRIPCION¯ Habilitar pesaje manual en TAL y TEX                          *
* AUTOR(ES)  ¯ Carlos Chamochumbi Tejada                                     *
* DURACION   ¯ Del 20/06/24 al 21/06/24                                      *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.ch"
*-Procedure Solpesma(cCade)
Procedure Solpesma(f)
   Local cFileSPM:= f

   OL_AutoYield(.T.)

   Set Epoch To 1980
   Set Delete On
   Set Date French
   Set Century On

   C_ERROR     := C_TABLA:= C_INTENSO:= C_NORMAL:= "W/B"; C_ACCION := "W*/B"
   T_PSM_IMP   := "Atat30"
   T_PSM_EXP   := "Yalt26"
   Configvar("solpesma.ini")

   If !N3tUs3(T_PSM_IMP) .Or. !N3tUs3(T_PSM_EXP)
      DbCloseall(); Return
   EndIf

   cCade:= Memoread(PATH_TXT+cFileSPM)
   aCade:= Split(cCade,";")

   If Str(Len(aCade),1) == "6"
      If !Empty(aCade[3])
         fSernum:= cBuscar:= PadL(Val(aCade[2]),6,"0")
         fConite:= PadL(Val(aCade[3]),3," ")
      Else
         fPernum:= cBuscar:= PadL(Val(aCade[2]),8,"0"); fConite:= ""
      EndIf
      fTiktip:= Upper(allTrim(aCade[4]))
      fUlkvig:= allTrim(aCade[5])
      fEmpcod:= aCade[6]

      dDate:= Stod(Left(fUlkvig,8))
      cTime:= SubS(fUlkvig,9)

      If !(fTiktip $ "IS") .Or. Empty(dDate) .Or. (Empty(fConite) .and. fTiktip <> "S") .Or. !TimeValid(cTime)
         cBuscar:= ""
      EndIf

      If !Empty(cBuscar)
         cFile:= If(!Empty(fConite),T_PSM_IMP,T_PSM_EXP)
         Select(cFile)
         DbAppend()
         If !Empty(fConite)
            Repl Sernum With cBuscar
            Repl Conite With fConite
         Else
            Repl Pernum With cBuscar
         EndIf
         Repl Tiktip With fTiktip
         Repl Ulkvig With fUlkvig, Empcod With fEmpcod
         DbCommit()
      EndIf
   Else
      cBuscar:= ""; fConite:= "null"
   EndIf

   Print_On(PATH_TXT+cFileSPM)
   If !Empty(cBuscar) .and. DbSeek(cBuscar+fConite+fTiktip)
      ?? "Se registro el"+If(!Empty(fConite)," servicio "," permiso ")+cBuscar+fConite+" correctamente, modo '"+fTiktip+"' hasta el "+Ulkvig
   Else
      If fConite <> "null"
         ?? "No se pudo registrar informacion para el "+If(!Empty(fConite)," servicio "+fSernum," permiso "+fPernum)+fConite+" verifique."
      Else
         ?? "La solicitud no cumple con los datos requeridos, verifique."
      EndIf
   EndIf
   Print_Off()

   DbCloseall()

Return
