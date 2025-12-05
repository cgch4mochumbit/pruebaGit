*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure ChkDesp(fFacdsp)
   Local lReturn:= .T.
   Local cBuscar:= "1"+fAgecod+Left(fFacdsp,4)

   If !Existe(T_DESPACHADOR,1,cBuscar) .Or. Empty(fFacdsp)
      Error("Codigo "+allTrim(fFacdsp)+" no existe, verifique"); lReturn:= .F.
   ElseIf DarItem(T_DESPACHADOR,1,cBuscar,"Traffc") < Date()
      Error("Codigo "+allTrim(fFacdsp)+" expirado, verifique"); lReturn:= .F.
   EndIf

Return(lReturn)
