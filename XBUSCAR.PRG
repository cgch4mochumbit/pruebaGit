*--------------------------------------------------------------------*
* NOMBRE      : Buscar            FECHA DE CREACION : 29/05/93       *
* DESCRIPCION : Permite buscar un elemento en una Base de Datos      *
* PARAMETROS  :                                                      *
*    cCadKey  : Descripci¢n del Indexado Actual                      *
*    cValorKey: Valor del Indexado Actual                            *
*    cPrimKey : Cadena con la Clave Primaria                         *
* RETORNA     : Valor l¢gico indicando si se encontr¢ el elemento    *
*--------------------------------------------------------------------*

#Include "Inkey.ch"
#Include "Atlantis.ch"

Function xBuscar(cCadKey, cValorKey, cPrimKey)

   Local nCont, cSgteKey, cSegChar, cPicture, nLongitud
   Local lResult := .F., nRegis := Recno(), GetList:= {}

   cCadKey   := If(Empty(cCadKey), IndexKey(), cCadKey)
   cValorKey := If(Empty(cValorKey), &(IndexKey()), cValorKey)
   cPrimKey  := If(cPrimKey == NIL, "", cPrimKey)
   If ValType(cValorKey) == "D"
      cSgteKey  := Ctod("")
      cPicture  := "@D"
      nLongitud := 10
   Else
      cSgteKey  := Space(Len(cValorKey))
      cSegChar  := Substr(cValorKey,2,1)
      cPicture  := "@K" + If(cSegChar < "a" .Or. cSegChar > "z", "!", "")
      nLongitud := Max( Max( Len(cCadKey), Len(cValorKey) ), 10 )
   Endif
   Window(18,60-nLongitud,21,75," Buscar ")
   @19,62-nLongitud Say "Clave     ¯ " + cCadKey
   @20,62-nLongitud Say "Expresi¢n ¯ "
   SetCursor(1)
   While .T.
      @20,74-nLongitud Get cSgteKey Picture cPicture Valid !Empty(cSgteKey)
      Read
      If Lastkey() == K_ESC
         Exit
      Elseif ValType(cValorKey) == "D"
         If DbSeek(cSgteKey)
            lResult := .T.  ;  nRegis := Recno()
            Exit
         Else
            Error("La Clave Digitada no fue Encontrada")
         Endif
      Elseif Dbseek(Rtrim(cPrimKey+cSgteKey))
         lResult := .T.  ;  nRegis := Recno()
         Exit
      Else
         Error("La Clave Digitada no fue Encontrada")
      Endif
   Enddo
   DbGoto(nRegis)
   SetCursor(0)
   Window()

Return(lResult)
