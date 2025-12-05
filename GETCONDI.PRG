*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure GetCondi(ccFile,nnIndi,ccBuscar,ccReturn)
   Local nnSele:= Sele(), nnIndi_2:= IndexOrd(), nnGoto_2:= Recno()
   Local nnGoto_3:= (ccFile)->(Recno())
   Local llReturn:= ""

   llReturn:= DarItem(ccFile,nnIndi,ccBuscar,ccReturn)
   If Empty(llReturn)
      Error("No se ha definido condicion para codigo "+ccBuscar+", verifique")
   Else
      llReturn:= &llReturn
   EndIf
   (ccFile)->(DbGoto(nnGoto_3))
   DbSelect(nnSele,nnIndi_2); DbGoto(nnGoto_2)

Return(llReturn)
