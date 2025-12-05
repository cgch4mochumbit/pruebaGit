*-------------------------------------------------------------------------*
* SISTEMA     : Almusa                                                    *
* UBICACION   : Deposito Temporal                                         *
* PROGRAMA    : Ta1r                                                      *
* DESCRIPCION : Eliminar Cancelaciones                                    *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 20/06/13 al 20/06/13                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta1r()
   Local lWhile:= .T.
   Local aFiles:= {M_FACTURAS,M_ABONOSCTA,M_CANCELACION,D_CANCELACION}
   Priva fCancce

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   Window(10,21,14,55," Eliminar P.Cobranza ")
   Showtecla({"Esc"},{"Salir"})

   While lWhile
      @12,23 Say "P.Cobranza ¯" Get fCancce In Cancce Valid Existe(M_CANCELACION,3,fCancce:= Padl(Val(fCancce),8,'0'))
      SetCursor(ON); Read
      If Lastkey() # ESC
         If Multibox("¨ Esta seguro de eliminar P.Cobranza "+fCancce+" ?",;
                     " Confirme ",{" Si "," No "},C_TABLA) == 1
            EliminaCargo()
            Multibox("P.Cobranza "+fCancce+" eliminado"," Aviso ",,C_TABLA)
         EndIf
      Else
         lWhile:= .F.
      EndIf
   End

   aClose(aFiles)
   Window(); Showtecla()

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure EliminaCargo()
   Local aGoto:= {}, fBuscar, fCanimp, nSele:= Sele()
   Local nI:= nF:= 0, aFiles:= {M_CANCELACION,D_CANCELACION}
   Local fClicod:= Spac(11)
   Priva aBuscar:= {"Cantdc+Canndc","Cantpo+Candoc"}

   Mensaje("Espere un momento, por favor"," Procesando ",C_ACCION)
   For nF:= 1 To Len(aFiles)
      fBuscar:= ""; fCanimp:= 0; aGoto:= {}
      DbSelect(aFiles[nF],3)
      DbSeek(fCancce)
      If Empty(fClicod)
         fClicod:= Daritem(M_FACTURAS,10,&(aBuscar[nF]),"Clicod_2")
      EndIf
      While fCancce == Cancce .and. !eof()
         fBuscar:= &(aBuscar[nF]); fCanimp:= Canimp; aadd(aGoto,Recno())
         DbSelect(M_FACTURAS,15)
         If DbSeek(fClicod+fBuscar) .and. Recordlock()
          *-Repl Facsit With If(Facsit == "C","P",Facsit)
            Repl Facfca With If(!Empty(Facfca),Ctod(''),Facfca)
            Repl Factic With Factic-fCanimp
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         DbSelect(M_ABONOSCTA,2)
         If DbSeek(fClicod+fBuscar) .and. Recordlock()
            Repl Docfca With If(!Empty(Docfca),Ctod(''),Docfca)
            Repl Docsld With Docsld+fCanimp
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         Select(aFiles[nF])
         DbSkip()
      End

      For nI:= 1 To Len(aGoto)
          DbGoto(aGoto[nI])
          If Recordlock()
             Repl Imgflg With Flag(Imgflg,.F.)
             DbDelete(); DbUnlock()
          EndIf
      Next
   Next
   Mensaje()
   Sele(nSele)

Return
