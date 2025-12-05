*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   :                                                           *
* PROGRAMA    : Ta5f                                                      *
* DESCRIPCION : Tabla de IMO /SGC                                         *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 19.05.20 al 19.05.20                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta5f
   Local _Tsetip:= "L"
   Local aCampos:= {"' '+Tsedes+'   '+Tran(Tseimp,'@R 999.99')+' '"}
   Local bFuncti:= {|x,y| CtrImoSgc(x,y)}, bFiltro := { || _Tsetip == Tsetip }

   If !NetUse(T_TARIFA_SERV)
      Return
   EndIf
 *-DbSetFilter({|| !Empty(Tseaux) })
   DbSetFilter({|| Empty(Tsecnt) })

   DbSelect(T_TARIFA_SERV, 2)
   DbSeek(_Tsetip)
   Window(06,10,20,62," Tabla de Servicios APM/DPW ")
   @07,11 Say "              Descripci¢n                 Importe " Color C_INTENSO
   ShowTecla({"Esc","Enter"},{"Salir","Edita"})
   Keyb Chr(19)
   Browsing(08,11,19,61,aCampos,,bFuncti,"","",_Tsetip,bFiltro)
   ShowTecla() ; Window() ; DbCloseArea()

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
Procedure CtrImoSgc( nMod, oObj )
   Local nKey:= LastKey(), nReturn := 1

   If Str(nMod,1) $ "12"
      Tone(250,0)
   ElseIf nKey == ENTER
      nReturn:= If(MttoImoSgc(.F.),2,1)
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
Procedure MttoImoSgc()
   Local _Tsedes, _Tseimp, _Tseaux, _nRecno:= Recno(), _nIndi:= IndexOrd()
   Local lReturn:= .F.

   _Tsedes:= Tsedes; _Tseaux:= Tseaux
   _Tseimp:= Tseimp; _cCampo:= "Tsefc"+If("-20" $ Tsedes,"2","4")

   Window(20,10,22,62," Editar ")
   @21,12 Get _Tsedes Pict "@!" When .F.
   @21,55 Get _Tseimp Pict "@R 999.99" Valid _Tseimp >= 0
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() # ESC .and. Recordlock()
      Repl Tseimp With _Tseimp
      Repl Imgflg With Flag(Imgflg,.F.)
      DbCommit(); DbUnlock()

      If !Empty(_Tseaux)
         DbClearFilter()
         DbSetOrder(1)
         If DbSeek(_Tseaux) .and. Recordlock()
            Repl &_cCampo With _Tseimp
            Repl Imgflg With Flag(Imgflg,.F.)
            DbCommit(); DbUnlock()
         EndIf
         DbSetOrder(_nIndi)
       *-DbSetFilter({|| !Empty(Tseaux) })
         DbSetFilter({|| Empty(Tsecnt) })
         DbGoto(_nRecno)
      EndIf

      lReturn:= .T.
   EndIf
   Window()

Return(lReturn)
