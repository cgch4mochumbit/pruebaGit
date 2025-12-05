*----------------------------------------------------------------------------*
* SISTEMA     ¯ Terminal de Almacenamiento                                   *
* UBICACION   ¯ Servicios                                                    *
* PROGRAMA    ¯ TA18                                                         *
* DESCRIPCION ¯ Control de liquidaci¢n de Servicios                          *
* AUTOR(ES)   ¯ R.E.N.R.                                                     *
* DURACION    ¯ Del 99.99.99 al 99.99.99                                     *
* MODIFICACION¯ Carlos Chamochumbi Tejada                                    *
* DURACION    ¯ Del 09.01.06 al 09.01.06                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta18()
   Priva fSersit, lSeguir:= .T.
   Priva aFiles := { M_SERVICIO, TAB_GENERAL }

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(05,01,22,78, " Liquidaci¢n de Servicios ",, FALSE)
   DispBox(07,03,21,76,, C_INTENSO)    ;    @ 09,04 Say Repli ("Ä", 72)
   @ 08,05 Say "Servicio" + Spac(1) + "Nav" + Spac(2) + "Viaje" + Spac(4) + ;
               "Fecha"    + Spac(3) + "Manifiesto" + Spac(2) + "N§ Exp."  + ;
                Spac(2) + "Fecha" + Spac(3) + "A.Mar¡timo"    Color C_INTENSO

   While lSeguir
      fSersit := " "
      @06,03 Say "Situaci¢n ¯" Get fSersit In Sersit Show 21 Valid    ;
             !Empty(fSersit) .And. EXISTE(TAB_GENERAL,1,"16" + fSersit)
      SetCursor( ON ) ; Read ; SetCursor( OFF )
      If Lastkey() # ESC
         Pro18()
      Else
         lSeguir:= .F.
      EndIf
   End
   Window(); ShowTecla()
   aClose(aFiles)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Pro18
   Local cBuscar:= If(fSersit == "P", "0", "1")
   Local bFiltro:= {|| IIf(Empty(Serexp),'0','1') == cBuscar}
   Local bFuncti:= {|x,y| CtrPro18(x,y)}
   Local aCampos := { "' '+Sernum+'  '+Sernav+' '+Servje+' '+Dtoc(Serflg)+"+;
                      "' '+Sernma+' '+Serexp+' '+Dtoc(Serfex)+' '+"+;
                      "DarItem('TSI002',1,'25'+Seragm,'Left(Grlids,10)')" }

   DbSelect(M_SERVICIO, 5)
   ShowTecla({"Esc","Enter","F5"},{"Salir","Expediente","Buscar"})
   Browsing(10,04,20,75, aCampos,, bFuncti,"","", cBuscar, bFiltro)
   Scroll(10,04,20,75)
   ShowTecla()
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure CtrPro18(nMod, oObj)
   Local nKey := Lastkey(), nReturn:= 1
   Local fSerexp, fSerfex

   If nKey == ENTER .And. !Empty(Sernum)
      ShowTecla({"Esc"}, {"Salir"})  ;  Window(12,14,18,65," Expediente ")
      fSerexp:= Serexp; fSerfex:= Serfex
      @ 13,46 Say "Servicio N§ " + Sernum Color C_INTENSO
      @ 14,16 Say "Agente Mar¡timo ¯"
      @ 14,34 Say DarItem(TAB_GENERAL,1,'25'+Seragm,'Left(Grlids,26)') Color C_Intenso
      @ 15,16 Say "Nro. Expediente ¯" Get fSerexp
      @ 16,16 Say "Fecha Recepci¢n ¯" Get fSerfex
      SetCursor( ON ) ; Read ;  SetCursor( OFF )
      If Lastkey() # ESC .and. RecordLock()
         Repl Serexp With fSerexp, Serfex With fSerfex
         Repl Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock();  nReturn:= 2
      EndIf
      Window(); ShowTecla()
      If fSersit == "P" .and. !Empty(Serexp)
         oObj:Refreshall(); oObj:GoTop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F5 .and. !Empty(Sernum)
      nReturn:= BuscaSrv()
      If If(fSersit == "P", '0', '1') <> If(Empty(Serexp),'0','1')
         oObj:Refreshall(); oObj:GoTop()
      EndIf
      Keyb Chr(19)
   ElseIf nKey == ESC
      nReturn:= 0
   EndIf
Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure BuscaSrv()
   Local nGoto:= Recno(), nReturn:= 1, nIndi:= IndexOrd()
   Local cBuscar:= Spac( 6)

   Window(18,48,21,77, " Buscar ")
   ShowTecla( {"Esc"}, {"Salir"} )
   @19,50 Say "Clave     ¯"
   @20,50 Say "Expresion ¯" Get cBuscar Pict "@!" Valid Val(cBuscar:= PadL(Val(cBuscar),6,'0')) > 0
   SetCursor( ON ); Read; SetCursor( OFF )
   If Lastkey() <> ESC
      DbSetOrder(1)
      If DbSeek(cBuscar) .and. If(fSersit == "P", "0", "1") == If(Empty(Serexp),'0','1')
         nReturn:= 2; nGoto:= Recno()
      Else
         Error("La Clave ingresada no existe.")
      EndIf
   EndIf
   Window(); ShowTecla()
   DbSetOrder(nIndi)
   DbGoto(nGoto)

Return(nReturn)
