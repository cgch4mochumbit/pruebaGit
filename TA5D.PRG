*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : Ta5d                                                         *
* DESCRIPCION : Mantenimiento de Comisionistas                               *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 18.04.12 Al 18.04.12                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta5d
   Local aFiles := {T_COMISIONES,T2_TARIFAS,T2_COMISIONES,M_CLIENTES,TAB_GENERAL}
   Local bFuncti:= {|x,y| CtrTa5d(x,y)}
   Local aCampos:= {"if(!empty(clicod),'*',' ')+Comcod+' '+Left(Comdes,18)+' '+DarItem(T2_TARIFAS,1,Trfcod,'Left(Trfdes,18)')+"+;
                    "' '+Str(Comc20,6,2)+' '+Str(Comc40,6,2)+' '+Str(Comsto,6,2)+Comsto_tc+Str(Comvei,6,2)+"+;
                    "Comvei_tc+Commnd+' '+Concom+' '+Comcod_2+' '"}
   Priva nOrden:= 1

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   Window(05,00,22,79," Mantenimiento de Comisionistas ",,FALSE)
   ShowTecla({"Esc", "Enter", "Ins", "Del", "F5", "F6"},;
             {"Salir","Edita","A¤ade","Anula","Buscar", "Ordenar"})
   @06,02 Say "Cd    Comisionista          Tarifa       CNT-20 CNT-40 STO    VEI    M CA Aso" Color C_INTENSO

   DbSelect(T2_COMISIONES,1)
   DbGotop(); Keyb Chr(19)
   Browsing(07,01,21,78, aCampos,, bFuncti,"","","","")
   Window(); ShowTecla()
   aClose(aFiles)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Ctrta5d(nMod, oObj)
   Local nKey := Lastkey(), nReturn:= 1

   If nKey == ESC
      nReturn:= 0
   ElseIf nKey == INSERT
      nReturn:= If(Mttota5d(.T.),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == ENTER .and. !Empty(Comcod)
      nReturn:= If(Mttota5d(.F.),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == F5 .and. !Empty(Comcod)
      If BuscaComi()
         nReturn:= 2
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F6 .and. !Empty(Comcod)
      nOrden := CreaTabla({"Codigo      ","Descripci¢n "},,IndexOrd())
      If nOrden > 0
         DbSetOrder(nOrden)
         nReturn:= 2
      EndIf
      Keyb Chr(19)
   EndIf

Return(nReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function BuscaComi()
   Local nPos := Recno(), lOkey := FALSE, lSearch := TRUE, nIndex:=Indexord()
   Local cExpresion:= Space(30)

   ShowTecla( {"Esc"}, {"Salir"} )
   Window(18,48,21,77, " Buscar ")
   While lSearch
      @19, 50 Say "Clave     ¯"
      @20, 50 Say "Expresion ¯" Get cExpresion Pict "@S15" Valid !Empty( cExpresion )
      SetCursor( ON )  ;  Read  ;  SetCursor( OFF )
      DbSetOrder(nOrden)
      If Lastkey() <> ESC
         If DbSeek("1"+Alltrim(cExpresion),.T.)
            lOkey := TRUE  ;  lSearch := FALSE
         Else
            Error("La Clave ingresada no existe.")
         EndIf
      Else
         DbGoto( nPos ) ; lSearch := FALSE
         Keyb Chr(19)
      EndIf
   EndDo
   DbSetOrder( nIndex )
   Window()  ;   ShowTecla()
Return( lOkey )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure MttoTa5d(lAdd)
   Local cTitulo:= If(lAdd,"A¤ade","Edita")+" Item"
   Local lReturn:= .F., fComcod, fClicod

   fComcod:= Comcod
   If lAdd
      If !GenNewItem(@fComcod)
         Return(lReturn)
      EndIf
   EndIf

   fComdes:= If(lAdd,Spac(35),Comdes)
   fTrfcod:= If(lAdd,"AA"    ,Trfcod)
   fCommnd:= If(lAdd,Spac( 1),Commnd)
   fComc20:= If(lAdd,0,Comc20)
   fComc40:= If(lAdd,0,Comc40)
   fComsto:= If(lAdd,0,Comsto)
   fComvei:= If(lAdd,0,Comvei)
   fConcom:= If(lAdd,Spac( 1),Concom)
   fComsto_tc:= If(lAdd," ",Comsto_tc)
   fComvei_tc:= If(lAdd," ",Comvei_tc)
   fComcod_2 := If(lAdd,"  ",Comcod_2)
   fConcom_2 := If(lAdd,"  ",Concom_2)
   fClicod:= if(lAdd,space(6),clicod)

   Window(09,14,20,63,cTitulo)
   Showtecla({"Esc"},{"Salir"})
   @11,17 Say "Codigo  ¯" Get fComcod Pict "@!" When .F.
   @12,17 Say "Nombre  ¯" Get fComdes Pict "@" Valid !Empty(fComdes)
   @13,17 Say "Tarifa  ¯" Get fTrfcod In Trfco2 Ret Trfcod Show 30
   @14,17 Say "Cliente ¯" Get fClicod In Clicod Show 27
   @15,17 Say "Moneda  ¯" Get fCommnd In Canmc1 Show 10
   @15,40 Say "Com ALM ¯" Get fConcom In Concom Ret Comnum Show 10
   @16,17 Say "Com C20 ¯" Get fComc20 In Factpd
   @16,40 Say "Com STO ¯" Get fComsto In Factpd
   @16,57 Get fComsto_tc In Comcxt Show 4
   @17,17 Say "Com C40 ¯" Get fComc40 In Factpd
   @17,40 Say "Com VEI ¯" Get fComvei In Factpd
   @17,57 Get fComvei_tc In Comcxt Show 4
   @18,17 Say "Cod. Aso¯" Get fComcod_2 In Comcod Key "1" Show 8 Valid Empty(fComcod_2) .Or. (fComcod <> fComcod_2 .and. Existe(T2_COMISIONES,1,"1"+fComcod_2))
   @18,40 Say "Com ALM ¯" Get fConcom_2 In Ageapc Show 2 Valid Empty(fConcom_2) .Or. Existe(TAB_GENERAL,1,"05"+fConcom_2)
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      If If(lAdd,Recordadd(),Recordlock())
         If lAdd
            Repl Comcod With fComcod, Comsit With "1"
         EndIf
         Repl Comdes With fComdes, Comsto With fComsto
         Repl Trfcod With fTrfcod, Commnd With fCommnd
         Repl Concom With fConcom, Comc20 With fComc20
         Repl Comc40 With fComc40, Comvei With fComvei, clicod with fClicod
         Repl Comsto_tc With fComsto_tc
         Repl Comvei_tc With fComvei_tc
         Repl Comcod_2  With fComcod_2, Imgflg With Flag(Imgflg,lAdd)
         Repl Concom_2  With fConcom_2
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   Window(); Showtecla()

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure GenNewItem(fComcod)
   local nSele:= Sele(), nIndi:= (T2_COMISIONES)->(IndexOrd())
   local nGoto:= (T2_COMISIONES)->(Recno())
   local lReturn:= .T., nAsc, cID_COMCOD:= ID_COMCOD

   DbSelect(T2_COMISIONES,1)
   if !endSeek(ACTIVO+ID_COMCOD)
      nAsc:= 48
   else
      nAsc:= asc(right(comCod,1))
      if str(nAsc,2) == "57"
         nAsc:= 64
      endIf
      nAsc+= 1
   endIf
   fComcod:= ID_COMCOD+chr(nAsc)

   dbSetOrder(nIndi); dbGoTo(nGoto)
   Select(nSele)

Return(lReturn)
