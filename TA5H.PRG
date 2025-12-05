*----------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                   *
* UBICACION   : Tablas                                                       *
* PROGRAMA    : Ta5h                                                         *
* DESCRIPCION : Mantenimiento de Tarifas                                     *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                    *
* DURACION    : Del 28.06.24 Al 28.06.24                                     *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta5h
   Local aFiles := {T_TARIFA_DESC,T_TARIFA_ALMA,T2_TARIFAS,T_TARIFA_SERV,M_CLIENTES,TAB_GENERAL}
   Local bFuncti:= {|x,y| CtrTa5h(x,y)}
   Local aCampos:= {"if(!empty(clicod),'*',' ')+Trfcod+' '+Left(Trfdes,36)+"+;
                    "' '+Tracod+'  '+Trfs_d+'  '+Trfs_t+'  '+Trfs_a+'  '+Trfs_b+'  '+Clicga+'   '+Mindes+'   '+Minalm+' '"}
   Priva nOrden:= 1

   If !aOpen(aFiles)
      aClose(aFiles); Return
   EndIf

   Window(05,01,22,78," Mantenimiento de Tarifas ",,FALSE)
   ShowTecla({"Esc", "Enter", "F5", "F6"},;
             {"Salir","Edita","Buscar", "Ordenar"})
   @06,04 Say "Cd    Descripcion de Tarifa             Alm Des Trc Afo Bal GAd MnD MnA" Color C_INTENSO

   DbSelect(T2_TARIFAS,1)
   DbGotop(); Keyb Chr(19)
   Browsing(07,02,21,77, aCampos,, bFuncti,"","","","")
   Window(); ShowTecla()
   aClose(aFiles)

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Ctrta5h(nMod, oObj)
   Local nKey := Lastkey(), nReturn:= 1

   If nKey == ESC
      nReturn:= 0
   ElseIf nKey == ENTER .and. !Empty(Trfcod)
      nReturn:= If(Mttota5h(.F.),2,nReturn)
      Keyb Chr(19)
   ElseIf nKey == F5 .and. !Empty(Trfcod)
      If BuscaTrf()
         nReturn:= 2
      EndIf
      Keyb Chr(19)
   ElseIf nKey == F6 .and. !Empty(Trfcod)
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
Function BuscaTrf()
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
         If DbSeek(Alltrim(cExpresion),.T.)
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
Procedure MttoTa5h(lAdd)
   Local cTitulo:= If(lAdd,"A¤ade","Edita")+" Item"
   Local lReturn:= .F., fComcod, fClicod
   Local fTrfcod, fTrfdes, fTracod, fTrfs_d, fTrfs_t, fTrfs_a, fTrfs_b, fClicga
   Local fMindes, fMinalm, fTrfs_m, fTrfs_f, fTrfs_z

   fTrfcod:= Trfcod
   fTrfdes:= If(lAdd,Spac(40),Trfdes)
   fTracod:= If(lAdd,"  ",Tracod)
   fTrfs_d:= If(lAdd,"  ",Trfs_d)
   fTrfs_t:= If(lAdd,"  ",Trfs_t)
   fTrfs_f:= If(lAdd,"  ",Trfs_f)
   fTrfs_z:= If(lAdd,"  ",Trfs_z)
   fTrfs_k:= If(lAdd,"  ",Trfs_k)
   fTrfs_a:= If(lAdd,"  ",Trfs_a)
   fTrfs_b:= If(lAdd,"  ",Trfs_b)
   fTrfs_m:= If(lAdd,"  ",Trfs_m)
   fClicga:= If(lAdd," ",Clicga)
   fMindes:= If(lAdd," ",Mindes)
   fMinalm:= If(lAdd," ",Minalm)
   fClicod:= If(lAdd,space(6),clicod)

   Window(09,14,21,63,cTitulo)
   Showtecla({"Esc"},{"Salir"})
   @11,17 Say "Codigo  ¯" Get fTrfcod Pict "@!" When .F.
   @12,17 Say "Tarifa  ¯" Get fTrfdes Pict "@!S35" Valid !Empty(fTrfdes)
   @13,17 Say "Cliente ¯" Get fClicod In Clicod Show 27
   @14,17 Say "Trf.ALM ¯" Get fTracod In Tracod Ret "Tracod" View "Tracod+' '+left(Trades,7)+' '+Str(Tradls,2)+' ['+Str(Tradc1,3)+' '+Str(Traic1,8,4)+'] ['+Str(Tradc2,3)+' '+Str(Traic2,8,4)+'] ['+Str(Tradc3,3)+' '+Str(Traic3,8,4)+'] ['+Str(Tradc4,3)+' '+Str(Traic4,8,4)+']'"
   @14,40 Say "Trf.DES ¯" Get fTrfs_d In Trdcod Ret "Trdcod" View "Trdcod+' '+GetTp()+' STO:'+Str(Trdsto,5,2)+' C20:'+Str(Trdc20,6,2)+' C40:'+Str(Trdc40,6,2)+' VEI:'+Str(Trdvei,6,2)+' C20P:'+Str(Trdc20p,6,2)+' C40P:'+Str(Trdc40p,6,2)"
   @15,17 Say "Trf.TRC ¯" Get fTrfs_t In Trfs_t Ret "Tsecod" Key "T" View "Tsecod+' '+Left(Tsedes,15)+' '+If(Tsemnd == 'D','US$','S/ ')+' '+Str(Tseimp,7,2)+' PELIG: '+Subs(Tsefrm,27,3)+' FR: '+SubS(Tsefrm,58,3)"
   @15,40 Say "Trf.AFO ¯" Get fTrfs_a In Trfs_t Ret "Tsecod" Key "A" View "Tsecod+' '+Left(Tsedes,22)+' '+If(Tsemnd == 'D','US$','S/ ')+' '+Str(Tseimp,7,2)"
   @16,17 Say "Mov.SUC ¯" Get fTrfs_f In Trfs_t Ret "Tsecod" Key "F" View "Tsecod+' '+Left(Tsedes,22)+' '+If(Tsemnd == 'D','US$','S/ ')+' '+Str(Tseimp,7,2)"
   @16,40 Say "Cuadilla¯" Get fTrfs_z In Trfs_t Ret "Tsecod" Key "Z" View "Tsecod+' '+Left(Tsedes,22)+' '+If(Tsemnd == 'D','US$','S/ ')+' '+Str(Tseimp,7,2)"
   @17,17 Say "Uso.Maq ¯" Get fTrfs_m In Trfs_m Show 9  Key "M" Ret Tsecod View "If(Tsemnd == 'S','S/ ','US$')+' '+allTrim(Str(Tseimp,8,2))+' '+Left(Tsedes,30)"
   @17,40 Say "Ser.Ext ¯" Get fTrfs_b In Trfs_b Show 9  Key "B" Ret Tsecod View "If(Tsemnd == 'S','S/ ','US$')+' '+allTrim(Str(Tseimp,8,2))+' '+Left(Tsedes,30)"
   @18,17 Say "Trf.GAD ¯" Get fClicga In Clicga Show 10 Key "205" Ret Tsecnt View "allTrim(Str(Tseimp*100,3))+'% '+Left(Tsedes,20)"
   @18,40 Say "Precinto¯" Get fTrfs_k In Trfs_k Ret "Tsecod" Key "K" View "Tsecod+' '+Left(Tsedes,22)+' '+If(Tsemnd == 'D','US$','S/ ')+' '+Str(Tseimp,7,2)"
   @19,17 Say "Min DES ¯" Get fMindes In Ageapc Show 2
   @19,40 Say "Min ALM ¯" Get fMinalm In Ageapc Show 2
   SetCursor(ON); Read; SetCursor(OFF)
   If Lastkey() <> ESC
      If If(lAdd,Recordadd(),Recordlock())
         Repl Clicga With fClicga, Mindes With fMindes, Tracod With fTracod
         Repl Minalm With fMinalm, Trfs_d With fTrfs_d, Trfdes With fTrfdes
         Repl Trfs_a With fTrfs_a, clicod with fClicod, Tracud With "S"
         Repl Trfs_b With fTrfs_b, Trfs_m With fTrfs_m, Trfs_t With fTrfs_t
         Repl Trfs_f With fTrfs_f, Trfs_z With fTrfs_z, Tracod_2 With "00"
         Repl Trfs_k With fTrfs_k, Imgflg With Flag(Imgflg,.F.)
         DbCommit(); DbUnlock(); lReturn:= .T.
      EndIf
   EndIf
   Window(); Showtecla()

Return(lReturn)

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure FltTrfSrv(cFiltro,lFtl)

   lFtl:= If(lFtl == NIL,.T.,lFtl)

   If lFtl
      (T_TARIFA_SERV)->(DbSetFilter({|| &cFiltro }))
   Else
      (T_TARIFA_SERV)->(DbClearFilter())
   EndIf

Return(.T.)
