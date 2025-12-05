*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1B                                                      *
* DESCRIPCION : Registro de Manifiesto CNT - Vacios                       *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 24/09/97 al 25/09/97                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*

#Include "Atlantis.ch"
Procedure Ta1b
   Priva lContinuar := lViewCono := .T.
   Priva fSernum, fSernav, fServje, fSerflg
   Priva fSerfud, fSernma, fSeradu, fSeragm
   Priva aFiles := { M_SERVICIOS, T_PUERTOS, T_TERMINALES, TAB_GENERAL, ;
                     M_CON_VACIOS, M_CNT_VACIOS, H_CONTENEDOR }

   If !Aopen( aFiles )
      Aclose( aFiles )  ;  Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(04,01,22,78, " Control de Manifiestos CNT - Vacios ",,FALSE)
   @05,03 Say "Servicio    ¯" + Space(36) + "Aduana       ¯"
   @06,03 Say "Nave        ¯" + Space(36) + "Nro. Viaje   ¯"
   @07,03 Say "Llegada     ¯" + Space(36) + "Fin Descarga ¯"
   @08,03 Say "Ag.Maritimo ¯" + Space(36) + "Manifiesto   ¯"
   @09,01 Say "Ã"+Padc(" Conocimientos ",76,"Ä")+"´" Color C_Intenso
   @10,02 To 21, 77 Color C_Intenso
   @11,04 Say "Item Lin. Pto.    Conocimiento Madre      T.Sal   " +;
               "T.Descarga          " Color C_Intenso
   While lContinuar
      fSernum := Space(6)
      Scroll(06,17,08,50) ; Scroll(05,67,08,77) ; Scroll(12,04,20,75)
      @05,17 Get fSernum In Sernum View Sernum +' '+;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
             ' V: '+ Servje +' '+ Dtoc(Serflg) ;
             Ret Sernum Alias M_SERVICIOS  ;
             Valid ChkService( @fSernum )

      SetCursor( ON ) ; Read ; SetCursor( OFF)
      If Lastkey() != ESC
         @05,17 Say fSernum Color C_Intenso
         GetTa1b01() ; ProcTa1b()
      Else
         lContinuar := FALSE
      EndIf
   Enddo

   Aclose( aFiles )  ;  Window()  ;  ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ProcTa1b()
   Local aCampos := {}
   ShowTecla({"Esc", "Ins", "Enter", "Del", "Tab"},;
             {"Salir","Ingresar","Modificar","Eliminar", "Detalle"})

   DbSelect( M_CON_VACIOS,1 )
   DbSeek(fSernum)
   aCampos := {"' '+Conite+' '+Conlin+' '+Puecod+'  '+Left(Conmdr,22)+'  '+" +;
               "Contas+'   '+Carga()+Space(10)+Consit+Space(17)"}
   Mensaje("Espere un momento por favor", " Procesando ", C_Accion)
   DbFunct  := { |x, y| CtrTa1b(x, y) }
   Dbfiltro := { || fSernum == Sernum }
   Mensaje()

   Browsing(12,04,20,75, aCampos,, DbFunct,"","",fSernum,Dbfiltro)
   ShowTecla()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa1b(nModo, oObj)
   Local nKey:= Lastkey(), nResult:= 1, nAlt := 0
   lViewCono := If(Consit != "A", FALSE, TRUE)

   If Str(nModo,1) $ '12' ; Tone(300,1)
   ElseIf nKey == INSERT
      nResult := If(Ta1bPartida("1"), 2, nResult)
   ElseIf nKey == ENTER
      If(!Empty(Conite),Ta1bPartida("2"),Tone(125,0))
   ElseIf nKey == TAB .And. !Empty(Sernum+Conite) .And. Consit != "A"
      Ta1bCnts()
   ElseIf nKey == DEL .And. !Empty(Sernum+Conite) .And. Consit != "A"
      nResult := If(DeleteCon(), 2, nResult)
   ElseIf nKey == ESC
      nAlt := MultiBox("¨ Salir de Manifiesto ?", " Confirme ",;
                        {" Si ", " No "}, C_Tabla)
      If nAlt == 1
         nResult := 0
      EndIf
      Keyb Chr(19)
   EndIf

Return( nResult )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1bPartida( cModoTrt )
    Local lInser := FALSE , nRecno := Recno(), cTitulo := ""
    Priva fConlin, fPuecod, fConmdr, fConmdr
    Priva fContas, fContpd, fConfre, fConsit, cGet := " "
    Priva cSernum, cConite, cConlin

    If cModoTrt == "2" .And. !RecordLock()
       Setlastkey(0) ; Return(lInser)
    EndIf

    If cModoTrt == "2"
       cSernum:= Sernum
       cConite:= Conite
       If !Checkimput(cSernum,cConite)
          lViewCono:= .T.
       EndIf
       cConlin := fConlin := Conlin  ;  fPuecod := Puecod  ;  fConmdr := Conmdr
       fConite := Conite  ;  fContas := Contas  ;  fContpd := Contpd
    Else
       fConlin := Space(3) ; fPuecod := Space(6)
       fConmdr := Space(25); fContas := Space(5)
       fContpd := Space(1) ; fConfre := Date()
       fConsit := Space(1) ; fConite := 0
       fConite := Chr(Newitem() + 1) ; lViewCono := .F.
    EndIf

    If Asc(fConite) == 90
       Error("No se puede ingresar m s items")
       Setlastkey(0); DbGoTo(nRecno)
       Return(lInser)
    EndIf

    cTitulo := If(lViewCono," Consulta de", "")+" Conocimiento "+ Padl(fConite,3)+" "
    ShowTecla({"Esc"}, {"Salir "})
    Window(09,12,17,67,cTitulo)
    @11,14 Say "Linea               ¯" Get fConlin In Conlin Show 26
    @12,14 Say "Puerto de Embarque  ¯" Get fPuecod In Puecod Show 23
    @13,14 Say "Conocimiento Madre  ¯" Get fConmdr In Conmdr
    @14,14 Say "Terminal Salida     ¯" Get fContas In Contas Show 20 Ret Talcod
    @15,14 Say "Tipo de Descarga    ¯" Get fContpd In Contpd Show 7
    If lViewCono
       Clear Gets
       @0,85 Get cGet
       Read
    Else
       SetCursor( ON ) ; Read ; SetCursor( OFF)
    EndIf
    If Lastkey() != ESC .And. !lViewCono
       If(cModoTrt == "1", RecordAdd(),)
       If cModoTrt == "1"
          Repl Sernum With fSernum, Conite With Padl(fConite,3)
          Repl Confre With Date()
       EndIf
       Repl Conlin With fConlin, Puecod With fPuecod, Conmdr With fConmdr
       Repl Contas With fContas, Contpd With fContpd
       Repl Imgflg With If(cModoTrt == "1", Flag(Imgflg), Flag(Imgflg,.F.))
       Repl Audpak With Packet()
       DbCommit() ; lInser := TRUE
       If cConlin != fConlin .And. cModoTrt == "2"
          ChangeLine(cSernum,cConite,fConlin)
       EndIf
    Else
       If !lViewCono
          DbGoTo(nRecno)
       EndIf
    EndIf
    DbUnlock()
    Window() ; ShowTecla() ; Setlastkey(0)

Return( lInser )

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DeleteCon()
  Local lDelete:= .F., nAlert:= 0
  Local nArea:= Select(), cSernum:= cConite:= ""

  If !RecordLock()
     Setlastkey(0) ; Return(lDelete)
  EndIf

  Showtecla({"Esc"},{"Salir"})

  cSernum:= Sernum
  cConite:= Conite

  If Checkimput(cSernum,cConite)
     Multibox("!Al Eliminar el Conocimiento, todo su Detalle se perder ",;
              " Precauci¢n ",,C_Error)

     nAlert:= Multibox("Eliminar el Conocimiento "+Conite," Confirme ",;
                      {" Si "," No "},C_Tabla)

     If nAlert == 1 .And. (M_CNT_VACIOS)->(Filelock())

        Repl Consit With "A" , Audpak With Packet()
        Repl Imgflg With Flag(Imgflg,FALSE)

        DbSelect(M_CNT_VACIOS, 1)
        DbSeek(cSernum+cConite)
        While cSernum+cConite == Sernum+Conite .And. !Eof()
           Repl Imgflg With Flag(Imgflg,FALSE)
           Dbdelete()
           DbSkip()
        End
        DbCommitAll() ; DbUnlockAll()
        lDelete:= .T.
     EndIf
  Else
     Error("Conocimiento no puede ser Eliminado ya que "+;
           "habido ingreso de contenedores a Dep¢sito")
     DbUnlock()
  EndIf
  Showtecla() ; Select(nArea)
  Setlastkey(19)

Return(lDelete)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1bCnts()
    Local nArea:= Select(), aCampos:= {}
    Priva fConite1:= Conite, fConlin1:= Conlin

    If RecordLock()
       Setlastkey(0)
       Window(08,19,18,60," Detalle de Conocimiento "+fConite1+" ")
       @16,19 Say "Ã"+Repli("Ä",40)+"´" Color C_Intenso
       @09,21 Say "Item   Contenedor   Tam. Tipo  Tara" Color C_Intenso
       Showtecla({"Esc","Ins","Enter","Del"},;
                 {"Salir","Ingresar","Modificar","Eliminar"})

       DbSelect(M_CNT_VACIOS, 1)
       DbSeek(fSernum+fConite1)

       aCampos  := {"Space(2)+Cntite+'  '+Tran(Cntnum,'@R !!!!-9999999')+'   '+Cnttam+'   '+Cnttpo+'  '+Tran(Cnttar,'9,999')+Space(14)"}
       DbFunct  := { |x, y| CtrCnts(x, y) }
       Dbfiltro := { || fSernum == Sernum .And. fConite1 == Conite}
       Browsing(10,20,15,59, aCampos,, DbFunct,"","",fSernum+fConite1,Dbfiltro)

       Window() ; Showtecla()
       Select(nArea)
       DbUnlock()
    EndIf

    SetLastKey(19)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrCnts(nModo, oObj)
    Local nKey:= Lastkey(), nResult:= 1

    If Str(nModo,1) $ '12' ; Tone(300,1)
    ElseIf nKey == INSERT
        nResult:= If(MttoCnts("1"), 2, nResult)
    ElseIf nKey == ENTER .And. !Empty(fSernum+fConite1) .And. Empty(Cntfid)
        nResult:= If(MttoCnts("2"), 2, nResult)
    ElseIf nKey == DEL .And. !Empty(fSernum+fConite1) .And. Empty(Cntfid)
        If DelCnts()
           If fSernum+fConite1 != Sernum+Conite
              oObj:Gotop()
           EndIf
           nResult := 2
        EndIf
    ElseIf nKey == ESC
        nResult:= 0
    EndIf

Return(nResult)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure MttoCnts(cModocnt)
  Local nCntite:= 0, lInsert:= .F.
  Priva fCntnum, fCntaux, fCnttam, fCnttpo, fCnttar
  Priva lExito:= .F.

  If cModocnt == "2"
     nCntite:= Cntite
     fCntnum:= fCntaux:= Cntnum ; fCnttam:= Cnttam
     fCnttpo:= Cnttpo ; fCnttar:= Cnttar
  Else
     fCntnum:= fCntaux:= Space(11) ; fCnttam:= Space(2)
     fCnttpo:= Space(2)  ; fCnttar:= 0
     nCntite:= (M_CON_VACIOS)->Contcm + 1
  EndIf

  @17,22 Say If(cModocnt == "1",PadL(nCntite,3," "),nCntite) Color C_Intenso
  @17,27 Get fCntnum In Cntnum Valid !Empty(fCntnum) .And. ValChange(fCntnum, fCntaux)
  @17,42 Get fCnttam In Cnttam When  ViewValor()
  @17,47 Get fCnttpo In Cntclb When  ViewValor()
  @17,52 Get fCnttar Pict "@R 9,999" Valid fCnttar > 0
  Setcursor( ON ) ; Read ; Setcursor( OFF )
  If LastKey() != ESC
     If(cModocnt == "1", RecordAdd(),RecordLock())
     If cModocnt == "1"
        Repl Sernum With fSernum , Conite With fConite1
        Repl Cntite With PadL(nCntite,3," ")
        Repl (M_CON_VACIOS)->Contcm With nCntite
        Repl (M_CON_VACIOS)->Imgflg With Flag((M_CON_VACIOS)->Imgflg,FALSE)
     EndIf
     Repl Cntnum With fCntnum , Cnttam With fCnttam
     Repl Cnttpo With fCnttpo , Cnttar With fCnttar
     Repl Conlin With fConlin1, Cntsit With "2"
     Repl Imgflg With Flag(Imgflg, If(cModocnt == "1",,FALSE))
     DbCommit() ; DbUnlock()  ; lInsert := TRUE
  EndIf
  Setlastkey(19)
  Scroll(17,20,17,59)
Return(lInsert)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelCnts()
  Local lDelete:= .F., nAlert:= nRecno:= 0

  Showtecla({"Esc"},{"Salir"})
  nAlert:= Multibox("Eliminar Contenedor "+Tran(Cntnum,'@R !!!!-9999999'),;
                   " Confirme ",{" Si "," No "},C_Tabla)

  If nAlert == 1 .And. Recordlock()
     Repl Imgflg With Flag(Imgflg,FALSE)
     Dbdelete() ; DbUnlock()
     DbSkip()   ; nRecno := Recno()
     While fSernum == Sernum .And. fConite1 == Conite .And. !Eof()
        If Recordlock()
           Repl Cntite With Padl(Val(Cntite)-1,3," ")
           Repl Imgflg With Flag(Imgflg,FALSE)
           DbCommit() ; DbUnlock()
        EndIf
        DbSkip()
     End
     DbGoTo(nRecno) ; lDelete:= .T.
     Repl (M_CON_VACIOS)->Contcm With (M_CON_VACIOS)->Contcm - 1
     Repl (M_CON_VACIOS)->Imgflg With Flag((M_CON_VACIOS)->Imgflg,FALSE)
  EndIf

  Showtecla()
  Setlastkey(19)
Return(lDelete)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetTa1b01()

   @05,67 Get fSeradu In Seradu Show 7
   @06,17 Get fSernav In Sernav Show
   @06,67 Get fServje In Servje
   @07,17 Get fSerflg In Serflg
   @07,67 Get fSerfud In Serfud
   @08,17 Get fSeragm In Seragm Show 20
   @08,67 Get fSernma In Sernma
   SetCursor(ON) ; Read ; SetCursor(OFF)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function ChkService( fSernum )
    Local lOkey := .T., nArea := Select()

    fSernum := Padl(Val(fSernum),6,'0')
    DbSelect(M_SERVICIOS, 1)
    If DbSeek(fSernum)
       fSernav := Sernav ; fServje := Servje
       fSerflg := Serflg ; fSerfud := Serfud
       fSernma := Sernma ; fSeradu := Seradu
       fSeragm := Seragm
       Clear Type
       Keyb Chr(PGDN)
    Else
       Error("Numero de Servicio no existe")  ;  lOkey:= .F.
    EndIf
    Select(nArea)

Return(lOkey)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Carga()
  Local cValor := ""
  cValor := Daritem(TAB_GENERAL,1,'24'+Contpd,'Left(Grlids,10)')
Return(cValor)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Newitem()
  Local nValor := 64
  DbSeek(fSernum)
  DbEval({|| nValor += 1},,{|| fSernum == Sernum },,,.T.)
Return(nValor)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Valchange(cValor, cValaux)
  Local lReturn:= .T.
  Local nArea:= Select()

  If cValor != cValaux
     DbSelect(H_CONTENEDOR, 2)
     If DbSeek("1"+cValor)
        Error("Contenedor todav¡a se encuentra en Dep¢sito")
        lReturn:= .F.
     ElseIf DbSeek("0"+cValor)
        fCnttam:= Cnttam
        fCnttpo:= Cnttpo
        lExito:= .T.
     EndIf
     Select(nArea)
  Else
     DbSelect(H_CONTENEDOR, 2)
     If DbSeek("0"+cValor)
        fCnttam:= Cnttam
        fCnttpo:= Cnttpo
        lExito:= .T.
     EndIf
     Select(nArea)
  EndIf
Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ViewValor()
  If lExito
     __Keyboard(Chr(13))
  EndIf
Return(.T.)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Checkimput(cSernum,cConite)
  Local nArea:= Select()
  Local lReturn:= .T.
  DbSelect(M_CNT_VACIOS, 1)
  DbSeek(cSernum+cConite)
  While cSernum+cConite == Sernum+Conite .And. !Eof()
     If !Empty(Cntfid)
        lReturn:= .F.
        Exit
     EndIf
     DbSkip()
  End
  Select(nArea)
Return(lReturn)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ChangeLine(cSernum, cConite, fConlin)
  Local nArea:= Select()

  DbSelect(M_CNT_VACIOS, 1)
  DbSeek(cSernum+cConite)
  If Filelock()
     While cSernum+cConite == Sernum+Conite .And. !Eof()
        Repl Conlin With fConlin, Imgflg With Flag(Imgflg,.F.)
        DbSkip()
     End
     DbCommitAll(); DbUnLockAll()
  EndIf
  Select(nArea)
Return

