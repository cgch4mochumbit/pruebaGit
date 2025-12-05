*-------------------------------------------------------------------------*
* SISTEMA     : Control de Contenedores Vacios.                           *
* UBICACION   : Manifiestos.                                              *
* PROGRAMA    : TA1C                                                      *
* DESCRIPCION : Ingreso de CNT - Vacios.                                  *
* AUTOR(ES)   : Carlos Chamochumbi Tejada.                                *
* DURACION    : 26/09/97 al 26/09/97                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
  Procedure Ta1c()
    Local lContinue:= .T.
    Local aFiles:= {TAB_GENERAL,T_PUERTOS,T_AGENCIAS,M_SERVICIOS,M_CON_VACIOS,;
                    M_CNT_VACIOS,T_LINEAS,H_CONTENEDOR}

    Priva cGet:= " ", lConsulta:= .F., lFoundAtam17
    Priva lBloqueo:= .T., lModifica:= .F.

    Priva fSernum, fConite, fCntite, fCntnum, fCnttam, fCnttpo
    Priva fConlin, fAgecod, fCntfid, fCntint, fCntobs, fCnttra
    Priva fCntlvs, fCntlvq, fCntrtc, fCntrep, fCntman, fCntcpl
    Priva fCntcpa, fCntsit, fImpser, fImpite, fImpnav, fImpfud
    Priva fImplin, fImpori, fEmtfid
    Priva zCntrep, zCntlvs, zCntlvq, zCntrtc

    If !Aopen(aFiles)
        Aclose(aFiles)
        Return
    EndIf

    Window(06,06,21,74," Registro de CNT - Vacios ")
    Showtecla({"Esc"},{"Salir"})

    @08,08 Say "Contenedor  ¯"
    @09,08 Say "Tama¤o      ¯"
    @09,42 Say "Tipo  ¯"
    @10,06 Say "Ã"+Repli("Ä",28)+" Descarga "+Repli("Ä",29)+"´" Color C_INTENSO
    @11,08 Say "Servicio    ¯"
    @12,08 Say "Nave        ¯"
    @12,42 Say "Descarga    ¯"
    @13,08 Say "L¡nea       ¯"
    @13,42 Say "Pto. Origen ¯"
    @14,08 Say "Agente      ¯"
    @15,06 Say "Ã"+Repli("Ä",29)+" Estado "+Repli("Ä",30)+"´" Color C_INTENSO
    @16,08 Say "Interchange ¯"
    @16,42 Say "Reparaci¢n  ¯"
    @17,08 Say "Lav. Simple ¯"
    @17,42 Say "Lav.Qu¡mico ¯"
    @18,08 Say "R. Trincaje ¯"
    @19,08 Say "Observaci¢n ¯"

    While lContinue
       Initialize()
       @08,22 Get fCntnum In Cntnum
       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          lFoundAtam17 := BuscarCnt(fCntnum)
          If lBloqueo
             If lFoundAtam17 != NIL
                FoundCnt()
             Else
                GroupGets1(.F.)
             EndIf
          EndIf
       Else
          lContinue:= .F.
       EndIf
    End

    Window(); Showtecla()
    Aclose(aFiles)
Return

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure BuscarCnt(cContainer)
    Local lExito

    DbSelect(H_CONTENEDOR, 2)
    If DbSeek("1"+cContainer)
       If Rlock()
          lExito:= .T.
       Else
          Error("El Registro Actual de "+Dbf()+" se encuentra bloqueado")
          lBloqueo:= .F.
       EndIf
    Else
       DbSelect(M_CNT_VACIOS, 2)
       If DbSeek("2"+cContainer)
          If Rlock()
             lExito:= .F.
          Else
             Error("El Registro Actual de "+Dbf()+" se encuentra bloqueado")
             lBloqueo:= .F.
          EndIf
       EndIf
    EndIf
  Return(lExito)

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure Numformat(fCntint)
    Local lReturn:= .T.
    fCntint:= Padl(Val(fCntint),8,"0")
  Return(lReturn)

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure Initialize()
    fCntnum:= Space(11); fSernum:= Space(06); fConite:= Space(03)
    fCnttam:= Space(02); fCnttpo:= Space(02); fConlin:= Space(03)
    fAgecod:= Space(04); fCntfid:= Ctod("") ; fCntint:= Space(08)
    fCntobs:= Space(30); fCnttra:= fCntman:= " "; fCntcpl:= "P"
    fCntrep:= fCntlvs:=  fCntlvq:= fCntrtc:= "N"
    zCntrep:= zCntlvs:=  zCntlvq:= zCntrtc:= " "
    fCntcpa:= fCntsit:=  " "
    fImpnav:= Space(03); fImpfud:= Ctod("") ; fImpori:= Space(06)
    fEmtfid:= Ctod("")
    lConsulta:= lModifica:= .F.
    lBloqueo:= .T.

    Scroll(09,22,09,36); Scroll(09,50,09,64)
    Scroll(11,22,14,38); Scroll(12,56,13,72)
    Scroll(16,22,18,36); Scroll(16,56,17,72)
    Scroll(19,22,19,72)

    @06,06 Say "Ú"+Repli("Ä",20)+" Registro de CNT - Vacios "+;
                   Repli("Ä",21)+"¿"  Color C_INTENSO

  Return

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure FoundCnt()
    Local nArea := Select()

    If lFoundAtam17
       lModifica:= If(!Empty(Emtfid), .T., lModifica)

       fCnttam:= Cnttam; fCnttpo:= Cnttpo; fSernum:= Impser
       fImpnav:= Impnav; fImpfud:= Impfud
       fConlin:= Implin; fImpori:= Impori; fAgecod:= Impage

       If !lModifica
          fConite:= Impite
          fCntfid:= fEmtfid:= Date()
          fCntsit:= "1"
          If !Empty(fAgecod)
             fCntman:= fCntcpa:= "P"
          EndIf
       EndIf

       lConsulta:= If(!Empty(Emtfsd), .T., lConsulta)
    Else
       fSernum:= Sernum; fConite:= Conite
       fEmtfid:= fCntfid:= Date(); fCnttra:= "P"
       fCnttam:= Cnttam; fCnttpo:= Cnttpo
       fCntsit:= "1"

       DbSelect(M_SERVICIOS, 1)
       DbSeek(fSernum)
       fImpnav:= Sernav; fImpfud:= Serfud

       DbSelect(M_CON_VACIOS, 1)
       DbSeek(fSernum+fConite)
       fConlin:= Conlin; fImpori:= Puecod

       Select(nArea)
       lConsulta:= If(!Empty(Cntfsd), .T., lConsulta)
    EndIf

    If lModifica
       @06,06 Say "Ú"+Repli("Ä",18)+" Modificaci¢n de CNT - Vacios "+;
                      Repli("Ä",19)+"¿"  Color C_INTENSO
    EndIf
    If lConsulta
       @06,06 Say "Ú"+Repli("Ä",20)+" Consulta de CNT - Vacios "+;
                      Repli("Ä",21)+"¿"  Color C_INTENSO
    EndIf

    If lFoundAtam17
       If lModifica
          DbSelect(M_CNT_VACIOS, 2)
          DbGoTop()
          DbSeek("1"+fCntnum)
          fCntint:= Cntint
          zCntrep:= fCntrep:= Cntrep
          zCntlvs:= fCntlvs:= Cntlvs
          zCntlvq:= fCntlvq:= Cntlvq
          zCntrtc:= fCntrtc:= Cntrtc
          fCntrep:= If(fCntrep $ "PC", "S", "N")
          fCntlvs:= If(fCntlvs $ "PC", "S", "N")
          fCntlvq:= If(fCntlvq $ "PC", "S", "N")
          fCntrtc:= If(fCntrtc $ "PC", "S", "N")
          fCntobs:= Cntobs
          If Recordlock()
             Select(nArea)
             GroupGets1(.T.)
             DbUnLock()
          EndIf
       Else
          GroupGets1(.T.)
       EndIf
    Else
       GroupGets1(.T.)
    EndIf

    Select(nArea)
    DbUnlockAll()
  Return

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure GroupGets1(lClearGets)
    @09,22 Get fCnttam In Cnttam Show 12
    @09,50 Get fCnttpo In Cntclb Show 12
    @11,22 Get fSernum In Sernum View Sernum + ' ' + ;
         Daritem(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') + ;
         ' V: ' + Servje + ' ' + Dtoc(Serflg) Ret Sernum Alias ;
         M_SERVICIOS Valid SeekService(@fSernum)
    @12,22 Get fImpnav In Sernav Show 12 When Viewnav(fSernum)
    @12,56 Get fImpfud When Empty(fSernum)
    @13,22 Get fConlin In Conlin Show 12
    @13,56 Get fImpori In Puecod Show 9
    @14,22 Get fAgecod In Agecod Show 16
    If lClearGets
       Clear Gets
       GroupGets2(lClearGets)
    Else
       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC .And. !lClearGets
          GroupGets2(lClearGets)
       EndIf
    EndIf
  Return

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure SeekService(fSernum)
    Local lCheck := TRUE
    If !Empty( fSernum )
       fSernum := PadL(Val(fSernum),6,"0")
       If !(M_SERVICIOS)->(DbSeek(fSernum))
          lCheck := FALSE
       Else
          fImpnav:= (M_SERVICIOS)->Sernav
          fImpfud:= (M_SERVICIOS)->Serfud
       EndIf
    Else
       lCheck := FALSE
    EndIf
  Return(lCheck)

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure Viewnav(fSernum)
    Local lWhen:= .F.
    @12,26 Say Daritem(TAB_GENERAL,1,"03"+fImpnav,"Left(Grlids,12)")
  Return(lWhen)

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure GroupGets2(lClearGets)
    Local Getlist := {}
    If lClearGets
       If !lFoundAtam17
           @14,22 Get fAgecod In Agecod Show 16
       EndIf
    EndIf
    @16,22 Get fCntint Pict "@K 99999999" Valid !Empty(fCntint) .And. Numformat(@fCntint)
    @16,56 Get fCntrep In Cntrep Show 2 When zCntrep != "C"
    @17,22 Get fCntlvs In Cntlvs Show 2 When zCntlvs != "C"
    @17,56 Get fCntlvq In Cntlvq Show 2 When zCntlvq != "C"
    @18,22 Get fCntrtc In Cntrtc Show 2 When zCntrtc != "C"
    @19,22 Get fCntobs Pict "@!"
    If lConsulta
       Clear Gets
       @0,85 Get cGet
       Read
    Else
       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC .And. !lConsulta
          fCntlvs:= If(fCntlvs == "S", "P", " ")
          fCntlvq:= If(fCntlvq == "S", "P", " ")
          fCntrtc:= If(fCntrtc == "S", "P", " ")
          fCntrep:= If(fCntrep == "S", "P", " ")
          ReplAtam17(lClearGets)
       EndIf
    EndIf
  Return

*------------------------------------------------------------------------*
*-                                                                      -*
*------------------------------------------------------------------------*
  Procedure ReplAtam17(lClearGets)
    If lClearGets
       If lFoundAtam17
          If Recordlock() .And. !lModifica
             Repl Emtfid With fEmtfid
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnLock()
          EndIf

          If !lModifica
             DbSelect(M_CNT_VACIOS,1)
             If EndSeek(fSernum+fConite)
                fCntite:= Padl(Val(Cntite)+1,3," ")
             Else
                fCntite:= "  1"
             EndIf
          Else
             DbSelect(M_CNT_VACIOS)
          EndIf

          If(!lModifica, RecordAdd(), )
          If !lModifica
             Repl Sernum With fSernum, Conite With fConite
             Repl Cntite With fCntite, Cntnum With fCntnum
             Repl Cnttam With fCnttam, Cnttpo With fCnttpo
             Repl Conlin With fConlin, Agecod With fAgecod
             Repl Cntfid With fCntfid, Cntman With fCntman
             Repl Cntcpl With fCntcpl, Cntcpa With fCntcpa
             Repl Cntsit With fCntsit, Imgflg With Flag(Imgflg)
          EndIf
          Repl Cntint With fCntint, Cntobs With fCntobs
          Repl Cntlvs With If(zCntlvs != "C", fCntlvs, zCntlvs)
          Repl Cntlvq With If(zCntlvq != "C", fCntlvq, zCntlvq)
          Repl Cntrtc With If(zCntrtc != "C", fCntrtc, zCntrtc)
          Repl Cntrep With If(zCntrep != "C", fCntrep, zCntrep)
          Repl Imgflg With Flag(Imgflg,.F.)
          DbCommit(); DbUnlock()
       Else
          If Recordlock()
             Repl Agecod With fAgecod
             Repl Cntfid With fCntfid, Cnttra With fCnttra
             Repl Cntint With fCntint, Cntobs With fCntobs
             Repl Cntlvs With fCntlvs, Cntlvq With fCntlvq
             Repl Cntrtc With fCntrtc, Cntrep With fCntrep
             Repl Cntsit With fCntsit, Cntcpl With fCntcpl
             Repl Imgflg With Flag(Imgflg,.F.)
             DbCommit(); DbUnlock()
          EndIf

          DbSelect(H_CONTENEDOR)
          If RecordAdd()
             Repl Cntnum With fCntnum, Cnttam With fCnttam
             Repl Cnttpo With fCnttpo, Impser With fSernum
             Repl Impite With fConite, Impnav With fImpnav
             Repl Impfud With fImpfud, Implin With fConlin
             Repl Impori With fImpori, Impage With fAgecod
             Repl Emtfid With fEmtfid, Cntsit With fCntsit
             Repl Imgflg With Flag(Imgflg)
             DbCommit(); DbUnlock()
          EndIf
       EndIf
    Else
       DbSelect(M_CNT_VACIOS,1)
       If EndSeek(fSernum+"  Z")
          fCntite:= Padl(Val(Cntite)+1,3," ")
       Else
          fCntite:= "  1"
       EndIf
       If RecordAdd()
          Repl Sernum With fSernum, Conite With "  Z"
          Repl Cntite With fCntite, Cntnum With fCntnum
          Repl Cnttam With fCnttam, Cnttpo With fCnttpo
          Repl Conlin With fConlin, Agecod With fAgecod
          Repl Cntfid With Date() , Cntman With "P"
          Repl Cntcpl With fCntcpl, Cntcpa With "P"
          Repl Cntint With fCntint, Cntobs With fCntobs
          Repl Cntlvs With fCntlvs, Cntlvq With fCntlvq
          Repl Cntrtc With fCntrtc, Cntrep With fCntrep
          Repl Cntsit With "1"    , Imgflg With Flag(Imgflg)
          DbCommit(); DbUnlock()
       EndIf
       DbSelect(H_CONTENEDOR)
       If RecordAdd()
          Repl Cntnum With fCntnum, Cnttam With fCnttam
          Repl Cnttpo With fCnttpo, Impser With fSernum
          Repl Impite With "  Z"  , Impnav With fImpnav
          Repl Impfud With fImpfud, Implin With fConlin
          Repl Impori With fImpori, Emtfid With Date()
          Repl Impage With fAgecod, Cntsit With "1"
          Repl Imgflg With Flag(Imgflg)
          DbCommit(); DbUnlock()
       EndIf
    EndIf
  Return
