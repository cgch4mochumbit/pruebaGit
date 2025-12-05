*-------------------------------------------------------------------------*
* SISTEMA     : Control de Contenedores Vacios.                           *
* UBICACION   : Manifiestos.                                              *
* PROGRAMA    : TA1G                                                      *
* DESCRIPCION : Registro de Lavado de CNT - Vacios.                       *
* AUTOR(ES)   : Carlos Chamochumbi Tejada.                                *
* DURACION    : 13/01/98 al 13/01/98                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
  Procedure Ta1g()
    Local lContinue:= .T.
    Local aFiles:= {TAB_GENERAL,M_CNT_VACIOS}
    Local fCntnum, fCnttam, fCnttpo, fCntflv

    SetKey( F7,{ || Princnt() } )

    If !Aopen(aFiles)
        Aclose(aFiles)
        Return
    EndIf

    DbSelect(M_CNT_VACIOS, 2)
    fCntnum:= Space(11)

    Window(10,18,17,61," Registro de Lavado de CNT - Vacios ")
    Showtecla({"Esc","F7"},{"Salir","CNT Pendientes"})

    @12,20 Say "Contenedor  ¯ "
    @13,20 Say "Tama¤o    ¯ "
    @14,20 Say "Tipo      ¯ "
    @15,20 Say "F. Lavado ¯ "

    While lContinue
       fCntflv:= Date()
       @12,34 Get fCntnum In Cntnum Valid If(DbSeek("1"+fCntnum),.T.,.F.)
       SetCursor(ON); Read; SetCursor(OFF)
       If Lastkey() != ESC
          fCnttam:= Cnttam
          fCnttpo:= Cnttpo
          fCntflv:= If(!Empty(Cntflv),Cntflv,fCntflv)
          @13,34 Say fCnttam Color "N/I"
          @13,37 Say Daritem(TAB_GENERAL,1,"08"+fCnttam,"Left(Grlids,20)")
          @14,34 Say fCnttpo Color "N/I"
          @14,37 Say Daritem(TAB_GENERAL,1,"09"+fCnttpo,"Left(Grlids,12)")
          @15,34 Get fCntflv Valid fCntflv <= Date()
          SetCursor(ON); Read; SetCursor(OFF)
          If Lastkey() != ESC
             If Recordlock()
                Repl Cntflv With fCntflv, Imgflg With Flag(Imgflg,.F.)
                DbCommit(); DbUnlock()
             EndIf
             fCntnum:= Space(11)
          EndIf
          Scroll(13,34,15,58)
       Else
          lContinue:= .F.
       EndIf
    End

    Window(); Showtecla()
    Aclose(aFiles)
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Princnt()
  Local nArea:= Select(), nRecno:= Recno()
  Local cFileTxt:= Filetmp(), nLin:= 0
  Local nCnt:= 1
  Priva nLon:= 35, nPag:= 1

  SetKey( F7,NIL )

  DbSelect(M_CNT_VACIOS, 2)
  DbSeek("1")

  Mensaje("Generando Retiro", " Procesando ", C_ACCION)
  Print_On(cFileTxt)
  HeadCnt()

  While !Eof()
    If Len(Alltrim(Cntlvs+Cntlvq)) > 0 .And. Empty(Cntflv)
       ? ' '+Str(nCnt,4)+' '+Tran(Cntnum,"@R !!!!-9999999")+'  '+Cnttam+;
         '  '+Cnttpo+' '+If(Empty(Cntlvs+Cntlvq),'',If(!Empty(Cntlvs),' X ',Space(5)+'X '))
       nLin += 1; nCnt += 1
       If nLin > 48
          ? Repl('-', nLon)
          ? PadC("***** Continua *****",nLon)
          ?? ; Eject; nPag++; nLin := 0
          HeadCnt()
       EndIf
    EndIf
    DbSkip()
  End
  ? Repl('-', nLon)
  ? PadC("***** Fin de Reporte *****",nLon)
  Eject
  Print_Off()
  Mensaje()
  Viewfile(cFileTxt,85,05,01,22,78)
  Ferase(cFileTxt)
  DbGoTo(nRecno)
  Keyb Chr(19)
  SetKey( F7,{ || Princnt() } )
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure HeadCnt()
  ?'ALMUSA - TERMINAL'+Space(12)+'PG: '+Str(nPag,2)
  ?
  ? PadC("CNT's PENDIENTES DE LAVADO",nLon)
  ?'+----+------------+---+---+---+---+'
  ?'|Item| Contenedor |Tam|Tip|L.S|L.Q|'
  ?'+----+------------+---+---+---+---+'
Return
