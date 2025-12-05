*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1E                                                      *
* DESCRIPCION : Retiro de CNT - Vacios                                    *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 06/10/97 al 06/10/97                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*

#Define SEPARADO "00000000"
#Include "Atlantis.ch"
Procedure Ta1e
  Local lContinua:= .T.
  Priva nRetnum, cRetcar, nRettc2, nRettc4
  Priva cRetsit, fCntfsd, fEmtfsd
  Priva cFile:= Filetmp("DBF"), lFound, lSave
  Priva cNtx:= Left(cFile,8)+".NTX"
  Priva aCnts:= {}, lMenu:= .T., nI:= 1

  Priva aFiles:= { TAB_GENERAL , T_DOCUMENTOS, M_RET_VACIOS,;
                   M_CNT_VACIOS, H_CONTENEDOR }

  Priva aStruc:= {{"TCNTNUM", "C", 11, 0},{"TCNTTAM", "C", 2, 0},;
                  {"TCNTTPO", "C",  2, 0}}

  DbCreate(cFile, aStruc)

  If !Aopen( aFiles ) .Or. !NetUse(Left(cFile,8),,.F.)
     Aclose( aFiles )  ;  Return
  EndIf

  Window(06,15,21,64," Retiro de Contenedores Vacios ")
  Showtecla({"Esc"},{"Salir"})

  @08,17 Say "Retiro  ¯"
  @09,17 Say "Cliente ¯"
  @10,17 Say "Cnt.'20 ¯"+Space(10)+"Cnt.'40 ¯"
  @12,15 Say "Ã"+Repl("Ä",17)+" Contenedores "+Repl("Ä",17)+"´" Color C_INTENSO

  Window(13,17,20,62,,,.F.)
  @14,20 Say "Contenedor    Tam.   Tipo" Color C_INTENSO

  While lContinua
    nRetnum:= Space(08)   ; cRetcar:= Space(30)
    nRettc2:= nRettc4:= 0 ; fCntfsd:= fEmtfsd:= Ctod("")
    lSave:= lFound:= .F.  ; cRetsit:= " "; aCnts:= {}

    @08,28 Get nRetnum In Retcnt Valid CheckNum(@nRetnum)
    @09,28 Get cRetcar Pict "@!" Valid !Empty(cRetcar)
    @10,28 Say Str(nRettc2,3) Color C_INTENSO
    @10,47 Say Str(nRettc4,3) Color C_INTENSO
    SetCursor(ON); Read; SetCursor(OFF)
    If Lastkey() != ESC
       Retdetalle()
    Else
       lContinua:= .F.
    EndIf
  End

  Window(); Window(); Showtecla()
  Aclose(aFiles); (cFile)->(DbCloseArea())
  Ferase(cFile)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CheckNum(nRetnum)
  Local lReturn:= .T.
  If Empty(nRetnum)
     nRetnum:= GenCodigo("B",.F.)
  Else
     nRetnum:= PadL(Val(nRetnum),8,"0")
     If !(M_RET_VACIOS)->(DbSeek(nRetnum))
        Error("N£mero de Retiro No Existe")
        nRetnum:= Space(08)
        lReturn:= .F.
     Else
        cRetcar:= (M_RET_VACIOS)->Retcar
        nRettc2:= (M_RET_VACIOS)->Rettc2
        nRettc4:= (M_RET_VACIOS)->Rettc4
        lFound:= .T.
        Keyb Chr(18)
     EndIf
  EndIf
Return(lReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure RetDetalle()
  Local aCampos:= {}
  Local aTeclas:= {"Esc","Ins","Del","F2"}
  Local aFuncti:= {"Salir","Agregar","Borrar","Grabar"}

  If lFound
     DbSelect(M_RET_VACIOS)
     DbSeek(nRetnum)
     If Retsit $ " I"
        If !Recordlock()
           Return
        EndIf
        CargaDetalle()
        aTeclas:= {"Esc","Del","F7"}
        aFuncti:= {"Salir","Anular Retiro","Imprimir"}
     Else
        Error("N£mero de Retiro Anulado")
        Return
     EndIf
  Else
     Mensaje("Espere un momento por favor", "Procesando", C_ACCION)
     CargaCNT()
     Mensaje()
  EndIf
  Showtecla(aTeclas,aFuncti)
  DbSelect(Left(cFile,8))
  DbGoTop()
  Keyb Chr(19)
  aCampos:= {"Tran(TCntnum,'@R !!!!-9999999')+'    '+TCnttam+'     '+TCnttpo+Space(22)"}
  DbEdit(15,19,19,60,aCampos,"CtrTa1e",,"","",,"")
  Scroll(15,19,19,60)
  If lFound
     DbSelect(M_RET_VACIOS)
     DbUnlock()
  End
  (cFile)->(__DbZap())
  Showtecla()
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure Ctrta1e(nMod, nCam)
  Local nKey := LastKey(), nReturn := 1
  Local cMensaje:= "Salir de Retiro Nro "+nRetnum
  Local aOpciones:= {" No "," Si "}

  If Str(nMod,1) $ "12" ; Tone(300,1)
  ElseIf Chr(nKey) $ Chr(19)+Chr(5)+Chr(14)+Chr(31)+Chr(30)+Chr(18)+Chr(3)
    @10,28 Say Str(nRettc2,3) Color C_INTENSO
    @10,47 Say Str(nRettc4,3) Color C_INTENSO
  ElseIf nKey == INSERT
    If !lFound .And. !lSave
       If AddContainer()
          Keyb Chr(30)
          nReturn:= 2
       EndIf
    EndIf
  ElseIf nKey == DEL .And. !Empty(TCntnum)
    If !lFound .And. !lSave
       If DelContainer()
          nReturn:= 2
       EndIf
    Else
       Mensaje("Anulando Retiro", "Procesando", C_ACCION)
       If AnularRetiro()
          nReturn:= 0
       EndIf
       Mensaje()
    EndIf
  ElseIf nKey == F2 .And. !Empty(TCntnum)
    If !lFound .And. !lSave
       If GrabarRetiro()
          nReturn:= 2
       EndIf
    EndIf
  ElseIf nKey == F7 .And. !Empty(TCntnum)
    If lFound .Or. lSave
       PrintRetiro()
    EndIf
  ElseIf nKey == ESC
    If Multibox(cMensaje," Confirme ",aOpciones, C_TABLA) == 2
       If !lFound .And. !lSave
          Restaura()
       EndIf
       nReturn := 0
    EndIf
    Keyb Chr(19)
  Endif
Return(nReturn)

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure Restaura()
  Local nArea:= Select()
  Local cCntnum:= ""

  DbSelect(Left(cFile,8))
  DbGoTop()
  While !Eof()
    cCntnum:= TCntnum
    DbSelect(M_CNT_VACIOS, 2)
    DbSeek("1"+cCntnum)
    If Recordlock()
       Repl Retnum With ""
       Repl Imgflg With Flag(Imgflg,.F.)
       DbUnlock(); DbCommit()
    EndIf
    Select(Left(cFile,8))
    DbSkip()
  End
  Select(nArea)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CargaDetalle()
  Local nArea:= Select()
  DbSelect(M_CNT_VACIOS, 5)
  DbSeek(nRetnum)
  While nRetnum == Retnum .And. !Eof()
    (cFile)->(DbAppend())
    Repl (left(cFile,8))->TCntnum With Cntnum
    Repl (left(cFile,8))->TCnttam With Cnttam
    Repl (left(cFile,8))->TCnttpo With Cnttpo
    DbSkip()
  End
  Select(nArea)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure CargaCNT()
  Local nArea:= Select()

  DbSelect(M_CNT_VACIOS, 2)
  DbSeek("1")

  While Cntsit == "1" .And. !Eof()
    If Empty(Retnum)
       AAdd(aCnts,Cntnum+"  "+Cnttam+"  "+Cnttpo)
    EndIf
    DbSkip()
  End
  Select(nArea)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure GrabarRetiro()
  Local nArea:= Select()
  Local cMensaje:= "Grabar Informaci¢n de Retiro Nro "+nRetnum
  Local aOpciones:= {" Si "," No "}
  Local cCntnum

  If Multibox(cMensaje," Confirme ",aOpciones, C_TABLA) == 1
     Mensaje("Grabando Informaci¢n", "Procesando", C_ACCION)
     DbGoTop()
     DbSelect(M_RET_VACIOS, 1)
     DbSeek(nRetnum)
     If If(!lFound, RecordAdd(), Recordlock()) .And.;
           (M_CNT_VACIOS)->(Filelock()) .And. (H_CONTENEDOR)->(Filelock())
        If !lFound
           nRetnum:= GenCodigo("B",.T.)
           Repl Retnum With nRetnum
           Repl Imgflg With Flag(Imgflg)
        EndIf
        Repl Retcar With cRetcar, Rettc2 With nRettc2
        Repl Rettc4 With nRettc4, Retsit With cRetsit
        Repl Imgflg With Flag(Imgflg,.F.)

        DbSelect(M_CNT_VACIOS, 2)
        While !(cFile)->(Eof())
          cCntnum:= (Left(cFile,8))->TCntnum
          DbSeek("1"+cCntnum)
          If Retnum == SEPARADO
             Repl Retnum With nRetnum
             Repl Cntfsd With Date()
             Repl Cntsit With "0"
             Repl Imgflg With Flag(Imgflg,.F.)
             DbSelect(H_CONTENEDOR, 2)
             DbSeek("1"+cCntnum)
             Repl Emtfsd With Date()
             Repl Cntsit With "0"
             Repl Imgflg With Flag(Imgflg,.F.)
             Select(M_CNT_VACIOS)
          EndIf
         (cFile)->(DbSkip())
        End
        DbCommitAll(); DbUnlockAll()
        (cFile)->(DbGoTop())
        Showtecla()
        Showtecla({"Esc","Del","F7"},{"Salir","Anular Retiro","Imprimir"})
        lSave:= .T.
     EndIf
     Mensaje()
  EndIf
  Select(nArea)
Return(lSave)

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure AddContainer()
  Local nArea:= Select()
  Local lAniadir:= .F.
  Local cCntnum, cCnttam, cCnttpo

  DbSelect(M_CNT_VACIOS, 2)
  lMenu:= .T.; nI:= 1
  Asort(aCnts)
  If Len(aCnts) > 0
     Window(06,53,17,75," Tabla",C_TABLA)
     Setcolor(C_TABLA)
     While lMenu
       Achoice(07,54,16,74,aCnts,,"MenuKey",nI)
     End
     Window()
     Setcolor(C_NORMAL)
     If LastKey() == ENTER
        cCntnum:= SubStr(aCnts[nI],01,11)
        cCnttam:= SubStr(aCnts[nI],14,02)
        cCnttpo:= SubStr(aCnts[nI],18,02)
        If DbSeek("1"+cCntnum) .And. Empty(Retnum)
           If Recordlock()
              Repl Retnum With SEPARADO
              Repl Imgflg With Flag(Imgflg,.F.)
              DbCommit(); DbUnlock()
           EndIf
           If(cCnttam == "20", nRettc2 += 1, nRettc4 += 1)
           lAniadir:= .T.
           Adel(aCnts,nI)
        Else
           Error("Contenedor pertenece al Retiro Nro "+Retnum)
        EndIf
     EndIf

     Select(nArea)
     If lAniadir
        DbAppend()
        Repl TCntnum With cCntnum, TCnttam With cCnttam
        Repl TCnttpo With cCnttpo
        DbCommit()
     EndIf
  Else
     Error("No Hay Elementos a elegir")
     Select(nArea)
  EndIf
  Keyb Chr(19)
Return(lAniadir)

*----------------------------------------------------------------------------*
*-                                                                          -*
*----------------------------------------------------------------------------*
Function MenuKey( nModo, nPos, nPos2 )
   Local nKey:= Lastkey(), nResult:= 2
   Local nNewpos:= 0, cValor:= ""
   If nModo == 1                         //*------->  TOP
      Tone(300,1)
      nI:= 1
      nResult:= 0
   ElseIf nModo == 2                     //*------->  BOT
      Tone(300,1)
      nI:= Len(aCnts)
      nResult:= 0
   Else
      If nKey == ENTER
         nResult:= 0; lMenu:= .F.; nPos1:= nI:= nPos
      ElseIf Chr(nKey) > Chr(31)
         Keyb Chr(nKey)
         cValor:= Buscar(aCnts, 20, 17, 54)
         nNewpos:= ASCAN(aCnts,{ |cPar| cPar = cValor})
         If nNewPos > 0
            nI:= nNewpos
         Else
            Tone(300,2)
         EndIf
         nResult:= 0
      ElseIf nKey == ESC
         lMenu:= .F.; nResult:= 0
      EndIf
   EndIf
Return(nResult)

*----------------------------------------------------------------------------*
*-                                                                          -*
*----------------------------------------------------------------------------*
Function Buscar(aArray, nAncho, nFil , nCol )
  Local GetList:= {}, nSpace:= nAncho
  Local nGet:= Space(nSpace)
  Local nFil1:= nFil, nCol1:= (nCol+nAncho)+1
  Local nI:= 0, cPicture:= "@!"

  Window(nFil1,nCol-1,nFil1+2,nCol1,,C_TABLA)
  @nFil1,nCol-1 Say "Ã" Color C_TABLA
  @nFil1,nCol1  Say "´" Color C_TABLA
  @nFil1+1,nCol Get nGet Pict cPicture
  SetCursor(ON); Read; SetCursor(OFF)
  If LastKey() == ESC
     nGet:= Space(nSpace)
  EndIf
  Window()
Return(AllTrim(nGet))

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure DelContainer()
  Local nArea:= Select(), lDelete:= .T.
  Local cCntnum, cCnttam, nRecno:= 0, nPos:= 0

  cCntnum:= TCntnum
  cCnttam:= TCnttam

  DbDelete(); DbSkip()
  nRecno:= Recno()
  DbGoTo(nRecno)

  DbSelect(M_CNT_VACIOS, 2)
  DbSeek("1"+cCntnum)
  If Recordlock()
     Repl Retnum With ""
     Repl Imgflg With Flag(Imgflg,.F.)
     DbUnlock(); DbCommit()
  EndIf
  nPos:= Ascan(aCnts,NIL)
  aCnts[nPos]:= Cntnum+"  "+Cnttam+"  "+Cnttpo
  If(cCnttam == "20", nRettc2 -= 1, nRettc4 -= 1)

  Select(nArea)
  Keyb Chr(19)
Return(lDelete)

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure AnularRetiro()
  Local nArea:= Select(), lAnular:= .F.
  Local nAlt:= 0, cCntnum

  nAlt:= Multibox("Anular Retiro Nro "+nRetnum," Confirme ",;
                    {" Si "," No "},C_Tabla)

  If nAlt == 1
     If (M_CNT_VACIOS)->(Filelock()) .And. (H_CONTENEDOR)->(Filelock())
        DbGoTop()
        While !Eof()
           cCntnum:= TCntnum

           DbSelect(H_CONTENEDOR, 2)
           DbSeek("0"+cCntnum)
           Repl Emtfsd With fEmtfsd
           Repl Cntsit With "1"
           Repl Imgflg With Flag(Imgflg,.F.)

           DbSelect(M_CNT_VACIOS, 2)
           DbSeek("0"+cCntnum)
           Repl Retnum With ""
           Repl Cntfsd With fCntfsd
           Repl Cntsit With "1"
           Repl Imgflg With Flag(Imgflg,.F.)

           Select(nArea)
           DbSkip()
        End
        DbCommit(); DbUnlockAll()

        DbSelect(M_RET_VACIOS, 1)
        DbSeek(nRetnum)
        If Recordlock()
           Repl Retsit With "A"
           Repl Imgflg With Flag(Imgflg,.F.)
           DbCommit(); DbUnlock()
        EndIf

        lAnular:= .T.
     EndIf
  EndIf
  Select(nArea)
Return(lAnular)

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure PrintRetiro()
  Local nArea:= Select(), nRecno:= Recno()
  Local cFileTxt:= Filetmp(), nLin:= 0
  Local cCntnum1:= cCnttam1:= cCnttpo1:= "", n1:= -1
  Local cCntnum2:= cCnttam2:= cCnttpo2:= "", n2:= 0

  DbSelect(M_RET_VACIOS, 1)
  DbSeek(nRetnum)
  If Retsit != "I"
     If Recordlock()
        Repl Retsit With "I", Imgflg With Flag(Imgflg,.F.)
        DbUnlock(); DbCommit()
     EndIf
  EndIf

  Mensaje("Generando Retiro", "Procesando", C_ACCION)
  Select(nArea)
  DbGoTop()
  Print_On(cFileTxt)
  ?? Chr(ESC)+Chr(67)+Chr(33)
  Cab_Retiro()

  While !Eof()
    If Empty(cCntnum1+cCnttam1+cCnttpo1)
       cCntnum1:= TCntnum; cCnttam1:= TCnttam; cCnttpo1:= TCnttpo
       n1 += 2
    ElseIf Empty(cCntnum2+cCnttam2+cCnttpo2)
       cCntnum2:= TCntnum; cCnttam2:= TCnttam; cCnttpo2:= TCnttpo
       n2 += 2
    EndIf

    If !Empty(cCntnum2+cCnttam2+cCnttpo2)
       ? "|"+"  "+Str(n1,3)+".- "+If(!Empty(cCntnum1), Tran(cCntnum1,"@R !!!!-9999999"), Space(11))+;
         "  "+cCnttam1+"  "+cCnttpo1+Space(6)+"|"+"  "+Str(n2,3)+".- "+;
         If(!Empty(cCntnum2), Tran(cCntnum2,"@R !!!!-9999999"), Space(11))+;
         "  "+cCnttam2+"  "+cCnttpo2+Space(6)+"|"
       nLin += 1
       If nLin > 15
          ? "+"+Repl("-",34)+"+"+Repl("-",34)+"+"
          Eject; nLin:= 0; Cab_Retiro(.T.)
       EndIf
       cCntnum1:= cCnttam1:= cCnttpo1:= ""
       cCntnum2:= cCnttam2:= cCnttpo2:= ""
    EndIf

    DbSkip()
  End

  If !Empty(cCntnum1+cCnttam1+cCnttpo1)
     ? "|"+"  "+Str(n1,3)+".- "+Tran(cCntnum1,"@R !!!!-9999999")+"  "+cCnttam1+;
       "  "+cCnttpo1+Space(6)+"|"+Space(34)+"|"
     nLin += 1
  EndIf

  While nLin < 15
     ? "|"+Space(34)+"|"+Space(34)+"|"
     nLin += 1
  End

  ? "+"+Repl("-",34)+"+"+Repl("-",34)+"+"
  Eject
  ?? Chr(ESC)+"@"
  Print_Off()
  Mensaje()
  Viewfile(cFileTxt,85,05,01,22,78)
  Ferase(cFileTxt)
  DbGoTo(nRecno)
  Keyb Chr(19)
Return

*---------------------------------------------------------------------------*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure Cab_Retiro(lAdicional)
  lAdicional:= If(lAdicional == NIL, .F., lAdicional)
  ?;?;?;?
  ? Space(55)+"RETIRO: "+nRetnum
  ? Space(21)+"RETIRO DE CONTENEDORES VACIOS"+Space(5)+"FECHA : "+Dtoc(Date())
  ? Space(29)+If(lAdicional, "< ADICIONAL >", Space(13))+Space(13)+"HORA  : "+Time()
  ? "CLIENTE : "+cRetcar
  ? "+"+Repl("-",69)+"+"
  ? "|"+"CONTENEDORES :"+Space(55)+"|"
  ? "+"+Repl("-",34)+"+"+Repl("-",34)+"+"
Return
