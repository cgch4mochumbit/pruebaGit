*--------------------------------------------------------------------------*
*-                                                                        -*
*-                                                                        -*
*-                                                                        -*
*--------------------------------------------------------------------------*
#Include "Inkey.ch"

Procedure Ta51
    Si2("01")
Return

Procedure Ta52
 *-Priva cCodUsr := CD_USUARIO

 *-SetKey(K_F10, {|| __Keyboard( Chr(K_ESC) ) })
 *-Keyboard Chr(K_CTRL_PGDN)
 *-CrtBrowse(06,14,21,65,CD_EMPRESA+"tat15")
 *-SetKey(K_F10, NIL)
   Si2("02")

Return

Procedure Ta53
    Si2("03")
Return

*-Procedure Ta54
*-   Local nNum:= 0
*-   Priva cCodUsr := CD_USUARIO
*-
*-   SetKey(K_F10, {|| __Keyboard( Chr(K_ESC) ) })
*-   Keyboard Chr(K_CTRL_PGDN)
*-   CrtBrowse(06,14,21,65,T_CAMBIO,,"PrnAtat08")
*-*  CrtBrowse(06,14,21,65,CD_EMPRESA+"tat08",,"PrnAtat08")
*-   SetKey(K_F10, NIL)
*-
*-   If !NetUse(M_FACTURAS)
*-      Return
*-   EndIf
*-   DbSelect(M_FACTURAS,9)
*-   DbSeek(Spac( 8)+"1T")
*-   DbEval({|| nNum++ },,{|| Facnfa+Facsit+Factip == Spac( 8)+"1T" },,,.F.)
*-   If nNum > 0
*-      Multibox(" Hay "+Ltrim(Str(nNum,3))+" Factura(s) tipo 'T' x Agrupar"," Aviso ",,C_TABLA)
*-   EndIf
*-   (M_FACTURAS)->(DbCloseArea())
*-
*-Return

Procedure Ta57
    Si2("07")
Return

Procedure Ta59
    Si2("15")
Return

Procedure Ta5A
    Si2("25")
Return

*--------------------------------------------------------------------------*
*-                                                                        -*
*-                                                                        -*
*-                                                                        -*
*--------------------------------------------------------------------------*
Procedure PrnAtat08()
*-  Local nReg:= Recno(), nOrd:= IndexOrd(), cFileTmp, nPag:= 1, nLine:= 0
*-  Priva fFechIni:=Ctod(""), fFechFin:= Date()
*-
*-  ShowTecla({"Esc"}, {"Salir"})
*-  Window(11,24,15,55, " Impresi¢n ")
*-  @13,26 Say "Del  ¯" Get fFechIni
*-  @13,42 Say "Al"     Get fFechFin Valid fFechFin >= fFechIni .Or.;
*-                                         Lastkey() == 5
*-  SetCursor(1)
*-  Read
*-  SetCursor(0)
*-  Window() ; ShowTecla()
*-
*-  If Lastkey() != K_ESC
*-     Mensaje("Un Momento, Generando Documento"," Proceso ",C_ACCION)
*-     cFileTxt := FileTmp()
*-     Print_On( cFileTxt )
*-
*-     CabAopt21( nPag )
*-     DbSeek(fFechIni, .T.)
*-     While fFechIni <= fFechFin .And. !Eof()
*-         ? Space(4)+ Dtoc(Tcafrg) +Space(7)+ Tran(Tcavco, '999.999') +;
*-           Space(7)+ Tran(Tcavve, '999.999')
*-         nLine ++
*-         If nLine > 49
*-            ? Repl("-", 46)
*-            ? Padc("***** Continua *****",46)  ;  Eject  ; nLine:=0 ; nPag++
*-            CabAopt21( nPag )
*-         EndIf
*-         DbSkip()
*-     Enddo
*-     ? Repl("-", 46)
*-     ? Padc("***** Fin del Reporte *****",46)  ;  Eject
*-     Print_Off()          ;  Mensaje()
*-     PrintFile(cFileTxt, 1)
*-     Ferase(cFileTxt)
*-  EndIf
*-  DbSetOrder(nOrd)  ;  DBGoto(nReg)

Return

*--------------------------------------------------------------------------*
*-                                                                        -*
*-                                                                        -*
*-                                                                        -*
*--------------------------------------------------------------------------*
*-Procedure CabAopt21( nPag )

*-  ? Padr(DS_EMPRESA,26) + Space(7)+ "Pagina ¯ " + Padl(nPag,4)
*-  ?
*-  ? '              TIPOS DE CAMBIO                 '
*-  ? Padc('DEL '+ShortDate(fFechIni) +' AL '+ ShortDate(fFechFin), 46)
*-  ?
*-  ? '+--------------+--------------+--------------+'
*-  ? '|    FECHA     |    COMPRA    |    VENTA     |'
*-  ? '+--------------+--------------+--------------+'
*-  *      99/99/99       999.999       999.999

*-Return
