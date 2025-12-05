*----------------------------------------------------------------------------*
* SISTEMA     ╞ Terminal de Almacenamiento                                   *
* UBICACION   ╞ Servicios                                                    *
* PROGRAMA    ╞ TA1A                                                         *
* DESCRIPCION ╞ Servicios Extraordinarios                                    *
* AUTOR(ES)   ╞ Alfredo Cordova Arandia                                      *
* DURACION    ╞ Del 14.08.97 al 14.08.97                                     *
* MODIFICADO  ╞ Carlos Chamochumbi Tejada                                    *
*----------------------------------------------------------------------------*
* AUTOR       | FECHA                  | DESCRIPCION DE LA MODIFICACION      *
*----------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta1A
   Priva lSeguir := TRUE, fVolnum, fVolite, fVolfre, fHorain, fHorafi, fAvitrf, cFiletmp, fTrfcod
   Priva fConhjo, fAgecod, fAviimp, fNavdes, fAgedes, fSernum, fSerflg, fAvinum
   Priva H_INI, H_FIN

   Priva aFiles := { T_TARIFA_SERV, TAB_GENERAL, M_SERVICIO  , M_CONOCIMIENTO,;
                     M_TRATOS     , M_RETIROS  , M_ORDEN_TRAB, T_AGENCIAS    , M_AVISOS,;
                     T2_TARIFAS   , M_VOLANTES , T_TARIFAS   , M_FACTURAS    , M_CLIENTES, T_DOCUMENTOS }

   Priva aView  := { "Avinum +'   '+ DarItem(T_AGENCIAS, 1, Agecod, 'Agedes') +" +;
                     "'   '+ Tran(Aviimp, '99,999,999.99') + ' '" }

   Priva aDbf   := { {"Agecod", "C", 4, 0}, {"Retfre", "D", 8, 0},;
                     {"Rethsa", "C", 4, 0}, {"Retnum", "C", 8, 0},;
                     {"Pernum", "C", 8, 0}, {"Clicod", "C", 6, 0},;
                     {"Volnum", "C", 8, 0}, {"Volite", "C", 3, 0},;
                     {"Trfcod", "C", 2, 0}, {"Volfre", "D", 8, 0}}

   cFiletmp := Left(FileTmp("DBF"), 8)
   DbCreate(cFiletmp, aDbf)
   If !Aopen(aFiles) .Or. !NetUse(cFiletmp,, FALSE)
      AClose(aFiles) ; Return
   EndIf
   H_INI := DarItem(TAB_GENERAL, 1, "SEINI", "AllTrim(Grlids)")
   H_FIN := DarItem(TAB_GENERAL, 1, "SEFIN", "AllTrim(Grlids)")

   Mensaje("Espere un momento por favor", " Procesando ", C_Accion)
   (cFiletmp)->( DbCreateIndex(cFiletmp, "Agecod+Dtos(Retfre)+Rethsa",;
                 {|| Agecod+Dtos(Retfre)+Rethsa } ))
   ProcesaAvisos()
   Mensaje()

   DbSelect(M_AVISOS, 2)
   ShowTecla({"Esc"}, {"Salir"})
   Window(7,9,20,70, " Avisos de Cobranza Generados ")
   @8,10 Say " Nro Aviso        Agencia de Aduana         Importe US$ "
   @9,09 Say "ц" + Repl("д", 60) + "╢" Color C_Intenso
   cKeyFill:= Chr(0)
   bFiltro := { || cKeyFill == Aviprn }
   bFunct  := {|x, y| CtrTa1A(x, y)}
   ShowTecla({"Esc", "F7"}, {"Salir ", "Imprimir"})
   Browsing(10,10,19,69, aView,,bFunct,"","", cKeyFill, bFiltro)
   Window()  ;  ShowTecla()
   (cFiletmp)->( DbCloseArea() )   ;   Ferase( cFiletmp+".DBF" )
   Aclose(aFiles)                  ;   Ferase( cFiletmp+".NTX" )

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function CtrTa1A(nModo, oObj)
    Local nKey := Lastkey(), nResult := 1, fAvinum, aAvisos

    If nModo == 0
       //
    ElseIf nKey == F7
       If Empty(Avinum)
          ShowTecla({"Esc"}, {"Salir"})
          Window(12,25,16,55, " Imprimir Aviso ")
          @14,27 Say "Numero ╞" Get fAvinum In Avinum ;
                 Valid PadNumero(@fAvinum, 8) .And. Existe(M_AVISOS, 1,fAvinum )
          SetCursor(ON)
          Read
          SetCuRsor(OFF)
          Window() ; ShowTecla()
          If Lastkey() != ESC
             PrnAviso(fAvinum,.T.)
             DbSelect( M_AVISOS, 2)
          EndIf
       Else
          DbSeek(cKeyFill)  ;  aAvisos := {}
          While cKeyFill == Aviprn .And. !Eof()
             PrnAviso(Avinum, .F.)
             AAdd(aAvisos, Avinum) ; DbSkip()
          Enddo
          For I:=1 To Len(aAvisos)
             If DbSeek(cKeyFill + aAvisos[I]) .And. RecordLock()
                Repl Aviprn With Chr(Asc(Aviprn)+1), Imgflg With Flag(Imgflg,.F.)
                DbCommit() ; DbUnlock()
             EndIf
          Next
       EndIf
       DbSeek(cKeyFill)  ;  nResult := 2
    ElseIf nKey == ESC
       nResult := 0
    EndIf

Return( nResult )

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProcesaAvisos()
    Local cPendientes := "P", fOrdsrv := "B", fTrfs_B, aRetiros

    *------------------------- Cargar Pendientes ------------------------*
    DbSelect(M_RETIROS, 5)
    DbSeek( cPendientes )
    While cPendientes == Retfhr .And. !Eof()
       fPernum := Pernum  ;  fRetnum := Retnum
       fRetfre := Retfre  ;  fRethsa := Rethsa
       fAgecod := DarItem(M_FACTURAS, 4, fPernum, "Agecod")
       fClicod := (M_FACTURAS)->Clicod
       fVolnum := (M_FACTURAS)->Volnum
       fVolite := (M_FACTURAS)->Volite
       fSerNum := (M_FACTURAS)->SerNum
       fConIte := (M_FACTURAS)->ConIte
       fVolfre := DarItem(M_VOLANTES, 1, fVolnum, "Volfre")
       fTrfcod := Daritem(M_CONOCIMIENTO,1,fSerNum+fConIte,'Trfcod')
       Select(cFiletmp)
       DbAppend()
       Repl Agecod With fAgecod, Retfre With fRetfre, Pernum With fPernum
       Repl Rethsa With frethsa, Retnum With fRetnum, Clicod With fClicod
       Repl Volnum With fVolnum, Volite With fVolite, Trfcod With fTrfcod
       Repl Volfre With fVolfre
       Select(M_RETIROS)
       DbSkip()
    Enddo

    *------------------------- Generar Servicios ------------------------*
    Select(cFiletmp)
    DbGotop()
    While !Eof()
       fAgecod := Agecod
       cTarifas:= If(Volfre >= fNET,T2_TARIFAS,T_TARIFAS)
       fTrfs_B := DarItem(cTarifas, 1, Trfcod, 'Trfs_B')
       nTrfSex := DarItem(T_TARIFA_SERV, 1, fOrdsrv+fTrfs_B, 'Tseimp')
       If Str(nTrfSex,4,2) = "0.00"
          DbSkip() ; Loop
       EndIf

       While fAgecod == Agecod .And. !Eof()
          fRetfre := Retfre
          While fAgecod+Dtos(fRetfre) == Agecod+Dtos(Retfre) .And. !Eof()
             aRetiros := {}
             If Rethsa < H_INI
                While fAgecod+Dtos(fRetfre)== Agecod+Dtos(Retfre) .And.;
                   Rethsa < H_INI .And. !Eof()
                   AAdd(aRetiros, Retnum)  ;  DbSkip()
                Enddo
                DbSkip(-1)  ;  fRethsa := Rethsa
                nHoras := Val(Left(fRethsa,2))+ If(Val(Subs(fRethsa,3))>0,1,0)
             Else
                While fAgecod+Dtos(fRetfre)== Agecod+Dtos(Retfre) .And. !Eof()
                   AAdd(aRetiros, Retnum)  ;  DbSkip()
                Enddo
                DbSkip(-1)  ;  fRethsa := Rethsa
                nHoras := Val(Left(fRethsa,2))-17 + If(Val(Subs(fRethsa,3))>0,1,0)
             EndIf
             fPernum := Pernum  ;  fVolnum := Volnum  ;  fVolite := Volite
             fAviimp := Round(nTrfSex*nHoras,2)       //  nTrfSex

             Select(M_AVISOS)
             If Val(fAvinum:= GenCodigo("A",TRUE)) > 0 .And.;
                Val(fOrdnum:= GenCodigo("6",TRUE)) > 0 .And.;
                (M_ORDEN_TRAB)->( RecordAdd() )        .And.;
                RecordAdd()

                Repl Avinum With fAvinum, Avifre With Date()
                Repl Agecod With fAgecod, Volnum With fVolnum
                Repl Volite With fVolite, Avitrf With nTrfSex
                Repl Aviimp With fAviimp, Aviprn With Chr(0)
                Repl Imgflg With Flag(Imgflg)
                DbCommit() ; DbUnlock()

                Select(M_ORDEN_TRAB)
                Repl Ordnum With fOrdnum, Volnum With fVolnum
                Repl Volite With fVolite, Ordfre With Date()
                Repl Agecod With fAgecod, Ordsrv With fOrdsrv
                Repl Ordimp With fAviimp, Ordsit With "P"
                Repl Ordprn With Chr(0) , Imgflg With Flag(Imgflg)
                DbCommit() ; DbUnlock()

                DbSelect(M_RETIROS, 1)
                For I:=1 To Len(aRetiros)
                   fRetnum := aRetiros[I]
                   If DbSeek( fRetnum ) .And. RecordLock()
                      Repl Retfhr With " ", Imgflg With Flag(Imgflg,.F.)
                      DbCommit() ; DbUnlock()
                   EndIf
                Next
             EndIf

             Select(cFiletmp)
             DbSkip()
          Enddo
       Enddo
    Enddo

Return

*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure PrnAviso( Avinum1, lBuscar )
   Local cFileTxt, nArea := Select()

   If lBuscar
      DbSelect( M_AVISOS, 1)
      DbSeek( Avinum1 )
   EndIf

   fAvinum := Avinum  ;  fVolnum := Volnum  ;  fVolite := Volite
   fAgecod := Agecod  ;  fAviimp := Aviimp  ;  fAvitrf := Avitrf
   fAgedes := DarItem(T_AGENCIAS,1,fAgecod, 'Agedes')

   fSernum := DarItem(M_TRATOS,3, fVolnum, 'Sernum')
   fConite := (M_TRATOS)->Conite

   Select(M_SERVICIO)
   DbSeek( fSernum )
   fSerflg := Serflg
   fNavdes := DarItem(TAB_GENERAL,1, '03'+Sernav, 'Grlids')
   fConhjo := DarItem(M_CONOCIMIENTO,1, fSernum+fConite, 'Conhjo')

   cFileTxt := FileTmp()
   Print_On( cFileTxt )

   ?? Chr(ESC) + Chr(67) + Chr(33)
   ? ; ? ; ? ; ?
   ? '                                                       NUMERO: '+ fAvinum
   ? '                    A V I S O  D E  C O B R A N Z A    FECHA : '+ Dtoc(Date())
   ? '                                                       HORA  : '+ Time()
   ? 'VOLANTE   : ' + fVolnum + If(Empty(fVolite), '', '-'+fVolite)
   ? 'AGENCIA   : ' + fAgedes +Space(13)+                   'CODIGO: '+ fAgecod
   ? 'здддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддд©'
   ? 'Ё VAPOR/NAVE   : '+ fNavdes     +Space(05)+ 'LLEGADA  : '+ Dtoc(fSerflg) +'Ё'
   ? 'Ё CONOCIMIENTO : '+ fConhjo     +Space(10)+ 'SERVICIO : '+ fSernum +'  Ё'
   ? 'цддддддддддбддддддддддддддддддддддддддддддддбдддддддддддддддддддддддддд╢'
   ? 'Ё   TIPO   Ё          DESCRIPCION           Ё        IMPORTE US$       Ё'
   ? 'цддддддддддаддддддддддддддддддддддддддддддддадддддддддддддддддддддддддд╢'
   ? 'Ё     B     SERVICIO EXTRAORDINARIO BALANZA'+ Space(7) + Tran(fAviimp, '9,999,999.99') + Padl('Ё',10)
   ? 'Ё           ( TARIFA US$ ' + Padr(Alltrim(Tran(fAvitrf, '999,999.99')) +' X H. )',17)  + Padl('Ё',30)
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё                                                                      Ё'
   ? 'Ё CANCELAR EN UN PLAZO MAXIMO DE 8 DIAS A PARTIR DE LA FECHA           Ё'
   ? 'Ё IMPORTE NO INCLUYE I.G.V.                                            Ё'
   ? 'юдддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддддды'
   Eject
   ?? Chr(ESC) + "@"
   Print_Off()
   PrintFile(cFileTxt, 1)   ;   Ferase( cFileTxt )  ;  Select( nArea )

Return
