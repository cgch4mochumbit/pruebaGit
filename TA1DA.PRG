*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1D                                                      *
* DESCRIPCION : Adicion a Facturas Contenedores Vacios ( Refrigerados )   *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 23/07/96 al 23/07/96                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure CargaRifers()
    Local nCnt := 0

    DbSelect(M_TARJAS, 5)
    DbSeek( "P" )
    While "P" == Tarfcn .And. !Eof()
        fConlin := DarItem(M_CONOCIMIENTO,1, Sernum+Conite, 'Conlin')
        If fConlin == fAgelin
           xCntfia := DarItem(M_INGRESOS,1, Tarnum, 'Ingfre')
           fCntnum := DarItem(M_CONTENEDOR,1, Sernum+Conite+Contrt+Merite, 'Cntnum')
           fCnttam := (M_CONTENEDOR)->Cnttam
           fCnttpo := (M_CONTENEDOR)->Cnttpo
           fCnttdf := (M_CONTENEDOR)->Cntdfl
           If fCnttdf > 0
              nInd    := If(fCnttam == '20',1,2)
              xSernum := Sernum    ;  fCntrtc := "X"
              fConite := Conite    ;  fCntite := Merite
              aTcntf[7,nInd] += 1  ;  fCntcrr := Padl(++nCnt,3)

              Select( cFiletmp )
              DbAppend()
              Repl Cntcrr With fCntcrr, Cnttam With fCnttam, Cnttpo With fCnttpo
              Repl Cntnum With fCntnum, Sernum With xSernum, Conite With fConite
              Repl Cntite With fCntite, Cnttdf With fCnttdf, Cntrtc With fCntrtc
              nC20 += If(fCnttam == '20', 1,0)
              nC40 += If(fCnttam == '40', 1,0)
           EndIf
        EndIf
        Select(M_TARJAS)
        DbSkip()
    Enddo

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure SaveFRiffer()
    Local xSernum, fConite, fCntite

    DbSelect(M_TARJAS, 1 )
    Select(M_FACTURAS)
    If (D_CNT_FACTURA)->( FileLock() ) .And.;
       (M_TARJAS     )->( FileLock() ) .And. RecordAdd()

       fFacnum := GenCodigo("4", TRUE)
       Repl Facnum With fFacnum, Facfre With fFacfre, Factip With fFactip
       Repl Factde With fFactde, Facttr With fFacttr, Factal With fFactal
       Repl Factma With fFactma, Factls With fFactls, Factlq With fFactlq
       Repl Factce With fFactce, Factig With fFactig, Factot With fFactot
       Repl Sernum With fSernum, Factbf With fFactbf, Agecod With fAgecod
       Repl Conlin With fConlin, Facrfl With fFacrfl, Facffa With fFacfua
       Repl Factrt With fFactrt, Clifac With fClifac, Facsit With ACTIVO
       Repl Facprn With Chr(0) , Imgflg With Flag(Imgflg)

       Select( cFiletmp )
       DbGotop()    ;   nSec := 1
       While !Eof()
          xSernum := Sernum  ;  fConite := Conite  ;  fCntite := Cntite
          fFacclb := "CTN"   ;  fCntfua := Cntfua  ;  fOldfua := Oldfua
          fCnttra := If(Empty(Cnttra), '', 'C')
          fCntman := If(Empty(Cntman), '', 'C')
          fCntlvs := If(Empty(Cntlvs), '', 'C')
          fCntlvq := If(Empty(Cntlvq), '', 'C')
          fCntrtc := If(Empty(Cntrtc), '', 'C')    ;  fFaccbf := 1
          fFacite := Padl(nSec++,3)                ;  fCnttdf := Cnttdf

          Select( D_CNT_FACTURA )
          DbAppend()
          Repl Facnum With fFacnum, Facite With fFacite
          Repl Faccbf With fFaccbf, Facclb With fFacclb
          Repl Sernum With xSernum, Merite With fConite
          Repl Tarite With fCntite, Cntfua With fOldfua
          Repl Cnttra With fCnttra, Cntman With fCntman
          Repl Cntlvs With fCntlvs, Cntlvq With fCntlvq
          Repl Cnttdf With fCnttdf, Cntrtc With fCntrtc
          Repl Imgflg With Flag(Imgflg)

          Select( M_TARJAS )
          If DbSeek(xSernum+fConite+'FCL'+fCntite)
             Repl Tarfcn With If(Empty(fCntrtc), Tarfcn, fCntrtc)
             Repl Imgflg With Flag(Imgflg,.F.)
          EndIf
          Select( cFiletmp )
          DbSkip()
       Enddo
    EndIf
    DbUnlockAll()  ;  DbCommitAll()

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure DelFRiffer()

    DbSelect(M_TARJAS, 1)
    Select(M_FACTURAS)
    If RecordLock() .And. (D_CNT_FACTURA)->( FileLock() ) .And.;
                          (M_TARJAS     )->( FileLock() )

       Repl Facsit With INACTIVO, Imgflg With Flag(Imgflg,.F.)

       Select( cFiletmp )
       DbGotop()
       While !Eof()
          xSernum := Sernum  ;  fConite := Conite  ;  fCntite := Cntite
          fCntrtc := If(Empty(Cntrtc), '', 'P')
          Select( M_TARJAS )
          If DbSeek(xSernum+fConite+'FCL'+fCntite)
             Repl Tarfcn With If(Empty(fCntrtc), Tarfcn, fCntrtc)
             Repl Imgflg With Flag(Imgflg,.F.)
          EndIf
          Select( cFiletmp )
          DbSkip()
       Enddo
       DbUnlockAll()  ;  DbCommitAll()
    EndIf

Return

