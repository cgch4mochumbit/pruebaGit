*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : AL42                                                      *
* DESCRIPCION : Listado de Contenedores x Servicio                        *
* AUTOR(ES)   : Alfredo Cordova Arandia                                   *
* DURACION    : 27.11.96 al 27.11.96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
* DURACION    : 16.07.10 al 16.07.10                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
Procedure Ta4B
   Priva lSeguir:= TRUE, fSernum, fContrt, fReptpo, fSendto:= "2"
   Priva aFiles := { M_SERVICIOS, M_CONOCIMIENTO, M_CONTENEDOR, TAB_GENERAL }

   If !Aopen(aFiles)
      Aclose(aFiles)  ;  Return
   EndIf

   ShowTecla({"Esc"}, {"Salir"})
   Window(10,16,15,64, " Listado de Contenedores x Servicio ")
   While lSeguir
      @12,18 Say "Enviar a         ¯" Get fSendto In Sendto Show 20
      @13,18 Say "Nro. de Servicio ¯" Get fSernum In Sernum  View Sernum +' '+;
              DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
              ' V: '+ Servje +' '+ Dtoc(Serflg)  Ret Sernum  ;
              Alias M_SERVICIOS  Valid PadNumero(@fSernum, 6) .And. Existe(M_SERVICIO, 1,fSernum )
      SetCursor( ON )
      Read
      SetCursor( OFF)
      If Lastkey() <> ESC
         PrnTa4B()
      Else
         lSeguir := FALSE
      EndIf
   Enddo
   Window()  ;  ShowTecla()
   Aclose(aFiles)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure PrnTa4B()
    Local cFileTxt := FileTmp(), nCnt := 0
    Priva nPag:= 1, nLine:= 0, nTpeso := 0, nLon:= 100

    Mensaje("Generando Reporte", " Procesando ", C_Accion)

    Select( M_SERVICIOS )
    DbSeek( fSernum )
    fSernav := Sernav; fServje := Servje; fSerflg := Serflg; fSerori:= Serori; fSernma:= Sernma
    fNave   := DarItem(TAB_GENERAL,1,'03'+fSernav,'Grlids')
    fOrides := StrTran(DarItem(TAB_GENERAL,1,"70"+fSerori,"Grlids"),";","-")
    cChr    := If(fSendto == "2"," ",";")

    DbSelect( M_CONTENEDOR, 5)
    DbSeek( fSernum )
    Print_On( cFileTxt )
    If fSendto == "2"
       ?? TypeLet(L_12_CPP)
    EndIf
    CabRep4B()
    While fSernum == Sernum .And. !Eof()
        fCntnum := If(!Empty(Cntnur),Cntnur,Cntnum)
        fCnttam := Cnttam; fCntclb := Cntclb; fCnttpo := Cnttpo
        fCntscn := Cntscn; fCnttma := Cnttma
        fCntsll := If(!Empty(Cntsll_2),Cntsll_2,Cntsll)
        fConite := Conite   ;  fContrt := Contrt
        fCntcne := If(Cntclb == "RF ",Cntcne, " ")
        fConcon := DarItem(M_CONOCIMIENTO, 1, fSernum+fConite, 'Concon')
        fContpo := (M_CONOCIMIENTO)->Contpo
        fCntimo := If(!Empty(Cntimo),"S"," ")

        If fSendto == "1"
           fContpo := fContpo+"-"+DarItem(TAB_GENERAL,1,"62"+fContpo,"allTrim(Upper(Grlids))")
           fCnttpo := DarItem(TAB_GENERAL,1,"06"+fCnttpo,"allTrim(Upper(Grlids))")
        EndIf

        nPeso   := 0
        DbEval({|| nPeso += Cntpbm},,{|| fCntnum == Cntnum },,,.T.)
        nAuxPes := Round((nPeso+fCnttma)/1000, 2)

      *-nAuxPes := nRound(Cntpre/1000, 10,2)
      *-?  If(fSendto == "2",' ',"")+Padl(++nCnt,4) +cChr+ fCnttam +cChr+fCnttpo+cChr+fCntclb+cChr+fCntcne+cChr+If(fCntscn=="S","SCANNER",Spac(7))+cChr+
      *-?? fCntnum+If(fSendto == "2"," ","")+cChr+If(fSendto== "2",Left(fCntsll,20),allTrim(fCntsll))+cChr+ If(fSendto == "2",Left(fConcon,21),allTrim(fConcon))+cChr
      *-?? fContrt+cChr+ Tran(nAuxPes, '@R 999.99')+cChr+If(!Empty(fCntimo),"SI","  ")

        ?  If(fSendto == "2",' ',"")+Padl(++nCnt,4)+cChr+If(fSendto == "2",Left(fConcon,21),allTrim(fConcon))+cChr
        ?? fContpo+cChr+fCntnum+If(fSendto == "2"," ","")+cChr+If(fSendto== "2",Left(fCntsll,20),allTrim(fCntsll))+cChr
        ?? fContrt+cChr+Tran(nAuxPes, '@R 999.99')+cChr+fCnttam+cChr+fCnttpo+cChr+fCntclb+cChr+fCntcne+cChr
        ?? If(fSendto == "2"," "+fCntimo+" ",fCntimo)+cChr+If(fCntscn=="S","SCANNER",Spac(7))

        nLine ++    ;   nTpeso += nAuxPes
        If fSendto == "2" .and. nLine > 48
           ? Repl("-",nLon)
           ? Padc("***** Continua *****",nLon)
           Eject  ;  nLine:=0  ;  nPag ++  ;  CabRep4B()
        EndIf

    Enddo
    If fSendto == "2"
       ? Repl('-',nLon)
       ? "T O T A L : " + Space(51) + Tran(nTpeso, "9,999,999.99")
       ? Repl('-',nLon)
       ? Padc("***** Fin del Reporte *****",nLon)
       Eject
       ?? TypeLet(L_12_CPP)
    Else
       ? "TOTAL;;;;;;"+Tran(nTpeso, "9,999,999.99")
    EndIf
    Print_Off()  ;  Mensaje()

    If fSendto == "1"
       CreaXls(PATH_XLS,cFileTxt,nLon+20)
    Else
       ViewFile(cFileTxt,nLon+20,05,01,22,80)
    EndIf
    Ferase(cFileTxt)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure CabRep4B()

   If fSendto == "2"
      ? Padr(Upper(DS_EMPRESA), 40) + Space(43) + "PAGINA : " + Str(nPag,8)
      ? Space(29) + "RELACION DE CONTENEDORES" +Space(30)+ "FECHA  : " + Dtoc(Date())
      ? "SERVICIO: " +fSernum+"   MFTO: "+fSernma
      ?
      ? 'NAVE : ' + fNave +'    '+'VIAJE : '+ fServje +'  '+'ETA: '+ Dtoc(fSerflg)
      ? 'ORIGEN : '+ fOrides
      ? '+----+---------------------+--+------------+--------------------+---+------+--+--+--+--+---+-------+'
      ? '| Nro|    Consignatario    |TD| Contenedor |     Sello(s)       |Trt|Ton.  |Tm|Tp|Cb|CE|IMO| SINI  |'
      ? '|    |                     |  |            |                    |   |Manif.|  |  |  |  |   |       |'
      ? '+----+---------------------+--+------------+--------------------+---+------+--+--+--+--+---+-------+'
   Else
      ? Upper(DS_EMPRESA)
      ? "RELACION DE CONTENEDORES"
      ? "SERVICIO - " + fSernum+"   MFTO: "+fSernma
      ? 'NAVE;'+fNave+';VIAJE;'+fServje+';ETA;'+Dtoc(fSerflg)
      ? 'ORIGEN:;'+fOrides
      ? 'Nro;Consignatario;Tipo Desp;Contenedor;Sello(s);Trato;Ton.Manif;Tam;Tipo Carga;Cb;CE;IMO;SINI'
   EndIf

Return
