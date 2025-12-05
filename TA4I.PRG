*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : TA46                                                      *
* DESCRIPCION : Listados de Facturas Canceladas                           *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 09.10.96 al 09.10.96                                      *
* MODIFICADO  : Carlos Chamochumbi Tejada                                 *
* DURACION    : 07.04.98 al 07.04.98                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure TA46
  Priva lContinue := .T., nCol:= 19, nFil:= 10
  Priva fSernum, fCliente, fFactip, fFecini:= fFecfin:= Date(), Cliente
  Priva aFile := { M_FACTURAS, M_CLIENTES, T_AGENCIAS, TAB_GENERAL, M_SERVICIO, T_CAMBIO }

  fSernum:= Space(6); fCliente:= Space(6)
  fFactip:= " "; Cliente:= "Clicod"

  If !Aopen( aFile )
     Aclose( aFile )  ;  Return
  EndIf

  (M_FACTURAS)->( DbSetFilter( {|| Facsit == ACTIVO } ) )
  Window(nFil,nCol,nFil+07,nCol+41, " Facturas Canceladas ")
  ShowTecla({"Esc "}, {"Salir"})

  While lContinue
    @nFil+02,nCol+02 Say "Servicio   ¯" Get fSernum In Sernum View Sernum + ' ' + ;
                          DARITEM(TAB_GENERAL,1,"03"+Sernav, 'Left(Grlids,20)') + ;
                          ' V: ' + Servje + ' ' + Dtoc(Serflg) Ret Sernum Alias ;
                          M_SERVICIO Valid Empty(fSernum) .Or. CheckCod( @fSernum )
    @nFil+03,nCol+02 Say "Tipo       ¯" Get fFactip In Factip Show 12 Valid FacTipo(fFactip)
    @nFil+04,nCol+02 Say "Cliente    ¯" Get fCliente In &Cliente Show 18;
                                        When Cliente_When(fCliente);
                                        Valid Empty(fCliente).Or.!Empty(fCliente)
    @nFil+05,nCol+02 Say "Del        ¯" Get fFecIni
    @nFil+05,nCol+25 Say "Al ¯" Get fFecFin Valid fFecFin >= fFecIni .And.  ;
                          fFecFin <= Date() .Or. Lastkey() == ARROW_UPP
    SetCursor( ON ); Read; SetCursor(OFF)
    IIf(LastKey()==ESC ,lContinue:= .F.,RepFac())
  End
  Window(); ShowTecla()
  Aclose( aFile )

Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure RepFac
   Local cFileTxt:= FileTmp(), nLin:= 0, nLong:= 232
   Local fFactde:= fFactal:= fFactse:= fFactdc:= 0
   Local fFactce:= fFactig:= fFactsol:= fFacttr:= 0
   Local fFactls:= fFactlq:= fFactrt:= fFactma:= 0
   Local fFactdol:= ffFactdol:= 0
   Local nFiltro:= 0
   Priva nPag:= 1

   DbSelect(M_FACTURAS,3)
   (M_FACTURAS)->(DbSeek(Dtos(fFecIni),.T.))

   Mensaje("Generando Reporte", " Procesando ", C_ACCION)
   Print_On(cFileTxt)
   ?? TypeLet( L_CONDENSADO); CabRep()
   While Facfca <= fFecFin .And. !Eof()
     nFiltro:= Filter_Text(If(!Empty(fFactip),fFactip,))
     If nFiltro>0
        If nFiltro==1
           fAgedes:= Daritem(T_AGENCIAS,1,Agecod,"PadL(Upper(AgeDes),21)")
        ElseIf nFiltro==2
           fAgedes:= Daritem(TAB_GENERAL,1,"02"+Conlin,"PadL(Upper(Grlids),21)")
        ElseIf nFiltro==3
           fAgedes:= Daritem(M_CLIENTES,1,If(Factip $ 'FAG',Clifac,Clicod),"PadL(Upper(Clides),21)")
        EndIf
        nTcavve:= DARITEM(T_CAMBIO,1,Facfca,'Tcavve')
        fFactdol:= FacTot / nTcavve
        ? ' '+Facnum+' '+FacTip+' '+Dtoc(Facfca)+' '+fAgedes+' '+ ;
          Sernum+' '+Conite+'  '+Volnum+'  '+Tran(Factde,'9,999,999.99')+' '+;
          Tran(Factal,'9,999,999.99')+' '+Tran(Factpd,'999.99')+'    '+;
          Tran(Factdc,'99,999.99')+' '+Tran(Facttr,'9,999,999.99')+'  '+Tran(Factce,'9,999,999.99')+' '+;
          Tran(Factse,'9,999,999.99')+' '+Tran(Factls,'99,999.99')+' '+;
          Tran(Factlq,'99,999.99')+' '+Tran(Factrt,'99,999.99')+' '+;
          Tran(Factma,'99,999.99')+' '+Tran(Factig,'9,999,999.99')+' '+;
          Tran(Factot,'99,999,999.99')+' '+Tran(fFactdol,'99,999,999.99')
          nLin += 1
          fFactde += Factde ; fFactal += Factal ; fFactce += Factce
          fFactse += Factse ; fFactls += Factls ; fFactlq += Factlq
          fFactrt += Factrt ; fFactma += Factma ; fFactig += Factig
          fFacttr += Facttr ; fFactdc += Factdc
          fFactsol += Factot ; ffFactdol += fFactdol
     EndIf
     If nLin > 48
        ? Repl('-', nLong)
        ? PadC("***** Continua *****",nLong)
        ? ; Eject; nPag++; nLin:= 0;  CabRep()
     EndIf
     DbSkip()
   End
   ? Repl('-', nLong)
   ? Space(65)+Tran(fFactde,'9,999,999.99')+' '+Tran(fFactal,'9,999,999.99');
     +'        '+Tran(fFactdc,'9,999,999.99')+' '+Tran(fFacttr,'9,999,999.99')+'  '+;
     Tran(fFactce,'9,999,999.99')+' '+Tran(fFactse,'9,999,999.99')+' '+;
     Tran(fFactls,'99,999.99')+' '+Tran(Factlq,'99,999.99')+' '+;
     Tran(Factrt,'99,999.99')+' '+Tran(Factma,'99,999.99')+' '+;
     Tran(fFactig,'9,999,999.99')+' '+Tran(fFactsol,'99,999,999.99')+' '+;
     Tran(ffFactdol,'99,999,999.99')
   ? Repl('-', nLong)
   ? PadC("***** Fin del Reporte ****", nLong)
   ?? TypeLet(L_CONDENSADO, .F.)
   Eject
   Print_Off(); Mensaje()
   ViewFile(cFileTxt,245,05,01,22,78)
   Ferase(cFileTxt)
 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CheckCod(fSernum)
   Local lCheck:= .T.
   If !Empty(fSernum)
      fSernum:= PadL(Val(fSernum),6,"0")
      If !Existe(M_SERVICIO,1,fSernum)
         lCheck:= .F.
      EndIf
   EndIf
 Return(lCheck)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure CabRep
   Local cAgencia:= Space(43), cHead:= Space(103)+;
   If( !Empty(fSernum),"FACTURAS CANCELADAS - SERVICIO &fSernum "+Space(75),Space(9)+"FACTURAS CANCELADAS"+Space(85) )
   fRange:= '   '+"Del "+ShortDate(fFecini)+" Al "+ShortDate(fFecfin)+'  '
   ? "ALMUSA - TERMINAL DE ALMACENAMIENTO"+Space(181)+"PAGINA: "+PadL(nPag,8)
   ? cHead+"FECHA : "+Dtoc(Date())
   ? cAgencia+Space(63)+fRange+Space(79)+"HORA  : "+Time()
   ? "+--------+-+--------+---------------------+------+----+---------+------------+------------+------+------------+------------+-------------+------------+---------+---------+---------+---------+------------+-------------+-------------+"
   ? "|Factura |T| Fecha  |       Cliente       | Serv |Item| Volante |  Descarga  | Almacenaje | Dcto | Tot.Dcto.  |  Tracci¢n  | Cons.Elect. | Ord.Trab   |Lav.Sim. |Lav.Qui. |Trincaje |Manipuleo|   I.G.V.   |  Total S/.  |  Total US$  |"
   ? "+--------+-+--------+---------------------+------+----+---------+------------+------------+------+------------+------------+-------------+------------+---------+---------+---------+---------+------------+-------------+-------------+"
 Return

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure Factipo(fFactip)
   Cliente:= If(fFactip == "C","Clicod",If(fFactip == "G","Agecod","Conlin"))
   fCliente:= Space(If(fFactip == "C",6,If(fFactip == "G",4,3)))
 Return(.T.)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure Cliente_When(fCliente)
   Local nRow:= Row(), nCol:= Col(), nLen:= Len(fCliente)
   @nRow+1,nCol+nLen Say Space(If(Str(nLen,1) $ '34',22,20))
   SetPos(nRow,nCol)
 Return(.T.)

*--------------------------------------------------------------------------*
*                                                                          *
*                                                                          *
*--------------------------------------------------------------------------*
 Procedure Filter_Text(fFactip)
   Local nFiltro, cFiltro, lFiltro1, lFiltro2, lFiltro3

   nFiltro:= 0
   cFiltro:= "Facfca<= fFecfin"+If(!Empty(fSernum),".And. fSernum == Sernum","")

   lFiltro1:= cFiltro+".And.Factip $ 'FAG'.And.Empty(Clifac)"+If(!Empty(fCliente),".And.fCliente==Agecod","")+;
              ".Or."+cFiltro+".And.Factip=='O'.And.!Empty(Agecod)"+;
               If(!Empty(fCliente),".And.fCliente==Agecod","")

   lFiltro2:= cFiltro+".And.Factip=='L'"+If(!Empty(fCliente),".And.fCliente==Conlin","")+;
              ".Or."+cFiltro+".And.Factip=='O'.And.!Empty(Conlin)"+;
               If(!Empty(fCliente),".And.fCliente==Conlin","")

   lFiltro3:= cFiltro+".And.Factip $ 'FAG'.And.!Empty(Clifac)"+If(!Empty(fCliente),".And.fCliente==Clifac","")+;
              ".Or."+cFiltro+".And.Factip=='O'.And.!Empty(Clicod)"+;
               If(!Empty(fCliente),".And.fCliente==Clicod","")

   If fFactip != NIL
      If fFactip=="G"
         nFiltro:= If(&lFiltro1,1,nFiltro)
      ElseIf fFactip=="L"
         nFiltro:= If(&lFiltro2,2,nFiltro)
      ElseIf fFactip=="C"
         nFiltro:= If(&lFiltro3,3,nFiltro)
      EndIf
   Else
      nFiltro:= If(&lFiltro1,1,If(&lFiltro2,2,If(&lFiltro3,3,nFiltro)))
   EndIf

 Return(nFiltro)
