*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento                                *
* UBICACION   : Manifiestos                                               *
* PROGRAMA    : TA1m                                                      *
* DESCRIPCION :                                                           *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 11.09.08 al 11.09.08                                      *
*-------------------------------------------------------------------------*
*   AUTOR  |   FECHA   |           DESCRIPCION DE LA MODIFICACION         *
*-------------------------------------------------------------------------*
#Include "Atlantis.ch"
#Define  CR_LF      Chr(13)+Chr(10)
Procedure Ta1m
   Local lContinuar:= .T.
   Priva fSernum, fSerflg , fSerfud, fSeradu, fSerama, fSernma, fTsccod, fConite, fTarnai, fTarmai
   Priva aID, aAI, aEnviar, xEnvfec, xEnvglo, xOrdnum
   Priva xIngtpb, xCntsll, xCntsit, xCntset, xCntnur, xCntest, xContpc, xConenv
   Priva xCntide, xCntpre, xCntpla, xCntinf, xIngpla, xIngbre, xIngdni
   Priva xConinf, xContpc, xConenv, xConcra, xConsit, xConhjo, xConfud_2, xCntsit_2, xIngtpb_2
   Priva xContbm, xContpm, xSerprd, xConmanif, xConsit_2
   Priva xConfud, xItesec, xItenum, xItetpr, xItetbr, xIteest, xItenur, xItecnt
   Priva xActnum, xActdes, xActinv, lReNumera
   Priva cFileBL:= Filetmp(), cFileEQP:= Filetmp(), cFileXml:= Filetmp('xml')

   Priva aFiles := { M_SERVICIOS , M_CONOCIMIENTO, M_TRATOS, M_MERCADERIA,;
                     M_CONTENEDOR, M_VEHICULOS, T_DOCUMENTOS,M_TARJAS, M_INGRESOS,;
                     TAB_GENERAL , M_VOLANTES , T_XML, T_NSIGAD}

   aStr0:={ {"Tscflg", "C", 1,0}, {"Tsccod", "C", 4,0}, {"Sernum", "C", 6,0},;
            {"Conite", "C", 3,0}, {"Ordnum", "C",10,0}, {"Tiknum", "C", 6,0},;
            {"Ordcrr", "C",10,0}, {"Contpc", "C", 2,0}, {"Conhjo", "C",25,0},;
            {"Concra", "C", 3,0}, {"Consit", "C", 1,0}, {"Conenv", "C", 2,0},;
            {"Confud", "C",19,0}, {"Contbr", "N",10,0}, {"Contpr", "N",15,3},;
            {"Contbm", "N",10,0}, {"Contpm", "N",15,3},;
            {"Acttpo", "C", 3,0}, {"Actnum", "C",15,0}, {"Actdes", "C",90,0}}

   aStr1:={ {"Tsccod", "C", 4,0}, {"Sernum", "C", 6,0},;
            {"Conite", "C", 3,0}, {"Contpc", "C", 2,0}, {"Itenum", "C", 4,0},;
            {"Iteest", "C", 3,0}, {"Itenur", "C",11,0}, {"Itetbr", "N", 7,0},;
            {"Itetpr", "N",12,3}}

   aStr2:={ {"Tsccod", "C", 4,0}, {"Contpc", "C", 2,0}, {"Sernum", "C", 6,0},;
            {"Conite", "C", 3,0}, {"Cntnur", "C",11,0}, {"Cntest", "C", 3,0},;
            {"Cntsit", "C", 1,0}, {"Cntsll", "C",30,0}, {"Cntset", "C", 6,0},;
            {"Ingtpb", "N",12,3}, {"Ingpla", "C", 8,3}, {"Ingbre", "C",10,0},;
            {"Ingdni", "C", 8,0}}

   Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)

   cFtmp0 := FileTmp("DBF")   ;  cFiletmp0:= Left(cFtmp0, 8)
   cFtmp1 := FileTmp("DBF")   ;  cFiletmp1:= Left(cFtmp1, 8)
   cFtmp2 := FileTmp("DBF")   ;  cFiletmp2:= Left(cFtmp2, 8)
   DbCreate(cFiletmp0, aStr0)
   DbCreate(cFiletmp1, aStr1) ;  DbCreate(cFiletmp2, aStr2)

   If !Aopen( aFiles ) .Or. !NetUse(cFiletmp0,,.F.) .Or.;
      !NetUse(cFiletmp1,,.F.) .Or. !NetUse(cFiletmp2,,.F.)
      Aclose( aFiles )  ;  Return
   EndIf

   Select(cFiletmp0)
   DbCreateIndex(cFiletmp01:= Left(Filetmp('ntx'),8),"Tsccod+Sernum+Conite",{|| Tsccod+Sernum+Conite })
   DbClearIndex()
   DbSetIndex(cFiletmp01)

   Select(cFiletmp1)
   DbCreateIndex(cFiletmp11:= Left(Filetmp('ntx'),8),"Tsccod+Sernum+Conite+Contpc",{|| Tsccod+Sernum+Conite+Contpc })
   DbClearIndex()
   DbSetIndex(cFiletmp11)

   Select(cFiletmp2)
   DbCreateIndex(cFiletmp21:= Left(Filetmp('ntx'),8),"Tsccod+Sernum+Conite+Contpc+Cntnur",{|| Tsccod+Sernum+Conite+Contpc+Cntnur })
   DbClearIndex()
   DbSetIndex(cFiletmp21)

   Mensaje()

   ShowTecla({"Esc"}, {"Salir"})
   Window(04,01,22,78, " Envios a NSIGAD ",,FALSE)
   @05, 03 Say "Servicio    ¯"
   @06, 03 Say "Aduana      ¯"
   @07, 03 Say "Llegada     ¯"
   @08, 03 Say "Fin Descarg ¯" + Space(36) + "Manifiesto   ¯"
   @09, 01 Say "Ã"+Padc(" Transacciones ",76,"Ä")+"´" Color C_Intenso
   @10, 02 To 21, 77 Color C_Intenso

   While lContinuar
      fSernum := Space(6)
      @06,17 Clear To 08,50
      @05,67 Clear To 08,77
      @11,04 Clear To 20,75
      @05,17 Get fSernum In Sernum View Sernum +' '+;
             DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
             ' V: '+ Servje +' '+ Dtoc(Serflg);
             Ret Sernum Alias M_SERVICIOS ;
             Valid ChkServicio( @fSernum )
      SetCursor(ON); Read; SetCursor( OFF)
      If Lastkey() <> ESC

         uFile1:= FCreate(cFileEQP,0); FClose(uFile1)
         uFile1:= FCreate(cFileBL,0) ; FClose(uFile1)

         @05, 17 Say fSernum Color C_Intenso
         (cFiletmp0)->( __DbZap() )
         (cFiletmp1)->( __DbZap() )
         (cFiletmp2)->( __DbZap() )

         GetTa1m()

         @06, 17 Say fSeradu Color C_INTENSO
         @07, 17 Say fSerflg Color C_INTENSO
         @08, 17 Say fSerfud Color C_INTENSO
         @08, 67 Say Left(fSerama,4)+'-'+fSernma Color C_INTENSO

         aTitu0:= {"S","Tsc","Orden","Ticket","Numeracion","Tc","Conocimiento","Det","Sit","Fecha Operacion","UE","Bul Manif","Bul Recib","Peso Manif","Peso Recib","Acta Inventario","Motivo"}
         aView0:= {"Tscflg","Tsccod","Ordnum","Tiknum","Ordcrr","Contpc","Conhjo","Concra","Consit","Confud","Conenv","Contbm","Contbr","Contpm","Contpr","Actnum","Actdes"}
         bFunct  := { |x, y| CtrTa1m(x, y) }; aEnviar:= {}; fTsccod:= ""

         Select(cFileTmp0)
         DbGotop(); Keyb Chr(19)
         Showtecla({"Esc","Barra","Tab","F2","F3","F7"},{"Salir","Marca","Detalle","Envia","Recibe","Imprime"})
         Browsing(11,04,20,75, aView0,aTitu0, bFunct,""," ",,)
         Showtecla()
      Else
         lContinuar := .F.
      EndIf
   Enddo

   (cFiletmp0)->( DbCloseArea() ); Ferase( cFtmp0 ); Ferase( cFiletmp01+".ntx" )
   (cFiletmp1)->( DbCloseArea() ); Ferase( cFtmp1 ); Ferase( cFiletmp11+".ntx" )
   (cFiletmp2)->( DbCloseArea() ); Ferase( cFtmp2 ); Ferase( cFiletmp21+".ntx" )
   Ferase(cFileBL); Ferase(cFileEQP)
   aclose(aFiles); Window(); ShowTecla()

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure GetTa1m()
   Local aF:= {{"fud","b",-1},{"flg","e",1}}, q:= 0

   aID:= {}; aAI1:= {}; aAI2:= {}; fTarnai:= fTarmai:= ""
   fSernma:= DarItem(M_SERVICIOS,1,fSernum,"Sernma")
   fSeradu:= (M_SERVICIOS)->Seradu
   fSerama:= FmtFecha(Left(fSernma,4),"")
   fSernma:= AllTrim(SubS(fSernma,5))

   DbSelect(M_INGRESOS,10)
   For q:= 1 To Len(aF)
       If(q<2,EndSeek(fSernum),DbSeek(fSernum))
       While fSernum == Sernum .and. &("!"+aF[q][2]+"of()")
          &("fSer"+aF[q][1]):= FmtFecha(Ingfre,Inghin)
          If DarItem(M_CONOCIMIENTO,1,fSernum+Conite,"Contpd") == "D"
             Exit
          EndIf
          DbSkip(aF[q][3])
       End
   Next

   DbSelect(M_CONOCIMIENTO,1)
   DbSeek(fSernum)
   While fSernum == Sernum .and. !eof()
      fConite:= Conite
      If Consit <> "A"
         fTsccod:= If(Empty(Tsccod),"0109",Tsccod)
         fConfud:= ""
         If fTsccod == "0109"
          *-fConfud:= FmtFecha(DarLastItem(M_INGRESOS,11,fSernum+Conite,"Ingfre"),(M_INGRESOS)->Inghin)
            fConfud:= GetConfud(fSernum+fConite)
         ElseIf fTsccod $ "0111.0113"
            fConfud:= FmtFecha(Date(),StrTran(Left(Time(),5),":",""))
         ElseIf fTsccod == "0107"
            fConfud:= FmtFecha(DarLastItem(M_TARJAS,1,fSernum+Conite,"Tarftd"),"")
         EndIf
         fConcra:= Concra
         fConhjo:= Conhjo
         fItetpr:= fItetbr:= 0; fContpc:= fIteest:= ""; fItenum:= 0
         fItetpm:= fItetbm:= 0

         DbSelect(M_TRATOS,1)
         DbSeek(fSernum+fConite)
         While fSernum+fConite == Sernum+Conite .and. !eof()
            If Contrt $ "STO.LCL.VEI"
               fItetpr:= Contpr; fItetpm:= Contpm
               fItetbr:= If(Contrt == "VEI",Contcr,Contbr)
               fItetbm:= If(Contrt == "VEI",Contcn,Contbm)
               fContpc:= If(Contrt == "VEI","07","10")
               fIteest:= "70"; fItenum+= 1; fItenur:= ""

               If Contpi > 0
                  aadd(aAI2,Sernum+Conite+Spac(17)+Str(fItenum,4))
               EndIf
               AddBl(); AddCabe()
            Else
               fContpc:= "09"; nIteI:= 0
               DbSelect(M_CONTENEDOR,1)
               DbSeek(fSernum+fConite)
               While fSernum+fConite == Sernum+Conite .and. !eof()
                  If !Empty(Cntnur)
                     fItetpr:= Cntpre-Cnttre; fItenur:= Cntnur
                     fItetbr:= Cntblt; fIteest:= "70"; fItenum+= 1
                     fItetbm:= fItetpm:= 0

                     If !Empty(DarItem(M_TARJAS,1,Sernum+Conite+Contrt+Cntite,"Tarnai"))
                        aadd(aAI1,Sernum+Conite+Contrt+Cntite+fItenur+Str(++nIteI,4))
                        aadd(aID,Cntnur)
                        fIteest:= "119"
                     EndIf
                     AddBl(); AddCabe()
                  EndIf
                  DbSkip()
               End
               AddCnts(fSernum+fConite)

            EndIf
            Select(M_TRATOS)
            DbSkip()
         End
      EndIf
      Select(M_CONOCIMIENTO)
      DbSkip()
   End

   If Len(aAI2) > 0
      aSort(aAI2); fTsccod:= "0115"
      For q:= 1 To Len(aAI2)
          fSernum:= SubS(aAI2[q],1,6)
          fConite:= SubS(aAI2[q],7,3)
          fIteest:= "119"
          fConhjo:= DarItem(M_CONOCIMIENTO,1,fSernum+fConite,"Conhjo")
          fConcra:= (M_CONOCIMIENTO)->Concra
          fItetpm:= fItetbm:= 0

          fItetpr:= DarItem(M_TARJAS,1,fSernum+fConite,"Tarpei")
          fItetbr:= (M_TARJAS)->Tarbli
          fItenur:= ""; fItenum:= Val(Right(aAI2[q],4))
          fConfud:= FmtFecha((M_TARJAS)->Tarfai,(M_TARJAS)->Tarhai)

          fTarnai:= Left((M_TARJAS)->Tarnai,4)+PadL(Val(SubS((M_TARJAS)->Tarnai,5)),11,"0")
          fTarmai:= (M_TARJAS)->Tarmai

          AddBl(); AddCabe()
      Next
   EndIf

   If Len(aAI1) > 0
      aSort(aAI1); fTsccod:= "0115"; fSernum:= fConite:= ""
      For q:= 1 To Len(aAI1)
          If fSernum+fConite <> Left(aAI1[q],9)
             fSernum:= SubS(aAI1[q],1,6)
             fConite:= SubS(aAI1[q],7,3)
             fIteest:= "119"
             fConhjo:= DarItem(M_CONOCIMIENTO,1,fSernum+fConite,"Conhjo")
             fConcra:= (M_CONOCIMIENTO)->Concra
             aAux:= Split(GetFaiCnt(),";")
             fConfud:= FmtFecha(Stod(aAux[3]),aAux[4])
             fTarnai:= Left(aAux[1],4)+PadL(Val(SubS(aAux[1],5)),11,"0")
             fTarmai:= aAux[2]
          EndIf
          fItetpr:= DarItem(M_TARJAS,1,Left(aAI1[q],15),"Tarpei")
          fItetbr:= (M_TARJAS)->Tarbli
          fItetpm:= fItetbm:= 0
          fItenur:= SubS(aAI1[q],16,11)
          fItenum:= Val(Right(aAI1[q],4))
          AddBl(); AddCabe(); AddCnts("",fSernum+fItenur)
      Next
   EndIf

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AddBl()
   Local nSele:= Sele()

   Select(cFiletmp1)
   If Recordadd()
      Repl Sernum with fSernum, Tsccod with fTsccod
      Repl Contpc with fContpc
      Repl Conite with fConite
      Repl Itenum with Str(fItenum,4)
      Repl Itetpr with fItetpr, Itenur with fItenur
      Repl Itetbr with fItetbr, Iteest with fIteest
      DbCommit()
   EndIf
   Select(nSele)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure FmtFecha(d,t)
   Local f

   If ValType(d) <> "D"
      f:= d+"-01-01"
   Else
      f:= Tran(Dtos(d),"@R 9999-99-99")
   EndIf
   f+= "T"+If(Empty(t),"00:00:00",Tran(t,"@R 99:99")+":00")

Return(f)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure AddCnts(cBuscar,cBusca2)
   Local nSele:= Sele()
   Local nGoto:= (M_CONTENEDOR)->(Recno())
   Local nIndi:= (M_CONTENEDOR)->(IndexOrd())
   Local cCondi:= "Sernum+Conite", nNtx:= 11

   If cBusca2 <> NIL
      cBuscar:= cBusca2
      nNtx   := 6
      cCondi := "Sernum+Cntnur"
   EndIf

   DbSelect(M_INGRESOS,nNtx)
   DbSeek(cBuscar)
   While cBuscar == &cCondi .and. !eof()
      If !Empty(Cntnur) .and. Ingsit <> "A"
         fCntnur:= Cntnur; fIngtpb:= Ingtpb-Ingtar
         fIngpla:= Ingpla; fIngbre:= Ingbre
         DbSelect(cFileTmp2,1)
         If !DbSeek(fTsccod+fSernum+fConite+fContpc+fCntnur) .and. Recordadd()
       *-If Recordadd()
            Repl Sernum With fSernum, Tsccod With fTsccod
            Repl Contpc With fContpc, Conite With fConite
            Repl Cntnur With fCntnur
          *-Repl Ingtpb With fIngtpb
            Repl Cntsit With If(fTsccod == "0113","2","1")
            Repl Cntsll With DarItem(M_CONTENEDOR,5,fSernum+fCntnur,"If(!Empty(Cntsll_2),Cntsll_2,Cntsll)")
            Repl Cntset With Left((M_CONTENEDOR)->Cntslr,6)
            Repl Cntest With If(ascan(aID,fCntnur)>0,"119","70")
            Repl Ingpla With fIngpla, Ingbre With fIngbre
          *-Repl Ingdni With SubS(fIngbre,2)
            DbCommit()
         EndIf
      EndIf
      Select(M_INGRESOS)
      DbSkip()
   End

   DbSelect(M_CONTENEDOR,nIndi)
   DbGoto(nGoto)

   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa1m(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1

   If nModo == 0
      //
   ElseIf nKey == TAB .and. !Empty(Tsccod)
      cBuscar:= Tsccod+Sernum+Conite
      aTitu1:= {"Secu","Est","Contenedor","Bultos","Peso Bruto","Cnt + Carga",;
                "Est","Sit","Placa","Brevete","Precintos","Sit.Prec"}
      aView1:= {"Itenum","Iteest","Itenur","Itetbr",;
                "Itetpr","GetCmp(cBuscar,'Ingtpb')",;
                "GetCmp(cBuscar,'Cntest')",;
                "GetCmp(cBuscar,'Cntsit')","GetCmp(cBuscar,'Ingpla')",;
                "GetCmp(cBuscar,'Ingbre')","GetCmp(cBuscar,'Cntsll')",;
                "GetCmp(cBuscar,'Cntset')"}
      bFunct  := { |x, y| CtrTa1m1(x, y) }
      bFiltro := { || cBuscar == Tsccod+Sernum+Conite }

      cScreen:= SaveScreen(09,01,20,75)
      @09, 01 Say "Ã"+Padc(" Transaccion "+Tsccod+" - "+allTrim(Conhjo)+" - "+Contpc+" ",76,"Ä")+"´" Color C_Intenso
      DbSelect(cFileTmp1,1)
      Keyb Chr(19)
      Showtecla({"Esc"},{"Salir"})
      Browsing(11,04,20,75, aView1,aTitu1, bFunct,""," ",cBuscar,bFiltro)
      Showtecla()
      RestScreen(09,01,20,75,cScreen)
      Select(cFiletmp0)
   ElseIf nKey == BARSPACE .and. !Empty(Tsccod) .and. Empty(Ordcrr)
      lMarca:= .T.
      If Empty(Tscflg)
         If Empty(fTsccod)
            fTsccod:= Tsccod; xOrdnum:= Ordnum
            aadd(aEnviar,Tsccod+Sernum+Conite)
         Else
            If fTsccod <> Tsccod
               Error("No se puede seleccionar transacciones distintas, verifique")
               lMarca:= .F.
            ElseIf xOrdnum <> Ordnum
               Error("No se puede seleccionar ordenes distintas, verifique")
               lMarca:= .F.
            Else
               aadd(aEnviar,Tsccod+Sernum+Conite)
            EndIf
         EndIf
      Else
         aDel(aEnviar,aScan(aEnviar,Tsccod+Sernum+Conite))
         aSize(aEnviar,Len(aEnviar)-1)
         If !(Len(aEnviar) > 0)
            fTsccod:= xOrdnum:= ""
         EndIf
      EndIf

      If lMarca
         Repl Tscflg With If(!Empty(Tscflg),"","*")
         DbCommit()
      EndIf

      Keyb Chr(19); nResult:= 2
   ElseIf nKey == F2 .and. Empty(Ordcrr)
      nSele:= Sele(); nGoto:= Recno()

      If !Empty(Ordnum)
         fTsccod:= Tsccod; xOrdnum:= Ordnum
         DbGotop()
         While !eof()
            If Ordnum == xOrdnum
               aadd(aEnviar,Tsccod+Sernum+Conite)
            EndIf
            DbSkip()
         End

         While (nOp:= Multibox("¨ Que accion desea realizar ?"," Confirme ",{" ReEnviar "," ReNumerar "},C_TABLA)) == 0
         End
         lRenumera:= If(nOp>1,.T.,.F.)
      EndIf

      If !(Len(aEnviar) > 0)
         Error(" No hay BL's seleccionados, verifique")
      Else
         Mensaje("Espere un momento, por favor"," Mensaje ",C_ACCION)
         GenEnvio(); aEnviar:= {}; fTsccod:= xOrdnum:= ""
         Repl all Tscflg with ""
         DbCommit()
         Mensaje()
      EndIf
      Select(nSele); DbGoto(nGoto)

      Keyb Chr(19); nResult:= 2
   ElseIf nKey == F3 .and. !Empty(Tiknum) .and. Empty(Ordcrr)

      If Multibox("¨ Consultar tiket "+Tiknum+ " en Aduanas ?",;
                  " Confirme ",{" No "," Si "},C_TABLA) > 1
         Print_On(PATH_OUT_NPDA+Tiknum+".tik")
         Print_Off()
      EndIf

      Keyb Chr(19)
   ElseIf nKey == F7
      nSele:= Sele(); nGoto:= Recno()

      If !Empty(Ordnum)
         fTsccod:= Tsccod; xOrdnum:= Ordnum
         DbGotop()
         While !eof()
            If Ordnum == xOrdnum
               aadd(aEnviar,Tsccod+Sernum+Conite)
            EndIf
            DbSkip()
         End
      EndIf

      If !(Len(aEnviar) > 0)
         Error(" No hay BL's seleccionados, verifique")
      Else
         Ta1mRpt()
      EndIf
      Select(nSele); DbGoto(nGoto)

      Keyb Chr(19)
   ElseIf nKey == ESC
      nResult:= 0
      Keyb Chr(19)
   EndIf

Return(nResult)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure AddCabe()
   Local nSele:= Sele()

   DbSelect(cFiletmp0,1)
   lFound:= DbSeek(fTsccod+fSernum+fConite)
   If If(lFound,Recordlock(),Recordadd())
      If !lFound
         Repl Tsccod with fTsccod
         Repl Sernum with fSernum, Conite with fConite
         Repl Conhjo with fConhjo, Concra with fConcra
         Repl Conenv with "71"   , Confud with fConfud
         Repl Contpc with fContpc, Consit with If(fTsccod == "0113","2","1")
         Repl Ordnum with DarItem(T_NSIGAD,1,fTsccod+fSernum+fConite,"Ordnum")
         Repl Tiknum with (T_NSIGAD)->Tiknum
         Repl Ordcrr with (T_NSIGAD)->Ordcrr

         If !Empty(fTarnai)
            Repl Acttpo with "35", Actnum with fTarnai
            Repl Actdes with fTarmai
         EndIf

      EndIf
      Repl Contbr with Contbr+fItetbr, Contpr with Contpr+fItetpr
      Repl Contbm with Contbm+fItetbm, Contpm with Contpm+fItetpm
      DbCommit()
   EndIf
   Select(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Function CtrTa1m1(nModo, nPos)
   Local nKey:= Lastkey(), nResult:= 1

   If nModo == 0
      //
   ElseIf nKey == ESC
      nResult:= 0
      Keyb Chr(19)
   EndIf

Return(nResult)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GenEnvio()
   Local cXml1, cXml2, cXml3

   aEnviar:= aSort(aEnviar)
   xEnvfec:= FmtFecha(Date(),StrTran(Left(Time(),5),":",""))
   xEnvglo:= DarItem(TAB_GENERAL,1,"67"+fTsccod,"alltrim(Grlids)")

   If Empty(xOrdnum) .Or. lReNumera
      xOrdnum:= Str(Year(Date()),4)+GenCodigo("X",.T.)
      GrabaOrdnum(); lReNumera:= .F.
   EndIf

   xSerprd:= If(SeEnvia("xSerprd"),ReplXLMTag(Memoread(PATH_TA+"XML\Serprd.txt"))+CR_LF,"")

   cXml1:= ReplXLMTag(Memoread(PATH_TA+"XML\xml_p1.txt"))
   cXml2:= ReplXLMTag(Memoread(PATH_TA+"XML\xml_p2.txt"))
   cXml3:= ReplXLMTag(Memoread(PATH_TA+"XML\xml_p3.txt"))
   If (cFiletmp2)->(RecC()) > 0
      RelCnts()
   EndIf
   RelBls()

   uFile1:= Fcreate(cFileXml,0)
   uFile2:= Fopen(cFileEQP); nSize2:= Fseek(uFile2,0,2); Fseek(uFile2,0,0)
   uFile3:= Fopen(cFileBL) ; nSize3:= Fseek(uFile3,0,2); Fseek(uFile3,0,0)

   nLonline:= 1000; uTmp:= Spac(nLonline); uSizeAct:= 0

   Fwrite(uFile1,cXml1)
   If nSize2 > 0
      FwriteFromFile(uFile1,uFile2,nSize2,1000)
   EndIf

   Fwrite(uFile1,cXml2)
   FwriteFromFile(uFile1,uFile3,nSize3,1000)
   Fwrite(uFile1,cXml3)

   Fclose(uFile1)
   Fclose(uFile2)
   Fclose(uFile3)

   FileCopy(cFileXml,PATH_OUT_NPDA+cFileXml)
   LF_Ferase(PATH_OUT_NPDA+xOrdnum+"_"+fTsccod+".xml")
   LF_Frename(PATH_OUT_NPDA+cFileXml,PATH_OUT_NPDA+xOrdnum+"_"+fTsccod+".xml")

   nH:= LF_Fcreate(PATH_OUT_NPDA+xOrdnum+"_"+fTsccod+".snd")
   fWrite(nH,PATH_OUT_NPDA+xOrdnum+"_"+fTsccod+".xml")
   fClose(nH)

   Multibox("Orden "+PATH_OUT_NPDA+xOrdnum+" generada, para "+;
            "Transaccion "+fTsccod," Aviso ",,C_TABLA)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure RelCnts()
   Local nSele:= Sele()
   Local aCntsll:= {}, aEQP:= Split(Memoread(PATH_TA+"XML\EQP.txt"),";")

   Print_On(cFileEQP)
   ?? aEQP[1]+CR_LF
   For j:= 1 To Len(aEnviar)
       DbSelect(cFiletmp2,1)
       DbSeek(aEnviar[j])
       While aEnviar[j] == Tsccod+Sernum+Conite .and. !eof()
          xCntide:= xCntpre:= xCntpla:= xCntinf:= ""
          xIngtpb:= allTrim(Str(Ingtpb,12,3))
          xCntest:= Cntest; xCntnur:= Cntnur; xCntsit:= Cntsit
          xIngpla:= Ingpla; xIngbre:= Ingbre; xIngdni:= Ingdni
          aCntsll:= Split(Cntsll,"/")

          For i:= 1 To Len(aCntsll)
              xCntset:= SubS(Cntset,i,1)
              xCntset:= If(Empty(xCntset),"1",xCntset)

              If !Empty(xCntpre)
                 xCntpre+= CR_LF
              EndIf
              xCntsll:= allTrim(aCntsll[i])

              xCntpre+= ReplXLMTag(Memoread(PATH_TA+"XML\CNTpre.txt"))
          Next

          If !Empty(xCntpre)
             xCntpre:= xCntpre+CR_LF
          EndIf

          xCntest:= If(SeEnvia("xCntest"),ReplXLMTag(Memoread(PATH_TA+"XML\cntest.txt"))+CR_LF,"")
          xCntsit:= If(SeEnvia("xCntsit"),ReplXLMTag(Memoread(PATH_TA+"XML\cntsit.txt"))+CR_LF,"")
          xCntnur:= CR_LF+ReplXLMTag(Memoread(PATH_TA+"XML\cntnur.txt"))
          xCntpre:= If(SeEnvia("xCntpre"),xCntpre,"")
          xIngdni:= If(SeEnvia("xIngdni"),ReplXLMTag(Memoread(PATH_TA+"XML\ingdni.txt"))+CR_LF,"")
          xCntpla:= If(SeEnvia("xCntsit"),ReplXLMTag(Memoread(PATH_TA+"XML\CNTpla.txt")),"")

        *-xCntinf:= xCntide+xCntpre+xCntpla
          ?? ReplXLMTag(Memoread(PATH_TA+"XML\cntinf.txt"))+CR_LF

          DbSkip()
       End
   Next

   ?? aEQP[2]+CR_LF
   Print_Off()

   Sele(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure ReplXLMTag(cXml)
   Local nSele:= Sele()
   Local cValue:= ""

   DbSelect(T_XML,1)
   DbGoTop()
   While !eof()
      cValue:= allTrim(Xmlval)
      If Xmlcmb <> "T"
         cValue:= &cValue
      EndIf
      cXml:= StrTran(cXml,allTrim(Xmltag),allTrim(cValue))
      DbSkip()
   End

   Sele(nSele)

Return(cXml)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure RelBls()
   Local xBL:= "", nSele:= Sele()
   Local aBL:= Split(Memoread(PATH_TA+"XML\BL.txt"),";")

   Print_On(cFileBL)
   For j:= 1 To Len(aEnviar)
       DbSelect(cFiletmp0,1)
       DbSeek(aEnviar[j])
       While aEnviar[j] == Tsccod+Sernum+Conite .and. !eof()
          xContpc:= Contpc; xConenv:= Conenv
          xConcra:= Concra; xConsit:= Consit; xConhjo:= Conhjo
          xContbm:= allTrim(Str(Contbm,10)); xContpm:= allTrim(Str(Contpm,15,3))
          xConfud:= Confud; xItesec:= ""; xActnum:= Actnum; xActdes:= Actdes

          ?? aBL[1]+CR_LF

          xConcra  := If(SeEnvia("xConcra"),ReplXLMTag(Memoread(PATH_TA+"XML\Concra.txt"))+CR_LF,"")
          xConmanif:= If(SeEnvia("xConmanif"),ReplXLMTag(Memoread(PATH_TA+"XML\Conmanif.txt"))+CR_LF,"")
          xConsit  := If(SeEnvia("xConsit"),ReplXLMTag(Memoread(PATH_TA+"XML\Consit.txt"))+CR_LF,"")
          xActinv  := If(SeEnvia("xActinv"),ReplXLMTag(Memoread(PATH_TA+"XML\Actinv.txt"))+CR_LF,"")
          xConfud  := If(SeEnvia("xConfud"),ReplXLMTag(Memoread(PATH_TA+"XML\Confud.txt"))+CR_LF,"")

          ?? ReplXLMTag(Memoread(PATH_TA+"XML\Coninf.txt"))

          DbSelect(cFiletmp1,1)
          DbSeek(aEnviar[j])
          While aEnviar[j] == Tsccod+Sernum+Conite .and. !eof()
             xItenum:= Itenum; xItetpr:= Str(Itetpr,12,3); xItetbr:= Str(Itetbr,7)
             xIteest:= Iteest; xItenur:= Itenur; xItecnt:= ""

             xItenum:= If(SeEnvia("xItenum"),ReplXLMTag(Memoread(PATH_TA+"XML\Itenum.txt"))+CR_LF,"")
             xItetpr:= If(SeEnvia("xItetpr"),ReplXLMTag(Memoread(PATH_TA+"XML\Itetpr.txt"))+CR_LF,"")
             xItetbr:= If(SeEnvia("xItetbr"),ReplXLMTag(Memoread(PATH_TA+"XML\Itetbr.txt"))+CR_LF,"")
             xIteest:= If(SeEnvia("xIteest"),ReplXLMTag(Memoread(PATH_TA+"XML\Iteest.txt"))+CR_LF,"")
             xItecnt:= If(SeEnvia("xItecnt"),ReplXLMTag(Memoread(PATH_TA+"XML\Itecnt.txt"))+CR_LF,"")

             ?? ReplXLMTag(Memoread(PATH_TA+"XML\Itesec.txt"))+CR_LF
             DbSkip()
          End
          Select(cFiletmp0)
          ?? ReplXLMTag(Memoread(PATH_TA+"XML\Confin.txt"))+CR_LF

          ?? aBL[2]+CR_LF
          DbSkip()
       End
   Next
   Print_Off()

   Sele(nSele)

Return(xBL)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetCmp(cBuscar,cCampo)
Return(DarItem(cFiletmp2,1,cBuscar+Contpc+Itenur,cCampo))

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GrabaOrdnum()
   Local lFound, nSele:= Sele()
   Local nGoto:= (cFiletmp0)->(Recno())

   Select(T_NSIGAD)
   For j:= 1 To Len(aEnviar)
       If If(DbSeek(aEnviar[j]),Recordlock(),Recordadd())
          Repl Tsccod with SubS(aEnviar[j],1,4)
          Repl Sernum with SubS(aEnviar[j],5,6)
          Repl Conite with SubS(aEnviar[j],11,3)
          Repl Concra with DarItem(cFiletmp0,1,aEnviar[j],"Concra")
          Repl Ordnum with xOrdnum
          DbUnlock(); DbCommit()
       EndIf
   Next

   DbSelect(cFiletmp0,1)
   For j:= 1 To Len(aEnviar)
       If DbSeek(aEnviar[j]) .and. Recordlock()
          Repl Tsccod with SubS(aEnviar[j],1,4)
          Repl Sernum with SubS(aEnviar[j],5,6)
          Repl Conite with SubS(aEnviar[j],11,3)
          Repl Ordnum with xOrdnum
          DbUnlock(); DbCommit()
       EndIf
   Next
   DbGoto(nGoto)
   Sele(nSele)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1mRpt()
   Local nPag:= nLin:= 0, nLon:= 129
   Local cFiletxt:= Filetmp(), cChr:= " ", cBuscar, nTpr

   Mensaje("Espere un momento por favor"," Mensaje ",C_ACCION)
   DbSelect(cFiletmp0,1)
   Print_On(cFiletxt)
   ?? TypeLet(L_12_CPP)+TypeLet(L_CONDENSADO)
   Ta1mCabRpt(++nPag)
   For j:= 1 To Len(aEnviar)
       DbSeek(aEnviar[j])
       While aEnviar[j] == Tsccod+Sernum+Conite .and. !eof()
          ?  " "+Conhjo+cChr+Concra+cChr+Contpc+cChr+Consit+cChr+Conenv+cChr
          ?? Confud+cChr+Actnum+cChr+Tran(Contbm,"@R 9,999,999")+cChr+Tran(Contbr,"@R 9,999,999")+cChr+Tran(Contpm,"@R 9,999,999.999")+cChr+Tran(Contpr,"@R 9,999,999.999"); ++nLin
          DbSelect(cFiletmp1)
          DbSeek(aEnviar[j]); nTpr:= 0
          While aEnviar[j] == Tsccod+Sernum+Conite .and. !eof()
             cBuscar:= aEnviar[j]+Contpc+Itenur
             ?  Spac( 7)+Itenum+cChr+Iteest+cChr+Itenur+cChr
             ?? Tran(Itetbr,"@R 9,999,999")+cChr+Tran(Itetpr,"@R 9,999,999.999")+cChr
             ?? Tran(DarItem(cFiletmp2,1,cBuscar,'Ingtpb'),'@R 9,999,999.999')+cChr
             ?? (cFiletmp2)->Cntest+cChr+(cFiletmp2)->Cntsit+cChr
             ?? (cFiletmp2)->Ingpla+cChr+(cFiletmp2)->Ingbre+cChr
             ?? (cFiletmp2)->Cntsll+cChr+(cFiletmp2)->Cntset
             nTpr+= Itetpr
             If ++nLin > 48
                ? Repl('-', nLon)
                ? PadC("***** Continua *****",nLon)
                ? ; Eject ; nLin := 0; Ta1mCabRpt(++nPag)
             EndIf
             DbSkip()
          End
          ? Spac(38)+Repl("=",13)
          ? Spac(38)+Tran(nTpr,"@R 9,999,999.999")
          ? Spac(38)+Repl("=",13)
          ?; nLin+= 4
          Select(cFiletmp0)
          DbSkip()
       End
   Next
   ? Repl("-",nLon)
   ? PadC("***** Fin de Reporte *****",nLon)
   ?? TypeLet(L_CONDENSADO,.F.)+TypeLet(L_RESET)
   Eject
   Print_Off(); Mensaje()
   ViewFile(cFiletxt,215,05,01,22,78,,.T.)
   Ferase(cFiletxt)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure Ta1mCabRpt(nPag)
   ?? Upper(DS_EMPRESA)
   ? Spac(114)+"PAGINA: "+Str(nPag,8)
   ? Spac(22)+"RELACION DE MERCADERIA A ENVIAR A ADUANAS - SERVICIO: "+fSernum+Spac(24)+"FECHA : "+Dtoc(Date())
   ? Spac(114)+"HORA  : "+Time()
   ? "Manifiesto  : "+Left(fSerama,4)+"-"+fSernma
   ? "Transaccion : "+fTsccod+"-"+DarItem(TAB_GENERAL,1,"67"+fTsccod,"Grlids")
   ? "F.Inicio Ope: "+fSerflg
   ? "F.Final  Ope: "+fSerfud
   ? "+-------------------------+---+--+-+--+-------------------+---------------+---------+---------+-------------+-------------+"
   ? "|      Conocimiento       |Det|TC|S|UE| Fecha Operacion   |Acta Inventario| Bul Man | Bul Rec | Peso Manif. | Peso Recib. |"
   ? "+-------------------------+---+--+-+--+-------------------+---------------+---------+---------+-------------+-------------+"
Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetFaiCnt()
   Local nGoto:= Recno(), nSele:= Sele(), nIndi:= IndexOrd()
   Local cCade:= Spac( 8), cRetu:= ";"

   DbSelect(M_TARJAS,1)
   DbSeek(fSernum+fConite)
   While fSernum+fConite == Sernum+Conite .and. !eof()
      If allTrim(Dtos(Tarfai)+Tarhai) > cCade
         cCade:= Dtos(Tarfai)+Tarhai
         cRetu:= Tarnai+";"+allTrim(Tarmai)
      EndIf
      DbSkip()
   End
   cRetu+= ";"+SubS(cCade,1,8)+";"+Right(cCade,4)

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(cRetu)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure FWriteFromFile(uFw,uFr,nSizeFr,n)
   Local nSizeAct:= 0, uTmp:= Spac(n)

   While Fread(uFr,@uTmp,n) > 0 .and. nSizeAct <= nSizeFr
      If (uCrLf:= At(CR_LF,uTmp)) > 0
         uTmp:= Left(uTmp,uCrLf+1)
      EndIf
      Fwrite(uFw,uTmp)
      nSizeAct+= Len(uTmp)
      Fseek(uFr,nSizeAct,0)
      uTmp:= Spac(n)
   End

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure GetConfud(cBuscar)
   Local nSele:= Sele(), nGoto:= Recno(), nIndi:= IndexOrd()
   Local cBusca2, cFechaHora:= cFechaAct:= Fmt:= ""

   If (M_CONTENEDOR)->(DbSeek(cBuscar))
      Select(M_CONTENEDOR)
      While Sernum+Conite == cBuscar .and. !eof()
         cBusca2:= Sernum+Cntnur
         cFechaAct:= DarLastItem(M_INGRESOS,6,cBusca2,"Dtos(Ingfre)+Inghin")
         If Val(cFechaAct) > Val(cFechaHora)
            cFechaHora:= cFechaAct
         EndIf
         DbSkip()
      End
      Fmt:= FmtFecha(Stod(Left(cFechaHora,8)),Right(cFechaHora,4))
   Else
      Fmt:= FmtFecha(DarLastItem(M_INGRESOS,11,fSernum+Conite,"Ingfre"),(M_INGRESOS)->Inghin)
   EndIf

   DbSelect(nSele,nIndi)
   DbGoto(nGoto)

Return(Fmt)

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure BuscaRpta()
   Local nSele:= Sele, nIndi:= IndexOrd(), nGoto:= Recno()
   Local cFile:= cText:= "", n:= i:= 0, aLine, aCampo

   While Empty(cFile:= FileSeek(PATH_IN_NPDA+"*.npd")) .Or. ++n <= TOPE_WAIT
      Inkey(0.5); n+= 0.5; Loop
   End

   If n > TOPE_WAIT
      Error("No se ha obtenido respuesta, verifique conexion")
   Else
      Ferase(PATH_IN_NPDA+cFile)
      cFile:= FileSeek(PATH_IN_NPDA+"*.rcv")
      cText:= Memoread(PATH_IN_NPDA+cFile)
      Ferase(PATH_IN_NPDA+cFile)
      aLine:= Split(cText,CR_LF)

      Select(cFiletmp0)
      If !(Len(aLine) > 1)
         aCampo:= Split(aLine[1],";")
         Repl all Tiknum with aCampo[2] for Ordnum == aCampo[1]
         DbCommitAll()
         DbSelect(T_SIGAD,2)
         If DbSeek(aCampo[1])
            While aCampo[1] == Ordnum .and. !eof()
               If Recordlock()
                  Repl Ordcrr with aCampo[2]
                  DBCommit(); DbUnlock()
               EndIf
               DbSkip()
            End
         EndIf
      Else
         For i:= 1 To Len(aLine)
             aCampo:= Split(aLine[1],";")
             Repl all Ordcrr with aCampo[2] For Ordnum+Concra == aCampo[1]+aCampo[3]
             DbCommitAll()
             DbSelect(T_SIGAD,2)
             If DbSeek(aCampo[1]+aCampo[3]) .and. Recordlock()
                Repl Ordcrr with aCampo[2]
                DbCommit(); DbUnlock()
             End
             Select(cFiletmp0)
         Next
      EndIf
   EndIf

   Select(nSele,nIndi)
   DbGoto(nGoto)

Return

*-------------------------------------------------------------------------*
*-                                                                       -*
*-                                                                       -*
*-------------------------------------------------------------------------*
Procedure SeEnvia(cValue)
   Local cCondi:= DarItem(T_XML,2,Upper(cValue),"alltrim(Tscdes)")
Return(&cCondi)
