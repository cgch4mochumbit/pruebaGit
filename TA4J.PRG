*-------------------------------------------------------------------------*
* SISTEMA     : Terminal de Almacenamiento.                               *
* UBICACION   : Reportes                                                  *
* PROGRAMA    : Ta4j                                                      *
* DESCRIPCION : Solicitud de Descarga Directa                             *
* AUTOR(ES)   : Carlos Chamochumbi Tejada                                 *
* DURACION    : 07.08.01 al 07.08.01                                      *
*-------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta4j()
  Local lWhile:= .T., fSernum
  Local aFiles:= {M_SERVICIO ,M_CONOCIMIENTO,M_MERCADERIA,M_CONTENEDOR,;
                  M_VEHICULOS,T_PUERTOS,TAB_GENERAL}
  Priva fSernma, fSernav, fSerflg
  Priva aConmdr:= {}, aBuscar:= {}, aPuecod:= {}
  Priva aCntnum:= {}, aVeichm:= {}
  Priva nTotbul:= nTotcn2:= nTotcn4:= nTotvei:= 0
  Priva nVolbul:= nVolcnt:= nVolvei:= 0

  If !aOpen(aFiles)
     aClose(aFiles); Return
  EndIf

  Window(11,19,15,60," Descarga Directa ")
  Showtecla({"Esc"},{"Salir"})

  While lWhile
     fSernum:= Spac( 6)
     @13,21 Say "Servicio ¯ " Get fSernum In Sernum Show 20 View Sernum +' '+;
          DarItem(TAB_GENERAL,1,'03'+Sernav, 'Left(Grlids,20)') +;
          ' V: '+ Servje +' '+ Dtoc(Serflg) ;
          Ret Sernum Alias M_SERVICIO  ;
          Valid Letitpass(@fSernum)
     SetCursor(ON); Read; SetCursor(OFF)
     If Lastkey() # ESC
        Genletter(fSernum)
     Else
        lWhile:= .F.
     EndIf
  End

  Window(); Showtecla()
  aClose(aFiles)

Return

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Letitpass(fSernum)
  Local lReturn:= .T., bBlock:= Setkey(F4,NIL)

  fSernum:= Padl(Val(fSernum),6,"0")
  If !Existe(M_SERVICIO,1,fSernum)
     Error("El Dato Ingresado No es V lido. Presione F4 para tabla de Ayuda")
     lReturn:= .F.
  EndIf
  Setkey(F4,bBlock)

Return(lReturn)

*-----------------------------------------------------------------------------*
*-                                                                           -*
*-                                                                           -*
*-----------------------------------------------------------------------------*
Procedure Genletter(fSernum)
   Local nArea:= Sele()


   DbSelect(M_SERVICIO,1)
   DbSeek(fSernum)
   fSernma:= Sernma; fSernav:= Sernav; fSerflg:= Serflg
   aConmdr:= {}; aBuscar:= {}; aPuecod:= {}; aCntnum:= {}; aVeichm:= {}
   nTotbul:= nTotcn2:= nTotcn4:= nTotvei:= 0
   nVolbul:= nVolcnt:= nVolvei:= nPesbul:= nPescnt:= nPesvei:= 0

   DbSelect(M_CONOCIMIENTO,1)
   If DbSeek(fSernum)
      While fSernum == Sernum .and. !eof()
         If Contpd == "D"
            If ascan(aConmdr,Conmdr) == 0
               aadd(aConmdr,Conmdr)
            EndIf
            aadd(aBuscar,Sernum+Conite)
            If ascan(aPuecod,Puecod) == 0
               aadd(aPuecod,Puecod)
            EndIf
         EndIf
         DbSkip()
      End

      If Len(aConmdr) > 0
         Mensaje( " Generando Reporte ", " Procesando ", C_ACCION )
         DbSelect(M_MERCADERIA,1)
         For nI:= 1 To Len(aBuscar)
             cBuscar:= aBuscar[nI]+"STO"
             DbSeek(cBuscar)
             While cBuscar == Sernum+Conite+Contrt .and. !eof()
                nTotbul+= Merblt; nVolbul+= Merpes
                DbSkip()
             End
         Next
         nPesbul:= nVolbul
         nVolbul:= Round((nVolbul/1000),2)

         DbSelect(M_CONTENEDOR,1)
         For nI:= 1 To Len(aBuscar)
             cBuscar:= aBuscar[nI]
             DbSeek(cBuscar)
             While cBuscar == Sernum+Conite .and. !eof()
                If ascan(aCntnum,Cntnum) == 0
                   If(Cnttam == "20",nTotcn2+=1,nTotcn4+=1)
                   nVolcnt+= (Cntpbm+Cnttma)
                   aadd(aCntnum,Cntnum)
                EndIf
                DbSkip()
             End
         Next
         nPescnt:= nVolcnt
         nVolcnt:= Round((nVolcnt/1000),2)

         DbSelect(M_VEHICULOS,1)
         For nI:= 1 To Len(aBuscar)
             cBuscar:= aBuscar[nI]
             DbSeek(cBuscar)
             While cBuscar == Sernum+Conite .and. !eof()
                If ascan(aVeichm,Veichm) == 0
                   nTotvei+= 1; nVolvei+= Veipbm
                   aadd(aVeichm,Veichm)
                EndIf
                DbSkip()
             End
         Next
         nPesvei:= nVolvei
         nVolvei:= Round((nVolvei/1000),2)

         Print_On(cFiletxt:= Filetmp()); nLon:= 80
         ?; ?; ?; ?; ?; ?; ?; ?; ?; ?

        ?? Typelet(L_ITALICA)
         ? Typelet(L_SUBRAYADO)+Typelet(L_NEGRITA)+"S/"+fSernum+;
           Typelet(L_SUBRAYADO,.F.)+Typelet(L_NEGRITA,.F.); ?
         ? PadC('Callao, '+Fecha(date()),nLon); ?; ?
         ? "Se¤or:"+Spac(45)+"Codigo:"+Typelet(L_NEGRITA)+"3306"+Typelet(L_NEGRITA,.F.)
         ? "Jefe del Departamento de Operaciones del"+Spac(11)+"Mfto:"+;
           Typelet(L_NEGRITA)+SubS(fSernma,1,4)+"-"+SubS(fSernma,5)+Typelet(L_NEGRITA,.F.)
         ? Typelet(L_NEGRITA)+"TERMINAL PORTUARIO DEL CALLAO"+Typelet(L_NEGRITA,.F.)+Spac(22)+;
           "V./:"+Typelet(L_NEGRITA)+Daritem(TAB_GENERAL,1,'03'+fSernav,'Grlids')+;
           Typelet(L_NEGRITA,.F.)
         ? Typelet(L_SUBRAYADO)+"Presente.-"+Typelet(L_SUBRAYADO,.F.)+Spac(41)+;
           "B/L N§:"
         For nI:= 1 To Len(aConmdr)
            ? Spac(51)+aConmdr[nI]
         Next

         If nTotcn2 > 0
            ? Spac(51)+Padl(nTotcn2,3,"0")+" Contenedor(es) de 20'"
         EndIf

         If nTotcn4 > 0
            ? Spac(51)+Padl(nTotcn4,3,"0")+" Contenedor(es) de 40'"
         EndIf

         If nTotvei > 0
            ? Spac(51)+Padl(nTotvei,3,"0")+" Vehiculo(s)"
         EndIf

         If nTotbul > 0
            ? Spac(51)+Padl(nTotbul,3,"0")+" Bultos"; ?; ?
         EndIf

         ?; ?
         ? "Muy se¤or nuestro:"

         cBloque1:= Spac(10)+"Nos es grato dirigirnos a usted para solicitarle se sirva "+;
                    "ordenar a quien corresponda la descarga directa de lo siguiente:"

         ? Memoline(cBloque1,69,1)
         ? Memoline(cBloque1,69,2); ?

         If (nTotcn2+nTotcn4) > 0
             ? Typelet(L_NEGRITA)
            ?? Upper(Alltrim(Numtochar(nTotcn2+nTotcn4)))+"("+Padl(nTotcn2+nTotcn4,3,'0')+")"+;
               " Contenedor(es) lleno(s) con "+Alltrim(Tran(nVolcnt,'@R 99,999.99'))+" T.M"
            ?? Typelet(L_NEGRITA,.F.)
         EndIf

         If nTotvei > 0
             ? Typelet(L_NEGRITA)
            ?? Upper(Alltrim(Numtochar(nTotvei)))+"("+Padl(nTotvei,3,'0')+")"+;
               " Veh¡culo(s) con "+Alltrim(Tran(nVolvei,'@R 99,999.99'))+" T.M"
            ?? Typelet(L_NEGRITA,.F.)
         EndIf

         If nTotbul > 0
             ? Typelet(L_NEGRITA)
            ?? Upper(Alltrim(Numtochar(nTotbul)))+"("+Padl(nTotbul,3,'0')+")"+;
               " Bulto(s) con "+Alltrim(Tran(nVolbul,'@R 99,999.99'))+" T.M"
            ?? Typelet(L_NEGRITA,.F.)
         EndIf

         cBloque2:= "el(los) cual(es) arribaran a bordo de la "+;
                    Typelet(L_NEGRITA)+"M/N "+Daritem(TAB_GENERAL,1,'03'+fSernav,'Alltrim(Grlids)')+;
                    Typelet(L_NEGRITA,.F.)+" de fecha "+Dtoc(fSerflg)+" con un peso total de "+;
                    Typelet(L_NEGRITA)+Alltrim(Tran(nPescnt+nPesvei+nPesbul,'@R 9,999,999.999'))+" Kilos "+;
                    Typelet(L_NEGRITA,.F.)+"de mercaderia general procedente de "+;
                    Typelet(L_NEGRITA)+If(Len(aPuecod) > 1,"VARIOS PUERTOS",Daritem(T_PUERTOS,1,aPuecod[1],'Alltrim(Puedes)'))+;
                    Typelet(L_NEGRITA,.F.)+"."

         cBloque2_1:= Memoline(cBloque2,69,1)
         cBloque2_2:= Memoline(cBloque2,69,2)
         cBloque2_3:= Memoline(cBloque2,69,3)

         ?
         ? cBloque2_1
         ? Alltrim(cBloque2_2)

         If !Empty(cBloque2_3)
            ? Alltrim(cBloque2_3)
         EndIf

         ?; ?; ?
         ? Spac(15)+"Sin otro particular, nos reiteramos de usted."; ?
         ? Spac(48)+"Atentamente,";?; ?; ?; ?; ?; ?; ?; ?
        ?? Typelet(L_ITALICA,.F.)
         Eject
         Print_Off(); Mensaje()
         ViewFile(cFiletxt,nLon+20,05,01,22,80)
         Ferase(cFiletxt)
      Else
         Error("No existen Conocimientos para Descarga Directa")
      EndIf
   Else
      Error("No hay informaci¢n para generar solicitud")
   EndIf
   Sele(nArea)

Return
