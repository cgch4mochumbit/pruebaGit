*----------------------------------------------------------------------------*
* SISTEMA     : TAL                                                          *
* UBICACION   : Reportes de Contenedores Vacios                              *
* PROGRAMA    : Ta62.PRG                                                     *
* DESCRIPCION : Iventario de contenedores                                    *
* AUTOR(ES)   : Ra£l E. Nieves Rodr¡guez                                     *
* DURACION    : Del 21.10.97 al 21.10.97                                     *
*----------------------------------------------------------------------------*
*             |                         |                                    *
*----------------------------------------------------------------------------*
#Include "Atlantis.Ch"
Procedure Ta62
   Local nF1 := nC1 := 1, lSeguir := TRUE
   Priva fConlin, aFiles := {M_CNT_VACIOS, H_CONTENEDOR, TAB_GENERAL}

   If !Aopen(aFiles)
      Aclose(aFiles) ; Return
   EndIf

   Window(nF1+10,nC1+20,nF1+14,nC1+57, " Inventario de Contenedores ")
   Showtecla({"Esc"}, {"Salir"})    ;     @nF1+12,nC1+22 Say "L¡nea ¯"

   While lSeguir
      fConlin := Spac(3)
      @nF1+12,nC1+30 Get fConlin In Conlin Show 22 Valid Empty(fConlin) .Or. ;
                     EXISTE(TAB_GENERAL, 1, "02"+fConlin)

      SetCursor( ON ) ; Read ; SetCursor( OFF )

      If Lastkey() == ESC  ;   lSeguir := FALSE
      Else                 ;          ProTa62()
      EndIf
   EndDo
   Showtecla()  ;  Window()  ;   Aclose(aFiles)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure ProTa62()
   Priva Filtro, cFilter1, cFilter2, cFilter3, cFilter4, cFilter5
   Priva I, aArray := {}, cFiletxt := FileTmp(), fCadena := ''
   Priva Vartot, Varsub, nLenArray, Cadena11 := Cadena22 := ''

   cFilter1 := '!Empty(Impfit) .And. Empty(Impfst)' + ;
               If(Empty(fConlin),'',' .And. fConlin == Implin')
   cFilter2 := '!Empty(Impfst) .And. Empty(Emtfid)' + ;
               If(Empty(fConlin),'',' .And. fConlin == Implin')
   cFilter3 := '!Empty(Emtfid) .And. Empty(Emtfsd)' + ;
               If(Empty(fConlin),'',' .And. fConlin == Implin')
   cFilter4 := '!Empty(Emtfsd)'                     + ;
               If(Empty(fConlin),'',' .And. fConlin == Implin')
   cFilter5 := '!Empty(Emtfid) .And. Empty(Emtfsd)' + ;
               If(Empty(fConlin),'',' .And. fConlin == Implin')

   Mensaje(" Generando reporte ", " Proceso ",  C_ACCION)

   DbSelect(TAB_GENERAL, 1)         ;        DbSeek('09')
   While Grlcod == '09' .And. !Eof()
      Aadd(aArray, Alltrim(Grlicd))
      DbSkip()
   EndDo

   nLenArray := Len(aArray)

   For n := 1 To nLenArray
      fCadena := fCadena + Alltrim(aArray[n]) + Space(4)
   Next

   For n := 1 To nLenArray * 2
      Vartot := 'nTot' + Padl(n,2,'0')
      Varsub := 'sTot' + Padl(n,2,'0')
      Priva &Vartot := 0
      Priva &Varsub := 0
   Next

   Print_On(cFileTxt)

   ?Padc('INVENTARIO DE CONTENEDORES', 78)
   ?Spac(26) + Repl('Ä', 26)               ; ?
   ?Padl('CALLAO, ' + Fecha( Date() ), 78) ; ?
   ?Spac(28) + fCadena                     ; ?

   DbSelect(H_CONTENEDOR, 2) ; DbGotop()

   For I := 1 To 5
      DbSeek('1')
      Filtro := &('cFilter' + Str(I,1))
      While Cntsit == '1' .And. !Eof()
         If &Filtro
            If I != 3 .And. I != 5 ;               Suma()
            Else
               If     I == 3
                  fCntnum := Cntnum
                  DbSelect(M_CNT_VACIOS,2)
                  If DbSeek('1' + fCntnum)
                     If Empty(Cntrep)
                        Select(H_CONTENEDOR)   ;   Suma()
                     EndIf
                  EndIf
               ElseIf I == 5
                  fCntnum := Cntnum
                  DbSelect(M_CNT_VACIOS,2)
                  If DbSeek('1' + fCntnum)
                     If !Empty(Cntrep)
                        Select(H_CONTENEDOR)   ;   Suma()
                     EndIf
                  EndIf
               EndIf
               Select(H_CONTENEDOR)
            EndIf
         EndIf
         DbSkip()
      EndDo
      Print_Line(I)

      For nn := 1 To nLenArray * 2
          &('sTot' + Padl(nn,2,'0')) := 0
      Next
      DbGotop()
   Next

   For aa := 1 To nLenArray
      Cadena11 := Cadena11 + Cambio2(aa) + '   '
   Next
   For aa := nLenArray + 1 To nLenArray * 2
      Cadena22 := Cadena22 + Cambio2(aa) + '   '
   Next


   ?"TOTAL ¯            20'     " + Cadena11
   ?"                   40'     " + Cadena22
   ?Replicate('-', 78)
   Eject  ; Print_Off() ; Mensaje()
   Viewfile(cFiletxt,100,5,1,22,78)
   Ferase(cFiletxt)
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Print_Line(nConta)
   Local Cadena1 := Cadena2 := ''
   For aa := 1 To nLenArray
      Cadena1 := Cadena1 + Cambio1(aa) + '   '
   Next
   For aa := nLenArray + 1 To nLenArray * 2
      Cadena2 := Cadena2 + Cambio1(aa) + '   '
   Next
   If     nConta == 1
      ?"FULL AT PORT       20'     " + Cadena1
      ?"                   40'     " + Cadena2 ; ?
   ElseIf nConta == 2
      ?"FULL AT CONSIGNEE  20'     " + Cadena1
      ?"                   40'     " + Cadena2 ; ?
   ElseIf nConta == 3
      ?"EMPTY AT PORT      20'     " + Cadena1
      ?"                   40'     " + Cadena2 ; ?
   ElseIf nConta == 4
      ?"EMPTY AT SHIPPER   20'     " + Cadena1
      ?"                   40'     " + Cadena2 ; ?
   ElseIf nConta == 5
      ?"EMPTY DAMAGED      20'     " + Cadena1
      ?"                   40'     " + Cadena2 ; ?Repl('-',78)
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Procedure Suma()
   Local xx := 0
   If Cnttam == '20'
      For nn := 1 To nLenArray
         If Cnttpo == Alltrim(aArray[nn])
            &('sTot' + Padl(nn,2,'0'))++
            &('nTot' + Padl(nn,2,'0'))++
         EndIf
      Next
   Else
      For nn := 1 To nLenArray
         If Cnttpo == Alltrim(aArray[nn])
            xx := nLenArray + nn
            &('sTot' + Padl(xx,2,'0'))++
            &('nTot' + Padl(xx,2,'0'))++
         EndIf
      Next
   EndIf
Return
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function Cambio1(zz)
   Local nNumero := &('sTot' + Padl(zz,2,'0'))
   Local nResult := If(Empty(nNumero),'  -', Tran(nNumero,'999'))
Return(nResult)
*----------------------------------------------------------------------------*
*                                                                            *
*                                                                            *
*----------------------------------------------------------------------------*
Function Cambio2(zz)
   Local aNumero := &('nTot' + Padl(zz,2,'0'))
   Local aResult := If(Empty(aNumero),'  -', Tran(aNumero,'999'))
Return(aResult)
