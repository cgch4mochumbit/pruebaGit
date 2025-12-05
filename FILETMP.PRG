*--------------------------------------------------------------------*
* NOMBRE      : FileTmp           FECHA DE CREACION : 06/04/93       *
* AUTOR       : Jos‚ Mart¡n Mori Pretell                             *
* DESCRIPCION : Genera el nombre de un archivo temporal              *
* PARAMETROS  :                                                      *
*    cExt     : Extensi¢n del archivo a generar, por defecto es "TXT"*
* RETORNA     : El nombre del archivo temporal generado              *
*--------------------------------------------------------------------*

#Define  PATH_TMP  ".\"

Function FileTmp(cExt)

   Local cFile, nFile

   cExt  := If(cExt == "","",".") + If(cExt == NIL, "Txt", cExt)
   While .T.
      cFile := "TMP" + Padl(Int(Seconds()),5,"0") + cExt
      If !File(PATH_TMP+cFile) .And. (nFile := Fcreate(PATH_TMP+cFile) ) # -1
         Fclose(nFile)  ;  Exit
      Endif
   Enddo

Return(cFile)
