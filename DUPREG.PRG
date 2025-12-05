#Include "atlantis.ch"
Procedure CloneFac(cFacNum)
  SET EPOCH TO 1980
  SET DATE  TO BRIT

  OL_AutoYield(.T.)

  If PCount() # 1
     ? "DupReg <cFacNum>"
     Return
  EndIf

  T_DOCUMENTOS := "ATAC01"
  M_FACTURAS   := "ATAV01"
  D_FACTURAS   := "ATAV02"
  M_ORDEN_TRAB := "ATAM09"
  Priva aFiles := { T_DOCUMENTOS, M_FACTURAS, D_FACTURAS, M_ORDEN_TRAB}
  If !Aopen( aFiles )
     Aclose( aFiles )  ;  Return
  EndIf

  dbSelect(M_FACTURAS,2)
  If dbSeek(cFacNum) .And. rLock()
    Priv aCam[fCount()]
    ? "Factura " + cFacNum + " "

    * Maestro de Facturas : Carga, Anulacion
    aFields(aCam)
    for i=1 to fCount()
      &("f"+aCam[i]) = &(aCam[i])
    next
    Replace FacSit With "0", PerNum With "9"+Right(fPerNum,7)
    Replace ImgFlg With iif(ImgFlg="0","0","1")
    ?? "."

    * A¤adiendo Registro
    dbAppend()
    fFacNum = GenCodigo("4",TRUE)
    fFacFuc = fFacFre
    fFacFre = Date()
    fFacFca = Date()
    fImgFlg = "0"
    for i=1 to fCount()
      campo = aCam[i]
      Replace &(aCam[i]) with &("f"+aCam[i])
    next
    ?? "."

    * Reemplazando Detalle de Factura
    dbSelect(D_FACTURAS,1)
    While dbSeek(cFacNum) .And. rLock()
      Replace FacNum With fFacNum, ImgFlg With iif(ImgFlg="0","0","1")
    End
    ?? "."

    * Reemplazando Ordenes de Trabajo
    dbSelect(M_ORDEN_TRAB ,4)
    While dbSeek(cFacNum) .And. rLock()
      Replace FacNum With fFacNum, ImgFlg With iif(ImgFlg="0","0","1")
    End
    ?? "." + fFacNum

  Else
    aStr := dbStruct()
    ? "Er01:Factura no encontrada"
  EndIf

  Close all
Return


*-------------------------------------------------------------------------*
*                                                                         *
*                                                                         *
*                                                                         *
*-------------------------------------------------------------------------*
Function GenCodigo(cCodigo, lSave)
   Local cAliasTmp := Alias(), cNuevo := "", nLong

   lSave := If( lSave == NIL, .T., lSave )
   DbSelect( T_DOCUMENTOS )
   If DbSeek(cCodigo)
      cNuevo := Padl(Docnro + 1, Doclon, "0")
      If lSave .And. RecordLock()
         Replace Docnro With Docnro + 1, Docfec With Date()
         DbCommit()  ;  DbUnlock()
      Endif
   Else
      Error("El Documento no tiene un Numerador definido")
      cNuevo := "******"
   Endif
   DbSelect(cAliasTmp)

Return( cNuevo )
