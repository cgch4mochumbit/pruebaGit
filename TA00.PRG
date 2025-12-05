*---------------------------------------------------------------------------*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*-                                                                         -*
*---------------------------------------------------------------------------*
Procedure TA0
   Local nCursor := SetCursor()
   Priva aMenu1:={}, aMenu2:={}, aMenu3:={}, aMenu4:={}, CD_PRG := ProcName()
   Priva fNET, lADMIN, lADMI2, lADMI3, FRM_PAGO, IMP_IGV, DET_IGV, CKEY, DET_PDI, DET_MTC, PRET_IGV, RET_IGV

   SET EPOCH TO 1980

   T_CAMBIO       := "Atcg01"
   M_SERVICIO     := CD_EMPRESA + "Tam01"
   M_CONOCIMIENTO := CD_EMPRESA + "Tam02"
   M_TRATOS       := CD_EMPRESA + "Tam03"
   M_MERCADERIA   := CD_EMPRESA + "Tam04"
   M_CONTENEDOR   := CD_EMPRESA + "Tam05"
   M_VEHICULOS    := CD_EMPRESA + "Tam06"
   M_TARJAS       := CD_EMPRESA + "Tam07"
   M_VOLANTES     := CD_EMPRESA + "Tam08"
   M_ORDEN_TRAB   := CD_EMPRESA + "Tam09"
   M_RETIROS      := CD_EMPRESA + "Tam10"
   D_RETIROS      := CD_EMPRESA + "Tam11"
   M_INGRESOS     := CD_EMPRESA + "Tam12"
   D_ORDEN_TRAB   := CD_EMPRESA + "Tam13"
   M_AVISOS       := CD_EMPRESA + "Tam14"
   M_CON_VACIOS   := CD_EMPRESA + "Tam15"
   M_CNT_VACIOS   := CD_EMPRESA + "Tam16"
   H_CONTENEDOR   := CD_EMPRESA + "Tam17"
   M_RET_VACIOS   := CD_EMPRESA + "Tam18"
   M_CHEQUES      := CD_EMPRESA + "Tam19"
   M_GASTOS       := CD_EMPRESA + "Tam20"
   M_COBRANZAS    := CD_EMPRESA + "Tam21"
 *-M_CMB_TICKETS  := CD_EMPRESA + "Tam22"
   M_DESGLOSE     := CD_EMPRESA + "Tam23"

*- ---------------------------------------
   M_EXP_SERVICIO := CD_EMPRESA + "Tam24"
   M_DAMS_EXP     := CD_EMPRESA + "Tam25"
   M_DAMS_IND_EXP := CD_EMPRESA + "Tam26"
   M_DAMS_ING_EXP := CD_EMPRESA + "Tam27"
   M_PERMISOS_EXP := CD_EMPRESA + "Tam28"
   D_PERMISOS_EXP := CD_EMPRESA + "Tam29"
   M_CTN_EXP      := CD_EMPRESA + "Tam30"
   D_CPE_OP       := CD_EMPRESA + "Tam31"
   D_CNT_OP       := CD_EMPRESA + "Tam32"

   M_TIKEXP_ING := "Yalt14"
   M_TIKEXP_SAL := "Yalt15"
   M_TIKEXP_REG := "Yalt17"

   M_R3TIROS    := "Dfimret"
   M_CUENTAS    := "Dfimcta"
   M_DEPOSITOS  := "Dfimdep"

*- ---------------------------------------

   T_DOCUMENTOS   := CD_EMPRESA + "Tac01"
 *-T_PUERTOS      := CD_EMPRESA + "Tat01"
   T_AGENCIAS     := CD_EMPRESA + "Tat02"
   T_DESPACHADOR  := CD_EMPRESA + "Tat03"
   T_TARIFA_DESC  := CD_EMPRESA + "Tat04"
   T_TARIFA_ALMA  := CD_EMPRESA + "Tat05"
   M_CLIENTES     := CD_EMPRESA + "Tat06"
   T_TARIFA_SERV  := CD_EMPRESA + "Tat07"
   T_TERMINALES   := CD_EMPRESA + "Tat09"
   T_LINEAS       := CD_EMPRESA + "Tat10"
   T_BREVETES     := CD_EMPRESA + "Tat11"
   T_PUERTOS      := CD_EMPRESA + "Tat12"
   T_DSCTO_DESC   := CD_EMPRESA + "Tat13"
   T_TARIFAS      := CD_EMPRESA + "Tat14"
 *-T_LINEAS       := CD_EMPRESA + "Tat15"
   T_FERIADOS     := CD_EMPRESA + "Tat17"
 *-T_RETIENE      := CD_EMPRESA + "Tat18"
   T_RETIENE      := "lmcr02"
   T_DIMENSIONES  := CD_EMPRESA + "Tat19"
   T_COMISIONES   := CD_EMPRESA + "Tat20"
   T2_COMISIONES  := CD_EMPRESA + "Tat21"
   T2_TARIFAS     := CD_EMPRESA + "Tat22"
   T_CHASIS       := CD_EMPRESA + "Tat23"
   T_AGENTES      := CD_EMPRESA + "Tat24"
   T_FILTROS      := CD_EMPRESA + "Tat25"
   T_SGCRUC       := CD_EMPRESA + "Tat26"
 *-T_XML          := CD_EMPRESA + "Tat28"
 *-T_NSIGAD       := CD_EMPRESA + "Tat29"
   T_PESO_MANUAL  := CD_EMPRESA + "Tat30"
   T_NUMERACION   := CD_EMPRESA + "Tat31"
   T_DUASXMERC    := CD_EMPRESA + "Tat32"
   T_LIGADOS      := CD_EMPRESA + "Tat33"
   T_BLOQUEO_DOC  := CD_EMPRESA + "Tat34"
   T_CASILLA      := CD_EMPRESA + "Tatci"
   M_FACTURAS     := CD_EMPRESA + "Tav01"
   D_FACTURAS     := CD_EMPRESA + "Tav02"
 *-M_CANCELACION  := CD_EMPRESA + "Tav03"
   D_CNT_FACTURA  := CD_EMPRESA + "Tav04"
   M_PERIODOS     := CD_EMPRESA + "Tav05"
   D_NOTAS        := CD_EMPRESA + "Tan02"
   M_PAGOS        := CD_EMPRESA + "Tav06"
   D_PAGOS        := CD_EMPRESA + "Tav07"
   C_PAGOS        := CD_EMPRESA + "Tav08"
   M_CANCELACION  := CD_EMPRESA + "Tav09"
   D_CANCELACION  := CD_EMPRESA + "Tav10"
   M_ABONOSCTA    := CD_EMPRESA + "Tav11"
   M_INTERESES    := CD_EMPRESA + "Tav12"
   T_NUM3R4C1ON   := CD_EMPRESA + "Tat35"
   T_RUBROS       := CD_EMPRESA + "Tat38"
   T_NUMERA_EXP   := CD_EMPRESA + "Tat39"
   T_FL4T         := CD_EMPRESA + "Tat42"

   fNET    := DarItem2(T_DOCUMENTOS,1,"N","Docfec")
   lADMIN  := "allTrim(Str(Asc(CD_USUARIO))) $ ADMIN"
   lADMI2  := "allTrim(Str(Asc(CD_USUARIO))) $ ADMI2"
   lADMI3  := "allTrim(Str(Asc(CD_USUARIO))) $ ADMI3"
   FRM_PAGO:= Split(Aux_PAGO,";")
   CKEY     := If(Dtos(Date()) >= FECINIXML,"2","1") // Doc. Fisico (1) / Electronico (2)

   DET_IGV := DarItem2("Tsi002",1,"BIDIGV","Val(Grlids)")
   DET_PDI := DarItem2("Tsi002",1,"BIDPDI","Val(Grlids)")
   DET_MTC := DarItem2("Tsi002",1,"BIDMTC","Val(Grlids)")
   RET_IGV := Daritem2("Tsi002",1,"BIRIGV","Val(Grlids)")
   PRET_IGV:= Daritem2("Tsi002",1,"BIPRIGV","Val(Grlids)")
   IMP_IGV:= SetIGV(T_DOCUMENTOS,"J")
   If !(IMP_IGV > 0)
      Error("IGV no definido, verifique")
      Return
   EndIf

   SetCancel( .F. )
   GetAccess(aMenu1, aMenu2, aMenu3, aMenu4)
   MenuBar(aMenu1)
   Set Key 294 to  Calendar
 *-Set Key 293 to _Calcula
   MenuPopup(aMenu1, aMenu2, aMenu3, aMenu4)
   SetCursor( nCursor )
   Set Key 294 to
   Set Key 293 to
Return
