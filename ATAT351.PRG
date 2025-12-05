#Include "atlantis.ch"
Procedure Atat351(cPath)
  SET EPOCH TO 1980
  SET DATE  TO BRIT

  OL_AutoYield(.T.)

  If PCount() # 1
     ? "atat351 <path_ta>"
     Return
  EndIf

  PATH_TA      := cPath
  T_ENVIOS_SDA := "atat35"
  Priva aFiles := {T_ENVIOS_SDA}
  If !Aopen( aFiles )
     Aclose( aFiles )  ;  Return
  EndIf

  Index On Sernum+If(Conenv $ "0107.0108","0",If(Conenv $ "0109.0110","1",If(Conenv $ "0111.0131","2",If(Conenv $ "0113.0132","3",If(Conenv=="0115","4",If(Conenv $ "0121.0122","5",If(Conenv=="0125","6",If(Conenv $ "4010.4011.4012","7","8"))))))))+Conenv+Conhjo To Atat35a

  aClose(aFiles)

Return
