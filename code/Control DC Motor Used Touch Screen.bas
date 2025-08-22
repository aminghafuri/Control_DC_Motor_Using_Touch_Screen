$regfile = "m16def.dat"
$crystal = 8000000
$hwstack = 256
$swstack = 256
$framesize = 256
'************************************************************************** Baud
$lib "glcdKS108.LBX"
'*************************************************************************** LCD
Config Graphlcd = 128 * 64sed , Dataport = Portc , Controlport = Portd , Ce = 2 , Ce2 = 3 , Cd = 6 , Rd = 5 , Reset = 1 , Enable = 4
'************************************************************************ TIMER2
Config Timer2 = Pwm , Prescale = 64 , Pwm = On , Compare Pwm = Clear Up
Enable Interrupts
'***************************************************************** Config Output
Config Portb.6 = Output                                     'Output For Right
Config Portb.5 = Output                                     'Output For Left
Config Portb.0 = Output                                     'Output For Buzer
'****************************************************************** Alias Output
Le Alias Portb.5
Ri Alias Portb.6
Buzer Alias Portb.0
Ri = 1 : Le = 0 : Buzer = 0
'**************************************************************** Dim Var As ...
Dim W As Word
Dim T As Byte
Dim X As Word
Dim Y As Word
Dim X1 As Word
Dim X2 As Word
Dim Y1 As Word
Dim Y2 As Word
Dim T1 As Byte
Dim T2 As Byte
Dim T3 As Byte
Dim T4 As Byte
Dim _adc As Bit
Dim Key As Byte
Dim _left As Bit
Dim _play As Bit
Dim Var0 As Word
Dim _right As Bit
Dim X_e As Single
Dim Y_e As Single
Dim Var1 As Single
Dim Code As String * 20
_right = 1 : _left = 0 : _play = 1 : _adc = 1 : Code = ""
'<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<<Start Program>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
Gosub Calibration_x1_y1
Calibration_x1_y1:
Cls
Pset 0 , 0 , 255
Pset 1 , 0 , 255
Pset 0 , 1 , 255
Pset 1 , 1 , 255
Code = "Touch the marked "
Lcdat 2 , 1 , Code , 0
Code = "        " + "Poiint"
Lcdat 3 , 1 , Code , 0
Lcdat 4 , 1 , " Amin ghafuri " , 1
Do
Gosub Scan
If X > 50 Then
Waitms 50
Gosub Scan
X1 = X
Y1 = Y
Cls
Lcdat 4 , 1 , " Amin ghafuri " , 1
Code = "    " + "Saved!" + "    "
Lcdat 6 , 1 , Code , 1
Do
Gosub Scan
If X < 50 Then Gosub Calibration_x2
Loop
End If
Loop
Return
Calibration_x2:
Cls
Pset 126 , 0 , 255
Pset 127 , 0 , 255
Pset 126 , 1 , 255
Pset 127 , 1 , 255
Code = "Touch the marked "
Lcdat 2 , 1 , Code , 0
Code = "        " + "Point"
Lcdat 3 , 1 , Code , 0
Lcdat 4 , 1 , " Amin ghafuri " , 1
Do
Gosub Scan
If X > 50 Then
Waitms 50
Gosub Scan
X2 = X
Cls
Lcdat 4 , 1 , " Amin ghafuri " , 1
Code = "    " + " Saved " + "    "
Lcdat 6 , 1 , Code , 1
Do
Gosub Scan
If X < 50 Then Gosub Calibration_y2
Loop
End If
Loop
Return
Calibration_y2:
Cls
Pset 0 , 62 , 255
Pset 1 , 62 , 255
Pset 0 , 63 , 255
Pset 1 , 63 , 255
Code = "Touch the marked "
Lcdat 2 , 1 , Code , 0
Code = "        " + "Point"
Lcdat 3 , 1 , Code , 0
Lcdat 4 , 1 , " Amin ghafuri " , 1
Do
Gosub Scan
If Y > 50 Then
Waitms 50
Gosub Scan
Y2 = Y
Cls
Lcdat 4 , 1 , " Amin ghafuri " , 1
Code = "    " + "Saved!" + "    "
Lcdat 6 , 1 , Code , 1
Do
Gosub Scan
If Y < 50 Then
If X1 > X2 Then
Var0 = X1 - X2
X_e = Var0 / 128
Else
Var0 = X2 - X1
X_e = Var0 / 128
End If
If Y1 > Y2 Then
Var0 = Y1 - Y2
Y_e = Var0 / 64
Else
Var0 = Y2 - Y1
Y_e = Var0 / 64
End If
Gosub Meno
End If
Loop
End If
Loop
Return
'******************************************************************** Sub [Meno]
Meno:
Cls
W = Getadc(4)
Key = 49
Do
Gosub Calibration
If Key = 200 Then
Key = 50
If _left = 1 Then
Lcdat 6 , 1 , "      Left      " , 1
End If
If _right = 1 Then
Lcdat 6 , 1 , "      Right     " , 1
End If
If _play = 1 Then
Lcdat 4 , 1 , "      Play      " , 1
Else
Lcdat 4 , 1 , "      Puse      " , 1
End If
If _adc = 0 Then
Lcdat 8 , 1 , "<<<  |+ADC|  >>>" , 0
End If
If _adc = 1 Then
Lcdat 8 , 1 , ">Digital control" , 1
End If
End If
If _adc = 1 Then
W = Getadc(4)
W = W / 4
End If
Lcdat 2 , 1 , "Speed : " ; W ; "   " , 0
If _play = 1 Then
Ri = _right : Le = _left
Ocr2 = Low(w)
End If
If _play = 0 Then
Ocr2 = Low(0)
End If
If X > 0 And X < 128 And Y > 24 And Y < 32 And Key <> 1 And Key = 50 Then
Key = 1
Toggle _play
End If
If X > 0 And X < 128 And Y > 40 And Y < 48 And Key <> 2 And Key = 50 Then
Key = 2
If _right = 1 Then
_right = 0 : _left = 1
Else
_right = 1 : _left = 0
End If
Ri = _right : Le = _left
End If
If X > 0 And X < 128 And Y > 56 And Y < 64 And _adc = 1 And Key <> 3 And Key = 50 Then
Key = 3 : _adc = 0
End If
If X > 40 And X < 88 And Y > 56 And Y < 64 And _adc = 0 And Key <> 4 And Key = 50 Then
Key = 4 : _adc = 1
End If
If X > 0 And X < 40 And Y > 56 And Y < 64 And _adc = 0 And Key <> 5 And Key = 50 Then
Key = 5
If W > 0 Then Decr W
Lcdat 8 , 1 , "     <<<<<<     " , 1
End If
If X > 88 And X < 128 And Y > 56 And Y < 64 And _adc = 0 And Key <> 6 And Key = 50 Then
Key = 6
If W < 255 Then Incr W
Lcdat 8 , 1 , "     >>>>>>     " , 1
End If
Loop
Gosub Meno
Return
'******************************************************************** Sub [Scan]
Scan:
Config Porta.0 = Output
Config Pina.1 = Input
Config Porta.2 = Output
Config Pina.3 = Input
Set Porta.0
Reset Porta.1
Reset Porta.2
Reset Porta.3
Config Adc = Single , Prescaler = Auto
Start Adc
X = Getadc(1)
Waitms 10
Config Pina.0 = Input
Config Porta.1 = Output
Config Pina.2 = Input
Config Porta.3 = Output
Reset Porta.0
Set Porta.1
Reset Porta.2
Reset Porta.3
Config Adc = Single , Prescaler = Auto
Start Adc
Y = Getadc(2)
Waitms 10
Return
'************************************************************* Sub [Calibration]
Calibration:
Config Porta.0 = Output
Config Pina.1 = Input
Config Porta.2 = Output
Config Pina.3 = Input
Set Porta.0
Reset Porta.1
Reset Porta.2
Reset Porta.3
Config Adc = Single , Prescaler = Auto
Start Adc
X = Getadc(1)

Config Pina.0 = Input
Config Porta.1 = Output
Config Pina.2 = Input
Config Porta.3 = Output
Reset Porta.0
Set Porta.1
Reset Porta.2
Reset Porta.3
Config Adc = Single , Prescaler = Auto
Start Adc
Y = Getadc(2)

If X < 50 And Y < 50 And Key <> 50 Then
Key = 200
End If
If X1 < X2 Then
Var0 = X - X1
Var1 = Var0 / X_e
X = Var1
End If
If X2 < X1 Then
Var0 = X - X2
Var1 = Var0 / X_e
X = Var1
X = 128 - X
End If
If Y1 < Y2 Then
Var0 = Y - Y1
Var1 = Var0 / Y_e
Y = Var1
End If
If Y2 < Y1 Then
Var0 = Y - Y2
Var1 = Var0 / Y_e
Y = Var1
Y = 64 - Y
End If
Buzer = 0
If X > 0 And X < 128 And Y > 24 And Y < 64 And Key = 50 Then
Buzer = 1
Waitms 20
End If
Return
'----------------------------------END PROGRAM----------------------------------
'Program Composer: Amin Ghafuri
'-------------------------------------------------------------------------------