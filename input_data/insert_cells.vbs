' Usage: cscript //nologo insert_cells.vbs "<workbook>" "<sheet>" "<range>" "<number_inserts>, ""<down|right>"

' VBScript doesn't know Excel's named constants, so define them here
Const xlShiftDown = -4121
Const xlShiftToRight = -4161

Set args = WScript.Arguments
If args.Count < 5 Then
    WScript.Echo "Expected 5 arguments: workbook, sheet, range, num_inserts, down|right"
    WScript.Quit 1
End If

wbPath    = args(0)
sheetName = args(1)
addr      = args(2)
num       = args(3)

If LCase(args(4)) = "right" Then
    shiftDir = xlShiftToRight
Else
    shiftDir = xlShiftDown
End If

Set xl = CreateObject("Excel.Application")
xl.Visible = False
xl.DisplayAlerts = False

On Error Resume Next
Set wb = xl.Workbooks.Open(wbPath)

For i = 1 to num Step 1
	wb.Worksheets(sheetName).Range(addr).Insert shiftDir
Next

If Err.Number <> 0 Then
    WScript.Echo "Error: " & Err.Description
    wb.Close False
    xl.Quit
    WScript.Quit 1
End If
On Error GoTo 0

wb.Save
wb.Close False
xl.Quit
WScript.Echo "Inserted blank cells at " & addr & " on " & sheetName