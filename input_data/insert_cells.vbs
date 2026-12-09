' Usage: cscript //nologo insert_cells.vbs "<workbook>" "<sheet>" "<range>" "<down|right>"

' VBScript doesn't know Excel's named constants, so define them here
Const xlShiftDown = -4121
Const xlShiftToRight = -4161

Set args = WScript.Arguments
If args.Count < 4 Then
    WScript.Echo "Expected 4 arguments: workbook, sheet, range, down|right"
    WScript.Quit 1
End If

wbPath    = args(0)
sheetName = args(1)
addr      = args(2)

If LCase(args(3)) = "right" Then
    shiftDir = xlShiftToRight
Else
    shiftDir = xlShiftDown
End If

Set xl = CreateObject("Excel.Application")
xl.Visible = False
xl.DisplayAlerts = False

On Error Resume Next
Set wb = xl.Workbooks.Open(wbPath)
wb.Worksheets(sheetName).Range(addr).Insert shiftDir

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