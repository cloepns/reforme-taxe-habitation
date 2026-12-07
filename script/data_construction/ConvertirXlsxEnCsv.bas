'==========================================================================
' MODE D'EMPLOI
'==========================================================================
' 1. Ouvrir Excel (un classeur vide suffit)
' 2. Alt + F11 pour ouvrir l'editeur VBA
' 3. Clic droit sur le classeur (a gauche) > Inserer > Module
' 4. Coller tout ce code dans le module (remplace l'ancien module)
'
' 5. Verifier d'abord qu'il n'y a pas d'erreur de compilation :
'    menu Debogage > Compiler VBAProject
'    (si une ligne est surlignee en rouge/jaune, c'est qu'il reste
'    un souci de continuation de ligne ou de syntaxe)
'
' 6. Lancer : placer le curseur dans ConvertirXlsxEnCsv() puis F5
'    -> une boite "Converti : ..." s'affiche apres chaque fichier,
'       cliquer OK pour passer au suivant (9 fichiers au total)
'
' 7. Si un fichier n'est pas trouve, VBA affichera une erreur
'    "Impossible de trouver le fichier" avec le chemin exact en cause
'    -> verifier que ce chemin existe bien tel quel sur ta machine
'==========================================================================

Sub ConvertirXlsxEnCsv()
 Dim fichiers As Variant
 fichiers = Array( _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2014-fichier-notice-trace\REI_2014.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2015-fichier-notice-trace\REI_2015.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2016-fichier-notice-trace\REI_2016.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2017-fichier-notice-trace\REI_COMPLET_2017.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2018-fichier-notice-trace\REI_2018.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2019-fichier-notice-trace\REI_COMPLET_2019.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2020-fichier-notice-trace\REI_COMPLET_2020.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2021-fichier-notice-trace\REI_2021.xlsx", _
"C:\Users\gouix\Documents\Cloé\Rproject\data\raw\rei_extracted\REI-2022-fichier-notice-trace\REI_2022.xlsx" _
 )

 Dim onglets As Variant
 onglets = Array(2, 2, 2, "REI_COMPLET_2017", "Feuil1", "REI_COMPLET_2019", "REI_COMPLET_2020", "REI_2021", "REI_2022")

 Dim i As Integer
 For i = 0 To 8
 Dim wb As Workbook
 Set wb = Workbooks.Open(fichiers(i))

 Dim ws As Worksheet
 If IsNumeric(onglets(i)) Then
 Set ws = wb.Sheets(CInt(onglets(i)))
 Else
 Set ws = wb.Sheets(onglets(i))
 End If

 ws.Copy
 Dim wbNew As Workbook
 Set wbNew = ActiveWorkbook

 Dim csvPath As String
 csvPath = Left(fichiers(i), InStrRev(fichiers(i), ".") - 1) & ".csv"

 wbNew.SaveAs Filename:=csvPath, FileFormat:=xlCSVUTF8
 wbNew.Close False
 wb.Close False

 MsgBox "Converti : " & csvPath
 Next i

 MsgBox "Tous les fichiers convertis !"
End Sub
