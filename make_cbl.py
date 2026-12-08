code = """       >>SOURCE FORMAT IS FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. CSISEvalFormReport.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT EvalFormFile ASSIGN TO "EvalForm.dat"
        ORGANIZATION IS LINE SEQUENTIAL.
    SELECT OccupationFile ASSIGN TO "Occupations.dat"
        ORGANIZATION IS LINE SEQUENTIAL.
    SELECT WorkSortFile ASSIGN TO "SortWork.tmp".
    SELECT SortedEvalFile ASSIGN TO "SortedEval.dat"
        ORGANIZATION IS LINE SEQUENTIAL.
    SELECT HtmlReportFile ASSIGN TO "CSISEvalForm.html"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.
FD  EvalFormFile.
01  EvalFormRec.
    02 InVisitorName        PIC X(20).
    02 InCountryName        PIC X(20).
    02 InOccupationCode     PIC X(2).
    02 InSiteEvaluation     PIC 9.
    02 InVisitorComment     PIC X(35).

FD  OccupationFile.
01  OccupationRec.
    02 InOccFileCode        PIC X(2).
    02 InOccFileName        PIC X(23).

SD  WorkSortFile.
01  WorkSortRec.
    02 WorkCountryName      PIC X(20).
    02 WorkOccupationCode   PIC X(2).
    02 WorkSiteEvaluation   PIC 9.

FD  SortedEvalFile.
01  SortedEvalRec.
    02 SrtCountryName       PIC X(20).
    02 SrtOccupationCode    PIC X(2).
    02 SrtSiteEvaluation    PIC 9.

FD  HtmlReportFile.
01  HtmlLine                PIC X(250).

WORKING-STORAGE SECTION.
01  FileFlags.
    02 EvalEofFlag          PIC 9 VALUE 0.
       88 EndOfEvalFile     VALUE 1.
    02 OccEofFlag           PIC 9 VALUE 0.
       88 EndOfOccFile      VALUE 1.
    02 SortedEofFlag        PIC 9 VALUE 0.
       88 EndOfSortedFile   VALUE 1.

01  OccupationTableArea.
    02 OccMaxCapacity       PIC 999 VALUE 100.
    02 OccLoadedCount       PIC 999 VALUE 0.
    02 OccEntry OCCURS 100 TIMES INDEXED BY OccIdx.
       03 TblOccCode        PIC X(2).
       03 TblOccName        PIC X(23).
       03 TblCountryOccCnt  PIC 9(6) VALUE 0.

01  EvalTextTableData.
    02 FILLER               PIC X(9) VALUE "Excellent".
    02 FILLER               PIC X(9) VALUE "Very Good".
    02 FILLER               PIC X(9) VALUE "Good     ".
    02 FILLER               PIC X(9) VALUE "Poor     ".
    02 FILLER               PIC X(9) VALUE "Very Poor".
01  EvalTextTable REDEFINES EvalTextTableData.
    02 EvalTextValue        PIC X(9) OCCURS 5 TIMES.

01  ControlBreakVars.
    02 CurrCountry          PIC X(20).
    02 CountryVisitors      PIC 9(6) VALUE 0.
    02 CountryEvalSum       PIC 9(8) VALUE 0.
    02 CountryAvgRounded    PIC 9 VALUE 0.
    02 BestOccCount         PIC 9(6) VALUE 0.
    02 BestOccName          PIC X(23) VALUE SPACES.
    02 CountryEvalText      PIC X(9) VALUE SPACES.

01  GrandTotalVars.
    02 TotalVisitors        PIC 9(7) VALUE 0.
    02 TotalEvalSum         PIC 9(9) VALUE 0.
    02 OverallAvgRounded    PIC 9 VALUE 0.
    02 OverallEvalText      PIC X(9) VALUE SPACES.

01  LoopCounters.
    02 SubIdx               PIC 999 VALUE 0.

01  DisplayFormats.
    02 EditCountryVisitors  PIC ZZ,ZZ9.
    02 EditTotalVisitors    PIC ZZZ,ZZ9.

01  HtmlDetailLine.
    02 FILLER               PIC X(8)  VALUE "<tr><td>".
    02 OutCountryName       PIC X(20).
    02 FILLER               PIC X(9)  VALUE "</td><td>".
    02 OutCountryVisitors   PIC X(6).
    02 FILLER               PIC X(9)  VALUE "</td><td>".
    02 OutBestOccName       PIC X(23).
    02 FILLER               PIC X(9)  VALUE "</td><td>".
    02 OutCountryEvalText   PIC X(9).
    02 FILLER               PIC X(10) VALUE "</td></tr>".

01  HtmlTotalLine1.
    02 FILLER               PIC X(47)
       VALUE "<tr><td colspan=""4""><hr></td></tr><tr><td><b>".
    02 FILLER               PIC X(27)
       VALUE "Total Visitors</b></td><td>".
    02 OutTotalVisitors     PIC X(7).
    02 FILLER               PIC X(27)
       VALUE "</td><td></td><td></td></tr>".

01  HtmlTotalLine2.
    02 FILLER               PIC X(43)
       VALUE "<tr><td><b>Overall Evaluation</b></td><td>".
    02 OutOverallEvalText   PIC X(9).
    02 FILLER               PIC X(27)
       VALUE "</td><td></td><td></td></tr>".

PROCEDURE DIVISION.
MainLogic.
    PERFORM LoadOccupationsTable
    SORT WorkSortFile ON ASCENDING KEY WorkCountryName
        INPUT PROCEDURE IS FilterAndPrepareRecords
        GIVING SortedEvalFile
    PERFORM GenerateHtmlReport
    STOP RUN.

LoadOccupationsTable.
    OPEN INPUT OccupationFile
    READ OccupationFile
        AT END SET EndOfOccFile TO TRUE
    END-READ
    PERFORM UNTIL EndOfOccFile OR OccLoadedCount >= OccMaxCapacity
        ADD 1 TO OccLoadedCount
        MOVE InOccFileCode TO TblOccCode(OccLoadedCount)
        MOVE InOccFileName TO TblOccName(OccLoadedCount)
        MOVE 0 TO TblCountryOccCnt(OccLoadedCount)
        READ OccupationFile
            AT END SET EndOfOccFile TO TRUE
        END-READ
    END-PERFORM
    CLOSE OccupationFile.

FilterAndPrepareRecords.
    OPEN INPUT EvalFormFile
    READ EvalFormFile
        AT END SET EndOfEvalFile TO TRUE
    END-READ
    PERFORM UNTIL EndOfEvalFile
        MOVE InCountryName TO WorkCountryName
        MOVE InOccupationCode TO WorkOccupationCode
        MOVE InSiteEvaluation TO WorkSiteEvaluation
        RELEASE WorkSortRec
        READ EvalFormFile
            AT END SET EndOfEvalFile TO TRUE
        END-READ
    END-PERFORM
    CLOSE EvalFormFile.

GenerateHtmlReport.
    OPEN INPUT SortedEvalFile
    OPEN OUTPUT HtmlReportFile
    PERFORM WriteHtmlHeader

    READ SortedEvalFile
        AT END SET EndOfSortedFile TO TRUE
    END-READ

    PERFORM UNTIL EndOfSortedFile
        MOVE SrtCountryName TO CurrCountry
        MOVE 0 TO CountryVisitors
        MOVE 0 TO CountryEvalSum
        PERFORM ResetCountryOccupationCounts

        PERFORM UNTIL EndOfSortedFile OR SrtCountryName NOT = CurrCountry
            ADD 1 TO CountryVisitors
            ADD SrtSiteEvaluation TO CountryEvalSum
            ADD 1 TO TotalVisitors
            ADD SrtSiteEvaluation TO TotalEvalSum
            PERFORM TallyOccupationCode
            READ SortedEvalFile
                AT END SET EndOfSortedFile TO TRUE
            END-READ
        END-PERFORM

        PERFORM FindMostCommonOccupation
        COMPUTE CountryAvgRounded ROUNDED = CountryEvalSum / CountryVisitors
        IF CountryAvgRounded < 1
            MOVE 1 TO CountryAvgRounded
        END-IF
        IF CountryAvgRounded > 5
            MOVE 5 TO CountryAvgRounded
        END-IF
        MOVE EvalTextValue(CountryAvgRounded) TO CountryEvalText

        MOVE FUNCTION TRIM(CurrCountry) TO OutCountryName
        MOVE CountryVisitors TO EditCountryVisitors
        MOVE EditCountryVisitors TO OutCountryVisitors
        MOVE FUNCTION TRIM(BestOccName) TO OutBestOccName
        MOVE CountryEvalText TO OutCountryEvalText
        WRITE HtmlLine FROM HtmlDetailLine
    END-PERFORM

    IF TotalVisitors > 0
        COMPUTE OverallAvgRounded ROUNDED = TotalEvalSum / TotalVisitors
        IF OverallAvgRounded < 1
            MOVE 1 TO OverallAvgRounded
        END-IF
        IF OverallAvgRounded > 5
            MOVE 5 TO OverallAvgRounded
        END-IF
        MOVE EvalTextValue(OverallAvgRounded) TO OverallEvalText
    ELSE
        MOVE SPACES TO OverallEvalText
    END-IF

    MOVE TotalVisitors TO EditTotalVisitors
    MOVE EditTotalVisitors TO OutTotalVisitors
    WRITE HtmlLine FROM HtmlTotalLine1

    MOVE OverallEvalText TO OutOverallEvalText
    WRITE HtmlLine FROM HtmlTotalLine2

    PERFORM WriteHtmlFooter
    CLOSE SortedEvalFile
    CLOSE HtmlReportFile.

ResetCountryOccupationCounts.
    PERFORM VARYING SubIdx FROM 1 BY 1 UNTIL SubIdx > OccLoadedCount
        MOVE 0 TO TblCountryOccCnt(SubIdx)
    END-PERFORM.

TallyOccupationCode.
    PERFORM VARYING SubIdx FROM 1 BY 1 UNTIL SubIdx > OccLoadedCount
        IF TblOccCode(SubIdx) = SrtOccupationCode
            ADD 1 TO TblCountryOccCnt(SubIdx)
        END-IF
    END-PERFORM.

FindMostCommonOccupation.
    MOVE 0 TO BestOccCount
    MOVE "Unknown" TO BestOccName
    PERFORM VARYING SubIdx FROM 1 BY 1 UNTIL SubIdx > OccLoadedCount
        IF TblCountryOccCnt(SubIdx) > BestOccCount
            MOVE TblCountryOccCnt(SubIdx) TO BestOccCount
            MOVE TblOccName(SubIdx) TO BestOccName
        END-IF
    END-PERFORM.

WriteHtmlHeader.
    MOVE "<!DOCTYPE html><html><head><meta charset=""utf-8"">" TO HtmlLine
    WRITE HtmlLine
    MOVE "<title>CSIS Evaluation Form Report</title>" TO HtmlLine
    WRITE HtmlLine
    MOVE "<style>body{background:#FFFFFF;font-family:Segoe UI,Arial,sans-serif;margin:32px;}table{border-collapse:collapse;width:760px;}th,td{padding:8px 12px;text-align:left;}th{border-bottom:2px solid #222;background:#f4f6f8;}tr:nth-child(even){background:#fafafa;}</style>" TO HtmlLine
    WRITE HtmlLine
    MOVE "</head><body bgcolor=""#FFFFFF"">" TO HtmlLine
    WRITE HtmlLine
    MOVE "<h1 style=""text-align:center;"">CSIS Web Site<br>Evaluation Form Report</h1>" TO HtmlLine
    WRITE HtmlLine
    MOVE "<table align=""center""><thead><tr>" TO HtmlLine
    WRITE HtmlLine
    MOVE "<th>CountryName</th><th>Visitors</th><th>Occupation</th><th>Evaluation</th>" TO HtmlLine
    WRITE HtmlLine
    MOVE "</tr></thead><tbody>" TO HtmlLine
    WRITE HtmlLine.

WriteHtmlFooter.
    MOVE "</tbody></table></body></html>" TO HtmlLine
    WRITE HtmlLine.
"""

with open("EvalFormRpt.cbl", "w", encoding="utf-8") as f:
    f.write(code.lstrip("\n"))
print("Wrote EvalFormRpt.cbl successfully")