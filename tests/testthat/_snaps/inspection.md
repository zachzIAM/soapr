# Client print and describe_operation wrap long signatures with hanging indents across width 80 and 200

    Code
      print(svc$client)
    Output
      <soapr::Client>
        SOAP: 1.1
        Endpoint: https://www.barraone.com:443/bdti/BDTInteractive
        Headers: 0 attached
        Operations (52):
          - GetExportJobStream(User: string, Client: string, Password: string,
            JobID: string)
          - Login(User: string, Client: string, Password: string)
          - LoginUserAgent(User: string, Client: string, Password: string,
            UserAgent: string)
          - GetColumnNames(Owner: string, FullColumnName: boolean)
          - GetCalcServers()
          - GetPositionsReport(Column: Column[], Grouping: Grouping[],
            CustomizeReportSetting: CustomizeReportSetting,
            SortCriteria: SortCriteria[])
          - GetPortfolioHistoryReport()
          - SubmitPositionsReport(Column: Column[], ReportSettings: KeyValue[])
          - SubmitRiskDecompReport(Column: Column[], ReportSettings: KeyValue[])
          - SubmitFEBReport(ReportSettings: KeyValue[])
          - SubmitStressTestPortfolioReport(Column: Column[], Scenarios: NameOwner[],
            ReportSettings: KeyValue[])
          - SubmitStressTestSummaryReport(Column: Column[], Scenarios: NameOwner[])
          - SubmitAllocationSelectionReport(Column: Column[],
            ReportSettings: KeyValue[])
          - RetrievePositionsReport(RequestId: string)
          - RetrieveReport(RequestId: string)
          - SetCurrentPortfolio(PortfolioName: string, PortfolioOwner: string)
          - CheckRequestStatus(RequestId: string)
          - SetCurrentSettings(CurrentSettings: CurrentSettings)
          - SetCurrentSettingsStoredAnalytics(CurrentSettingsStoredAnalytics:
            CurrentSettingsStoredAnalytics)
          - GetCurrentSettings(InclSessionOverride: boolean)
          ... and 32 more (use $describe_operation(name) to inspect)

---

    Code
      svc$client$describe_operation("SubmitStressTestPortfolioReport")
    Output
      <Operation: SubmitStressTestPortfolioReport>
        Signature: SubmitStressTestPortfolioReport(Column: Column[],
                   Scenarios: NameOwner[], ReportSettings: KeyValue[])
        SOAPAction: (none)
        Input: SubmitStressTestPortfolioReportInputMessage
        Output: SubmitStressTestPortfolioReportOutputMessage
                ({http://barra.com/cp/bdti}SubmitStressTestPortfolioReportResponse)
        Arguments:
          - Column: Column[]
          - Scenarios: NameOwner[]
          - ReportSettings: KeyValue[]

---

    Code
      svc$client$describe_operation("SetCurrentSettingsStoredAnalytics")
    Output
      <Operation: SetCurrentSettingsStoredAnalytics>
        Signature: SetCurrentSettingsStoredAnalytics(CurrentSettingsStoredAnalytics:
                   CurrentSettingsStoredAnalytics)
        SOAPAction: (none)
        Input: SetCurrentSettingsStoredAnalyticsInputMessage
        Output: SetCurrentSettingsStoredAnalyticsOutputMessage
                ({http://barra.com/cp/bdti}SetCurrentSettingsStoredAnalyticsResponse)
        Arguments:
          - CurrentSettingsStoredAnalytics: CurrentSettingsStoredAnalytics

---

    Code
      svc$client$describe_operation("SetCurrentSettingsKeyValStoredAnalytics")
    Output
      <Operation: SetCurrentSettingsKeyValStoredAnalytics>
        Signature: SetCurrentSettingsKeyValStoredAnalytics(
                     CurrentSettingsStoredAnalytics: KeyValue[])
        SOAPAction: (none)
        Input: SetCurrentSettingsKeyValStoredAnalyticsInputMessage
        Output: SetCurrentSettingsKeyValStoredAnalyticsOutputMessage
                ({http://barra.com/cp/bdti}SetCurrentSettingsKeyValStoredAnalyticsResponse)
        Arguments:
          - CurrentSettingsStoredAnalytics: KeyValue[]

