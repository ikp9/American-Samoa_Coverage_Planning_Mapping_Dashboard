# End-to-end synthetic import/export test. Runs in a temporary project copy.
# Rscript tests/test_pipeline.R
source("config.R")
source("R/as_functions.R")
source("R/as_schedule.R")
source("R/run_analysis.R")
source("R/prepare_data.R")
fixture<-if(nzchar(Sys.getenv("AS_TEST_FIXTURE_DIR")))Sys.getenv("AS_TEST_FIXTURE_DIR") else tempfile("as-pipeline-")
dir.create(fixture,recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(fixture,"data","Raw Patient Data"),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(fixture,"www"),recursive=TRUE,showWarnings=FALSE)
invisible(file.copy("R",fixture,recursive=TRUE,overwrite=TRUE))
invisible(file.copy(c("config.R","app.R","AS_Coverage_Planning_Mapping_Dashboard.Rproj"),fixture,overwrite=TRUE))
invisible(file.copy("www/styles.css",file.path(fixture,"www"),overwrite=TRUE))
invisible(file.copy(c("data/American_Samoa_GIS_Demographics.xlsx","data/CVX Codes.xlsx"),file.path(fixture,"data"),overwrite=TRUE))
invisible(file.create(file.path(fixture,".here")))
at<-as.Date("2026-09-30")
ages<-c(2,4,6,12,15,20,25,39,50,65,77,20)
ids<-paste0("PRIVATE_ID_",seq_along(ages))
births<-month_date(at,-ages)
names<-paste0("SYNTHETIC PERSON ",seq_along(ages)," (",ids,")")
roster<-data.frame(`Patient Name`=names,DOB=births,`Clinic Status`="ACTIVE",
  County="Pago Pago",City="Pago Pago",Clinic=c(rep("Tualauta Clinic",10),"Lealataua Clinic","Unknown clinic"),
  `Unexpected Sensitive Field`=rep("SHOULD_NEVER_EXPORT",12),check.names=FALSE)
rr<-data.frame(`Patient Name`=names,City=c("AUNUU","TAFUNA","FAGAIMA","GATAIVAI","TAFUNA","AFONO",
  "TAFUNA","FAGATOGO","OFU","NUUULI","not in crosswalk","MALAELOA"),County="Pago Pago",
  `Immunization Recommendations`="DTAP (4); MMR (2); PCV (4); RSV",check.names=FALSE)
rows<-list(); j<-0L
add_event<-function(i,cvx,m) {
  date<-month_date(births[i],m)
  if(date<=at) {
    j<<-j+1L;rows[[j]]<<-data.frame(`Patient Name`=names[i],`Vaccination Code ID`=cvx,
      `Vaccination Date`=date,check.names=FALSE)
  }
}
for(i in seq_along(ages)) {
  for(m in c(2,4,6,15))add_event(i,"20",m)
  for(m in c(2,4,6))add_event(i,"10",m)
  for(m in c(2,4,6,12)) {add_event(i,"48",m);add_event(i,"133",m)}
  for(m in c(0,2,6))add_event(i,"08",m)
  add_event(i,"03",12);add_event(i,"21",12);add_event(i,"83",12)
  for(m in c(2,4))add_event(i,"119",m)
}
add_event(6,"146",2);add_event(6,"110",4)
add_event(6,"306",2);add_event(6,"33",15);add_event(6,"28",15)
add_event(6,"999999",16)
details<-dplyr::bind_rows(rows)
# Duplicate same-date record must not add an antigen dose.
details<-dplyr::bind_rows(details,details[1,])
details<-dplyr::bind_rows(details,data.frame(`Patient Name`=names[6],`Vaccination Code ID`="03",
  `Vaccination Date`=at+1,check.names=FALSE))
# These active roster children are outside the 2-83-month analysis cohort.
# Their Details administrations must remain in the full-report product audit.
outside_names<-c("SYNTHETIC OUTSIDE (OUTSIDE_84)","SYNTHETIC OUTSIDE (OUTSIDE_1)")
outside_roster<-roster[c(1,1),]
outside_roster$`Patient Name`<-outside_names
outside_roster$DOB<-month_date(at,c(-84,-1))
roster<-dplyr::bind_rows(roster,outside_roster)
details<-dplyr::bind_rows(details,data.frame(`Patient Name`=outside_names[1],
  `Vaccination Code ID`="146",`Vaccination Date`=at-400,check.names=FALSE))
raw_dir<-file.path(fixture,"data","Raw Patient Data")
openxlsx::write.xlsx(roster,file.path(raw_dir,"Patient Roster_test.xlsx"))
openxlsx::write.xlsx(rr,file.path(raw_dir,"Reminder Recall_test.xlsx"))
openxlsx::write.xlsx(details,file.path(raw_dir,"Patient Details with Services_test.xlsx"))
result<-run_as_analysis(project_dir=fixture,analysis_date=at)
check<-function(value,label)if(!isTRUE(value))stop("FAILED: ",label)
check(all(file.exists(result$paths)),"All expected output workbooks exist")
check(result$run_qa$Value[result$run_qa$Measure=="Active children aged 2-83 months"]==12,"Denominator has one child per roster ID")
den<-result$tables[["IIS Denominator"]]
check(den$`Children (n)`[den$`Island/Atoll`=="American Samoa Total"]==12,"IIS territory total reconciles")
check(sum(den$`Children (n)`[den$`Island/Atoll`!="American Samoa Total"])==12,"County totals reconcile without geography duplication")
deid<-readxl::read_excel(result$paths[["deid"]])
check(!any(grepl("name|contact|address|birth|^dob$|unexpected",names(deid),ignore.case=TRUE)),"Allowlist excludes unrecognized identifiers")
check(!any(vapply(deid,function(x)any(grepl("PRIVATE_ID_|SHOULD_NEVER_EXPORT|SYNTHETIC PERSON",as.character(x))),logical(1))),"No source identifiers or free text in deidentified workbook")
patient<-readr::read_csv(file.path(fixture,"data","patient_dashboard.csv"),show_col_types=FALSE)
check(!any(grepl("rsv|nirsevimab|clesrovimab",names(patient),ignore.case=TRUE)),"Excluded antigen absent from dashboard")
check(nrow(patient)==12,"Dashboard child count reconciles")
full<-readxl::read_excel(result$paths[["full"]])
check(!any(full$patient_id %in% c("OUTSIDE_84","OUTSIDE_1")),"Early cohort filtering excludes children below 2 or above 83 months")
for(name in names(result$tables))check(!any(grepl("RSV",as.matrix(result$tables[[name]]),ignore.case=TRUE)),paste("Excluded antigen absent from",name))
check(!any(grepl("RSV",as.matrix(result$product_audit),ignore.case=TRUE)),"Excluded antigen absent from product-use audit")
expected<-list(
  `IIS Denominator`=c("Island/Atoll","District","County","Children (n)"),
  `Reminder by Village`=c("Island/Atoll","District","County","Village","Children on Reminder/Recall (n)"),
  `Needs by Vaccine`=c("Island/Atoll","District","County","Village","Vaccine Type","Children Due (n)"),
  `Products Needed`=c("Island/Atoll","District","County","Village","Vaccine Product","Doses Needed (n)"),
  `UTD by Village`=c("Island/Atoll","District","County","Village","Denominator","Children UTD (n)","Children UTD (%)"),
  `Coverage 19-35 Months`=c("Island/Atoll","District","County","Vaccine","Denominator","Children UTD (n)","Children UTD (%)"),
  `Series 19-35 Months`=c("Island/Atoll","District","County","Series","Denominator","Children UTD (n)","Children UTD (%)"))
for(name in names(expected))check(identical(names(result$tables[[name]]),expected[[name]]),paste("Requested columns:",name))
dose_header<-names(readxl::read_excel(result$paths[["tables"]],sheet="Dose Coverage",skip=2,n_max=1))
check(identical(gsub("\\r", "", dose_header),c("Vaccine Dose",paste0(AS_AGE_LEVELS,"\n(n = ",c(1,1,1,2,3,1,1,1,1),")"))),
  "Dose Coverage retains the territory-wide age matrix and cohort denominators")
community<-readr::read_csv(file.path(fixture,"data","community_summary.csv"),show_col_types=FALSE)
check(sum(community$child_population)==12,"Community child counts reconcile")
priority_path<-result$paths[["village_priority"]]
priority_export<-readxl::read_excel(priority_path,sheet="Village scores",skip=2)
check(nrow(priority_export)==nrow(community),"Village priority workbook retains every dashboard community")
check(all(priority_export$county==community$county & priority_export$district==community$district &
  priority_export$village==community$village & priority_export$priority_rank==community$priority_rank),
  "Village priority workbook preserves county splits and ranking order")
check(all(priority_export$priority_score==community$priority_score),"Village priority workbook scores match the dashboard")
check(identical(priority_export$priority_group,community$priority_group),"Village workbook uses reviewed priority groups")
check(identical(names(priority_export),names(village_priority_export(community))),"Village workbook uses the requested indicator order")
check(!any(grepl("patient_id|name|contact|address|birth|^dob$",names(priority_export),ignore.case=TRUE)),
  "Village priority workbook contains aggregate indicators only")
tafuna<-community[community$village=="Tafuna",]
check(length(unique(tafuna$population))==1,"Alias rows use one parent-village population value")
check(any(result$product_audit$cvx=="146") && any(result$product_audit$cvx=="110"),"Combination frequency audit includes observed products")
check(result$product_audit$`Administrations (n)`[result$product_audit$cvx=="146"]==2,
  "Product audit retains the Details administration outside the age cohort")
check(any(result$cvx_issues$issue=="After analysis date (excluded)"),"Future administrations excluded and flagged")
check(any(result$cvx_issues$issue=="Unmapped CVX (excluded)"),"Unknown CVX excluded and flagged")
check(deid$mmr_count[deid$age_months==20][1]==1,"Future MMR does not inflate coverage")
progress_path<-file.path(fixture,"data","Analytic Code Output","American_Samoa_Analysis_Progress.log")
progress_text<-readLines(progress_path)
check(any(grepl("Children assessed: 12 / 12",progress_text,fixed=TRUE)),"Live progress reports cohort completion")
check(grepl("COMPLETE",tail(progress_text,1),fixed=TRUE),"Successful run ends with COMPLETE in the progress log")
# Repeat with the two report roles. A newer ALLVAX file and legacy report must
# not displace the explicitly labelled Routine file for membership.
routine<-rr[1:10,]
routine$City[1]<-"PAGO PAGO"
allvax<-rr
allvax$`Immunization Recommendations`<-"COVID-19; Influenza"
allvax<-dplyr::bind_rows(allvax,allvax[12,])
routine_path<-file.path(raw_dir,"RR_ALL_0-7_101926_Routine.xlsx")
allvax_path<-file.path(raw_dir,"RR_ALL_0-7_101926_ALLVAX.xlsx")
openxlsx::write.xlsx(routine,routine_path)
openxlsx::write.xlsx(allvax,allvax_path)
Sys.setFileTime(allvax_path,Sys.time()+60)
Sys.setFileTime(file.path(raw_dir,"Reminder Recall_test.xlsx"),Sys.time()+120)
dual<-run_as_analysis(project_dir=fixture,analysis_date=at)
dual_full<-readxl::read_excel(dual$paths[["full"]])
dual_deid<-readxl::read_excel(dual$paths[["deid"]])
dual_dashboard<-readr::read_csv(file.path(fixture,"data","patient_dashboard.csv"),show_col_types=FALSE)
check(basename(dual$input_files[["Reminder"]])==basename(routine_path),"Routine file wins over newer ALLVAX and legacy reports")
check(basename(dual$input_files[["GeographyReminder"]])==basename(allvax_path),"ALLVAX file selected for residence")
check(nrow(dual_full)==12 && !anyDuplicated(dual_full$patient_id),"Two report linkage retains one row per roster child")
check(sum(dual_full$onreminder)==10 && sum(dual_deid$onreminder)==10 && sum(dual_dashboard$onreminder)==10,
  "Full, deidentified, and dashboard reminder flags use routine membership only")
check(all(dual_full$onreminder[dual_full$patient_id %in% ids[11:12]]==0),"ALLVAX-only children are not on routine reminder")
check(dual_full$village[dual_full$patient_id==ids[1]]=="Aunu'u","ALLVAX residence takes precedence over routine residence")
check(dual_full$village[dual_full$patient_id==ids[12]]!="Unknown","ALLVAX-only child gains residence")
check(!any(grepl("COVID|Influenza",dual_full$immunization_recommendations),na.rm=TRUE),"ALLVAX recommendations never enter private dataset")
dual_operational<-readxl::read_excel(dual$paths[["operational"]])
check(!any(grepl("COVID|Influenza",dual_operational$immunization_recommendations),na.rm=TRUE),"Operational recommendation text stays routine-only")
check(identical(full[order(full$patient_id),unname(AS_VACCINE_NEED_MAP)],
  dual_full[order(dual_full$patient_id),unname(AS_VACCINE_NEED_MAP)]),"ALLVAX does not alter calculated routine vaccine needs")
reminder_table<-dual$tables[["Reminder by Village"]]
check(reminder_table$`Children on Reminder/Recall (n)`[reminder_table$`Island/Atoll`=="American Samoa Total"]==10,
  "Reminder table excludes ALLVAX-only children")
# November exports put the report role before the date. Both role placements
# must select the same inputs and preserve all vaccination flags/denominators.
routine_new<-file.path(raw_dir,"RR_ALL_0-7_ROUTINE_112526.xlsx")
allvax_new<-file.path(raw_dir,"RR_ALL_0-7_ALLVAX_112526.xlsx")
check(file.rename(routine_path,routine_new) && file.rename(allvax_path,allvax_new),"Rename synthetic reports")
routine_path<-routine_new; allvax_path<-allvax_new
before_date<-run_as_analysis(project_dir=fixture,analysis_date=at,verbose=FALSE)
before_date_full<-readxl::read_excel(before_date$paths[["full"]])
check(basename(before_date$input_files[["Reminder"]])==basename(routine_path) &&
  basename(before_date$input_files[["GeographyReminder"]])==basename(allvax_path),
  "Role-before-date filenames select Routine and ALLVAX independently")
fields<-c("patient_id","village","onreminder",unname(AS_COVERAGE_MAP),unname(AS_VACCINE_NEED_MAP))
check(identical(dual_full[order(dual_full$patient_id),fields],
  before_date_full[order(before_date_full$patient_id),fields]),
  "Filename order preserves geography, membership, and vaccination status")
# Missing ALLVAX cities fall back to Routine; conflicting ALLVAX cities remain
# unresolved. Conflicts in the unused source do not discard ALLVAX residence.
city_routine<-data.frame(patient_id=c("A","B","C","C"),city=c("TAFUNA","TAFUNA","TAFUNA","AFONO"))
city_all<-data.frame(patient_id=c("A","B","B","C","D"),city=c(NA,"TAFUNA","AFONO","AUNUU","TAFUNA"))
city_link<-link_as_reminders(city_routine,city_all)
check(city_link$rr_city[city_link$patient_id=="A"]=="TAFUNA","Missing ALLVAX city falls back to routine")
check(is.na(city_link$rr_city[city_link$patient_id=="B"]) && city_link$rr_city_conflict[city_link$patient_id=="B"],
  "Conflicting ALLVAX residence stays unresolved")
check(city_link$rr_city[city_link$patient_id=="C"]=="AUNUU" && !city_link$rr_city_conflict[city_link$patient_id=="C"],
  "Unambiguous ALLVAX city supersedes routine source conflict")
check(city_link$onreminder[city_link$patient_id=="D"]==0,"ALLVAX-only ID cannot gain routine membership")
unlink(routine_path)
unlink(file.path(raw_dir,"Reminder Recall_test.xlsx"))
failed<-tryCatch({run_as_analysis(project_dir=fixture,analysis_date=at,verbose=FALSE);FALSE},error=function(e)TRUE)
check(failed,"ALLVAX alone cannot satisfy required routine input")
message("PASS: synthetic end-to-end workflow, requested table columns, reconciliation, and export privacy")
message("Synthetic fixture: ",fixture)
if(nzchar(Sys.getenv("AS_TEST_FIXTURE_MARKER")))writeLines(fixture,Sys.getenv("AS_TEST_FIXTURE_MARKER"))
