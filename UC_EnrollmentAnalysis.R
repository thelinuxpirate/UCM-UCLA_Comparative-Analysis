# DSA001 Final Project | Enrollment Planning: UC Merced & UCLA
# Daniel Martinez, Lesly Pueblas
library(ggplot2)
colors <- c("UC Merced"="#AD91D6", "UCLA"="#79BCE8")
theme_set(theme_minimal(base_size=14))
dir.create("Figures", showWarnings=FALSE)

# Applications
ucm_apps <- read.csv("UC-Data/UCM_Applicants.csv", fileEncoding="UTF-8-BOM")
ucla_apps <- read.csv("UC-Data/UCLA_Applicants.csv", fileEncoding="UTF-8-BOM")

applicants <- rbind(
  data.frame(Campus="UC Merced", Year=ucm_apps$Academic.Yr,
             Applicants=ucm_apps$app.redacted.calc),
  data.frame(Campus="UCLA", Year=ucla_apps$Academic.Yr,
             Applicants=ucla_apps$app.redacted.calc)
)

# Admissions
ucm_admits <- read.csv("UC-Data/UCM_Admits.csv", fileEncoding="UTF-8-BOM")
ucla_admits <- read.csv("UC-Data/UCLA_Admits.csv", fileEncoding="UTF-8-BOM")

admits <- rbind(
  data.frame(Campus="UC Merced", Year=ucm_admits$Academic.Yr,
             Admits=ucm_admits$adm.redacted.calc),
  data.frame(Campus="UCLA", Year=ucla_admits$Academic.Yr,
             Admits=ucla_admits$adm.redacted.calc)
)

# Incoming Students
ucm_new <- read.csv("UC-Data/UCM_FreshmanEnrollment.csv", fileEncoding="UTF-8-BOM")
ucla_new <- read.csv("UC-Data/UCLA_FreshmanEnrollment.csv", fileEncoding="UTF-8-BOM")

enrollees <- rbind(
  data.frame(Campus="UC Merced", Year=ucm_new$Academic.Yr,
             Enrollees=ucm_new$enr.redacted.calc),
  data.frame(Campus="UCLA", Year=ucla_new$Academic.Yr,
             Enrollees=ucla_new$enr.redacted.calc)
)

# Historical Fall Enrollment
ucm_enrollment <- read.delim("UC-Data/UCM_FallEnrollmentHistory.csv",
                            fileEncoding="UTF-16LE")
ucla_enrollment <- read.delim("UC-Data/UCLA_FallEnrollmentHistory.csv",
                             fileEncoding="UTF-16LE")

ucm_enrollment$Campus <- "UC Merced"
ucla_enrollment$Campus <- "UCLA"
enrollment <- rbind(ucm_enrollment, ucla_enrollment)

# rename columns and remove commas before converting to numbers
names(enrollment) <- c("Year", "Total", "Undergraduate", "Graduate",
                       "HealthScience", "Campus")
enrollment$Total <- as.numeric(gsub(",", "", enrollment$Total))
enrollment$Undergraduate <- as.numeric(gsub(",", "", enrollment$Undergraduate))
enrollment$Graduate <- as.numeric(gsub(",", "", enrollment$Graduate))
enrollment$HealthScience <- as.numeric(gsub(",", "", enrollment$HealthScience))

# compare both campuses from 2005 onward
enrollment <- subset(enrollment, Year >= 2005 & !is.na(Total))

# combine data by campus and year
admissions <- merge(applicants, admits, by=c("Campus", "Year"))
admissions$AdmissionRate <- admissions$Admits / admissions$Applicants

annual <- merge(admissions, enrollment, by=c("Campus", "Year"))
annual <- merge(annual, enrollees, by=c("Campus", "Year"), all.x=TRUE)

print(annual)

p1 <- ggplot(enrollment, aes(Year, Undergraduate, color=Campus)) +
  geom_line() + geom_point() +
  scale_color_manual(values=colors) +
  labs(title="Undergraduate enrollment since 2005", x="Fall year", y="Undergraduate students", color=NULL,
       caption="Source: UC Historical Fall Enrollment")
print(p1)
ggsave("Figures/01_enrollment.png", p1, width=9, height=5, dpi=300)

latest <- 2025
p2 <- ggplot(subset(admissions, Year == latest),
             aes(Campus, AdmissionRate * 100, fill=Campus)) +
  geom_col() +
  scale_fill_manual(values=colors) +
  labs(title=paste("Admission rates in", latest), x=NULL, y="Admission rate (%)",
       caption="Source: UC Undergraduate Admissions Summary") + theme(legend.position="none")
print(p2)
ggsave("Figures/02_admission_rates.png", p2, width=9, height=5, dpi=300)

p3 <- ggplot(annual, aes(Applicants, Undergraduate, color=Campus)) +
  geom_point(size=3) +
  scale_color_manual(values=colors) +
  labs(title="Student demand versus campus enrollment, 2017–2025", x="Annual applicants", y="Total undergraduate enrollment", color=NULL,
       caption="Each point is a campus-year. Sources: UC Admissions and Fall Enrollment")
print(p3)
ggsave("Figures/03_demand_vs_enrollment.png", p3, width=9, height=5, dpi=300)

# skip the header row; columns 1, 2 and 11 are institution, measure and 2025
ucm_school <- read.delim("UC-Data/UCM_UnderGradAdmissions.csv",
                         fileEncoding="UTF-16LE", header=FALSE, skip=1)
ucla_school <- read.delim("UC-Data/UCLA_UnderGradAdmissions.csv",
                          fileEncoding="UTF-16LE", header=FALSE, skip=1)

ucm_school$Campus <- "UC Merced"
ucla_school$Campus <- "UCLA"
school <- rbind(ucm_school, ucla_school)

# keep only the published percentage rows
school <- subset(school, grepl("percent", V2))
school$Institution <- school$V1
school$Share <- as.numeric(gsub("%", "", school$V11))

p4 <- ggplot(subset(school, !is.na(Share)), aes(Institution, Share, fill=Campus)) + geom_col(position="dodge") + coord_flip() +
  scale_fill_manual(values=colors) +
  labs(title=paste("Admitted students by prior institution type,", latest), x=NULL, y="Share of admits (%)", fill=NULL,
       caption="Source: UC Undergraduate Admissions Summary; rounded published percentages")
print(p4)
ggsave("Figures/04_institution_type.png", p4, width=9, height=5, dpi=300)

p5 <- ggplot(enrollees, aes(Year, Enrollees, color=Campus)) +
  geom_line() + geom_point() +
  scale_color_manual(values=colors) +
  labs(title="Incoming enrollment, 2017–2025", x="Year",
       y="Reported enrollees", color=NULL,
       caption="Source: UC Undergraduate Admissions Summary; confirm applicant-type filters")
print(p5)
ggsave("Figures/05_incoming_enrollment.png", p5, width=9, height=5, dpi=300)

summary_data <- subset(annual, Year %in% c(2017, 2024, 2025))
summary_data$AdmissionRate <- round(summary_data$AdmissionRate * 100, 1)
print(summary_data[c("Campus", "Year", "Applicants", "Admits",
                           "AdmissionRate", "Enrollees", "Undergraduate", "Total")])
# compare undergraduate enrollment in the first and last years
print(subset(enrollment, Year %in% c(min(Year), max(Year))))

ucm_2024 <- subset(annual, Campus == "UC Merced" & Year == 2024)
ucm_2025 <- subset(annual, Campus == "UC Merced" & Year == 2025)
print(round((ucm_2025$Applicants / ucm_2024$Applicants - 1) * 100, 1))
print(round((ucm_2025$Undergraduate / ucm_2024$Undergraduate - 1) * 100, 1))