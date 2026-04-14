 ***************************************************
*****************************************************
*****                 Do-file                   *****
*****                                           *****
*****            Universität Bern               *****
*****         Institut für Soziologie           *****
*****                                           *****
*****         Frühjahrssemester 2026            *****
*****                                           *****
*****  Seminar: Angewandte Regressionsanalyse   *****
*****                                           *****
*****                 Übung  1                  *****
*****                                           *****
*****      Autor: Dr. Sebastian Mader-Eiler     *****
*****               27.02.2026                  *****
*****************************************************
 ***************************************************


*****************************************************************************************************************
* Themen:																									    *
* Bivariate und multiple OLS Regression, Transformationen, Polynome, Dummy Variablen und Interaktionenseffekte. *
*****************************************************************************************************************


*****************************************************
* Bearbeitet von:
* Name:
* Vorname:
*****************************************************


clear
capture log close
set more off, permanently
version 16.1

global datapath `""C:\Users\Luder\OneDrive - Universitaet Bern\Dokumente\UniBe - Politologie\FS26\Regressionsanalyse\Übung 1 Abgabe""'
cd $datapath

* Datensatz laden
use SHPss_2016.dta, clear


*************************************
*           Aufgabe 1               *
*************************************

*1a: Univariate Verteilungen von volwork_h und age
*------------------------------------------------------------
* Bevor wir die Verteilungen beschreiben, bereinigen wir die Daten:
* Negative Werte entstehen im SHP durch Antwortverweigerungen oder Filterfehler
* und sind inhaltlich nicht sinnvoll – sie werden daher als fehlende Werte behandelt.

	replace volwork_h = . if volwork_h < 0
	replace age       = . if age < 0

* tabstat liefert alle gewünschten Kennzahlen kompakt in einer Tabelle.
* So erhalten wir auf einen Blick Lagemasse, Streuung und die Form der Verteilung.

	tabstat volwork_h age, stats(n mean p50 sd range skewness) ///
	columns(statistics) varwidth(15) format(%9.3f)

	* Detaillierte Betrachtung für allfällige Auffälligkeiten
		sum volwork_h, d
		sum age, d


*1b: Bivariate OLS-Regression – Erklärt das Alter die Freiwilligenarbeit?
*------------------------------------------------------------
* Wir schätzen ein bivarieates Regressionsmodell, um zu sehen, ob und wie stark
* das Alter mit den monatlichen Freiwilligenstunden zusammenhängt.

	reg volwork_h age
	est sto m1b

	* i: Anpassungsgüte und Interpretation der Koeffizienten
	*    R² gibt an, wie viel Varianz in der Freiwilligenarbeit durch das Alter erklärt wird.
	*    Konstante (b0): Vorhergesagter Wert für age=0 – inhaltlich nicht sinnvoll,
	*    da niemand 0 Jahre alt ist (wird in 1c behoben).
	*    Alterskoeffizient (b1): Um wie viele Stunden verändert sich die Freiwilligenarbeit
	*    pro zusätzlichem Lebensjahr im Durchschnitt?

	* ii: Statistische Signifikanz
	*    Der p-Wert zeigt, ob der beobachtete Effekt mit hoher Wahrscheinlichkeit nicht
	*    durch Zufall entstanden ist. Bei p<0.05 verwerfen wir die Nullhypothese (kein Effekt).

	* iii: Inhaltliche Relevanz – Effektgrösse über z-Standardisierung einordnen
	*    Standardisierte Koeffizienten (beta) machen Effekte grössenunabhängig vergleichbar.
	*    Ein Wert nahe 0 signalisiert einen inhaltlich kleinen Effekt,
	*    unabhängig von der statistischen Signifikanz.

		egen volwork_h_z = std(volwork_h)
		egen age_z       = std(age)

		reg volwork_h_z age_z
		est sto m1b_z

	* Vergleich: unstandardisiert vs. z-standardisiert
		esttab m1b m1b_z, b(%6.3f) se star r2 n ///
		title("Modell 1b: Bivariate OLS – unstandardisiert vs. z-standardisiert")


*1c: Zentrierung des Alters – Konstante inhaltlich interpretierbar machen
*------------------------------------------------------------
* Wenn wir das Alter am Stichprobenmittelwert zentrieren (Mittelwert abziehen),
* repräsentiert die Konstante den vorhergesagten Wert für eine Person mit
* durchschnittlichem Alter – das ist eine realistische, im Datensatz vorkommende Person.
* Der Slope ändert sich durch die Zentrierung nicht.

	sum age
	gen age_cr = age - r(mean)

	reg volwork_h age_cr
	est sto m1c

	* Konstante: Für eine Person mit dem Durchschnittsalter beträgt die vorhergesagte
	*   monatliche Freiwilligenarbeitszeit b0 Stunden.
	* Alterskoeffizient: gleiche Interpretation wie in 1b.


*************************************
*           Aufgabe 2               *
*************************************

*2a: Grafische Analyse der abhängigen Variable
*------------------------------------------------------------
* Wir visualisieren die Verteilung der Freiwilligenstunden.
* Zeitnutzungsvariablen sind typischerweise stark rechtsschief:
* viele Personen leisten keine oder kaum Freiwilligenarbeit, wenige investieren sehr viel.

	hist volwork_h, percent kdensity normal ///
	xtitle("Stunden Freiwilligenarbeit pro Monat") ///
	title("Univariate Verteilung: Freiwilligenarbeit (volwork_h)")

	* i: Die Verteilung ist stark rechtsschief mit einem langen rechten Schwanz und
	*    einem grossen Anteil an Nullwerten. Eine OLS-Regression auf dieser Skala
	*    verletzt die Normalverteilungsannahme der Residuen.

	* ii: Log-Transformation für mehr Symmetrie
	*    Da volwork_h Nullwerte enthalten kann, addieren wir vor dem Logarithmieren +1,
	*    um ln(0) zu vermeiden. Die transformierte Variable misst den Effekt auf log-Skala.

		gen volwork_h_ln = ln(volwork_h + 1)

	hist volwork_h_ln, percent kdensity normal ///
	xtitle("ln(Stunden Freiwilligenarbeit + 1)") ///
	title("Verteilung nach Log-Transformation")


*2b: OLS-Regression mit log-transformierter abhängiger Variable
*------------------------------------------------------------
* Mit der log-transformierten AV schätzen wir dasselbe Modell wie in 1b.
* Die Interpretation ändert sich: b1 gibt näherungsweise die prozentuale Veränderung
* der Freiwilligenstunden pro zusätzlichem Lebensjahr an (b1*100%).
* Der exakte Wert lautet: (exp(b1)-1)*100 Prozent.

	reg volwork_h_ln age
	est sto m2b

	* Signifikanz: analog zu 1b über p-Wert beurteilen.


*************************************
*           Aufgabe 3               *
*************************************

*3a: Grafischer Ansatz – Ist der Alterseffekt tatsächlich nichtlinear?
*------------------------------------------------------------
* Bevor wir Polynome einsetzen, prüfen wir grafisch, ob die Beziehung zwischen
* Alter und Freiwilligenarbeit vom linearen Modell abweicht.
* Wir legen den linearen Fit, einen quadratischen Fit und einen flexiblen Lowess-Smoother
* (ohne vorausgesetzte Funktionsform) übereinander und vergleichen sie.

	scatter volwork_h age, msymbol(O) mlcolor(gs5) mfcolor(gs14) ///
	|| lfit  volwork_h age, lcolor(blue) ///
	|| qfit  volwork_h age, lcolor(red) ///
	|| lowess volwork_h age, lcolor(green) ///
	legend(order(2 "Linearer Fit" 3 "Quadratischer Fit" 4 "Lowess Fit")) ///
	xtitle("Alter") ytitle("Stunden Freiwilligenarbeit") ///
	title("Zusammenhang Alter und Freiwilligenarbeit – Funktionsform prüfen")

	* Was fällt auf? Falls der Lowess-Smoother eine Kurve beschreibt (z.B. umgekehrt
	* u-förmig) und deutlich vom linearen Fit abweicht, spricht das für eine
	* nichtlineare Spezifikation.


*3b: Polynomiale Modelle – Welche Ordnung passt am besten?
*------------------------------------------------------------
* Wir fügen schrittweise höhere Potenzen des Alters hinzu. Ein Polynom höherer Ordnung
* ist nur dann vorzuziehen, wenn der neue Term signifikant ist und adj. R² noch steigt.

	* Grad 1: lineares Modell (Basismodell aus 1b)
		reg volwork_h age
		est sto m3_p1

	* Grad 2: quadratisches Modell
		reg volwork_h c.age##c.age
		est sto m3_p2

	* Grad 3: kubisches Modell
		reg volwork_h c.age##c.age##c.age
		est sto m3_p3

	* Modellvergleich: Signifikanz der Terme und adj. R²
		esttab m3_p1 m3_p2 m3_p3, b(%6.3f) se star r2 ar2 n ///
		title("Polynomiale Modelle: Alterseffekt auf Freiwilligenarbeit")

	* Die angemessene Ordnung ist die, bei der der zuletzt hinzugefügte Term noch
	* signifikant ist und adj. R² noch steigt – danach bringt mehr Komplexität keinen Gewinn mehr.


*3c: Modellwahl – Linear oder nichtlinear?
*------------------------------------------------------------
* Auf Basis von 3a und 3b entscheiden wir uns für die Spezifikation, die den Zusammenhang
* inhaltlich und statistisch am besten abbildet, ohne das Modell unnötig zu verkomplizieren.
*
* [Begründung nach Ergebnissen: Falls der quadratische Term signifikant und adj. R²
*  höher als im linearen Modell -> quadratische Spezifikation bevorzugen.
*  Falls nicht, ist das lineare Modell die sparsamere und angemessenere Wahl.]


*3d: Quadratisches Modell – Grafik und Extremum des Alterseffekts
*------------------------------------------------------------
* Wir stellen den quadratischen Alterseffekt grafisch dar und berechnen das Extremum.
* Das Extremum liegt bei: age* = -b1 / (2 * b2)
* Ist b2 negativ (konkave Funktion), handelt es sich um ein Maximum –
* Freiwilligenarbeit steigt bis zu diesem Alter und nimmt danach ab.

	reg volwork_h c.age##c.age
	est sto m3d

	* i: Grafische Darstellung über predicted margins
	*    Wir visualisieren den erwarteten Verlauf der Freiwilligenstunden
	*    über das gesamte beobachtete Altersspektrum.
		sum age
		local agemin = r(min)
		local agemax = r(max)
		margins, at(age=(`agemin'(1)`agemax')) noatlegend
		marginsplot, recast(line) recastci(rarea) ///
		xtitle("Alter") ytitle("Vorhergesagte Stunden Freiwilligenarbeit") ///
		title("Quadratischer Alterseffekt auf Freiwilligenarbeit") ///
		plotopts(lpattern(solid) lwidth(medium) lcolor(dknavy))

	* ii: Extremum berechnen und Gesamteffekt interpretieren
	*    Koeffizienten direkt aus dem zuletzt geschätzten Modell auslesen.
		display "Extremum (Wendepunkt des Alterseffekts) bei Alter: " ///
		(-_b[age] / (2 * _b[c.age#c.age]))

	* Interpretation: Der Alterseffekt ist [konkav/konvex]. Freiwilligenarbeit
	*   [steigt/sinkt] zunächst mit dem Alter und erreicht bei ca. [Extremum] Jahren
	*   ihren [Höhe-/Tiefpunkt], danach [sinkt/steigt] sie wieder.


*************************************
*           Aufgabe 4               *
*************************************

*4a: Dummy-Variable Geschlecht – Männer=0, Frauen=1
*------------------------------------------------------------
* Wir rekodieren sex so, dass Männer die Referenzkategorie (0) bilden und Frauen
* den Wert 1 erhalten. Der Regressionskoeffizient misst dann den Unterschied
* von Frauen gegenüber Männern.

	fre sex
	recode sex (1=0 "Mann") (2=1 "Frau") (else=.), gen(sex_d)
	fre sex_d


*4b: Dummy-Variable Vereinsmitgliedschaft – Mitglieder=1, Nichtmitglieder=0
*------------------------------------------------------------
* Vereinsmitglieder erhalten den Wert 1 und bilden die aktive Gruppe.
* Nichtmitglieder (0) sind die Referenzkategorie.
* Anmerkung: Kodierung anhand des fre-Outputs prüfen und ggf. anpassen.

	fre clubs
	recode clubs (1=1 "Mitglied") (2=0 "Kein Mitglied") (else=.), gen(clubs_d)
	fre clubs_d


*4c: Drei Dummy-Variablen für Erwerbsstatus (wstat)
*------------------------------------------------------------
* Wir überführen den polytomen Erwerbsstatus in drei binäre Dummies.
* "Nicht erwerbstätig" (not in labor force) ist die Referenzkategorie –
* sie ergibt sich implizit, wenn alle drei Dummies den Wert 0 haben.
* Zunächst inspizieren wir die Kodierung von wstat.

	fre wstat
	* Anmerkung: Kodierungen bitte anhand des Outputs prüfen und ggf. anpassen.
	* Typische SHP-Kodierung:
	*   1=Vollzeit erwerbstätig, 2=Teilzeit erwerbstätig, 3=Selbstständig,
	*   4=Lehrling/Auszubildende, 5=Arbeitslos,
	*   6=Rentner/in, 7=Hausfrau/-mann, 8=Student/in, 9=Sonstiges

	* Dummy 1: Erwerbstätig (Vollzeit + Teilzeit + Selbstständig)
		gen wstat_emp = .
		replace wstat_emp = 0 if wstat != .
		replace wstat_emp = 1 if wstat == 1 | wstat == 2 | wstat == 3
		label define emp_lbl 0 "Nicht erwerbstätig" 1 "Erwerbstätig"
		label values wstat_emp emp_lbl

	* Dummy 2: Arbeitslos
		gen wstat_unemp = .
		replace wstat_unemp = 0 if wstat != .
		replace wstat_unemp = 1 if wstat == 5
		label define unemp_lbl 0 "Nicht arbeitslos" 1 "Arbeitslos"
		label values wstat_unemp unemp_lbl

	* Dummy 3: In Ausbildung (Lehrling oder Student/in)
		gen wstat_edu = .
		replace wstat_edu = 0 if wstat != .
		replace wstat_edu = 1 if wstat == 4 | wstat == 8
		label define edu_lbl 0 "Nicht in Ausbildung" 1 "In Ausbildung"
		label values wstat_edu edu_lbl

	* Plausibilitätsprüfung: keine Überschneidungen zwischen den Dummies
		tab wstat_emp  wstat_unemp
		tab wstat_emp  wstat_edu
		tab wstat_unemp wstat_edu


*4d: Multiple OLS-Regression mit Interaktionseffekt
*------------------------------------------------------------
* Wir schätzen die multiple Regression mit allen Prädiktoren.
* Der Interaktionsterm (##) testet, ob der Effekt der Vereinsmitgliedschaft
* für Männer und Frauen unterschiedlich gross ist.
* Referenzkategorie Erwerbsstatus: "nicht erwerbstätig" (not in labor force).

	reg volwork_h age wstat_emp wstat_unemp wstat_edu i.clubs_d##i.sex_d
	est sto m4d


*4e: Interpretation aller Regressionskoeffizienten inkl. stat. Signifikanz
*------------------------------------------------------------
* Alle Koeffizienten sind ceteris-paribus-Effekte, d.h. der Effekt eines Prädiktors
* unter Konstanthaltung aller anderen Variablen im Modell.
*
* Alter (age): Pro zusätzlichem Lebensjahr verändert sich die Freiwilligenarbeit
*   um b Stunden im Monat (c.p.). [Signifikanz: p-Wert beurteilen]
*
* Erwerbstätig (wstat_emp): Im Vergleich zu Nicht-Erwerbstätigen (Referenz) leisten
*   Erwerbstätige im Durchschnitt b Stunden mehr/weniger Freiwilligenarbeit (c.p.).
*
* Arbeitslos (wstat_unemp): Im Vergleich zu Nicht-Erwerbstätigen leisten Arbeitslose
*   im Durchschnitt b Stunden mehr/weniger Freiwilligenarbeit (c.p.).
*
* In Ausbildung (wstat_edu): Im Vergleich zu Nicht-Erwerbstätigen leisten Personen in
*   Ausbildung im Durchschnitt b Stunden mehr/weniger Freiwilligenarbeit (c.p.).
*
* Vereinsmitglied (1.clubs_d): Männliche Vereinsmitglieder leisten gegenüber männlichen
*   Nicht-Mitgliedern im Durchschnitt b Stunden mehr/weniger Freiwilligenarbeit (c.p.).
*
* Frau (1.sex_d): Frauen ohne Vereinsmitgliedschaft leisten im Vergleich zu Männern ohne
*   Vereinsmitgliedschaft im Durchschnitt b Stunden mehr/weniger Freiwilligenarbeit (c.p.).
*
* Interaktion (1.clubs_d#1.sex_d): Der Effekt der Vereinsmitgliedschaft ist für Frauen
*   um b Stunden grösser/kleiner als für Männer.


*4f: Grafische Darstellung des Interaktionseffekts
*------------------------------------------------------------
* Der Profilplot zeigt die vorhergesagten Freiwilligenstunden für alle vier Gruppen
* (Männer/Frauen × Vereinsmitglied/Nicht-Mitglied). Verlaufen die Linien nicht parallel,
* liegt ein Interaktionseffekt vor – der Einfluss der Vereinsmitgliedschaft hängt vom
* Geschlecht ab (oder umgekehrt).

	margins sex_d#clubs_d
	marginsplot, recast(scatter) ///
	xtitle("Vereinsmitgliedschaft (0=Nein, 1=Ja)") ///
	ytitle("Vorhergesagte Stunden Freiwilligenarbeit") ///
	title("Interaktionseffekt: Vereinsmitgliedschaft × Geschlecht") ///
	legend(order(1 "Männer" 2 "Frauen"))

	* Zahlenmässige Geschlechterunterschiede je nach Vereinsmitgliedschaft
	* margins, dydx() berechnet wie gross der Unterschied Frauen vs. Männer in jeder Gruppe ist.
		margins, dydx(sex_d) over(clubs_d)

	* Interpretation: Ist der Interaktionsterm (p-Wert aus 4d) signifikant (p<0.05),
	* unterscheidet sich der Effekt der Vereinsmitgliedschaft statistisch bedeutsam
	* zwischen Männern und Frauen.


*************************************
*           Aufgabe 5               *
*************************************

*5: Mediationsanalyse – Erklärt generalisiertes Vertrauen den Alterseffekt?
*------------------------------------------------------------
* Wir prüfen, ob das generalisierte Vertrauen (gtrust, 0–10) den Zusammenhang zwischen
* Alter und Freiwilligenarbeit mediiert – d.h. ob ein Teil des Alterseffekts dadurch
* erklärt wird, dass ältere Menschen mehr Vertrauen haben und deshalb mehr Freiwilligenarbeit leisten.
*
* Methodisch folgen wir Baron und Kenny (1986):
* Bedingung 1: Alter beeinflusst Freiwilligenarbeit.
* Bedingung 2: Alter beeinflusst generalisiertes Vertrauen.
* Bedingung 3: Wenn Vertrauen kontrolliert wird, sinkt der Alterseffekt auf Freiwilligenarbeit.

	* Negative Werte in gtrust als Missings behandeln
		replace gtrust = . if gtrust < 0

	* Modell 1 – Bedingung 1: Effekt von Alter auf Freiwilligenarbeit
		reg volwork_h age
		est sto m5_1

	* Modell 2 – Bedingung 2: Effekt von Alter auf generalisiertes Vertrauen
		reg gtrust age
		est sto m5_2

	* Modell 3 – Bedingung 3: Alters- und Vertrauenseffekt gleichzeitig
	*   Wenn der Alterskoeffizient kleiner wird als in M1, deutet das auf
	*   eine (partielle) Mediation durch Vertrauen hin.
		reg volwork_h age gtrust
		est sto m5_3

	* Koeffizientenplot für alle drei Modelle
	* Der Plot veranschaulicht, ob und wie stark der Alterseffekt schrumpft,
	* sobald Vertrauen als Mediator berücksichtigt wird.
	* ssc install coefplot  // falls noch nicht installiert

		coefplot m5_1 m5_2 m5_3, msymbol(O) mlabel xline(0) ///
		xtitle("Effektgrösse (OLS-Koeffizient)") ytitle("Prädiktoren") ///
		ciopts(recast(rcap)) drop(_cons) ///
		coeflabels(age = "Alter" gtrust = "Generalisiertes Vertrauen") ///
		format(%3.2f) ///
		legend(order(2 "M1: Alter → Freiwilligenarbeit" ///
		             4 "M2: Alter → Vertrauen" ///
		             6 "M3: Alter + Vertrauen → Freiwilligenarbeit")) ///
		title("Koeffizientenplot: Mediationsanalyse (Baron & Kenny 1986)")

	* Interpretation: Falls der Alterskoeffizient in M3 deutlich kleiner ist als in M1
	* und Vertrauen in M3 einen signifikanten Effekt hat (p<0.05),
	* schliesst man auf eine partielle Mediation durch generalisiertes Vertrauen.
