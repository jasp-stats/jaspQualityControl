import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Type 1 Instrument Capability")
		description:	qsTr("A dataset containing 50 consecutive measurements of the same master part.  <br><br> The example JASP file demonstrates the use of the Type 1 Instrument Capability.<br><br> <i>Real data.</i>")
		path:			"examples/Type1InstrumentCapability.jasp"
		dataFile:		"examples/Type1InstrumentCapability.csv"
	}

	DataFile
	{
		name:			qsTr("Linearity Study")
		description:	qsTr("A dataset containing 12 repeated measurements of five different parts and a reference value for each part.  <br><br> The example JASP file demonstrates the use of the Linearity Study.<br><br> <i>Synthetic data.</i>")
		path:			"examples/LinearityStudy.jasp"
		dataFile:		"examples/LinearityStudy.csv"
	}

	DataFile
	{
		name:			qsTr("Gauge r & R Study (Long Format)")
		description:	qsTr("A dataset containing measurements of ten different parts in the long format. Each part was measured three times each by three different operators.  <br><br> The example JASP file demonstrates the use of the Gauge r & R Study with long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/GaugerRLongFormat.jasp"
		dataFile:		"examples/GaugerRLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Gauge r & R Study (Wide Format)")
		description:	qsTr("A dataset containing measurements of ten different parts in the wide format. Each part was measured three times each by three different operators.  <br><br> The example JASP file demonstrates the use of the Gauge r & R Study with wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/GaugerRWideFormat.jasp"
		dataFile:		"examples/GaugerRWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Gauge r & R Study for Non-Replicable Measurement Systems (Long Format)")
		description:	qsTr("A dataset containing measurements of 15 different parts that represent the whole actual (or expected) range of variation from the manufacturing process. The measurements are done by destructive testing; hence each part can be measured only once. It is possible to identify a batch of parts enough alike that it is reasonable to consider them as if it is the same part. This means the measurement characteristic of interest is identical for each part in the batch is homogenous. This is important because the observed within-batch variation is used to estimate the repeatability of the measurement system. Each operator measures two parts from each batch.  The parts were randomised before measuring. The data are organised with all measurements in a single column. <br><br> The example JASP file demonstrates the use of the Gauge r & R (non replicable) with long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/GaugerRNestedLongFormat.jasp"
		dataFile:		"examples/GaugerRNestedLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Gauge r & R Study for Non-Replicable Measurement Systems  (Wide Format)")
		description:	qsTr("A dataset containing measurements of 15 different parts that represent the whole actual (or expected) range of variation from the manufacturing process. The measurements are done by destructive testing; hence each part can be measured only once. It is possible to identify a batch of parts enough alike that it is reasonable to consider them as if it is the same part. This means the measurement characteristic of interest is identical for each part in the batch is homogenous. This is important because the observed within-batch variation is used to estimate the repeatability of the measurement system. Each operator measures two parts from each batch.  The parts were randomised before measuring. The data are organised across rows. <br><br> The example JASP file demonstrates the use of the Gauge r & R (non replicable) with wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/GaugerRNestedWideFormat.jasp"
		dataFile:		"examples/GaugerRNestedWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Attribute Agreement Analysis (Long Format)")
		description:	qsTr("A dataset containing binary ratings (yes/no) of 15 different parts in the long format. Three raters rated each part three times.  <br><br> The example JASP file demonstrates the use of the Attribute Agreement Analyisis with long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/AttributesAgreementAnalysisLongFormat.jasp"
		dataFile:		"examples/AttributesAgreementAnalysisLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Attribute Agreement Analysis (Wide Format)")
		description:	qsTr("A dataset containing binary ratings (yes/no) of 15 different parts in the wide format. Three raters rated each part three times.  <br><br>  The example JASP file demonstrates the use of the Attribute Agreement Analyisis with wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/AttributesAgreementAnalysisWideFormat.jasp"
		dataFile:		"examples/AttributesAgreementAnalysisWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Range Method Study (Long Format)")
		description:	qsTr("A dataset containing two repeated measurements for five different parts in the long format.  <br><br> The example JASP file demonstrates the use of the Range Method Study with long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/RangeMethodDataLongFormat.jasp"
		dataFile:		"examples/RangeMethodDataLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Range Method Study (Wide Format)")
		description:	qsTr("A dataset containing two repeated measurements for five different parts in the wide format.  <br><br> The example JASP file demonstrates the use of the Range Method Study with wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/RangeMethodDataWideFormat.jasp"
		dataFile:		"examples/RangeMethodDataWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Variables Charts for Subgroups (Long Format)")
		description:	qsTr("A dataset containing 100 measurements made at 20 different timepoints in the long format. At each timepoint 5 measurements were made.  <br><br> The example JASP file demonstrates the use of the Variables Charts for Subgroups wiht long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/SubgroupChartLongFormat.jasp"
		dataFile:		"examples/SubgroupChartLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Variables Charts for Subgroups (Wide Format)")
		description:	qsTr("A dataset containing 100 measurements made at 20 different timepoints in the wide format. At each timepoint 5 measurements were made.  <br><br> The example JASP file demonstrates the use of the Variables Charts for Subgroups wiht wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/SubgroupChartWideFormat.jasp"
		dataFile:		"examples/SubgroupChartWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Variables Charts for Individuals")
		description:	qsTr("A dataset containing the yield for each month over one year. A column that specifies the stage for each month is added.  <br><br> The example JASP file demonstrates the use of the Variables Charts for Individuals.<br><br> <i>Synthetic data.</i>")
		path:			"examples/IndividualChartStages.jasp"
		dataFile:		"examples/IndividualChartStages.csv"
	}

	DataFile
	{
		name:			qsTr("Attributes Chart (P Chart)")
		description:	qsTr("A dataset containing the number of detected defects over 20 months and the corresponding (variable) sample sizes.  <br><br> The example JASP file demonstrates the use of the P chart of the Attributes Charts.<br><br> <i>Synthetic data.</i>")
		path:			"examples/PAttributesChart.jasp"
		dataFile:		"examples/PAttributesChart.csv"
	}

	DataFile
	{
		name:			qsTr("Attributes Chart (NP Chart)")
		description:	qsTr("A dataset containing the number of detected defects over 20 months and the corresponding (fixed) sample sizes.  <br><br> The example JASP file demonstrates the use of the NP chart of the Attributes Charts.<br><br> <i>Synthetic data.</i>")
		path:			"examples/NPAttributesChart.jasp"
		dataFile:		"examples/NPAttributesChart.csv"
	}

	DataFile
	{
		name:			qsTr("Process Capability Study (Long Format)")
		description:	qsTr("A dataset containing 100 measurements made at 20 different timepoints in the long format. At each timepoint 5 measurements were made.  <br><br> The example JASP file demonstrates the use of the Process Capability Study with long format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/ProcessCapabilityStudyLongFormat.jasp"
		dataFile:		"examples/ProcessCapabilityStudyLongFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Process Capability Study (Wide Format)")
		description:	qsTr("A dataset containing 100 measurements made at 20 different timepoints in the wide format. At each timepoint 5 measurements were made.  <br><br> The example JASP file demonstrates the use of the Process Capability Study with wide format data.<br><br> <i>Synthetic data.</i>")
		path:			"examples/ProcessCapabilityStudyWideFormat.jasp"
		dataFile:		"examples/ProcessCapabilityStudyWideFormat.csv"
	}

	DataFile
	{
		name:			qsTr("Analyze Design - Factorial Design")
		description:	qsTr("A dataset containing the yield of a machine operated under combinations of different settings.  <br><br> The example JASP file demonstrates the use of the Factorial Design Analysis.<br><br> <i>Synthetic data.</i>")
		path:			"examples/FactorialDesignAnalysis.jasp"
		dataFile:		"examples/FactorialDesignAnalysis.csv"
	}

	DataFile
	{
		name:			qsTr("Analyze Design - Response Surface Design")
		description:	qsTr("A dataset containing the measurements of ovality of the heat treated parts which were investigated with a statistically designed experiment with the objective of improving the yield.  <br><br> The example JASP file demonstrates the analysis of a response surface design.<br><br> <i>Real data.</i>")
		path:			"examples/ResponseSurfaceDesignAnalysis.jasp"
		dataFile:		"examples/ResponseSurfaceDesignAnalysis.csv"
	}
}
