
// Copyright (C) 2013-2018 University of Amsterdam
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

import QtQuick
import QtQuick.Layouts
import JASP.Controls

Form
{
	columns:									1

	info:										qsTr("Attribute Agreement Analysis assesses the agreement between the operators' ratings and a known standard's ratings. One of the aims is thus to determine the accuracy of the investigated operators.")

	infoBottom: 								"## " + qsTr("References") + "\n"
		+ "- Duncan, A. J. (1986). Quality control and industrial statistics. Richard D. Irwin, Inc.; Automotive Industry Action Group (2005). Statistical process control (SPC) – Reference manual. AIAG.\n"
		+ "\n---\n## " + qsTr("R Packages") + "\n"
		+ "- jaspGraphs\n- ggplot2\n- tidyr\n- psych\n- irr\n"

	DropDown
	{
		name: 									"dataFormat"
		label: 									qsTr("Data format")
		id: 									dataFormat
		indexDefaultValue: 						0
		info:									qsTr("Layout of the data: all observations in one column (\"Single column\") or spread across rows with a subgroup index (\"Across rows\").")
		values:
		[
			{ label: qsTr("Single column"), value: "longFormat"},
			{ label: qsTr("Across rows"), value: "wideFormat"},
		]
	}

	VariablesForm
	{
		id:										variablesFormLongFormat
		visible:								dataFormat.currentValue == "longFormat"

		AvailableVariablesList
		{
			name:								"variablesFormLongFormat"
		}

		AssignedVariablesList
		{
			name:								"measurementLongFormat"
			title:								qsTr("Results")
			id:									measurementLongFormat
			singleVariable:						true
			allowedColumns:						["ordinal", "nominal"]
			info:								qsTr("The ratings made by the operators (nominal or ordinal columns).")
		}

		AssignedVariablesList
		{
			name:								"operatorLongFormat"
			title:								qsTr("Operator")
			singleVariable:						true
			allowedColumns:						["nominal"]
			info:								qsTr("The operators in the measurement system.")
		}

		AssignedVariablesList
		{
			name:								"partLongFormat"
			title:								qsTr("Part")
			singleVariable:						true
			allowedColumns:						["nominal"]
			info:								qsTr("The parts of the measurement system.")
		}

		AssignedVariablesList
		{
			name:								"standardLongFormat"
			title:								qsTr("Standard")
			singleVariable:						true
			allowedColumns:						["ordinal", "nominal"]
			info:								qsTr("The ratings by the known standard (optional; nominal or ordinal column).")
		}
	}

	VariablesForm
	{
		id:										variablesFormWideFormat
		visible:								dataFormat.currentValue == "wideFormat"

		AvailableVariablesList
		{
			name:								"variablesFormwideFormat"
		}

		AssignedVariablesList
		{
			name:								"measurementsWideFormat"
			title:								qsTr("Results")
			id:									measurementsWideFormat
			allowedColumns:						["ordinal", "nominal"]
			info:								qsTr("The ratings made by the operators, one column per repeated rating (nominal or ordinal columns).")
		}

		AssignedVariablesList
		{
			name:								"operatorWideFormat"
			title:								qsTr("Operator")
			singleVariable:						true
			allowedColumns:						["nominal"]
			info:								qsTr("The operators in the measurement system.")
		}

		AssignedVariablesList
		{
			name:								"partWideFormat"
			title:								qsTr("Part")
			singleVariable:						true
			allowedColumns:						["nominal"]
			info:								qsTr("The parts of the measurement system.")
		}

		AssignedVariablesList
		{
			name:								"standardWideFormat"
			title:								qsTr("Standard")
			singleVariable:						true
			allowedColumns:						["ordinal", "nominal"]
			info:								qsTr("The ratings by the known standard (optional; nominal or ordinal column).")
		}

	}

	Section
	{
		title:									qsTr("Kappa study")
		info:									qsTr("Kappa studies for binary data, quantifying rater agreement.")

		Group
		{
			title: 								qsTr("Tables")

			TextField
			{
				name: 							"positiveReference"
				label: 							qsTr("Positive reference:")
				id:								positiveReference
				enabled:						!kendallsTau.checked
				info:							qsTr("The rating category treated as positive in the kappa studies, as it is written in the results (for example, \"Yes\", \"Go\", \"Good\").")
			}

			RadioButtonGroup
			{
				name:							"positiveReferenceCategory"
				title:							qsTr("Positive reference is the")
				enabled:						!kendallsTau.checked && positiveReference.value != ""
				info:							qsTr("Whether the positive reference is the accept (good) or the reject (defect) category. The miss rate (bad part accepted) and false alarm rate (good part rejected) of the study effectiveness summary are computed relative to the accept category.") + " " + qsTr("The kappas and the effectiveness do not depend on this choice.")

				RadioButton
				{
					value:						"accept"
					label:						qsTr("Accept (good) category")
					checked:					true
				}

				RadioButton
				{
					value:						"reject"
					label:						qsTr("Reject (defect) category")
				}
			}

			CheckBox
			{
				name:							"cohensKappa"
				label: 							qsTr("Cohen's kappa (interrater kappa)")
				id:								cohenskappa
				enabled:						positiveReference.value != ""
				checked:						!positiveReference.value == ""
				info:							qsTr("Compute Cohen's kappa (interrater kappa) per operator.")
			}

			CheckBox
			{
				name: 							"fleissKappa"
				label: 							qsTr("Fleiss' kappa (multirater kappa)")
				id:								fleisskappa
				checked:						!positiveReference.value == ""
				enabled:						!kendallsTau.checked
				info:							qsTr("Compute Fleiss' kappa (multirater kappa) per operator.")

			}
		}
	}

	Section
	{
		title: 									qsTr("Tau study")
		info:									qsTr("Tau study for ordinal data.")

		CheckBox
		{
			name: 								"kendallsTau"
			label: 								qsTr("Kendall's tau")
			id:									kendallsTau
			info:								qsTr("Compute Kendall's tau-b between the operators and, if a standard is given, between each operator and the standard. Requires numeric or ordinal ratings with more than two distinct values. Ordinal ratings in text (e.g. poor < fair < good) are ranked by the order of their labels in the data, shown below the table; in the \"Across rows\" format the trial columns must have their labels in the same order. A standard in text must be ordinal, with its labels in the same order as text ratings.")
		}
	}
}
