// Copyright (C) 2013-2023 University of Amsterdam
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
import JASP

Group
{
	title:		qsTr("Tests for control charts")
	info:		qsTr("Out-of-control tests used to flag special-cause variation. Choose a predefined test set (JASP defaults, Nelson laws, or Western Electric rules) or a custom selection in which each test can be individually enabled and its parameter adjusted.") + " "
		+ qsTr("JASP: the default set of tests. For charts of subgroups (e.g., X-bar & R or X-bar & s): Test 1; Test 2 (7 points); Test 3 (7 points). For charts of individuals (X-mR): additionally Test 5 (2 out of 3 points); Test 7 (15 points); Test 8 (8 points).") + " "
		+ qsTr("Nelson laws: Test 1; Test 2 (9 points); Test 3 (6 points); Test 4 (14 points); Test 5 (2 out of 3 points); Test 6 (4 out of 5 points); Test 7 (15 points); Test 8 (8 points).") + " "
		+ qsTr("Western Electric rules: Test 1; Test 2 (8 points); Test 5 (2 out of 3 points); Test 6 (4 out of 5 points).") + " "
		+ qsTr("Custom: select the tests to apply and modify the number of points N of each test.") + " "
		+ qsTr("Tests 5 to 8 are only applied to the chart of the central tendency (e.g., the X-bar or individuals chart); the range, standard deviation and moving range charts only use tests 1, 2, 3 and 4.")

	DropDown
	{
		name:									"testSet"
		label:									qsTr("Test set")
		id: 									testSet
		indexDefaultValue:						0
		info:									qsTr("Predefined set of out-of-control tests, or a custom selection that can be individually modified.")
		values: [
			{ label: qsTr("JASP"), value: "jaspDefault"},
			{ label: qsTr("Nelson laws"), value: "nelsonLaws"},
			{ label: qsTr("Western Electric rules"), value: "westernElectric"},
			{ label: qsTr("Custom selection"), value: "custom"}
		]
	}


	CheckBox
	{
		name: 								"rule1"
		label: 								qsTr("One point outside of control limits - Test 1: Beyond limit")
		checked:							true
		visible:							testSet.currentValue == "custom"
		info:								qsTr("Test 1 (beyond limit): flag one point beyond the control limits (a sporadic issue).")
	}

	CheckBox
	{
		name: 								"rule2"
		label: 								""
		checked:							true
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 2 (shift): flag N consecutive points on the same side of the central line (a mean shift).")

		IntegerField
		{
			name: 								"rule2Value"
			afterLabel:							qsTr("points in a row, on the same side of center line - Test 2: Shift")
			fieldWidth: 						25
			defaultValue: 						testSet.currentValue == "nelsonLaws" ? 9 : testSet.currentValue == "westernElectric" ? 8 : 7
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule3"
		label: 								""
		checked:							testSet.currentValue != "westernElectric"
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 3 (trend): flag N consecutive points all increasing or all decreasing (a trend).")

		IntegerField
		{
			name: 								"rule3Value"
			afterLabel:							qsTr("points in a row, all increasing or decreasing - Test 3: Trend")
			fieldWidth: 						25
			defaultValue: 						testSet.currentValue == "nelsonLaws" ? 6 : 7
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule4"
		label: 								""
		checked:							testSet.currentValue == "nelsonLaws" | testSet.currentValue == "custom"
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 4 (oscillation): flag N consecutive points alternating up and down.")

		IntegerField
		{
			name: 								"rule4Value"
			afterLabel:							qsTr("points in a row, alternating increase and decrease - Test 4: Oscillation")
			fieldWidth: 						25
			defaultValue: 						14
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule5"
		label: 								""
		checked:							true
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 5 (beyond 2 sigma, same side): flag when k out of k+1 consecutive points are more than two standard deviations from the central line on the same side (a shift).")

		IntegerField
		{
			name: 								"rule5Value"
			afterLabel:							qsTr("out of k+1 points > 2 std. dev. from center line (same side) - Test 5: Beyond 2 sigma, same side")
			fieldWidth: 						25
			defaultValue: 						2
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule6"
		label: 								""
		checked:							testSet.currentValue != "jaspDefault"
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 6 (beyond 1 sigma, same side): flag when k out of k+1 consecutive points are more than one standard deviation from the central line on the same side (a shift).")

		IntegerField
		{
			name: 								"rule6Value"
			afterLabel:							qsTr("out of k+1 points > 1 std. dev. from center line (same side) - Test 6: Beyond 1 sigma, same side")
			fieldWidth: 						25
			defaultValue: 						4
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule7"
		label: 								""
		checked:							testSet.currentValue == "nelsonLaws" | testSet.currentValue == "custom" | testSet.currentValue == "jaspDefault"
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 7 (reducing variation): flag N consecutive points within one standard deviation of the central line (hugging the central line).")

		IntegerField
		{
			name: 								"rule7Value"
			afterLabel:							qsTr("points in a row < 1 std. dev from center line (either side) - Test 7: Reducing variation")
			fieldWidth: 						25
			defaultValue: 						15
			min:								2
		}
	}

	CheckBox
	{
		name: 								"rule8"
		label: 								""
		checked:							testSet.currentValue == "nelsonLaws" | testSet.currentValue == "custom" | testSet.currentValue == "jaspDefault"
		visible:							testSet.currentValue == "custom"
		childrenOnSameRow:					true
		info:								qsTr("Test 8 (bimodal distribution): flag N consecutive points more than one standard deviation from the central line, on either side.")

		IntegerField
		{
			name: 								"rule8Value"
			afterLabel:							qsTr("points in a row > 1 std. dev from center line (either side) - Test 8: Bimodal distribution")
			fieldWidth: 						25
			defaultValue: 						8
			min:								2
		}
	}
}
