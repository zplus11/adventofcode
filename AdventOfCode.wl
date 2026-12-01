(* ::Package:: *)

AdventOfCode // ClearAll;
$SessionCredential = "AOC_SESSION";


(* ::Text:: *)
(*Get puzzle data for the specified year and day:*)


AdventOfCode[year_Integer, day_Integer] :=
	Module[
		{file, token, resp},
		
		file = FileNameJoin[{$UserBaseDirectory, "ApplicationData", "AdventOfCode",
			ToString[year], ToString[day] <> ".txt"}];
		If[FileExistsQ[file], Return[Import[file, "Text"]]];
		
		token = FirstCase[{SystemCredential[$SessionCredential], Environment[$SessionCredential]}, _String];
		If[MissingQ[token],
			Return[Failure["NoSession",
					<|"MessageTemplate" ->
						"Store your cookie with SystemCredential[\"AOC_SESSION\"] = " <>
						"\"...\" or set the AOC_SESSION environment variable."|>]]];
		
		resp = URLRead[HTTPRequest[
				"https://adventofcode.com/" <> ToString[year] <> "/day/" <> ToString[day] <> "/input",
					<|"Headers" -> {"Cookie" -> "session=" <> token,
						"User-Agent" -> "Wolfram Function Repository AdventOfCode (ResourceFunction)"}|>]];
		If[resp["StatusCode"] =!= 200,
			Return[Failure["HTTPError",
						<|"StatusCode" -> resp["StatusCode"],
							"Hint" -> "404: puzzle not unlocked; 400/302: expired or wrong session cookie"|>]]];
		Export[file, StringTrim[resp["Body"], "\n" ..], "Text", CreateIntermediateDirectories -> True];
		Import[file, "Text"]]


(* ::Text:: *)
(*Submit a solution:*)


AdventOfCode[year_Integer, day_Integer, part : 1 | 2, answer_] :=
	Module[
		{token, resp, body, msg},
		
		token = FirstCase[{SystemCredential["AOC_SESSION"], Environment["AOC_SESSION"]}, _String];
		If[MissingQ[token],
			Return[Failure["NoSession",
					<|"MessageTemplate" ->
						"Store your cookie with SystemCredential[\"AOC_SESSION\"] = " <>
						"\"...\" or set the AOC_SESSION environment variable."|>]]];
		
		resp = URLRead[HTTPRequest[
				"https://adventofcode.com/" <> ToString[year] <> "/day/" <> ToString[day] <> "/answer",
					<|"Method" -> "POST",
						"ContentType" -> "application/x-www-form-urlencoded",
						"Body" -> "level=" <> ToString[part] <> "&answer=" <> URLEncode[ToString[answer]],
						"Headers" -> {"Cookie" -> "session=" <> token,
						"User-Agent" -> "Wolfram Function Repository AdventOfCode (ResourceFunction)"}|>]];
		body = resp["Body"];
		
		msg = FirstCase[
			StringCases[body,
			RegularExpression["(?s)<article[^>]*>(.*?)</article>"] :> "$1"], _String, ""];
		msg = StringTrim @ StringReplace[msg, {
			RegularExpression["<[^>]*>"] -> "", "&nbsp;" -> " ", "&gt;" -> ">",
				"&lt;" -> "<", "&amp;" -> "&"}];
				
		Switch[
			Which[
				StringContainsQ[msg, "not the right answer"], "Wrong",
				StringContainsQ[msg, "the right answer"], "Correct",
				StringContainsQ[msg, "too recently"], "TooRecent",
				StringContainsQ[msg, "already complete"], "AlreadySolved",
				True, "Unknown"],
			"Correct", Success["CorrectAnswer", <|"MessageTemplate" -> "Correct answer!"|>],
			"AlreadySolved", Success["AlreadySolved", <|"MessageTemplate" -> "Puzzle already solved."|>],
			"Wrong", Failure["IncorrectAnswer", <|"MessageTemplate" -> "Incorrect answer."|>],
			"TooRecent", Failure["TooRecent", <|"MessageTemplate" -> "Please wait before submitting again."|>],
			_, Failure["UnknownResponse", <|"Message" -> msg|>]]]
