// The debug hover of ABL code: which text VS Code asks the debug adapter to evaluate.

import * as vscode from "vscode";

import { evaluatableRange } from "./evaluatableModel";

/**
 * Registers the provider of the text of a debug hover. VS Code evaluates the whole range that it
 * returns, so a hover over `my-var` evaluates `my-var` and never `my`, and a hover over a call
 * evaluates nothing, because the adapter reads references only.
 */
export function registerEvaluatableExpressions(): vscode.Disposable {
  return vscode.languages.registerEvaluatableExpressionProvider(
    { language: "abl" },
    {
      provideEvaluatableExpression(document, position) {
        const range = evaluatableRange(document.lineAt(position.line).text, position.character);
        if (range === undefined) {
          return undefined;
        }
        return new vscode.EvaluatableExpression(
          new vscode.Range(position.line, range.start, position.line, range.end),
        );
      },
    },
  );
}
