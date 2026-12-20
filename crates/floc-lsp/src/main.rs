mod completions;
mod document;
mod hover;
mod index;
mod line_index;
mod navigation;
mod outline;
#[cfg(test)]
mod test_util;

use std::collections::HashMap;
use std::sync::Arc;

use tokio::sync::RwLock;
use tower_lsp_server::jsonrpc::{Error, Result};
use tower_lsp_server::ls_types::*;
use tower_lsp_server::{Client, LanguageServer, LspService, Server};

use crate::completions::{
    function_completion_items, keyword_completion_items, variable_completion_items,
};
use crate::document::{Document, analyze_source};
use crate::index::RefKind;

#[derive(Debug)]
struct Backend {
    client: Client,
    documents: RwLock<HashMap<Uri, Arc<Document>>>,
}

impl Backend {
    fn new(client: Client) -> Self {
        Self {
            client,
            documents: Default::default(),
        }
    }

    async fn get_document(&self, uri: &Uri) -> Option<Arc<Document>> {
        let docs = self.documents.read().await;
        docs.get(uri).map(Arc::clone)
    }

    /// The document and the cursor offset in it.
    async fn at(&self, position: &TextDocumentPositionParams) -> Option<(Arc<Document>, usize)> {
        let doc = self.get_document(&position.text_document.uri).await?;
        let offset = doc.pos_to_offset(position.position);
        Some((doc, offset))
    }

    async fn update_diagnostic(&self, diagnostics: Vec<Diagnostic>, uri: Uri) {
        // An empty list clears previously reported diagnostics.
        self.client
            .publish_diagnostics(uri, diagnostics, None)
            .await;
    }
}

impl LanguageServer for Backend {
    async fn initialize(&self, _: InitializeParams) -> Result<InitializeResult> {
        Ok(InitializeResult {
            capabilities: ServerCapabilities {
                text_document_sync: Some(TextDocumentSyncCapability::Kind(
                    TextDocumentSyncKind::FULL,
                )),
                completion_provider: Some(CompletionOptions::default()),
                hover_provider: Some(HoverProviderCapability::Simple(true)),
                document_highlight_provider: Some(OneOf::Left(true)),
                definition_provider: Some(OneOf::Left(true)),
                references_provider: Some(OneOf::Left(true)),
                rename_provider: Some(OneOf::Right(RenameOptions {
                    prepare_provider: Some(true),
                    work_done_progress_options: Default::default(),
                })),
                document_symbol_provider: Some(OneOf::Left(true)),
                folding_range_provider: Some(FoldingRangeProviderCapability::Simple(true)),
                ..Default::default()
            },
            ..Default::default()
        })
    }

    async fn initialized(&self, _: InitializedParams) {
        self.client
            .log_message(MessageType::INFO, "server initialized!")
            .await;
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        let uri = params.text_document.uri;
        let (document, diagnostics) = analyze_source(params.text_document.text);

        self.documents.write().await.insert(uri.clone(), document);
        self.update_diagnostic(diagnostics, uri).await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        if let Some(change) = params.content_changes.into_iter().next() {
            let uri = params.text_document.uri;
            let (document, diagnostics) = analyze_source(change.text);

            self.documents.write().await.insert(uri.clone(), document);
            self.update_diagnostic(diagnostics, uri).await;
        }
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        let uri = params.text_document.uri;
        self.documents.write().await.remove(&uri);
        self.update_diagnostic(Vec::new(), uri).await;
    }

    async fn shutdown(&self) -> Result<()> {
        Ok(())
    }

    async fn document_highlight(
        &self,
        params: DocumentHighlightParams,
    ) -> Result<Option<Vec<DocumentHighlight>>> {
        let Some((doc, offset)) = self.at(&params.text_document_position_params).await else {
            return Ok(None);
        };

        let highlights = doc
            .index
            .occurrence_at(offset)
            .into_iter()
            .flat_map(|occurrence| doc.index.occurrences_of(occurrence.symbol))
            .map(|occurrence| DocumentHighlight {
                range: doc.span_to_range_utf16(&occurrence.span),
                kind: Some(match occurrence.kind {
                    RefKind::Read => DocumentHighlightKind::READ,
                    RefKind::Decl | RefKind::Write => DocumentHighlightKind::WRITE,
                }),
            })
            .collect::<Vec<_>>();

        Ok((!highlights.is_empty()).then_some(highlights))
    }

    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        let mut completions = keyword_completion_items();

        if let Some((doc, offset)) = self.at(&params.text_document_position).await {
            completions.extend(variable_completion_items(&doc.program, offset));
            completions.extend(function_completion_items(&doc.index));
        }

        Ok(Some(CompletionResponse::Array(completions)))
    }

    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        let Some((doc, offset)) = self.at(&params.text_document_position_params).await else {
            return Ok(None);
        };
        Ok(hover::hover(&doc, offset))
    }

    async fn goto_definition(
        &self,
        params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        let position = params.text_document_position_params;
        let Some((doc, offset)) = self.at(&position).await else {
            return Ok(None);
        };

        Ok(navigation::definition(&doc, offset).map(|range| {
            GotoDefinitionResponse::Scalar(Location {
                uri: position.text_document.uri,
                range,
            })
        }))
    }

    async fn references(&self, params: ReferenceParams) -> Result<Option<Vec<Location>>> {
        let position = params.text_document_position;
        let Some((doc, offset)) = self.at(&position).await else {
            return Ok(None);
        };

        let locations = navigation::references(&doc, offset, params.context.include_declaration)
            .into_iter()
            .map(|range| Location {
                uri: position.text_document.uri.clone(),
                range,
            })
            .collect::<Vec<_>>();

        Ok((!locations.is_empty()).then_some(locations))
    }

    async fn prepare_rename(
        &self,
        params: TextDocumentPositionParams,
    ) -> Result<Option<PrepareRenameResponse>> {
        let Some((doc, offset)) = self.at(&params).await else {
            return Ok(None);
        };
        Ok(navigation::prepare_rename(&doc, offset).map(PrepareRenameResponse::Range))
    }

    async fn rename(&self, params: RenameParams) -> Result<Option<WorkspaceEdit>> {
        let position = params.text_document_position;
        let Some((doc, offset)) = self.at(&position).await else {
            return Ok(None);
        };

        let edits =
            navigation::rename(&doc, offset, &params.new_name).map_err(Error::invalid_params)?;

        Ok(Some(WorkspaceEdit {
            changes: Some(HashMap::from([(position.text_document.uri, edits)])),
            ..Default::default()
        }))
    }

    async fn document_symbol(
        &self,
        params: DocumentSymbolParams,
    ) -> Result<Option<DocumentSymbolResponse>> {
        let Some(doc) = self.get_document(&params.text_document.uri).await else {
            return Ok(None);
        };
        Ok(Some(DocumentSymbolResponse::Nested(
            outline::document_symbols(&doc),
        )))
    }

    async fn folding_range(&self, params: FoldingRangeParams) -> Result<Option<Vec<FoldingRange>>> {
        let Some(doc) = self.get_document(&params.text_document.uri).await else {
            return Ok(None);
        };
        Ok(Some(outline::folding_ranges(&doc)))
    }
}

#[tokio::main]
async fn main() {
    let stdin = tokio::io::stdin();
    let stdout = tokio::io::stdout();

    let (service, socket) = LspService::new(Backend::new);
    Server::new(stdin, stdout, socket).serve(service).await;
}
