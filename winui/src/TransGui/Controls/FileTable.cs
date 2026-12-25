using Microsoft.UI.Xaml.Input;
using TransGui.Core;
using Windows.System;

namespace TransGui.Controls;

/// <summary>Binds a <see cref="FileTree"/> to a table; used by the Files tab and the Add torrent dialog.</summary>
internal sealed class FileTable
{
    private readonly Action<FileNode, bool> _check;

    public FileTree Tree { get; } = new();
    public TableView View { get; } = new() { ExternalSort = true };

    public FileTable(bool sizeOnly, Action<FileNode, bool> check)
    {
        _check = check;
        List<TableColumn> columns =
        [
            TableColumn.For<FileNode>(0, "File name", sizeOnly ? 560 : 350, DisplayName,
                create: () => new FileCell(ToggleExpand, check),
                update: (e, n) => ((FileCell)e).Set(n, IsTree, DisplayName(n), View.RowFontSize)),
            TableColumn.For<FileNode>(1, "Size", 90, n => Fmt.Size(n.Size), align: CellAlign.Right)
        ];
        if (!sizeOnly)
            columns.AddRange(
            [
                TableColumn.For<FileNode>(2, "Done", 80, n => Fmt.Size(n.Done), align: CellAlign.Right),
                TableColumn.For<FileNode>(3, "%", 80, n => Fmt.Percent(n.Progress), create: () => new ProgressCell(),
                    update: (e, n) => ((ProgressCell)e).Set(n.Progress, View.RowFontSize)),
                TableColumn.For<FileNode>(4, "Priority", 100, n => Fmt.Priority(n.Priority), align: CellAlign.Center)
            ]);
        View.SetColumns(columns);
        View.SortChanged += Refresh;
        View.RowKeyDown += OnKeyDown;
    }

    private bool IsTree => (FileSort)View.SortColumn == FileSort.Name;

    private string DisplayName(FileNode n) => IsTree ? n.Name : n.Path[Math.Min(Tree.CommonPrefixLength, n.Path.Length)..];

    public void Refresh() => View.SetRows(Tree.Rows((FileSort)View.SortColumn, View.SortDescending));

    private void ToggleExpand(FileNode n)
    {
        n.IsExpanded = !n.IsExpanded;
        Refresh();
    }

    private void OnKeyDown(KeyRoutedEventArgs e)
    {
        if (View.CurrentRow is not FileNode n) return;
        switch (e.Key)
        {
            case VirtualKey.Space:
                _check(n, n.IsChecked != true);
                e.Handled = true;
                break;
            case VirtualKey.Left when IsTree && n is { IsFolder: true, IsExpanded: true }:
            case VirtualKey.Right when IsTree && n is { IsFolder: true, IsExpanded: false }:
                ToggleExpand(n);
                e.Handled = true;
                break;
            case VirtualKey.Left when IsTree && n.Parent is not null:
                View.SelectOnly(n.Parent);
                View.FocusRows();
                e.Handled = true;
                break;
        }
    }
}
