#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
if ! printf '%s' "$input" | jq -es '
    length == 1 and (.[0] | type == "object" and (.tool_name | type == "string" and length > 0)
        and (.tool_input | type == "object")
        and (if .tool_name == "Bash" then (.tool_input.command | type == "string")
             elif .tool_name == "Read"
             then ([.tool_input.path, .tool_input.pattern, .tool_input.file_path] | any(type == "string"))
             elif (.tool_name | IN("Edit", "Write", "MultiEdit", "NotebookEdit"))
             then ((.tool_input.file_path // .tool_input.notebook_path) | type == "string")
             else true end))
' >/dev/null 2>&1; then
        echo 'Evaluator guard: invalid event; blocked.' >&2
        exit 2
fi
verdict=$(printf '%s' "$input" | perl -MJSON::PP -0777 -e "$(cat <<'PERL'
use strict;
use warnings;

my $event = decode_json(do { local $/; <STDIN> });
die "invalid event\n" unless ref($event) eq 'HASH' && defined($event->{tool_name})
    && !ref($event->{tool_name}) && length($event->{tool_name}) && ref($event->{tool_input}) eq 'HASH';
my $tool = $event->{tool_name};
my $input = $event->{tool_input};
if ($tool eq 'Bash') {
    die "invalid command\n" unless defined($input->{command}) && !ref($input->{command});
} elsif ($tool =~ /\A(?:Edit|Write|MultiEdit|NotebookEdit)\z/) {
    my $path = $input->{file_path} // $input->{notebook_path};
    die "invalid path\n" unless defined($path) && !ref($path);
}

sub normalize {
    my ($value) = @_;
    $value =~ s{/+}{/}g;
    $value =~ s{/(?:\./)+}{/}g;
    while ($value =~ s{(^|/)[^/\s"'`;|&<>]+/\.\.(?=/|$)}{$1}g) {
        $value =~ s{/+}{/}g;
    }
    return $value;
}
sub strings {
    my ($v) = @_;
    return () unless defined $v;
    return map { strings($_) } values %$v if ref($v) eq 'HASH';
    return map { strings($_) } @$v if ref($v) eq 'ARRAY';
    return () if ref($v);
    return ($v);
}
sub mcp_strings {
    my ($v) = @_;
    return () unless defined $v;
    if (ref($v) eq 'HASH') {
        my %body = map { $_ => 1 } qw(fact provenance content text prompt new_string old_string new_source message description);
        return map { $body{$_} ? () : mcp_strings($v->{$_}) } keys %$v;
    }
    return map { mcp_strings($_) } @$v if ref($v) eq 'ARRAY';
    return () if ref($v);
    return ($v);
}
my $boundary = qr{(?:/|$|[\s"'`;|&<>\)\]])};
my $holdout = qr{(?<![\w.\-])\.local/state/reinloom-eval(?=$boundary)};
my $evaluator = qr{(?<![\w.\-])scripts/(?:orchestration-eval\.mjs(?=$boundary)|concierge-eval\.mjs(?=$boundary)|orchestration-eval/(?!records/)|concierge-eval/(?!records/)|evaluator(?=$boundary))};
my @holdout_values;
if ($tool eq 'Bash') {
    @holdout_values = strings($input->{command});
} elsif ($tool =~ /\A(?:Edit|Write|MultiEdit|NotebookEdit)\z/) {
    @holdout_values = map { strings($input->{$_}) } qw(file_path notebook_path);
} elsif ($tool =~ /\A(?:Agent|Task)\z/) {
    @holdout_values = ();
} elsif ($tool =~ /\Amcp__/) {
    @holdout_values = mcp_strings($input);
} else {
    @holdout_values = map { strings($input->{$_}) } qw(path pattern file_path);
}
for my $value (@holdout_values) {
    if (normalize($value) =~ $holdout) { print 'holdout'; exit 0; }
}
if ($tool eq 'Bash') {
    my $command = $input->{command};
    my $normalized = normalize($command);
    if ($normalized =~ $evaluator && $command !~ /\AALLOW_EVALUATOR_EDIT=1\s/) {
        if ($command =~ /(?:^|[\s;&|])(?:rm|tee|cp|mv|install|truncate|ln|chmod|unlink|rsync)\b/m
            || $command =~ /(?:^|[\s;&|])aitools\s+(?:write|edit|replace|copy|move|rm|insert|apply|transform|doc\s+set|md\s+replace|batch|tx\s+commit|link)\b/m
            || $command =~ /(?:^|[\s;&|])(?:sed|perl)(?=\s)[^\n;&|]*?(?:^|\s)(?:--in-place\b|-[a-zA-Z]*i[a-zA-Z]*\b)/m) {
            print 'evaluator'; exit 0;
        }
        while ($normalized =~ /(?:\bof=|(?<![=<>])\d*(?:<>|>{1,2}[|&]?)\s*)["']?([^\s"'`;|&<>]+)/g) {
            if ($1 =~ $evaluator) { print 'evaluator'; exit 0; }
        }
    }
} elsif ($tool =~ /\A(?:Edit|Write|MultiEdit|NotebookEdit)\z/) {
    my $path = $input->{file_path} // $input->{notebook_path};
    if (normalize($path) =~ $evaluator) { print 'evaluator'; exit 0; }
}
print 'allow';
PERL
)") || { echo 'Evaluator guard: invalid input or parser failure; blocked.' >&2; exit 2; }
case $verdict in
        allow) exit 0 ;;
        holdout)
                cat >&2 <<'MSG'
❌ Holdout access blocked

The reserved evaluation data cannot be read or changed from an agent tool.

Use instead:
  Ask the operator to run the evaluation through its approved runner.

There is no override for this block.
MSG
                ;;
        evaluator)
                cat >&2 <<'MSG'
❌ Evaluator write blocked

The evaluator is protected from unintended changes.

Use instead:
  Read the evaluator or ask the operator to authorize its update.

If the operator has authorized the update, use Bash with this prefix:
  ALLOW_EVALUATOR_EDIT=1 <your command>
MSG
                ;;
        *) echo 'Evaluator guard: invalid parser result; blocked.' >&2 ;;
esac
exit 2
