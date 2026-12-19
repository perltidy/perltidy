# Test the block types of --dump-block-summary (-dbs):
#  - '-dbt=*' selects any block except nameless blocks, but nameless blocks
#    were listed, with the token before their brace as type ('{', '}' or
#    ';');
#  - '-dbt=closure' missed a nameless block at the start of another block,
#    whose type is '{';
#  - a 'package NAME BLOCK' was listed with type 'class'.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 2;

my $dir  = tempdir( CLEANUP => 1 );
my $file = "$dir/blocks.pl";

my $source = <<'EOS';
use v5.38;
use experimental 'class';
package Bar {
    sub beta { return 1 }
}
class Qux {
    method eps { return 4 }
}
sub f {
    { local $_ = 1; }
    my $x = 1;
    { local $_ = 2; }
    return;
}
EOS

open( my $fh, '>', $file ) or die "cannot write '$file': $!\n";
print {$fh} $source;
close($fh);

# Run -dbs with the given -dbt and return the types and lines of the table
sub dump_blocks {
    my ($dbt) = @_;
    my $out = "$dir/stdout.txt";
    open( my $saved_stdout, '>&', \*STDOUT ) or die "cannot dup STDOUT: $!\n";
    open( STDOUT,           '>',  $out )     or die "cannot write '$out': $!\n";
    Perl::Tidy::perltidy( argv => [ '-npro', '-dbs', '-dbl=0', $dbt, $file ] );
    close(STDOUT);
    open( STDOUT, '>&',    $saved_stdout ) or die "cannot restore STDOUT: $!\n";
    open( my $fh_out, '<', $out )          or die "cannot read '$out': $!\n";
    my @rows;

    while ( my $line = <$fh_out> ) {
        my @fields = split /,/, $line;
        next if ( $fields[1] !~ /^\d+$/ );
        push @rows, "$fields[1]:$fields[4]:$fields[5]\n";
    }
    close($fh_out);
    return join( q{}, @rows );
}

my $expect = <<'EOS';
3:package:Bar
4:sub(0):beta
6:class:Qux
7:method(0):eps
9:sub(0):f
EOS

is( dump_blocks('-dbt=*'), $expect, '-dbt=*: no nameless blocks' );

$expect = <<'EOS';
10:closure:
12:closure:
EOS

is( dump_blocks('-dbt=closure'), $expect, '-dbt=closure: all of them' );
