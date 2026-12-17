# Test that -sfp does not add a space between a function name and its paren
# where perl may take the function name for a filehandle or an indirect
# object: after a file test operator, or after a builtin function which takes
# a filehandle or an indirect object, directly or after its opening paren.
# There, a space would give a syntax error, or a different meaning, when the
# sub is declared after it.  The space is still added elsewhere.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
if ( -e filename() ) { print "I'm here\n"; }
print header();
print( header() );
my $n = fileno( to_filehandle($in) );
close to_filehandle($in);
my @s = sort( by_name(@list) );
my $x = lc( header() );
push @list, header();
sub filename      { return $0 }
sub header        { return "x\n" }
sub to_filehandle { return \*STDOUT }
sub by_name       { return @_ }
EOS

my $expect = <<'EOS';
if ( -e filename() ) { print "I'm here\n"; }
print header();
print( header() );
my $n = fileno( to_filehandle($in) );
close to_filehandle($in);
my @s = sort( by_name(@list) );
my $x = lc( header () );
push @list, header ();
sub filename      { return $0 }
sub header        { return "x\n" }
sub to_filehandle { return \*STDOUT }
sub by_name       { return @_ }
EOS

plan tests => 2;

foreach my $run ( 1, 2 ) {
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', '-sfp' ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    is( $output, $expect, "-sfp, run $run" );
    $source = $output;
}
