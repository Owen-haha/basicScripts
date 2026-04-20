#!/usr/bin/perl -w
use strict;
die "Usage:\tperl $0 [input] [output]\n" unless (@ARGV == 2);
my ($inf, $outf) = (@ARGV);
my (@tmp) = ();

print STDERR "Program Start...\n";

if ($inf =~ /\.gz/) { open IN,"gzip -dc $inf |"|| die $!;
} else { open IN, $inf || die $!;}
while(<IN>) {

}
close IN;

############### Output
open OUT,"> $outf" || die $!;
close OUT;

print STDERR "Program End!\n";

############# Subfunction
sub max{
	my $max = shift @_;
	foreach(@_) {
		$max = $_ if ($max < $_);
	}
	return $max;
}

